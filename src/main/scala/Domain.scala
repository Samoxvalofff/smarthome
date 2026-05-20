package smarthome


final case class HomeConfig(
                             comfortTempMin: Double,   // минимальная комфортная температура
                             comfortTempMax: Double,   // максимальная комфортная температура
                             dayTariff:      Double,   // тариф днём (руб/кВт·ч)
                             nightTariff:    Double,   // тариф ночью (руб/кВт·ч)
                             dayHourStart:   Int,      // начало дневного тарифа (включительно)
                             dayHourEnd:     Int,      // конец дневного тарифа (включительно)
                             maxLoad:        Double    // максимальная нагрузка (кВт)
                           )

// Устройства умного дома

sealed trait Device {
  def name:    String
  def powerKw: Double
}

case object Heater      extends Device { val name = "Обогреватель";       val powerKw = 2.0 }
case object AirCond     extends Device { val name = "Кондиционер";        val powerKw = 1.5 }
case object WashMachine extends Device { val name = "Стиральная машина";  val powerKw = 2.2 }
case object Dishwasher  extends Device { val name = "Посудомойка";        val powerKw = 1.8 }
case object Lights      extends Device { val name = "Освещение";          val powerKw = 0.3 }

val allDevices: List[Device] = List(Heater, AirCond, WashMachine, Dishwasher, Lights)


// Состояние дома для State


final case class HomeState(
                            currentTemp:   Double,
                            activeDevices: Set[Device],
                            totalConsumed: Double,
                            currentHour:   Int
                          )

object HomeState {
  // Начальное состояние
  val initial: HomeState = HomeState(
    currentTemp   = 20.0,
    activeDevices = Set.empty,
    totalConsumed = 0.0,
    currentHour   = 8
  )
}



object HomeReader {

  // Название текущего тарифа
  def currentTariff(hour: Int): Reader[HomeConfig, String] =
    Reader.asks { cfg =>
      if hour >= cfg.dayHourStart && hour <= cfg.dayHourEnd
      then s"Дневной (${cfg.dayTariff} руб/кВт·ч)"
      else s"Ночной (${cfg.nightTariff} руб/кВт·ч)"
    }

  // Числовое значение тарифа для расчётов
  def tariffRate(hour: Int): Reader[HomeConfig, Double] =
    Reader.asks { cfg =>
      if hour >= cfg.dayHourStart && hour <= cfg.dayHourEnd
      then cfg.dayTariff
      else cfg.nightTariff
    }

  // Нужно ли включить обогрев
  def shouldHeat(temp: Double): Reader[HomeConfig, Boolean] =
    Reader.asks(cfg => temp < cfg.comfortTempMin)

  // Нужно ли включить охлаждение
  def shouldCool(temp: Double): Reader[HomeConfig, Boolean] =
    Reader.asks(cfg => temp > cfg.comfortTempMax)

  // Безопасно ли включить устройство при текущей нагрузке
  def safeToEnable(device: Device, currentLoad: Double): Reader[HomeConfig, Boolean] =
    Reader.asks(cfg => currentLoad + device.powerKw <= cfg.maxLoad)
}


// WRITER


object HomeWriter {

  // Логируем переключение устройства
  def switchDevice(
                    device:  Device,
                    enable:  Boolean,
                    devices: Set[Device],
                    reason:  String
                  ): Writer[String, Set[Device]] = {
    val action     = if enable then "включено" else "выключено"
    val newDevices = if enable then devices + device else devices - device
    val load       = newDevices.toList.map(_.powerKw).sum
    for
      _   <- Writer.tell(s"[Устройство] ${device.name} $action. Причина: $reason")
      _   <- Writer.tell(s"[Нагрузка]   Суммарная нагрузка: $load кВт")
      res <- Writer.pure(newDevices)
    yield res
  }

  // Логируем тариф
  def logTariff(hour: Int, tariff: String): Writer[String, Unit] =
    Writer.tell(s"[Тариф]      Час $hour: $tariff")

  // Логируем потребление
  def logConsumption(added: Double, total: Double): Writer[String, Unit] =
    for
      _ <- Writer.tell(f"[Потребление] Добавлено: $added%.2f кВт·ч")
      _ <- Writer.tell(f"[Потребление] Итого:     $total%.2f кВт·ч")
    yield ()
}


// STATE


object HomeTransitions {

  // текущая нагрузка
  private def loadOf(devices: Set[Device]): Double =
    devices.toList.map(_.powerKw).sum

  // Включить или выключить устройство
  def switchDevice(
                    device: Device,
                    enable: Boolean,
                    config: HomeConfig
                  ): State[HomeState, Vector[String]] =
    State { st =>
      val load      = loadOf(st.activeDevices)
      val canEnable = HomeReader.safeToEnable(device, load).run(config)
      val alreadyOn = st.activeDevices.contains(device)

      val writerResult: Writer[String, Set[Device]] =
        if enable && !canEnable then
          for
            _ <- Writer.tell(s"[Отказ] ${device.name} не включён: " +
              s"превышение лимита ${config.maxLoad} кВт")
            r <- Writer.pure(st.activeDevices)
          yield r
        else if enable && alreadyOn then
          Writer.tell(s"[Инфо] ${device.name} уже включён")
            .flatMap(_ => Writer.pure(st.activeDevices))
        else if !enable && !alreadyOn then
          Writer.tell(s"[Инфо] ${device.name} и так выключен")
            .flatMap(_ => Writer.pure(st.activeDevices))
        else
          val reason = if enable then "ручное включение" else "ручное выключение"
          HomeWriter.switchDevice(device, enable, st.activeDevices, reason)

      val (newDevices, log) = writerResult.run
      (log, st.copy(activeDevices = newDevices))
    }

  // Установить температуру
  def setTemperature(temp: Double): State[HomeState, Unit] =
    State.modify(st => st.copy(currentTemp = temp))

  // Перейти к следующему часу + накопить потребление
  def tickHour(config: HomeConfig): State[HomeState, Vector[String]] =
    State { st =>
      val nextHour = (st.currentHour + 1) % 24
      val load     = loadOf(st.activeDevices)
      val consumed = load * 1.0
      val rate     = HomeReader.tariffRate(nextHour).run(config)
      val cost     = consumed * rate
      val newTotal = st.totalConsumed + consumed
      val tariff   = HomeReader.currentTariff(nextHour).run(config)

      val writerResult: Writer[String, Unit] =
        for
          _ <- HomeWriter.logTariff(nextHour, tariff)
          _ <- HomeWriter.logConsumption(consumed, newTotal)
          _ <- Writer.tell(f"[Стоимость]  За час: $cost%.2f руб")
        yield ()

      val (_, log) = writerResult.run
      (log, st.copy(currentHour = nextHour, totalConsumed = newTotal))
    }

  // Автоматически скорректировать
  def autoAdjust(config: HomeConfig): State[HomeState, Vector[String]] =
    State { st =>
      val heat = HomeReader.shouldHeat(st.currentTemp).run(config)
      val cool = HomeReader.shouldCool(st.currentTemp).run(config)
      val load = loadOf(st.activeDevices)

      val writerResult: Writer[String, Set[Device]] =
        if heat then
          if HomeReader.safeToEnable(Heater, load).run(config) then
            HomeWriter.switchDevice(
              Heater, enable = true, st.activeDevices,
              s"автоматика: ${st.currentTemp}°C < мин ${config.comfortTempMin}°C"
            )
          else
            Writer.tell("[Автоматика] Нужен обогрев, но нагрузка превышает лимит!")
              .flatMap(_ => Writer.pure(st.activeDevices))
        else if cool then
          if HomeReader.safeToEnable(AirCond, load).run(config) then
            HomeWriter.switchDevice(
              AirCond, enable = true, st.activeDevices,
              s"автоматика: ${st.currentTemp}°C > макс ${config.comfortTempMax}°C"
            )
          else
            Writer.tell("[Автоматика] Нужно охлаждение, но нагрузка превышает лимит!")
              .flatMap(_ => Writer.pure(st.activeDevices))
        else
          Writer.tell(s"[Автоматика] Температура ${st.currentTemp}°C в норме.")
            .flatMap(_ => Writer.pure(st.activeDevices))

      val (newDevices, log) = writerResult.run
      (log, st.copy(activeDevices = newDevices))
    }

  // Прочитать строки статуса
  def statusLines: State[HomeState, Vector[String]] =
    State.gets { st =>
      val deviceList =
        if st.activeDevices.isEmpty then Vector("  (нет активных устройств)")
        else st.activeDevices.toVector.map(d => s"  • ${d.name} (${d.powerKw} кВт)")
      val load   = loadOf(st.activeDevices)
      val tariff = s"час ${st.currentHour}: "
      Vector(
        f"  Температура:    ${st.currentTemp}%5.1f °C",
        f"  Текущий час:    ${st.currentHour}%2d:00",
        f"  Нагрузка:       $load%4.1f кВт",
        f"  Потреблено:     ${st.totalConsumed}%6.2f кВт·ч",
        "  Включённые устройства:"
      )
    }
}