package smarthome

// IO  ИНТЕРАКТИВНЫЙ СЦЕНАРИЙ

object Scenario {

  val defaultConfig: HomeConfig = HomeConfig(
    comfortTempMin = 18.0,
    comfortTempMax = 26.0,
    dayTariff      = 5.20,
    nightTariff    = 2.10,
    dayHourStart   = 7,
    dayHourEnd     = 23,
    maxLoad        = 5.0
  )

  //Вспомогательные IO-функции

  def printLines(lines: Vector[String]): IO[Unit] =
    lines.foldLeft(IO.pure(()))((acc, line) => acc.flatMap(_ => IO.println(line)))

  val separator: IO[Unit] = IO.println("─" * 45)

  def readDouble(prompt: String): IO[Double] =
    IO.print(prompt).flatMap { _ =>
      IO.readLine.flatMap { input =>
        input.toDoubleOption match
          case Some(d) => IO.pure(d)
          case None    => IO.println("Введите корректное число.").flatMap(_ => readDouble(prompt))
      }
    }

  def readInt(prompt: String): IO[Int] =
    IO.print(prompt).flatMap { _ =>
      IO.readLine.flatMap { input =>
        input.toIntOption match
          case Some(n) => IO.pure(n)
          case None    => IO.println("Введите целое число.").flatMap(_ => readInt(prompt))
      }
    }

  // Пункты меню

  type MenuEntry = (String, HomeState => IO[HomeState])

  def menuEntries(config: HomeConfig): List[MenuEntry] = List(
    "Посмотреть состояние дома"   -> actionStatus(config),
    "Изменить температуру"         -> actionSetTemp,
    "Управление устройством"       -> actionDevice(config),
    "Включить режим автоматики"    -> actionAutoAdjust(config),
    "Перейти к следующему часу"    -> actionTickHour(config),
    "Выйти"                        -> actionExit
  )

  //Реализации действий

  def actionStatus(config: HomeConfig): HomeState => IO[HomeState] = st =>
    val tariffStr = HomeReader.currentTariff(st.currentHour).run(config)
    val (lines, _) = HomeTransitions.statusLines.run(st)
    printLines(lines)
      .flatMap(_ => IO.println(s"  Тариф сейчас: $tariffStr"))
      .map(_ => st)

  val actionSetTemp: HomeState => IO[HomeState] = st =>
    readDouble("Введите новую температуру (°C): ").flatMap { temp =>
      val (_, newSt) = HomeTransitions.setTemperature(temp).run(st)
      IO.println(f"Температура установлена: ${newSt.currentTemp}%.1f °C").map(_ => newSt)
    }

  def actionDevice(config: HomeConfig): HomeState => IO[HomeState] = st =>
    val indexed    = allDevices.zipWithIndex
    val deviceMenu = indexed.map { case (d, i) => s"  ${i + 1}. ${d.name} (${d.powerKw} кВт)" }
    IO.println("\nДоступные устройства:").flatMap { _ =>
      printLines(deviceMenu.toVector).flatMap { _ =>
        readInt("Номер устройства (0 — отмена): ").flatMap { idx =>
          if idx == 0 then IO.pure(st)
          else
            allDevices.lift(idx - 1) match
              case None =>
                IO.println("Нет такого устройства.").map(_ => st)
              case Some(device) =>
                IO.println(s"${device.name}: 1 — включить, 2 — выключить, 0 — отмена")
                  .flatMap(_ => IO.readLine)
                  .flatMap { choice =>
                    choice.trim match
                      case "0" => IO.pure(st)
                      case c   =>
                        val enable = c == "1"
                        val (log, newSt) = HomeTransitions.switchDevice(device, enable, config).run(st)
                        printLines(log).map(_ => newSt)
                  }
        }
      }
    }

  def actionAutoAdjust(config: HomeConfig): HomeState => IO[HomeState] = st =>
    val (log, newSt) = HomeTransitions.autoAdjust(config).run(st)
    printLines(log).map(_ => newSt)

  def actionTickHour(config: HomeConfig): HomeState => IO[HomeState] = st =>
    val (log, newSt) = HomeTransitions.tickHour(config).run(st)
    printLines(log).map(_ => newSt)

  // Сигнал выхода
  val actionExit: HomeState => IO[HomeState] = st =>
    IO.println("До свидания!").map(_ => st.copy(currentHour = -1))

  //Меню и главный цикл

  def printMenu(entries: List[MenuEntry]): IO[Unit] = {
    val lines = entries.zipWithIndex.map { case ((label, _), i) => s"  ${i + 1}. $label" }
    IO.println("\n                          ")
      .flatMap(_ => IO.println("           УМНЫЙ ДОМ — МЕНЮ              "))
      .flatMap(_ => lines.foldLeft(IO.pure(()))((acc, l) => acc.flatMap(_ => IO.println(l))))
  }

  // показать меню → прочитать выбор → выполнить действие
  def step(st: HomeState, entries: List[MenuEntry]): IO[HomeState] =
    printMenu(entries).flatMap { _ =>
      readInt("Ваш выбор: ").flatMap { idx =>
        entries.lift(idx - 1) match
          case None              => IO.println("Нет такого пункта.").map(_ => st)
          case Some((_, action)) => separator.flatMap(_ => action(st))
      }
    }

  // Рекурсивный цикл
  def loop(st: HomeState, entries: List[MenuEntry]): IO[Unit] =
    step(st, entries).flatMap { newSt =>
      if newSt.currentHour == -1 then IO.pure(())
      else loop(newSt, entries)
    }


  val program: IO[Unit] =
    IO.println("")
      .flatMap(_ => IO.println("Добро пожаловать в Умный Дом!"))
      .flatMap(_ => IO.println(s"Конфигурация: " +
        s"${defaultConfig.comfortTempMin}–${defaultConfig.comfortTempMax} °C, " +
        s"макс. нагрузка ${defaultConfig.maxLoad} кВт"))
      .flatMap(_ => loop(HomeState.initial, menuEntries(defaultConfig)))
}


//ГЛАВНАЯ ТОЧКА ВХОДА

object Main extends App {
  Scenario.program.unsafeRun()
}