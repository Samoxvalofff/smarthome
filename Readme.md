Умный дом — вариант 14

Монады
Monad[M[_]] Трейт с pure, flatMap, map 
Reader[Env, A] Чтение конфигурации без передачи явного параметра 
Writer[Log, A] Накопление лога рядом с вычислением 
State[S, A] управление изменяемым состоянием 
IO[A] Отделение описания эффекта от его исполнения 

Предметная область (Domain.scala)
Reader (HomeReader): currentTariff, shouldHeat, shouldCool, safeToEnable — читают HomeConfig
Writer (HomeWriter): switchDevice, logTariff, logConsumption — объясняют почему что-то произошло
State (HomeState): switchDevice, setTemperature, tickHour, autoAdjust — переходы состояния

Сценарий (Scenario.scala)
Меню реализовано через List[(String, HomeState => IO[HomeState])] — без match/case по числу
Рекурсивный цикл через IO 
unsafeRun() вызывается — в Main
