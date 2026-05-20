package smarthome

trait Monad[M[_]] {
  def pure[A](a: A): M[A]
  def flatMap[A, B](ma: M[A])(f: A => M[B]): M[B]
  def map[A, B](ma: M[A])(f: A => B): M[B] =
    flatMap(ma)(a => pure(f(a)))
}


// READER[Env, A]

final case class Reader[Env, A](run: Env => A) {

  def flatMap[B](f: A => Reader[Env, B]): Reader[Env, B] =
    Reader(env => f(run(env)).run(env))

  def map[B](f: A => B): Reader[Env, B] =
    Reader(env => f(run(env)))
}

object Reader {
  // pure: игнорирует окружение, просто возвращает значение
  def pure[Env, A](a: A): Reader[Env, A] = Reader(_ => a)

  // ask: возвращает само окружение как значение
  def ask[Env]: Reader[Env, Env] = Reader(env => env)

  // asks: возвращает часть окружения, выбранную функцией f
  def asks[Env, A](f: Env => A): Reader[Env, A] = Reader(f)

  given readerMonad[Env]: Monad[[A] =>> Reader[Env, A]] with
    def pure[A](a: A): Reader[Env, A]                                        = Reader.pure(a)
    def flatMap[A, B](ma: Reader[Env, A])(f: A => Reader[Env, B]): Reader[Env, B] = ma.flatMap(f)
}


// WRITER[Log, A]

final case class Writer[Log, A](run: (A, Vector[Log])) {

  def flatMap[B](f: A => Writer[Log, B]): Writer[Log, B] = {
    val (a, log1)  = run
    val (b, log2)  = f(a).run
    Writer((b, log1 ++ log2))
  }

  def map[B](f: A => B): Writer[Log, B] =
    Writer((f(run._1), run._2))

  def value: A             = run._1
  def log: Vector[Log]     = run._2
}

object Writer {
  // pure: заворачиваем значение с пустым логом
  def pure[Log, A](a: A): Writer[Log, A] = Writer((a, Vector.empty))

  // tell: записываем сообщение в лог, значение — Unit
  def tell[Log](msg: Log): Writer[Log, Unit] = Writer(((), Vector(msg)))

  given writerMonad[Log]: Monad[[A] =>> Writer[Log, A]] with
    def pure[A](a: A): Writer[Log, A]                                          = Writer.pure(a)
    def flatMap[A, B](ma: Writer[Log, A])(f: A => Writer[Log, B]): Writer[Log, B] = ma.flatMap(f)
}


// STATE[S, A]

final case class State[S, A](run: S => (A, S)) {

  def flatMap[B](f: A => State[S, B]): State[S, B] =
    State { s =>
      val (a, s1) = run(s)
      f(a).run(s1)
    }

  def map[B](f: A => B): State[S, B] =
    State { s =>
      val (a, s1) = run(s)
      (f(a), s1)
    }
}

object State {
  // pure: не меняет состояние, просто возвращает значение
  def pure[S, A](a: A): State[S, A] = State(s => (a, s))

  // get: возвращает текущее состояние как значение
  def get[S]: State[S, S] = State(s => (s, s))

  // set: заменяет состояние на новое, возвращает Unit
  def set[S](s: S): State[S, Unit] = State(_ => ((), s))

  // modify: изменяет состояние функцией f
  def modify[S](f: S => S): State[S, Unit] = State(s => ((), f(s)))

  // gets: читает часть состояния функцией f
  def gets[S, A](f: S => A): State[S, A] = State(s => (f(s), s))

  given stateMonad[S]: Monad[[A] =>> State[S, A]] with
    def pure[A](a: A): State[S, A]                                       = State.pure(a)
    def flatMap[A, B](ma: State[S, A])(f: A => State[S, B]): State[S, B] = ma.flatMap(f)
}


// IO[A]

final case class IO[A](unsafeRun: () => A) {

  def flatMap[B](f: A => IO[B]): IO[B] =
    IO(() => f(unsafeRun()).unsafeRun())

  def map[B](f: A => B): IO[B] =
    IO(() => f(unsafeRun()))
}

object IO {
  // pure: оборачиваем уже готовое значение, без эффектов
  def pure[A](a: A): IO[A] = IO(() => a)

  // delay: оборачиваем выражение с эффектом 
  def delay[A](a: => A): IO[A] = IO(() => a)
  
  def print(msg: String): IO[Unit]   = delay(scala.Console.print(msg))
  def println(msg: String): IO[Unit] = delay(scala.Console.println(msg))


  val readLine: IO[String] = delay(scala.io.StdIn.readLine())

  given ioMonad: Monad[IO] with
    def pure[A](a: A): IO[A]                           = IO.pure(a)
    def flatMap[A, B](ma: IO[A])(f: A => IO[B]): IO[B] = ma.flatMap(f)
}