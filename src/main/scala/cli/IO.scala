package cli
// реализация IO-монады - её суть в том, что мы откладываем выполнения операций ввода-вывода в один запуск (в Commands),
// тем самым делая Menu максимально чистым классом
case class IO[+T](run: () => T) {
  def map[X](f: T => X): IO[X] = {
    IO(() => f(run()))
  }

  def flatMap[X](f: T => IO[X]): IO[X] = {
    IO(() => f(run()).run())
  }

  //связывает шаги вида IO[Either[E, A]], прерывая цепочку при Left, тем самы не надо разбирать Either вручную
  def flatMapEither[E, A, B](f: A => IO[Either[E, B]])(implicit ev: T <:< Either[E, A]): IO[Either[E, B]] = {
    flatMap {
      t =>
        ev(t) match {
          case Left(err) => IO.pure(Left(err))
          case Right(valA) => f(valA)
        }
    }
  }
}
object IO {
  // оборачивает уже готовое значение в IO без побочных эффектов
  def pure[T](value: T): IO[T] = IO(() => value)

  // пустое действие - в программе работает как заглушка в некоторых ветвлениях
  val unit: IO[Unit] = pure(())

  // аналог foreach, но для эффектов: выполняет IO для каждого элемента по очереди
  def traverse_[A](list: Iterable[A])(f: A => IO[Unit]): IO[Unit] =
    list.foldLeft(unit)((acc, item) => acc.flatMap(_ => f(item)))
}
