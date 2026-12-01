package netdiag.effect

final class IO[A](private val thunk: () => A):
  def run(): A = thunk()

  def map[B](f: A => B): IO[B] =
    IO(() => f(thunk()))

  def flatMap[B](f: A => IO[B]): IO[B] =
    IO(() => f(thunk()).thunk())

  def guarantee(finalizer: IO[Unit]): IO[A] = IO.delay {
    try thunk()
    finally finalizer.thunk()
  }

  def handleErrorWith(f: Throwable => IO[A]): IO[A] = IO.delay {
    try thunk()
    catch case scala.util.control.NonFatal(error) => f(error).thunk()
  }

object IO:
  def pure[A](value: A): IO[A] = IO(() => value)

  def delay[A](value: => A): IO[A] = IO(() => value)

  def defer[A](value: => IO[A]): IO[A] = IO(() => value.thunk())

  val unit: IO[Unit] = pure(())

  def traverse[A, B](values: List[A])(f: A => IO[B]): IO[List[B]] =
    values.foldLeft(pure(List.empty[B])) { (acc, value) =>
      acc.flatMap(results => defer(f(value)).map(_ :: results))
    }.map(_.reverse)

  def loop(step: IO[Boolean]): IO[Unit] = IO.delay {
    while step.thunk() do ()
  }
