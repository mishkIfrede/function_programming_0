package cli
import scala.io.StdIn

trait UserInterface {
    def printLine(line: String): Unit

    def readString(): String

    def readInt(): Int

    def readString(prompt: String): String = {
      printLine(prompt)
      readString()
    }

    def readInt(prompt: String): Option[Int] =
      readString(prompt).trim.toIntOption
}

case object CLI extends UserInterface {
  override def printLine(line: String): Unit = println(line)

  override def readString(): String = StdIn.readLine()

  override def readInt(): Int = StdIn.readInt()
}
// адаптер дляя UserInterface - оборачивает все предшествуюющщие методы в IO
class IO_CLI(ui: UserInterface) {
  def printLine(line: String): IO[Unit] = IO(() => ui.printLine(line))

  def readString(): IO[String] = IO(() => ui.readString())

  def readString(prompt: String): IO[String] = IO(() => ui.readString(prompt))

  def readInt(): IO[Int] = IO(() => ui.readInt())

  def readInt(prompt: String): IO[Option[Int]] = IO(() => ui.readInt(prompt))
}