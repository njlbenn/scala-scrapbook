import scala.reflect.ClassTag

object HelloMe {
  def main (args: Array[String]): Unit = {
    val greeting = if (args.length > 0) args(0) else Module[Neil].name
    println("Hello, " + greeting)
  }

  class Neil
  class Module private(val name: String)
  object Module {
    def apply[T](implicit ct: ClassTag[T]): Module =
      new Module(ct.runtimeClass.getSimpleName)
  }
}
