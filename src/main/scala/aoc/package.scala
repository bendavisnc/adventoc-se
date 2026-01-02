package aoc

trait InputContextProvider {

  def input(): String =
    io.Source.fromResource(this.getClass.getPackageName.replace('.', '/') + "/input.txt").mkString
}

def time[A](block: => A): A = {
  val start  = System.nanoTime()
  val result = block
  val end    = System.nanoTime()
  println(s"Elapsed time: ${(end - start) / 1e6} ms")
  result
}
