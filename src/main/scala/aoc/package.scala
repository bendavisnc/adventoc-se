package aoc

trait InputContextProvider {

  def input(): String =
    io.Source.fromResource(this.getClass.getPackageName.replace('.', '/') + "/input.txt").mkString
}
