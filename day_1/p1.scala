
import java.io.FileInputStream
import scala.io.BufferedSource

@main def main(): Unit =
  val stream = new FileInputStream("data.txt")
  val source = new BufferedSource(stream)
  val ids = source.getLines().map(_.toInt)
  val totals = ids.foldLeft(Map[Int, Int]())((acc, i) => acc + ((i, acc.getOrElse(i, 0) + 1)))
  val topThree = totals.toList.sortBy((i, c) => c)(using Ordering[Int].reverse).take(3).map((i, _) => i)
  val total = topThree.reduce((a, b) => a*b)
  print(total)
  
  