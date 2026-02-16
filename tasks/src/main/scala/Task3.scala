import java.io.BufferedReader
import java.io.FileReader
import java.io.File
object Task3 extends App {
  val file = new BufferedReader(new FileReader(new File("test3.txt")))
  val m_n = file.readLine().split(" ").map(_.toInt)
  val size = m_n.head
  val max_lim = m_n.last
  val seq_x = file.readLine().split(" ").map(_.toInt)
  val seq_y = (max_lim +: seq_x.map(_ - 1)).filter(y => !seq_x.contains(y) && y <= max_lim)
  val seq_res = for {
    y <- seq_y
  } yield seq_x.filter(_ < y).foldLeft(y)(_ - _)
  println(seq_res.max)
}
