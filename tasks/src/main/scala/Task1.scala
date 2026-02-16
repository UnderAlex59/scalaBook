import scala.io.StdIn
import java.io.FileReader
import java.io.BufferedReader
import scala.collection.mutable.HashMap

object Task1 extends App {
  val file = new BufferedReader(new FileReader("test1.txt")) 
  val data_size: Int = file.readLine().toInt
  val canonMap = "TINKOFF".toCharArray().groupMapReduce(id => id)(_ => 1)(_ + _)
  for (i <- 0 until data_size) {
    val line = file.readLine().toCharArray().groupMapReduce(id => id)(_ => 1)(_ + _)
    if (canonMap.equals(line)) println("Yes")
    else println("No")
  }
}