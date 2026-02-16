import java.io.BufferedReader
import java.io.FileReader

object Task2 extends App {
  val file = new BufferedReader(new FileReader("test2.txt")) 
  val data_size: Int = file.readLine().toInt
  for (i <- 0 until data_size) {
    val workers_count = file.readLine().toInt
    val workers_power = file.readLine().split(" ").map(_.toInt).sortBy(value => value).reverse
    val res = workers_power.reduce((left, rigth) => (left -1) + (rigth -1))
    println {
        if (res >= 0) "Yes"
        else "No"
    }
  }
}

