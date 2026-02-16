object Factorial extends App {
    def factorial(init: Int): Int = {
        def loop(value: Int, acc: Int): Int = value match {
            case value if value == 0 => acc
            case value if value > 0 => loop(value - 1, acc * value) 
        }
        loop(init, 1)
    }

    for(i <- 0 to 10) println(factorial(i))
}
