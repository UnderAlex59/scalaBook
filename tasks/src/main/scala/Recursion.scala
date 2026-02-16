object Recursion extends App {
    def maxTailRec(list: List[Int]): Option[Int] = {
        @annotation.tailrec
        def loop(list: List[Int], max: Int): Int = list match {
            case Nil => max
            case head :: tail => loop(tail, Math.max(head, max))
        }

        list match {
            case Nil => None
            case head :: tail => Some(loop(tail, head))
        }
    }

    println(maxTailRec(List.empty))
    println(maxTailRec(List(1)))
    println(maxTailRec(List(1, 2, 3, 4, 5)))

    def countOccurrences[A](list: List[A], target: A): Unit = {
        @annotation.tailrec
        def loop(list: List[A], init: Int): Int = list match {
            case Nil => init
            case head :: tail => loop(tail, init + {if(head == target) 1 else 0})
        }
        println(loop(list, 0))
    }

    countOccurrences(List.empty, 1)             
    countOccurrences(List(1, 2, 3), 1)        
    countOccurrences(List(1, 2, 3, 2, 4, 2), 2)

    def isPrime(n: Int): Boolean = {
        @annotation.tailrec
        def loop(remaining: List[Int]): Boolean = remaining match {
            case Nil => true
            case head :: tail if (n % head) != 0 => loop(tail)
            case _ => false
        }
        loop((2 to Math.round(Math.sqrt(n).toFloat)).toList)
    }
    println(isPrime(11))
    println(isPrime(12))


    def reverseTailRec[A](list: List[A]): List[A] = {
        def loop(remaining: List[A], res: List[A]): List[A] = remaining match {
            case Nil => res
            case list => loop(list.init, res :+ list.last) 
        }
        loop(list, Nil)
    }

    println(reverseTailRec(List.empty))          // List()
    println(reverseTailRec(List(1)))             // List(1)
    println(reverseTailRec(List(1, 2, 3, 4, 5))) // List(5, 4, 3, 2, 1)
}
