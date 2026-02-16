object HigherOrderedFunc extends App {
  def map[A, B](as: List[A])(f: A => B): List[B] = as match {
    case Nil => Nil
    case head :: next => f(head) :: map(next)(f)
  }


  println(map(List(1,2,3,4,5))(_*2))
  println(map(List("a", "b"))(_.toUpperCase))

  def validatorFactory[A](predicate: A => Boolean, errorMessage: String): A => Either[String, A] = item => {
    if (predicate(item)) Right(item)
    else Left(errorMessage)
  }
    
    val ageValidator = validatorFactory[Int](_ >= 18, "Age must be >= 18")
    val emailValidator = validatorFactory[String](_.contains("@"), "Invalid email format")

    // Применяем валидаторы
    println(ageValidator(25))    // Right(25)
    println(ageValidator(16))    // Left("Age must be >= 18")
    println(emailValidator("test@example.com")) // Right("test@example.com")
    println(emailValidator("invalid")) 
}
