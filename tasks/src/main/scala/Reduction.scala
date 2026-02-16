object Reduction extends App {
    sealed trait Expr

    case class Num(value: Int) extends Expr
    case class Add(left: Expr, right: Expr) extends Expr
    case class Sub(left: Expr, right: Expr) extends Expr
    case class Mul(left: Expr, right: Expr) extends Expr
    case class Var(name: String) extends Expr

    def oneStepReduction(expr: Expr): Expr = expr match {
        case Add(left: Num, right: Num) => Num(left.value + right.value)
        case Add(left, right) => Add(oneStepReduction(left), oneStepReduction(right))
        case Sub(left: Num, right: Num) => Num(left.value - right.value)
        case Sub(left, right) => Sub(oneStepReduction(left), oneStepReduction(right))
        case Mul(left: Num, right: Num) => Num(left.value * right.value)
        case Mul(left, right) => Mul(oneStepReduction(left), oneStepReduction(right))
        case simple => simple
    }
    println(oneStepReduction(Add(Num(2), Num(3))))
    println(oneStepReduction(Add(Var("x"), Mul(Num(2), Num(3)))))
    println(oneStepReduction(Mul(Var("y"), Sub(Var("x"), Num(1)))))

    def isCanonical(expr: Expr): Boolean = oneStepReduction(expr) == expr
    println(isCanonical(Num(5)))
    println(isCanonical(Var("x")))
    println(isCanonical(Add(Num(2), Num(3))))
    println(isCanonical(Add(Var("x"), Num(3))))

    def reduction(expr: Expr): Expr = {
        if (isCanonical(expr)) expr
        else reduction(oneStepReduction(expr))
    }

    println(reduction(Add(Num(2), Num(3)) ))
    println(reduction(Sub(Mul(Add(Num(1), Num(1)), Num(3)), Num(2))))
    println(reduction(Add(Var("x"), Mul(Num(2), Num(3)))))

    def optimizedOneStepReduction(expr: Expr): Expr = expr match {
        case Add(Num(0), right) => right
        case Add(left, Num(0)) => left
        case Sub(left, Num(0)) => left
        case Sub(left, right) if left == right => Num(0)
        case Mul(Num(0), right) => Num(0)
        case Mul(left, Num(0)) => Num(0)
        case Mul(Num(1), right) => right
        case Mul(left, Num(1)) => left
        case other => oneStepReduction(other)
    }
    println(optimizedOneStepReduction(Add(Num(2), Num(3))))
    println(optimizedOneStepReduction(Add(Var("x"), Num(0))))
    println(optimizedOneStepReduction(Sub(Num(5), Num(0))))
    println(optimizedOneStepReduction(Mul(Num(0), Var("y"))))
    println(optimizedOneStepReduction(Add(Add(Num(2), Num(0)), Num(3))))
    println(optimizedOneStepReduction(Mul(Sub(Num(1), Num(1)), Var("x"))))
    println(optimizedOneStepReduction(Add(Var("x"), Var("y"))))

/** 
 * Дан список из интов разделенных пробелом. Подсчитать количество перемен знака в последовательности, где ноль не перемена.
 * Например:
    -1 0 1 = 1 перемена знака (ноль не перемена, его нужно пропустить)
    -2 -5 10 = 1 перемена знака
    11 23 -5 0 = 1 перемена знака (ноль не перемена, его нужно пропустить)
    43 0 23 -2 -3 4 -1 = 3 перемены знака (ноль не перемена, его нужно пропустить) */

    def PositiveNegativeCount(elements: List[Int]): Int = {
        @annotation.tailrec
        def loop(remaining: List[Int], prev: Int, count: Int): Int = remaining match {
            case Nil => count
            case head :: tail => loop(tail, head, count + (head.sign - prev.sign).abs / 2) 
        }
        elements.filter(0 != _) match {
            case head :: tail => loop(tail, head, 0)
            case Nil => 0
        } 
    }
    println(PositiveNegativeCount(List(-1, 0, 1)))
    println(PositiveNegativeCount(List(-2, -5, 10)))
    println(PositiveNegativeCount(List(11, 23, -5, 0)))
    println(PositiveNegativeCount(List(43, 0, 23, -2, -3, 4, -1)))
}
