package advent.days

import advent.{Solution, Task}

object Day1 extends Task {

  override def solve(input: List[String]): (Solution, Solution) = {
    val numbers = input
      .map(_.toInt)
      .groupMapReduce(i => i)(_ => 1)(_ + _)
      .toList

    def solution[B](comparator: ((Int, Int)) => B)(implicit ord: Ordering[B]) = numbers
      .sortBy(comparator)
      .take(3)
      .map(_._1)
      .product

      (
        () => solution(-_._2),
        () => solution(_._2)
      )
  }
}
