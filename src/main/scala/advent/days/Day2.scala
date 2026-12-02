package advent.days

import advent.{Solution, Task}

object Day2 extends Task {

  override def solve(input: List[String]): (Solution, Solution) = {
    val program = input.head

    val waypoints = "roygbv"

    def distance(program: String): Int = {
      var distance = 0
      var index = 0
      for (char <- program) {
        distance = distance + 1
        index = (index + 1) % waypoints.length
        while (waypoints(index) != char) {
          index = (index + 1) % waypoints.length
          distance = distance + 1
        }
      }
      distance
    }

    (
      () => distance(program),
      () => {
        val cost = waypoints
          .zipWithIndex
          .map((c, i) => c match {
              case 'r' => 'r' -> 6
              case _ => c -> i
            }
          )
          .toMap

        distance(program.sortBy(-cost(_)))
      }
    )
  }
}
