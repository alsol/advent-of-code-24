package advent.days

import advent.common.{Grid, Point}
import advent.{Solution, Task}

object Day3 extends Task {

  override def solve(input: List[String]): (Solution, Solution) = {
    val trees = Grid(input)(c => c)
      .filter((_, c) => c == '#')
      .map((p, _) => p)
      .toSet

    val width = trees
      .map(_.x)
      .max

    val height = trees
      .map(_.y)
      .max

    (
      () => {
        var squares = 0

        /***
         * A - B
         * | \ |
         * C - D
         */

        for (a <- trees) {
          for (side <- 1 to Math.max(width - a.x, height - a.y)) {
            val d = Point(a.x + side, a.y + side)

            val b = Point(d.x, a.y)
            val c = Point(a.x, d.y)

            if (trees.contains(b) && trees.contains(d) && trees.contains(c)) {
              squares = squares + 1
            }
          }
        }

        squares
      },
      () => {
        var hits = 0

        /***
         *    D
         *  /  \
         * A   C
         * \  /
         *  B
         */

        for (a <- trees; b <- trees if a != b) {
          val side = b - a
          val perp = Point(-side.y, side.x)

          val c = b + perp
          val d = a + perp

          if (trees.contains(c) && trees.contains(d)) {
            hits = hits + 1
          }
        }

        hits / 4
      }
    )
  }
}
