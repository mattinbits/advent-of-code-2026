import java.io.FileInputStream
import scala.io.BufferedSource
import scala.compiletime.ops.boolean

def data(): Array[Array[Boolean]] =
    val stream = new FileInputStream("data.txt")
    val source = new BufferedSource(stream)
    val line_list = source.getLines().toList
    val grid = line_list.map(_.map(_ == '#').toArray).toArray
    grid


def walk_diag(row: Int, col: Int, step: Int, data: Array[Array[Boolean]]): Int = 
    if (row+step >= data.length || col+step >= data(row).length)
        0
    else
        val is_square = data(row)(col) && data(row+step)(col) && data(row)(col+step) && data(row+step)(col+step)
        return (if (is_square) 1 else 0) + walk_diag(row, col, step+1, data)


def walk_col(row: Int, col: Int, data: Array[Array[Boolean]]): Int =
    if (col == data(row).length -1)
        0
    else
        walk_diag(row, col, 1, data) + walk_col(row, col+1, data)

        


def walk_row(row: Int, data: Array[Array[Boolean]]): Int =
    if (row == data.length -1)
        0
    else
        walk_col(row, 0, data) + walk_row(row+1, data)

@main def d3p1(): Unit =
    print(walk_row(0, data()))

