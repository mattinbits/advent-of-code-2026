package d3p2

import java.io.FileInputStream
import scala.io.BufferedSource
import scala.compiletime.ops.boolean


var counter: Int = 0

def data(): Array[Array[Boolean]] =
    val stream = new FileInputStream("data.txt")
    val source = new BufferedSource(stream)
    val line_list = source.getLines().toList
    val grid = line_list.map(_.map(_ == '#').toArray).toArray
    grid

def walk_rotation(row: Int, col: Int, step: Int, rotation: Int, data: Array[Array[Boolean]]): Int =
    /*  
        "step" is the distance between corners of the square in the unrotated case.
        We don't rotate more than that, because that would be a rotation of 90 degrees,
        and that represents a different square that would be checked by a different
        invocation. 
    */
    if (rotation == step)
        0
    else
        /* 
          In the unrotated case, we find the top right corner by moving
          `step` places along the row. As we rotate, we take one less 
          step along the row and one more step along the column.
        */
        val r_step = step - rotation
        val c_step = rotation
        val tl_x = row
        val tl_y = col
        val tr_x = row + r_step
        val tr_y = col + c_step
        val br_x = tr_x - c_step
        val br_y = tr_y + r_step
        val bl_x = br_x - r_step
        val bl_y = br_y - c_step

        def outside_grid(x: Int, y: Int): Boolean = 
            x < 0 || x >= data.length || y >= data(0).length

        counter+=1

        val is_square =
            if (List((tl_x, tl_y), (tr_x, tr_y), (br_x, br_y), (bl_x, bl_y)).exists((x, y) => outside_grid(x, y)))
                0
            else if (data(tl_x)(tl_y) && data(tr_x)(tr_y) && data(br_x)(br_y) && data(bl_x)(bl_y))
                1
            else
                0

        return is_square + walk_rotation(row, col, step, rotation + 1, data)
        
        

def walk_diag(row: Int, col: Int, step: Int, data: Array[Array[Boolean]]): Int = 
    if (row+step >= data.length && col+step >= data(row).length)
        0
    else
        walk_rotation(row, col, step, 0, data) + walk_diag(row, col, step + 1, data)


def walk_col(row: Int, col: Int, data: Array[Array[Boolean]]): Int =
    println(s"Checking row ${row} col ${col}")
    if (col == data(row).length -1)
        0
    else
        walk_diag(row, col, 1, data) + walk_col(row, col+1, data)


def walk_row(row: Int, data: Array[Array[Boolean]]): Int =
    if (row == data.length -1)
        0
    else
        walk_col(row, 0, data) + walk_row(row+1, data)

@main def d3p2(): Unit =
    println(walk_row(0, data()))
    println(counter)

