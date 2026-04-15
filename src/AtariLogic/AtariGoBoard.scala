package AtariLogic
import AtariGo.Stone._

object AtariGoBoard {

  type Board = List[List[Stone]]

  type Coord2D = (Int, Int) //(row, column)

  def boardToString(board: Board): String = {
    def rowToString(row: List[Stone]): String = row match {
      case Nil => ""
      case cell :: rest =>
        val cellStr = cell match {
          case Black => "B"
          case White => "W"
          case Empty => "."
        }
        if (rest.isEmpty) cellStr else cellStr + "  " + rowToString(rest)
    }

    board match {
      case Nil => ""
      case row :: restRows =>
        val currentRowStr = rowToString(row)
        val restBoardStr = boardToString(restRows)
        if (restBoardStr.isEmpty) currentRowStr else currentRowStr + "\n" + restBoardStr
    }
  }


  def FindEmptySpaces(board: List[List[Stone]], x: Int = 0, y: Int = 0): List[Coord2D] = board match {
    case Nil => Nil
    case head :: tail =>
      if (y < head.length) {
        val current = if (head(y) == Empty) List((x, y)) else Nil
        current ::: FindEmptySpaces(board, x, y + 1)
      } else {
        FindEmptySpaces(tail, x + 1, 0)
      }
  }

  def createEmptyBoard(size: Int): Board = {
    List.fill(size)(List.fill(size)(Empty)) //T2 Nota: pode utilizar o metodo fill (da classe List) para inicializar o board;
  }
  def main(args: Array[String]): Unit = {
    val board = createEmptyBoard(9)
    println(boardToString(board))

    val emptySpaces = FindEmptySpaces(board)
    println(emptySpaces)
    println("Number of rows: " + board.size)

  }

}
