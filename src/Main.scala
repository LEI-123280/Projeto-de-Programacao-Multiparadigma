package AtariGo

import AtariLogic.AtariGoBoard.*
import IO.*
import Play.*
import Stone.*

object Main {

  def checkWinCondition(blackCaptured: Int, whiteCaptured: Int, goal: Int): Option[Stone] = {
    if (blackCaptured >= goal) Some(Black)
    else if (whiteCaptured >= goal) Some(White)
    else None
  }

  def gameLoop(
                board: Board,
                player: Stone,
                lstOpenCoords: List[Coord2D],
                turnCount: Int,
                rand: MyRandom,
                goal: Int,
                blackCaptured: Int,
                whiteCaptured: Int,
                history: List[(Board, List[Coord2D], Int, Int)],
                difficulty: Int
              ): Unit = {

    if (lstOpenCoords.isEmpty) {
      showGameOver()
      return
    }

    showTurnInfo(turnCount, player)
    displayBoard(board)

    if (player == Black) {
      showRedo()


      val startTime = System.currentTimeMillis()

      promptRowCoordinate(board.size)
      val x = readUserInput() - 1
      if (x == -2 && history.length >= 2) {
        val (prevBoard1, prevCoords1, prevBC1, prevWC1) = history.tail.head
        gameLoop(prevBoard1, Black, prevCoords1, turnCount - 2, rand, goal, prevBC1, prevWC1, history.drop(2), difficulty)
        return
      }
      promptColumnCoordinate(board.head.size)
      val y = readUserInput() - 1

      val elapsedTime = (System.currentTimeMillis() - startTime) / 1000
      if (elapsedTime > 30) {
        showTimesUp()
        gameLoop(board, White, lstOpenCoords, turnCount + 1, rand, goal, blackCaptured, whiteCaptured, history, difficulty)
      } else {

        play(board, player, (x, y), lstOpenCoords) match {
          case (Some(updatedBoard), newLstOpenCoords, captured) =>

            val newBlackCaptured = blackCaptured + captured

            checkWinCondition(newBlackCaptured, whiteCaptured, goal) match {
              case Some(winner) =>
                showWinner(winner)
                displayBoard(updatedBoard)
                return
              case None =>
                val newHistory = (board, lstOpenCoords, blackCaptured, whiteCaptured) :: history
                gameLoop(
                  updatedBoard, White, newLstOpenCoords,
                  turnCount + 1, rand, goal, newBlackCaptured, whiteCaptured, newHistory, difficulty
                )
            }

          case (None, _, _) =>
            showInvalidMove()
            gameLoop(board, player, lstOpenCoords, turnCount, rand, goal, blackCaptured, whiteCaptured, history, difficulty)
        }
      }

    } else {
      val (newBoard, newRand, newLstOpenCoords) = playComputer(board, rand, lstOpenCoords, difficulty)

      val captured = countCaptured(board, newBoard)

      val newWhiteCaptured = whiteCaptured + captured

      checkWinCondition(blackCaptured, newWhiteCaptured, goal) match {
        case Some(winner) =>
          showWinner(winner)
          displayBoard(newBoard)
          return
        case None =>
          val newHistory = (board, lstOpenCoords, blackCaptured, whiteCaptured) :: history
          gameLoop(
            newBoard, Black, newLstOpenCoords,
            turnCount + 1, newRand, goal, blackCaptured, newWhiteCaptured, newHistory, difficulty
          )
      }




    }
  }

  def main(args: Array[String]): Unit = {
    showWelcomeMessage()
    showPrompt1()
    val captureGoal = readUserInput()
    showPrompt2()
    val size = readUserInput()
    showDifficulty()
    val diff = readUserInput()
    showSeed()
    val seed = readUserSeed()
    val initialBoard = createEmptyBoard(size)
    val initialEmptySpaces = FindEmptySpaces(initialBoard)

    val initialHistory = List.empty[(Board, List[Coord2D], Int, Int)]

    gameLoop(initialBoard, Black, initialEmptySpaces, 1, AtariLogic.MyRandom(seed), captureGoal, 0, 0, initialHistory, diff)
  }
}