package AtariGo

import AtariLogic.AtariGoBoard.*
import AtariGo.Stone.*

import scala.annotation.tailrec
import scala.io.StdIn


object IO {
  def showWelcomeMessage(): Unit = {
    println("Bem-vindo ao Atari Go!")
  }

  def showPrompt1(): Unit = {
    print("\nQual o número de peças a capturar?: ")
  }

  def showPrompt2(): Unit = {
    print("\nQual o tamanho do tabuleiro que voce deseja?: ")
  }

  @tailrec
  def readUserInput(): Int = {
    try {
      val input = StdIn.readLine()
      input.toInt
    } catch {
      case _: NumberFormatException =>
        println("Entrada invalida. Por favor, digite um numero inteiro valido.")
        readUserInput()
    }
  }

  def readUserSeed(): Long = {
    try {
      val input = scala.io.StdIn.readLine()
      input.toLong
    } catch {
      case _: NumberFormatException =>
        println("Entrada inválida. Usando seed padrão 13.")
        13L
    }
  }


  def showTurnInfo(turnCount: Int, player: Stone): Unit = {
    println(s"\nTurno $turnCount: Vez do jogador ${if (player == Black) "Preto" else "Branco"}")
  }

  def displayBoard(board: Board): Unit = {
    println(boardToString(board))
  }

  def promptRowCoordinate(maxRow: Int): Unit = {
    println(s"Digite a coordenada da linha (1-${maxRow}):")
  }

  def promptColumnCoordinate(maxCol: Int): Unit = {
    println(s"Digite a coordenada da coluna (1-${maxCol}):")
  }

  def showMoveSuccess(): Unit = {
    println("Jogada realizada com sucesso!")
  }

  def showInvalidMove(): Unit = {
    println("Jogada invalida. Tente novamente.")
  }

  def showGameOver(): Unit = {
    println("Fim de jogo! Nao ha mais jogadas disponiveis.")
  }

  def showWinner(winner: Stone): Unit = {
    println(s"\nJogador ${if (winner == Black) "Preto" else "Branco"} venceu!")
  }

  def showTimesUp(): Unit = {
    println("Demoraste demasiado, acabou o tempo! Perdes o turno.")
  }

  def showRedo() = {
    println("Escreve -1 para fazer undo ou escolhe a linha")
  }

  def showDifficulty() = {
    println("\nEscolha a dificuldade do computador (1-Difícil, 2-Médio, 3-Fácil): ")
  }

  def showSeed() = {
    println("\nEscolha a seed: ")
  }

}