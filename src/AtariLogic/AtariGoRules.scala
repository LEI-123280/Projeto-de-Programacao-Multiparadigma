package AtariGo

import AtariLogic.AtariGoBoard.*
import Stone._

object Play {

  private val directions = List((-1, 0), (1, 0), (0, -1), (0, 1))

  private def isValidCoord(board: Board, coord: Coord2D): Boolean = {
    val (x, y) = coord
    x >= 0 && y >= 0 && x < board.size && y < board(x).size
  }

  def isSuicideMove(board: Board, coord: Coord2D, player: Stone): Boolean = {
    val (x, y) = coord
    val opponent = if (player == Black) White else Black

    // Verifica se todas as direções adjacentes estão ocupadas pelo oponente ou são bordas
    directions.foldLeft(true)((result, dir) => {
      val (dx, dy) = dir
      val nx = x + dx
      val ny = y + dy

      // Se estiver fora do tabuleiro, conta como bloqueado
      val isBlocked = if (nx < 0 || ny < 0 || nx >= board.size || ny >= board(nx).size) true
      else board(nx)(ny) == opponent

      // Só continua verdadeiro se todas as direções até agora forem bloqueadas
      result && isBlocked
    })
  }

  def checkAdjacentStones(
                           board: Board,
                           coord: Coord2D,
                           targetStone: Stone
                         ): List[Coord2D] = {

    def dfs(stack: List[Coord2D], visited: Set[Coord2D]): Set[Coord2D] = {
      if (stack.isEmpty) visited
      else {
        val (x, y) = stack.head
        val newVisited =
          if (!isValidCoord(board, (x, y)) || visited.contains((x, y)) || board(x)(y) != targetStone) {
            dfs(stack.tail, visited)
          } else {

            var neighbors = List.empty[Coord2D]
            for (dir <- directions) {
              neighbors = (x + dir._1, y + dir._2) :: neighbors
            }


            val unvisited = neighbors.filter(neighbor => !visited.contains(neighbor))
            dfs(unvisited ++ stack.tail, visited + ((x, y)))
          }
        newVisited
      }
    }

    dfs(List(coord), Set.empty).toList
  }

  def GetAllBlackStones(board: Board): List[Coord2D] = {
    def scanRows(r: Int): List[Coord2D] =
      if (r >= board.size) Nil
      else scanCols(r, 0) ::: scanRows(r + 1)

    def scanCols(r: Int, c: Int): List[Coord2D] =
      if (c >= board(r).size) Nil
      else {
        val tail = scanCols(r, c + 1)
        if (board(r)(c) == Black) (r, c) :: tail
        else tail
      }

    scanRows(0)
    }

  def playAdjacentRandomly(
                            board: Board,
                            rand: MyRandom,
                            lstOpenCoords: List[Coord2D]
                          ):(Board, MyRandom, List[Coord2D]) = {
    val computer = White

    val blackStones = GetAllBlackStones(board)

    if (blackStones.isEmpty) {
      playRandomly(board, rand, computer, lstOpenCoords, randomMove)
    } else {
      // escolhe uma pedra preta aleatória
      val (selected, rand1) = randomMove(blackStones, rand)
      // vizinhas vazias (cima, baixo, esquerda, direita)
      val neighbors = directions.foldLeft(List.empty[Coord2D]) { (acc, dir) =>
        val coord = (selected._1 + dir._1, selected._2 + dir._2)
        if (isValidCoord(board, coord) && !isSuicideMove(board,coord, computer) && board(coord._1)(coord._2) == Empty)
          coord :: acc
        else
          acc
      }

      if (neighbors.isEmpty) {
        // sem vizinhas vazias, tenta outra pedra preta
        playAdjacentRandomly(board, rand1, lstOpenCoords)
      } else {
        // escolhe uma vizinha vazia aleatoriamente e joga como White
        val (moveCoord, rand2) = randomMove(neighbors, rand1)
        play(board, computer, moveCoord, lstOpenCoords) match {
          case (Some(newBoard), newLstOpen, _) =>
            (newBoard, rand2, newLstOpen)
          case (None, _, _) =>
            playAdjacentRandomly(board, rand2, lstOpenCoords)
          }
        }
      }
    }

  def tryCapture(board: Board, coord: Coord2D, player: Stone): Boolean = {
    val (row, col) = coord
    val tempBoard = board.updated(row, board(row).updated(col, player))
    val (afterCapture, captured) = captureGroupStones(tempBoard, coord, player)
    captured > 0
  }

  def captureGroupStones(board: Board, lastMove: Coord2D, player: Stone): (Board, Int) = {
    val (x, y) = lastMove
    val opponent = if (player == Black) White else Black

    directions.foldLeft((board, 0)) { case ((currentBoard, count), (dx, dy)) =>
      val nx = x + dx
      val ny = y + dy

      if(isValidCoord(currentBoard, (nx, ny)) && currentBoard(nx)(ny) == opponent) {
        val group = checkAdjacentStones(currentBoard, (nx, ny), opponent)

        // Correção: Usar currentBoard (tabuleiro atualizado) para verificar liberdades
        val hasLiberties = group.exists { case (gx, gy) =>
          directions.exists { case (ldx, ldy) =>
            val lx = gx + ldx
            val ly = gy + ldy
            isValidCoord(currentBoard, (lx, ly)) && currentBoard(lx)(ly) == Empty // Usar currentBoard
          }
        }

        if (!hasLiberties) {
          val newBoard = group.foldLeft(currentBoard) { case (b, (gx, gy)) =>
            b.updated(gx, b(gx).updated(gy, Empty))
          }
          (newBoard, count + group.size)
        } else {
          (currentBoard, count)
        }
      } else {
        (currentBoard, count)
      }
    }
  }

  def randomMove(lstOpenCoords: List[Coord2D], rand: MyRandom): (Coord2D, MyRandom) = {
    if (lstOpenCoords.isEmpty) {
      throw new IllegalArgumentException("No open coordinates")
    }
    val (randomIndex, newRand) = rand.nextInt(lstOpenCoords.length)
    val selectedCoord = lstOpenCoords(randomIndex)

    (selectedCoord, newRand)
  }

  def ExistsInList(x: Int, y: Int, list: List[Coord2D]): Boolean = {
    list match {
      case Nil => false
      case (a, b) :: tail => if (a == x && b == y) true
      else
        ExistsInList(x, y, tail)
    }
  }


  def play(board: Board, player: Stone, coord: Coord2D, lstOpenCoords: List[Coord2D]): (Option[Board], List[Coord2D], Int) = {
    if (ExistsInList(coord._1, coord._2, lstOpenCoords) && isValidCoord(board, coord) && !isSuicideMove(board, coord, player)) {
      // Coloca a pedra no tabuleiro
      val (row, col) = coord
      val updatedRow = board(row).updated(col, player)
      val boardWithMove = board.updated(row, updatedRow)

      // Verifica e realiza capturas
      val (boardAfterCapture, capturedCount) = captureGroupStones(boardWithMove,coord, player)

      // Atualiza a lista de coordenadas vazias
      // - Remove a jogada atual
      // - Adiciona de volta as coordenadas das pedras capturadas
      val initialFiltered = lstOpenCoords.filter(c => c != coord)

      // Encontra todas as pedras capturadas (espaços vazios criados pela captura)
      val newEmptySpaces = for {
        r <- 0.until(boardAfterCapture.size)
        c <- 0.until(boardAfterCapture(r).size)
        if boardAfterCapture(r)(c) == Empty && boardWithMove(r)(c) != Empty
      } yield (r, c)

      val newLstOpenCoords = initialFiltered ++ newEmptySpaces

      (Some(boardAfterCapture), newLstOpenCoords, capturedCount)
    } else {
      (None, lstOpenCoords, 0)
    }
  }



  def playRandomly(board:Board,  r:MyRandom,player:Stone,lstOpenCoords:List[Coord2D],f:(List[Coord2D],MyRandom)=>(Coord2D,MyRandom)):(Board,MyRandom,List[Coord2D]) = {
    val (coord, newRand) = f(lstOpenCoords, r)
    play(board, player, coord, lstOpenCoords) match {
      case (Some(newBoard), newLstOpenCoords,_) => (newBoard, newRand, newLstOpenCoords)
      case (None, _,_) => playRandomly(board, newRand, player, lstOpenCoords,f)
    }
  }

  def playComputer(
                    board: Board,
                    rand: MyRandom,
                    lstOpenCoords: List[Coord2D],
                    difficulty: Int
                  ): (Board, MyRandom, List[Coord2D]) = {

    val computer = White

    difficulty match {
      case 1 => // Difícil: tenta capturar se possível
        val validCaptureCoords = lstOpenCoords.filter { coord =>
          !isSuicideMove(board, coord, computer) && tryCapture(board, coord, computer)
        }

        if (validCaptureCoords.nonEmpty) {
          val (moveCoord, newRand) = randomMove(validCaptureCoords, rand)
          play(board, computer, moveCoord, lstOpenCoords) match {
            case (Some(newBoard), newLstOpen, _) =>
              (newBoard, newRand, newLstOpen)
            case _ =>
              playAdjacentRandomly(board, newRand, lstOpenCoords)
          }
        } else {
          playAdjacentRandomly(board, rand, lstOpenCoords)
        }

      case 2 => // Médio: tenta jogar perto das pedras pretas
        playAdjacentRandomly(board, rand, lstOpenCoords)

      case _ => // Fácil ou valor inválido: joga completamente aleatório
        playRandomly(board, rand, computer, lstOpenCoords, randomMove)
    }
  }
  def countCaptured(oldBoard: Board, newBoard: Board): Int = {
    val oldStones = oldBoard.flatten.count(_ == Black)
    val newStones = newBoard.flatten.count(_ == Black)
    oldStones - newStones
  }


}

