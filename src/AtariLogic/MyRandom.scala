package AtariLogic

trait Random {
  def nextInt(x: Int): (Int, Random)
}

case class MyRandom(seed: Long) extends Random {
  def nextIntWithRandom: (Int, MyRandom) = {
    val newSeed = (seed * 0x5deece66dL + 0xbL) &
        0xffffffffffffL
    val nextRandom = MyRandom(newSeed)
    val n = (newSeed >>> 16).toInt
    (n, nextRandom)
  }

  def nextInt(x: Int): (Int, MyRandom) = {
    val newSeed = (seed * 0x5DEECE66DL + 0xBL) & 0xFFFFFFFFFFFFL
    val nextRandom = MyRandom(newSeed)
    val n = ((newSeed >>> 16).toInt) % x
    (if(n<0) - n else n, nextRandom)
  }
}
