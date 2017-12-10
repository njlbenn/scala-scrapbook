package com.github.njlbenn.scrapbook.jmhexperiments

object MatrixMultiplication {

  def multiply(a: Array[Array[Int]], b: Array[Array[Int]]): Array[Array[Int]] = {
    val aN = a.length
    val aM = a(0).length
    val bN = b.length
    val bM = b(0).length

    val c = Array.ofDim[Int](aN, bM)

    for {
      i <- a.indices
      aRow = a(i)
      j <- b.indices
      bRow = b(j)
      k <- bRow.indices
    } c(i)(k) += aRow(j) * bRow(k)

    c
  }
}
