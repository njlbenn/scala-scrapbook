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

  final class MatrixIntBufferWrapper private(
    protected val n: Int,
    protected val m: Int,
    protected val buf: java.nio.IntBuffer) {

    def multiply(that: MatrixIntBufferWrapper): Array[Array[Int]] = {
      val c = Array.ofDim[Int](n, that.m)
      var i = 0
      while (i < n) {
        var j = 0;
        while (j < that.n) {
          var k = 0
          while (k < that.m) {
            c(i)(k) += buf.get(m * i + j) * that.buf.get(that.m * j + k)
            k += 1
          }
          j += 1
        }
        i += 1
      }
      c
    }
  }
  object MatrixIntBufferWrapper {
    private val IntSizeInBytes = 4

    def from(a: Array[Array[Int]], direct: Boolean = false): MatrixIntBufferWrapper = {
      val n = a.length
      val m = a(0).length
      val buf =
        if (direct) java.nio.ByteBuffer.allocateDirect(n * m * IntSizeInBytes).asIntBuffer
        else java.nio.IntBuffer.allocate(n * m)

      for (row <- a) buf.put(row)

      new MatrixIntBufferWrapper(n, m, buf)
    }
  }

}
