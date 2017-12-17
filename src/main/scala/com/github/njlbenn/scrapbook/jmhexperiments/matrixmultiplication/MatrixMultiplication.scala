package com.github.njlbenn.scrapbook.jmhexperiments.matrixmultiplication

import scala.util, util.{Either, Left, Right}, util.control.NonFatal

object MatrixMultiplication {

  trait MatrixSig {
    type Matrix

    def construct(rows: Seq[Int]*): Either[Throwable, Matrix]
    def multiply(a: Matrix, b: Matrix): Either[Throwable, Matrix]
  }

  object AsArray extends MatrixSig {
    type Matrix = Array[Array[Int]]

    def construct(rows: Seq[Int]*): Either[Throwable, Matrix] = {
      try {
        val n = rows.length
        val m = rows(0).length
        val matrix = Array.ofDim[Int](n, m)
        for {
          i <- 0 until n
          j <- 0 until m
        } matrix(i)(j) = rows(i)(j)
        Right(matrix)
      } catch {
        case NonFatal(t) => Left(t)
      }
    }

    def multiply(a: Matrix, b: Matrix): Either[Throwable, Matrix] = {
      try {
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

        Right(c)
      } catch {
        case NonFatal(t) => Left(t)
      }
    }
  }

  val AsIntBufferDirect = new AsIntBuffer(direct = true)
  val AsIntBufferNonDirect = new AsIntBuffer(direct = false)

  final class AsIntBuffer(direct: Boolean) extends MatrixSig {

    type Matrix = IntBufferWrapper

    def construct(rows: Seq[Int]*): Either[Throwable, Matrix] = {
      try {
        val n = rows.length
        val m = rows(0).length
        val buf = allocate(n, m)

        for { row <- rows } buf.put(row.toArray)

        Right(new IntBufferWrapper(n, m, buf))
      } catch {
        case NonFatal(t) => Left(t)
      }
    }

    def multiply(a: Matrix, b: Matrix): Either[Throwable, Matrix] = {
      try Right(a.multiply(b))
      catch { case NonFatal(t) => Left(t) }
    }

    private[AsIntBuffer] final class IntBufferWrapper(
      protected val n: Int,
      protected val m: Int,
      protected val buf: java.nio.IntBuffer) {

      def multiply(that: IntBufferWrapper): IntBufferWrapper = {
        val newBuf = allocate(n, that.m)
        var i = 0
        while (i < n) {
          var j = 0;
          while (j < that.n) {
            var k = 0
            while (k < that.m) {
              val x = buf.get(m * i + j) * that.buf.get(that.m * j + k)
              newBuf.put(
                that.m * i + k,
                newBuf.get(that.m * i + k) + x
              )
              k += 1
            }
            j += 1
          }
          i += 1
        }
        new IntBufferWrapper(n, that.m, newBuf)
      }

      // just for debugging
      def toArray: Array[Int] = buf.array()
    }

    private def allocate(n: Int, m: Int): java.nio.IntBuffer = {
      val intSizeInBytes = 4
      if (direct) java.nio.ByteBuffer.allocateDirect(n * m * intSizeInBytes).asIntBuffer
      else java.nio.IntBuffer.allocate(n * m)
    }
  }

}
