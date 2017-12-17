package com.github.njlbenn.scrapbook.jmhexperiments.matrixmultiplication

import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations._ 

@OutputTimeUnit(TimeUnit.MILLISECONDS)
@BenchmarkMode(Array(Mode.Throughput))
class MatrixMultiplicationBenchmark {
  import MatrixMultiplicationBenchmark._

  @Benchmark
  def usingMatrixAsArray(data: TestData): AsArray.Matrix =
    multiplicationTest(AsArray)(data.a1, data.b1)

  @Benchmark
  def usingMatrixAsIntBufferDirect(data: TestData): AsIntBufferDirect.Matrix =
    multiplicationTest(AsIntBufferDirect)(data.a2, data.b2)

  @Benchmark
  def usingMatrixAsIntBufferNonDirect(data: TestData): AsIntBufferNonDirect.Matrix =
    multiplicationTest(AsIntBufferNonDirect)(data.a3, data.b3)

  private def multiplicationTest(sig: MatrixSig)(a: sig.Matrix, b: sig.Matrix): sig.Matrix = {
    sig.multiply(a, b).right.get
  }
}

object MatrixMultiplicationBenchmark {

  @State(Scope.Benchmark)
  class TestData {
    private val a: Seq[Seq[Int]] = Seq(Seq(1, 2, 3), Seq(4, 5, 6))
    private val b: Seq[Seq[Int]] = Seq(Seq(7, 8), Seq(9, 10), Seq(11, 12))

    val a1: AsArray.Matrix = construct(AsArray)(a: _*)
    val b1: AsArray.Matrix = construct(AsArray)(b: _*)

    val a2: AsIntBufferDirect.Matrix = construct(AsIntBufferDirect)(a: _*)
    val b2: AsIntBufferDirect.Matrix = construct(AsIntBufferDirect)(b: _*)

    val a3: AsIntBufferNonDirect.Matrix = construct(AsIntBufferNonDirect)(a: _*)
    val b3: AsIntBufferNonDirect.Matrix = construct(AsIntBufferNonDirect)(b: _*)
  }

  private def construct(sig: MatrixSig)(rows: Seq[Int]*): sig.Matrix = {
    sig.construct(rows: _*).right.get
  }
}
