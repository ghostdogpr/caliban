package caliban

import org.openjdk.jmh.annotations._

import java.util.concurrent.TimeUnit
import scala.concurrent.duration._
import scala.concurrent.Await

@State(Scope.Thread)
@BenchmarkMode(Array(Mode.Throughput))
@OutputTimeUnit(TimeUnit.SECONDS)
@Warmup(iterations = 5, time = 3, timeUnit = TimeUnit.SECONDS)
@Measurement(iterations = 5, time = 3, timeUnit = TimeUnit.SECONDS)
@Fork(1)
class SimpleQueryBenchmark {
  import SimpleQueryBenchmark._

  @Benchmark
  def runCaliban(): Unit = {
    val io = Caliban.interpreter.execute(simpleQuery)
    Caliban.run(io)
    ()
  }

  @Benchmark
  def runSangria(): Unit = {
    Await.result(Sangria.execute(simpleQuery), 1.minute)
    ()
  }

  @Benchmark
  def runGrackle(): Unit = {
    val io = Grackle.compileAndRun(simpleQuery)
    Grackle.run(io)
    ()
  }

  @Benchmark
  def runGql(): Unit = {
    Gql.run(Gql.compileAndRun(simpleQuery))
    ()
  }
}

object SimpleQueryBenchmark {
  val simpleQuery: String =
    """{
          characters{
            name
            origin
          }
       }""".stripMargin
}
