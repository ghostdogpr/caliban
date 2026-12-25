package caliban

import caliban.SimpleQueryBenchmark.simpleQuery
import caliban.ComplexQueryBenchmark.fullIntrospectionQuery
import caliban.FragmentsQueryBenchmark.fragmentsQuery
import sangria.parser.QueryParser
import zio.test._

import scala.concurrent.duration._
import scala.concurrent.{ Await, Future }

object SangriaSpec extends ZIOSpecDefault {
  override def spec =
    suite("Sangria")(
      test("Simple") {
        assertTrue(!Await.result(Sangria.execute(simpleQuery), 1.minute).toString.contains("errors"))
      },
      test("Complex") {
        assertTrue(!Await.result(Sangria.execute(fullIntrospectionQuery), 1.minute).toString.contains("errors"))
      },
      test("Fragments") {
        assertTrue(!Await.result(Sangria.execute(fragmentsQuery), 1.minute).toString.contains("errors"))
      },
      test("Parser") {
        val future = Future.fromTry(QueryParser.parse(fullIntrospectionQuery))
        assertTrue(Await.result(future, 1.minute).definitions.nonEmpty)
      }
    )
}
