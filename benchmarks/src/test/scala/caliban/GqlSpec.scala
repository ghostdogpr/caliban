package caliban

import caliban.ComplexQueryBenchmark.fullIntrospectionQuery
import caliban.FragmentsQueryBenchmark.fragmentsQuery
import caliban.SimpleQueryBenchmark.simpleQuery
import zio.test._

object GqlSpec extends ZIOSpecDefault {
  override def spec =
    suite("Gql")(
      test("Simple") {
        assertTrue(Gql.run(Gql.compileAndRun(simpleQuery)).errors.isEmpty)
      },
      test("Complex") {
        assertTrue(Gql.run(Gql.compileAndRun(fullIntrospectionQuery)).errors.isEmpty)
      },
      test("Fragments") {
        assertTrue(Gql.run(Gql.compileAndRun(fragmentsQuery)).errors.isEmpty)
      },
      test("Parser") {
        val result = gql.parser.parseQuery(fullIntrospectionQuery)
        assertTrue(result.isRight)
      }
    )
}
