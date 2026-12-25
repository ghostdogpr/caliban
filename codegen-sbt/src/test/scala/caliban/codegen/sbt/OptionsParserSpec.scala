package caliban.codegen.sbt

import caliban.codegen.Options
import caliban.tools.Header
import zio.test.*

object OptionsParserSpec extends ZIOSpecDefault {
  private val base =
    Options(
      "schema",
      "output",
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None,
      None
    )

  private def assertArgs(input: List[String], expected: Option[Options]) =
    OptionsParser.fromArgs(input).map(result => assertTrue(result == expected))

  override def spec =
    suite("OptionsParserSpec")(
      test("full arguments") {
        val input = List("schema", "output", "--scalafmtPath", "fmtPath", "--headers", "header1:value1,header2:value2")
        assertArgs(
          input,
          Some(
            base.copy(
              fmtPath = Some("fmtPath"),
              headers = Some(List(Header("header1", "value1"), Header("header2", "value2")))
            )
          )
        )
      },
      test("full arguments (--headers option first)") {
        val input = List("schema", "output", "--headers", "header1:value1,header2:value2", "--scalafmtPath", "fmtPath")
        assertArgs(
          input,
          Some(
            base.copy(
              fmtPath = Some("fmtPath"),
              headers = Some(List(Header("header1", "value1"), Header("header2", "value2")))
            )
          )
        )
      },
      test("minimum arguments") {
        val input = List("schema", "output")
        assertArgs(input, Some(base))
      },
      test("not enough arguments") {
        val input = List("schema")
        assertArgs(input, None)
      },
      test("--scalafmtPath value missing") {
        val input = List("schema", "output", "--scalafmtPath", "--headers", "header1:value1,header2:value2")
        assertArgs(input, None)
      },
      test("empty list") {
        val input = Nil
        assertArgs(input, None)
      },
      test("provide package name") {
        val input = List("schema", "output", "--packageName", "com.github.ghostdogpr")
        assertArgs(input, Some(base.copy(packageName = Some("com.github.ghostdogpr"))))
      },
      test("provide client name") {
        val input = List("schema", "output", "--clientName", "GraphqlClient.scala")
        assertArgs(input, Some(base.copy(clientName = Some("GraphqlClient.scala"))))
      },
      test("provide effect") {
        val input = List("schema", "output", "--effect", "cats.effect.IO")
        assertArgs(input, Some(base.copy(effect = Some("cats.effect.IO"))))
      },
      test("provide genView") {
        val input = List("schema", "output", "--genView", "true")
        assertArgs(input, Some(base.copy(genView = Some(true))))
      },
      test("provide extensibleEnums") {
        val input = List("schema", "output", "--extensibleEnums", "true")
        assertArgs(input, Some(base.copy(extensibleEnums = Some(true))))
      },
      test("provide scalarMappings") {
        val input = List("schema", "output", "--scalarMappings", "Long:scala.Long")
        assertArgs(input, Some(base.copy(scalarMappings = Some(Map("Long" -> "scala.Long")))))
      },
      test("provide imports") {
        val input = List("schema", "output", "--imports", "a.b.Clazz,b.c._")
        assertArgs(input, Some(base.copy(imports = Some(List("a.b.Clazz", "b.c._")))))
      },
      test("provide abstractEffectType") {
        val input = List("schema", "output", "--effect", "F", "--abstractEffectType", "true")
        assertArgs(input, Some(base.copy(effect = Some("F"), abstractEffectType = Some(true))))
      },
      test("provide preserveInputNames") {
        val input = List("schema", "output", "--preserveInputNames", "true")
        assertArgs(input, Some(base.copy(preserveInputNames = Some(true))))
      },
      test("header with a colon in the value") {
        val input = List("schema", "output", "--scalafmtPath", "fmtPath", "--headers", "aaa:bbb:ccc")
        assertArgs(input, Some(base.copy(fmtPath = Some("fmtPath"), headers = Some(List(Header("aaa", "bbb:ccc"))))))
      },
      test("provide excludeDeprecated") {
        val input = List("schema", "output", "--excludeDeprecated", "true")
        assertArgs(input, Some(base.copy(excludeDeprecated = Some(true))))
      },
      test("provide supportDeprecatedArgs, supportIsRepeatable & supportDeprecatedDirectives") {
        val input = List(
          "schema",
          "output",
          "--supportDeprecatedArgs",
          "false",
          "--supportIsRepeatable",
          "false",
          "--supportDeprecatedDirectives",
          "true"
        )
        assertArgs(
          input,
          Some(
            base.copy(
              supportIsRepeatable = Some(false),
              supportDeprecatedArgs = Some(false),
              supportDeprecatedDirectives = Some(true)
            )
          )
        )
      }
    )
}
