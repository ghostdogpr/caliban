package caliban.validation

import caliban._
import caliban.CalibanError.ValidationError
import caliban.Value.StringValue
import caliban.parsing.VariablesCoercer
import caliban.parsing.Parser
import caliban.parsing.adt.Document
import caliban.schema.RootType
import caliban.schema.Schema.auto._
import caliban.schema.ArgBuilder.auto._
import zio._
import zio.test._

object MultiOperationVariablesSpec extends ZIOSpecDefault {

  case class Queries(dummy: UIO[String])
  case class Mutations(
    sendEmail: String => UIO[Boolean],
    verifyToken: String => UIO[Boolean]
  )

  val queries   = Queries(dummy = ZIO.succeed("ok"))
  val mutations = Mutations(
    sendEmail = _ => ZIO.succeed(true),
    verifyToken = _ => ZIO.succeed(true)
  )

  val api = graphQL(RootResolver(queries, mutations))

  val rootType: RootType = api.validateRootSchema match {
    case Right(schema) =>
      RootType(
        schema.query.opType,
        Some(schema.mutation.get.opType),
        None,
        Nil,
        Nil,
        None
      )
    case Left(e)       => throw new RuntimeException(s"Schema validation failed: $e")
  }

  val multiOperationDocument: String =
    """
    mutation SendEmail($email: String!) {
      sendEmail(value: $email)
    }

    mutation VerifyToken($token: String!) {
      verifyToken(value: $token)
    }
    """

  val singleOperationDocument: String =
    """
    mutation SendEmail($email: String!) {
      sendEmail(value: $email)
    }
    """

  val parsedDoc = Parser.parseQuery(multiOperationDocument).toOption.get

  private def coerce(
    variables: Map[String, InputValue],
    operationName: Option[String],
    document: Document = parsedDoc
  ) =
    VariablesCoercer.coerceVariables(variables, document, rootType, skipValidation = false, operationName)

  override def spec = suite("Multi-Operation Variable Coercion")(
    suite("VariablesCoercer with operationName")(
      test("coercing variables for SendEmail should only require $email") {
        assertTrue(coerce(Map("email" -> StringValue("test@example.com")), Some("SendEmail")).isRight)
      },
      test("coercing variables for VerifyToken should only require $token") {
        assertTrue(coerce(Map("token" -> StringValue("abc123")), Some("VerifyToken")).isRight)
      },
      test("coercing SendEmail without $email should fail") {
        val result = coerce(Map.empty, Some("SendEmail"))
        assertTrue(result.left.toOption.exists(_.msg.contains("email")))
      }
    ),
    suite("VariablesCoercer without operationName")(
      test("single operation document - coercion works without operationName") {
        val result = Parser
          .parseQuery(singleOperationDocument)
          .flatMap(coerce(Map("email" -> StringValue("test@example.com")), None, _))
        assertTrue(result.isRight)
      },
      test("multi-operation document without operationName - falls back to checking all variables") {
        assertTrue(coerce(Map("email" -> StringValue("test@example.com")), None).isLeft)
      }
    ),
    suite("End-to-end execution with multi-operation documents")(
      test("executing SendEmail with only $email should succeed") {
        for {
          interpreter <- api.interpreter
          result      <- interpreter.execute(
                           multiOperationDocument,
                           operationName = Some("SendEmail"),
                           variables = Map("email" -> StringValue("test@example.com"))
                         )
        } yield assertTrue(result.errors.isEmpty) &&
          assertTrue(result.data.toString.contains("true"))
      },
      test("executing VerifyToken with only $token should succeed") {
        for {
          interpreter <- api.interpreter
          result      <- interpreter.execute(
                           multiOperationDocument,
                           operationName = Some("VerifyToken"),
                           variables = Map("token" -> StringValue("abc123"))
                         )
        } yield assertTrue(result.errors.isEmpty) &&
          assertTrue(result.data.toString.contains("true"))
      },
      test("executing SendEmail without $email should still fail") {
        for {
          interpreter <- api.interpreter
          result      <- interpreter.execute(
                           multiOperationDocument,
                           operationName = Some("SendEmail"),
                           variables = Map.empty[String, InputValue]
                         )
        } yield assertTrue(result.errors.nonEmpty) &&
          assertTrue(result.errors.exists(e => e.msg.toLowerCase.contains("email")))
      },
      test("executing VerifyToken without $token should still fail") {
        for {
          interpreter <- api.interpreter
          result      <- interpreter.execute(
                           multiOperationDocument,
                           operationName = Some("VerifyToken"),
                           variables = Map.empty[String, InputValue]
                         )
        } yield assertTrue(result.errors.nonEmpty) &&
          assertTrue(result.errors.exists(e => e.msg.toLowerCase.contains("token")))
      },
      test("single operation document executes without operationName") {
        for {
          interpreter <- api.interpreter
          result      <- interpreter.execute(
                           singleOperationDocument,
                           variables = Map("email" -> StringValue("test@example.com"))
                         )
        } yield assertTrue(result.errors.isEmpty)
      }
    )
  )
}
