package caliban.wrappers

import caliban.{ CalibanError, GraphQLResponse, ResponseValue, Value }
import com.github.plokhotnyuk.jsoniter_scala.core._
import zio.test._

import scala.util.Try

object CallbackMessageSpec extends ZIOSpecDefault {
  private val payload =
    GraphQLResponse(ResponseValue.ObjectValue(List("price" -> Value.IntValue(5))), Nil).toResponseValue

  private val encoded = List[(CallbackMessage, String)](
    CallbackMessage.Check("1", "XXX")                                                               ->
      """{"kind":"subscription","action":"check","id":"1","verifier":"XXX"}""",
    CallbackMessage.Next("1", "XXX", payload)                                                       ->
      """{"kind":"subscription","action":"next","id":"1","verifier":"XXX","payload":{"data":{"price":5}}}""",
    CallbackMessage.Complete("1", "XXX", Nil)                                                       ->
      """{"kind":"subscription","action":"complete","id":"1","verifier":"XXX"}""",
    CallbackMessage.Complete("1", "XXX", List(CalibanError.ExecutionError("Something went wrong"))) ->
      """{"kind":"subscription","action":"complete","id":"1","verifier":"XXX","errors":[{"message":"Something went wrong"}]}"""
  )

  private def decode(json: String): Option[CallbackMessage] =
    Try(readFromString[CallbackMessage](json)).toOption

  override def spec = suite("CallbackMessageSpec")(
    test("messages are written and read back in the format of the protocol") {
      assertTrue(encoded.forall { case (message, json) =>
        writeToString(message) == json && decode(json).contains(message)
      })
    },
    test("a complete message may have a null or empty list of errors") {
      def complete(errors: String) =
        decode(s"""{"kind":"subscription","action":"complete","id":"1","verifier":"XXX","errors":$errors}""")
      val expected                 = CallbackMessage.Complete("1", "XXX", Nil)
      assertTrue(complete("null").contains(expected), complete("[]").contains(expected))
    },
    test("messages that the protocol doesn't define are rejected") {
      val invalid = List(
        """{"kind":"subscription","action":"pause","id":"1","verifier":"XXX"}""",
        """{"kind":"query","action":"check","id":"1","verifier":"XXX"}""",
        """{"action":"check","id":"1","verifier":"XXX"}""",
        """{"kind":"subscription","action":"check","verifier":"XXX"}""",
        """{"kind":"subscription","action":"check","id":"1"}""",
        """{"kind":"subscription","action":"next","id":"1","verifier":"XXX"}""",
        """[]"""
      )
      assertTrue(invalid.flatMap(decode).isEmpty)
    }
  )
}
