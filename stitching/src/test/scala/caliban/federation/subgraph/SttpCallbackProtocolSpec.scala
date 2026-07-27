package caliban.federation.subgraph

import caliban.wrappers.CallbackConfig
import caliban.{ CalibanError, GraphQLResponse, ResponseValue, Value }
import sttp.capabilities.zio.ZioStreams
import sttp.client4.WebSocketStreamBackend
import sttp.client4.httpclient.zio.HttpClientZioBackend
import sttp.client4.testing.RecordingBackend
import sttp.model.{ Header, HeaderNames, Method, StatusCode, Uri }
import zio._
import zio.test._

/**
 * Verifies the wire format of the
 * [[https://www.apollographql.com/docs/graphos/routing/operations/subscriptions/callback-protocol callback protocol]].
 */
object SttpCallbackProtocolSpec extends ZIOSpecDefault {

  private val subscriptionId = "c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945"

  private implicit val config: CallbackConfig = CallbackConfig(
    callbackUrl = s"http://localhost:4000/callback/$subscriptionId",
    subscriptionId = subscriptionId,
    verifier = "XXX",
    heartbeatIntervalMs = None
  )

  private val payload = GraphQLResponse[CalibanError](
    ResponseValue.ObjectValue(
      List(
        "getLivePriceUpdates" -> ResponseValue.ObjectValue(
          List("__typename" -> Value.StringValue("Stock"), "price" -> Value.IntValue(5))
        )
      )
    ),
    Nil
  )

  /** A protocol whose backend answers every request with `status`, recording what was sent. */
  private def protocolReturning(status: StatusCode): (SttpCallbackProtocol, RecordingBackend) = {
    val stub: WebSocketStreamBackend[Task, ZioStreams] =
      HttpClientZioBackend.stub.whenAnyRequest.thenRespondAdjust("", status)
    val backend                                        = RecordingBackend(stub)
    (SttpCallbackProtocol(backend), backend)
  }

  private def sentBody(backend: RecordingBackend): String =
    backend.allInteractions.head._1.body.show.stripPrefix("string: ")

  private def sentRequest(backend: RecordingBackend) = backend.allInteractions.head._1

  override def spec = suite("SttpCallbackProtocolSpec")(
    suite("check")(
      test("POSTs a spec-compliant check message to the callback url") {
        val (protocol, backend) = protocolReturning(StatusCode.NoContent)
        for {
          _              <- protocol.check
          req             = sentRequest(backend)
          requestCount    = backend.allInteractions.size
          headers         = req.headers.toList
          jsonContentType = headers.exists(h => h.is(HeaderNames.ContentType) && h.value.startsWith("application/json"))
        } yield assertTrue(
          requestCount == 1,
          req.method == Method.POST,
          req.uri == Uri.unsafeParse(config.callbackUrl),
          headers.contains(Header("subscription-protocol", "callback/1.0")),
          jsonContentType,
          sentBody(backend) ==
            s"""{"action":"check","id":"$subscriptionId","verifier":"XXX","kind":"subscription"}"""
        )
      },
      test("succeeds when the router acknowledges with 204") {
        val (protocol, _) = protocolReturning(StatusCode.NoContent)
        protocol.check.exit.map(exit => assertTrue(exit.isSuccess))
      },
      test("succeeds on any 2xx status code") {
        val (protocol, _) = protocolReturning(StatusCode.Ok)
        protocol.check.exit.map(exit => assertTrue(exit.isSuccess))
      },
      test("fails when the router no longer knows the subscription (404)") {
        val (protocol, _) = protocolReturning(StatusCode.NotFound)
        protocol.check.either.map(result => assertTrue(result == Left(())))
      },
      test("fails when the router rejects the verifier (400)") {
        val (protocol, _) = protocolReturning(StatusCode.BadRequest)
        protocol.check.either.map(result => assertTrue(result == Left(())))
      }
    ),
    suite("next")(
      test("POSTs the response as the message payload") {
        val (protocol, backend) = protocolReturning(StatusCode.NoContent)
        for {
          _      <- protocol.next(payload)
          req     = sentRequest(backend)
          headers = req.headers.toList
        } yield assertTrue(
          req.method == Method.POST,
          req.uri == Uri.unsafeParse(config.callbackUrl),
          headers.contains(Header("subscription-protocol", "callback/1.0")),
          sentBody(backend) ==
            s"""{"action":"next","id":"$subscriptionId","verifier":"XXX","payload":{"data":{"getLivePriceUpdates":{"__typename":"Stock","price":5}}},"kind":"subscription"}"""
        )
      },
      test("does not surface a 404 from the router") {
        // NOTE: pins current behaviour. The spec says a 404 means the router has terminated the subscription, but
        // `next` ignores the status code, so nothing here stops the subscription from emitting.
        val (protocol, _) = protocolReturning(StatusCode.NotFound)
        protocol.next(payload).exit.map(exit => assertTrue(exit.isSuccess))
      }
    ),
    suite("complete")(
      test("POSTs a complete message without errors on a successful termination") {
        val (protocol, backend) = protocolReturning(StatusCode.NoContent)
        for {
          _ <- protocol.complete(None)
        } yield assertTrue(
          sentBody(backend) ==
            s"""{"action":"complete","id":"$subscriptionId","verifier":"XXX","kind":"subscription"}"""
        )
      },
      test("POSTs the errors that terminated the subscription") {
        val (protocol, backend) = protocolReturning(StatusCode.NoContent)
        for {
          _ <- protocol.complete(Some(List(CalibanError.ExecutionError("Something went wrong"))))
        } yield assertTrue(
          sentBody(backend) ==
            s"""{"action":"complete","id":"$subscriptionId","verifier":"XXX","errors":[{"message":"Something went wrong"}],"kind":"subscription"}"""
        )
      },
      test("never fails, whatever the router answers") {
        val (protocol, _) = protocolReturning(StatusCode.InternalServerError)
        protocol.complete(None).exit.map(exit => assertTrue(exit.isSuccess))
      }
    )
  )
}
