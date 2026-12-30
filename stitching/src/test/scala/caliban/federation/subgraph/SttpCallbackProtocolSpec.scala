package caliban.federation.subgraph

import caliban.wrappers.CallbackMessage
import sttp.capabilities.zio.ZioStreams
import sttp.client4.WebSocketStreamBackend
import sttp.client4.httpclient.zio.HttpClientZioBackend
import sttp.client4.testing.RecordingBackend
import sttp.model.{ Header, HeaderNames, Method, StatusCode, Uri }
import zio._
import zio.test._

import java.net.URI

object SttpCallbackProtocolSpec extends ZIOSpecDefault {

  private val url     = new URI("http://localhost:4000/callback/c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945")
  private val message = CallbackMessage.Check("c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945", "XXX")

  /** A protocol whose backend answers every request with `status`, recording what was sent. */
  private def protocolReturning(status: StatusCode): (SttpCallbackProtocol, RecordingBackend) = {
    val stub: WebSocketStreamBackend[Task, ZioStreams] =
      HttpClientZioBackend.stub.whenAnyRequest.thenRespondAdjust("", status)
    val backend                                        = RecordingBackend(stub)
    (SttpCallbackProtocol(backend), backend)
  }

  override def spec = suite("SttpCallbackProtocolSpec")(
    test("POSTs the message to the callback URL with the protocol version") {
      val (protocol, backend) = protocolReturning(StatusCode.NoContent)
      for {
        _              <- protocol.send(url, message)
        requests        = backend.allInteractions.map(_._1)
        targets         = requests.map(request => request.method -> request.uri)
        headers         = requests.flatMap(_.headers)
        bodies          = requests.map(_.body.show.stripPrefix("string: "))
        jsonContentType = headers.exists(h => h.is(HeaderNames.ContentType) && h.value.startsWith("application/json"))
      } yield assertTrue(
        targets == List(Method.POST -> Uri(url)),
        headers.contains(Header("subscription-protocol", "callback/1.0")),
        jsonContentType,
        bodies == List(
          """{"kind":"subscription","action":"check","id":"c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945","verifier":"XXX"}"""
        )
      )
    },
    test("succeeds on any 2xx status and fails on the others") {
      def succeeds(status: StatusCode) = protocolReturning(status)._1.send(url, message).isSuccess
      for {
        accepted <- ZIO.foreach(List(StatusCode.Ok, StatusCode.Accepted, StatusCode.NoContent))(succeeds)
        rejected <-
          ZIO.foreach(List(StatusCode.BadRequest, StatusCode.NotFound, StatusCode.InternalServerError))(succeeds)
      } yield assertTrue(accepted == List(true, true, true), rejected == List(false, false, false))
    }
  )
}
