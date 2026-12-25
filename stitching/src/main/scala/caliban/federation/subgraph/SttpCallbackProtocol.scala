package caliban.federation.subgraph

import caliban.CalibanError
import caliban.wrappers.CallbackMessage
import caliban.wrappers.SubscriptionManager.CallbackProtocol
import sttp.client4._
import sttp.client4.jsoniter._
import sttp.model.Uri
import zio.{ Task, ZIO, ZLayer }

import java.net.URI

/**
 * Sends the messages of the Apollo callback protocol with an sttp backend.
 */
final case class SttpCallbackProtocol(backend: Backend[Task]) extends CallbackProtocol {
  def send(url: URI, message: CallbackMessage): Task[Unit] =
    ZIO.suspend {
      backend.send(
        basicRequest
          .header(CallbackMessage.ProtocolHeader, CallbackMessage.ProtocolVersion)
          .post(Uri(url))
          .body(asJson(message))
          .response(ignore)
      )
    }.flatMap { response =>
      ZIO
        .fail(CalibanError.ExecutionError(s"The callback endpoint replied with status ${response.code.code}"))
        .unless(response.code.isSuccess)
        .unit
    }
}

object SttpCallbackProtocol {
  val live: ZLayer[Backend[Task], Nothing, CallbackProtocol] =
    ZLayer.fromFunction(SttpCallbackProtocol(_: Backend[Task]))
}
