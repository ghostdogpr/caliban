package caliban.federation.subgraph

import caliban.federation.subgraph.SttpCallbackProtocol.{ Check, Complete, Next }
import caliban.{ CalibanError, GraphQLResponse, ResponseValue }
import caliban.wrappers.{ CallbackConfig, SubscriptionManager }
import com.github.plokhotnyuk.jsoniter_scala.core.JsonValueCodec
import com.github.plokhotnyuk.jsoniter_scala.macros.{ CodecMakerConfig, JsonCodecMaker }
import sttp.client4.{ basicRequest, ignore, Backend, Request }
import sttp.client4.jsoniter._
import sttp.model.Uri
import zio.{ IO, Task, UIO }

case class SttpCallbackProtocol(backend: Backend[Task]) extends SubscriptionManager.CallbackProtocol {
  private val baseRequest = basicRequest
    .header("subscription-protocol", "callback/1.0")

  private def callbackReq(implicit config: CallbackConfig): Request[Unit] =
    baseRequest
      .post(Uri.unsafeParse(config.callbackUrl))
      .response(ignore)

  def check(implicit config: CallbackConfig): IO[Unit, Unit] =
    backend
      .send(
        callbackReq
          .body(asJson(Check(id = config.subscriptionId, verifier = config.verifier)))
      )
      .orElseFail(())
      .filterOrFail(_.code.isSuccess)(())
      .unit

  def next(response: GraphQLResponse[CalibanError])(implicit config: CallbackConfig): IO[CalibanError, Unit] =
    backend
      .send(
        callbackReq.body(
          asJson(Next(id = config.subscriptionId, verifier = config.verifier, payload = response))
        )
      )
      .unit
      .mapError(error => CalibanError.ExecutionError(error.getMessage, innerThrowable = Some(error)))

  def complete(errors: Option[List[CalibanError]])(implicit config: CallbackConfig): UIO[Unit] =
    backend
      .send(
        callbackReq.body(
          asJson(Complete(id = config.subscriptionId, verifier = config.verifier, errors = errors))
        )
      )
      .ignore
}

object SttpCallbackProtocol {

  final case class Message(
    action: String,
    id: String,
    verifier: String,
    errors: Option[List[CalibanError]],
    payload: Option[GraphQLResponse[CalibanError]],
    kind: String = "subscription"
  )

  object Message {
    implicit val jsoniterCodec: JsonValueCodec[Message] =
      JsonCodecMaker.make(CodecMakerConfig.withTransientDefault(false))
  }

  object Check {
    def apply(id: String, verifier: String): Message = Message("check", id, verifier, None, None)
  }

  object Next {
    def apply(id: String, verifier: String, payload: GraphQLResponse[CalibanError]): Message =
      Message("next", id, verifier, None, Some(payload))
  }

  object Complete {
    def apply(id: String, verifier: String, errors: Option[List[CalibanError]]): Message =
      Message("complete", id, verifier, errors, None)
  }
}
