package caliban.wrappers

import caliban.{ CalibanError, ResponseValue }
import com.github.plokhotnyuk.jsoniter_scala.core._
import com.github.plokhotnyuk.jsoniter_scala.macros._

/**
 * A message that a subgraph sends to the callback URL of a subscription, as defined by the
 * [[https://www.apollographql.com/docs/graphos/routing/operations/subscriptions/callback-protocol callback protocol]].
 */
sealed trait CallbackMessage extends Product with Serializable {

  /**
   * The subscription that the message belongs to.
   */
  def id: String

  /**
   * The secret chosen by the router, which proves that the message comes from the subgraph.
   */
  def verifier: String
}

object CallbackMessage {

  /**
   * Asks whether the subscription is still active. It is sent before the subscription starts, then as a heartbeat.
   */
  final case class Check(id: String, verifier: String) extends CallbackMessage

  /**
   * Carries one event. The payload is a complete GraphQL response, with its `data` and `errors`.
   */
  final case class Next(id: String, verifier: String, payload: ResponseValue) extends CallbackMessage

  /**
   * Ends the subscription. It failed if there are errors.
   */
  final case class Complete(id: String, verifier: String, errors: List[CalibanError]) extends CallbackMessage

  private[caliban] final val ProtocolHeader  = "subscription-protocol"
  private[caliban] final val ProtocolVersion = "callback/1.0"

  private final val Kind           = "subscription"
  private final val CheckAction    = "check"
  private final val NextAction     = "next"
  private final val CompleteAction = "complete"

  private final case class Wire(
    kind: String,
    action: String,
    id: String,
    verifier: String,
    payload: Option[ResponseValue] = None,
    errors: List[CalibanError] = Nil
  )

  private val wireCodec: JsonValueCodec[Wire] = JsonCodecMaker.make

  private def toWire(message: CallbackMessage): Wire =
    message match {
      case Check(id, verifier)            => Wire(Kind, CheckAction, id, verifier)
      case Next(id, verifier, payload)    => Wire(Kind, NextAction, id, verifier, payload = Some(payload))
      case Complete(id, verifier, errors) => Wire(Kind, CompleteAction, id, verifier, errors = errors)
    }

  private def fromWire(wire: Wire): Either[String, CallbackMessage] =
    if (wire.kind != Kind) Left("unsupported callback kind")
    else
      wire.action match {
        case CheckAction    => Right(Check(wire.id, wire.verifier))
        case NextAction     => wire.payload.toRight("missing callback payload").map(Next(wire.id, wire.verifier, _))
        case CompleteAction => Right(Complete(wire.id, wire.verifier, wire.errors))
        case _              => Left("unsupported callback action")
      }

  implicit val jsoniterCodec: JsonValueCodec[CallbackMessage] = new JsonValueCodec[CallbackMessage] {
    override def decodeValue(in: JsonReader, default: CallbackMessage): CallbackMessage =
      fromWire(wireCodec.decodeValue(in, wireCodec.nullValue)).fold(in.decodeError(_), identity)
    override def encodeValue(x: CallbackMessage, out: JsonWriter): Unit                 =
      wireCodec.encodeValue(toWire(x), out)
    override def nullValue: CallbackMessage                                             =
      null.asInstanceOf[CallbackMessage]
  }
}
