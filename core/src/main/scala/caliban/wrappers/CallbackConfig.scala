package caliban.wrappers

import caliban.InputValue
import caliban.InputValue.ObjectValue
import caliban.Value.{ IntValue, StringValue }
import zio.Duration

import java.net.URI
import scala.util.Try

/**
 * The callback details that the router sends in the `subscription` extension of a subscription request.
 *
 * @param callbackUrl       the absolute http or https URL that receives the messages
 * @param subscriptionId    the identifier of the subscription, repeated in every message
 * @param verifier          the secret chosen by the router, repeated in every message
 * @param heartbeatInterval the longest time the router waits between two `check` messages, or `None` if it expects none
 */
final case class CallbackConfig(
  callbackUrl: URI,
  subscriptionId: String,
  verifier: String,
  heartbeatInterval: Option[Duration]
) {

  /**
   * Writes the `subscription` extension, which `CallbackConfig.fromExtensions` reads.
   */
  private[caliban] def toExtensions: Map[String, InputValue] =
    Map(
      CallbackConfig.ExtensionName -> ObjectValue(
        Map(
          CallbackConfig.CallbackUrl         -> StringValue(callbackUrl.toString),
          CallbackConfig.SubscriptionId      -> StringValue(subscriptionId),
          CallbackConfig.Verifier            -> StringValue(verifier),
          // 0 disables heartbeats, so an interval shorter than a millisecond is rounded up.
          CallbackConfig.HeartbeatIntervalMs -> IntValue(heartbeatInterval.fold(0L)(_.toMillis.max(1L)))
        )
      )
    )
}

object CallbackConfig {
  private final val ExtensionName       = "subscription"
  private final val CallbackUrl         = "callbackUrl"
  private final val SubscriptionId      = "subscriptionId"
  private final val Verifier            = "verifier"
  private final val HeartbeatIntervalMs = "heartbeatIntervalMs"

  /**
   * Reads the `subscription` extension. Returns `None` if it is missing or invalid.
   */
  private[caliban] def fromExtensions(extensions: Map[String, InputValue]): Option[CallbackConfig] =
    for {
      fields         <- extensions.get(ExtensionName).collect { case ObjectValue(fields) => fields }
      callbackUrl    <- fields.get(CallbackUrl).collect { case StringValue(value) => value }.flatMap(httpUrl)
      subscriptionId <- fields.get(SubscriptionId).collect { case StringValue(value) => value }
      verifier       <- fields.get(Verifier).collect { case StringValue(value) => value }
    } yield CallbackConfig(
      callbackUrl,
      subscriptionId,
      verifier,
      fields.get(HeartbeatIntervalMs).collect {
        case value: IntValue if value.toLong > 0L => Duration.fromMillis(value.toLong)
      }
    )

  // The authority is checked instead of the host, because `URI` finds no host in names that contain an underscore.
  private def httpUrl(value: String): Option[URI] =
    Try(new URI(value)).toOption.filter { uri =>
      ("http".equalsIgnoreCase(uri.getScheme) || "https".equalsIgnoreCase(uri.getScheme)) &&
      (uri.getRawAuthority ne null)
    }
}
