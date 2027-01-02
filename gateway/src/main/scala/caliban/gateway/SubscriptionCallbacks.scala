package caliban.gateway

import caliban.gateway.SubscriptionCallbacks.Subscription
import caliban.gateway.internal.{ RemoteTransport, Secure, SubscriptionTermination }
import caliban.wrappers.{ CallbackConfig, CallbackMessage }
import com.github.plokhotnyuk.jsoniter_scala.core._
import zio._
import zio.http._
import zio.stm.{ STM, TMap, TQueue, USTM }

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import scala.util.control.NonFatal

/**
 * Receives the events of remote subscriptions through the
 * [[https://www.apollographql.com/docs/graphos/routing/operations/subscriptions/callback-protocol HTTP callback protocol]].
 *
 * Pass it to [[RemoteSubscriptionConfig.Callback]] and serve its `routes` next to the gateway. Use
 * [[SubscriptionCallbacks.make]] to create an implementation that keeps the active subscriptions in memory.
 */
trait SubscriptionCallbacks {
  private[gateway] def publicUrl: URL

  /**
   * Creates the route that receives the callbacks, `POST path/:id`. It verifies that every message comes from the
   * subgraph, so it must not require the authentication used by the gateway's clients.
   *
   * @param path the path that receives requests sent to the public URL, e.g., `/callback`
   */
  def routes(path: String): Routes[Any, Nothing]

  /**
   * Accepts callbacks for a new subscription until the scope closes or the subgraph completes it.
   */
  private[gateway] def register(
    heartbeatInterval: Duration,
    maxBytes: Int,
    validStructure: Array[Byte] => Boolean
  )(implicit trace: Trace): ZIO[Scope, Nothing, Subscription]
}

object SubscriptionCallbacks {

  /**
   * Creates a registry without active subscriptions. It keeps them in memory, so callbacks must reach the gateway
   * instance that started the subscription.
   *
   * @param publicUrl the absolute URL at which subgraphs can reach the callback route of this gateway instance
   */
  def make(publicUrl: URL)(implicit trace: Trace): UIO[SubscriptionCallbacks] =
    TMap.empty[String, Subscription].commit.map(new InMemory(publicUrl, _))

  private[gateway] type Message = Either[SubscriptionTermination.Error, CallbackMessage]

  /**
   * @param messages the verified messages in the order they arrived, including heartbeats
   */
  private[gateway] final class Subscription(
    val config: CallbackConfig,
    val maxBytes: Int,
    validStructure: Array[Byte] => Boolean,
    val messages: TQueue[Message]
  ) {
    private val verifier = config.verifier.getBytes(UTF_8)

    def verifies(message: CallbackMessage): Boolean =
      MessageDigest.isEqual(verifier, message.verifier.getBytes(UTF_8))

    def decode(bytes: Array[Byte]): Option[CallbackMessage] =
      if (!validStructure(bytes)) None
      else
        try Some(readFromArray[CallbackMessage](bytes))
        catch { case NonFatal(_) => None }
  }

  private final class InMemory(
    private[gateway] val publicUrl: URL,
    active: TMap[String, SubscriptionCallbacks.Subscription]
  ) extends SubscriptionCallbacks {

    def routes(path: String): Routes[Any, Nothing] =
      Routes(
        RoutePattern(Method.POST, path) / string("id") -> handler { (id: String, request: Request) =>
          receive(id, request.body).map(status => Response(status, ProtocolHeaders))
        }
      )

    private[gateway] def register(
      heartbeatInterval: Duration,
      maxBytes: Int,
      validStructure: Array[Byte] => Boolean
    )(implicit trace: Trace): ZIO[Scope, Nothing, Subscription] =
      ZIO.acquireRelease(
        for {
          id          <- Secure.secured(Random.nextUUID.map(_.toString))
          verifier    <- Secure.secured(Random.nextUUID.map(_.toString))
          config       = CallbackConfig(
                           publicUrl.addPath(id).toJavaURI,
                           id,
                           verifier,
                           Some(heartbeatInterval)
                         )
          messages    <- TQueue.bounded[Message](BufferSize).commit
          subscription = new Subscription(config, maxBytes, validStructure, messages)
          _           <- active.put(id, subscription).commit
        } yield subscription
      )(subscription => active.delete(subscription.config.subscriptionId).commit)

    private def receive(id: String, body: Body)(implicit trace: Trace): UIO[Status] =
      active.get(id).commit.flatMap {
        case None               => ZIO.succeed(Status.NotFound)
        case Some(subscription) =>
          RemoteTransport
            .readBody(body, body.knownContentLength, subscription.maxBytes)
            .foldZIO(
              _ => ZIO.succeed(Status.BadRequest),
              {
                case None        =>
                  deliver(id, Left(SubscriptionTermination.TooLarge)).commit.as(Status.RequestEntityTooLarge)
                case Some(bytes) =>
                  subscription.decode(bytes) match {
                    case Some(message) if message.id == id =>
                      if (subscription.verifies(message)) deliver(id, Right(message)).commit
                      else ZIO.succeed(Status.Unauthorized)
                    case _                                 => ZIO.succeed(Status.BadRequest)
                  }
              }
            )
      }

    /**
     * Waits while the buffer is full. A subscription that ends in the meantime is no longer active, which releases the
     * waiting request.
     */
    private def deliver(id: String, message: Message): USTM[Status] =
      active.get(id).flatMap {
        case None               => STM.succeed(Status.NotFound)
        case Some(subscription) =>
          val last = message match {
            case Left(_) | Right(_: CallbackMessage.Complete) => true
            case Right(_)                                     => false
          }
          subscription.messages.offer(message) *> active.delete(id).when(last).as(Status.NoContent)
      }
  }

  private final val BufferSize = 16

  private val ProtocolHeaders = Headers(CallbackMessage.ProtocolHeader, CallbackMessage.ProtocolVersion)
}
