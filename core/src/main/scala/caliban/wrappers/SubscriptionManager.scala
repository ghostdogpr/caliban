package caliban.wrappers

import caliban.wrappers.SubscriptionManager.Events
import caliban.{ CalibanError, ResponseValue }
import zio._
import zio.stream.ZStream

import java.net.URI

/**
 * Runs subscriptions in the background and sends their events to the router through the callback protocol.
 */
trait SubscriptionManager {

  /**
   * Asks the router to confirm the subscription, then sends it the events in the background.
   * Fails without running `events` if the router doesn't confirm.
   *
   * @param events the events to send. A failure ends the subscription and is reported to the router.
   */
  def start(config: CallbackConfig)(events: Events): IO[CalibanError, Unit]
}

object SubscriptionManager {

  /**
   * The events of a subscription, each one a complete GraphQL response with its `data` and `errors`.
   */
  type Events = ZStream[Any, NonEmptyChunk[CalibanError], ResponseValue]

  /**
   * Delivers messages to a callback URL.
   */
  trait CallbackProtocol {

    /**
     * Sends one message. It must fail if the router can't be reached or doesn't reply with a 2xx status, because both
     * end the subscription.
     */
    def send(url: URI, message: CallbackMessage): Task[Unit]
  }

  /**
   * Creates a manager whose subscriptions run until the scope closes.
   */
  val make: ZIO[Scope with CallbackProtocol, Nothing, SubscriptionManager] =
    for {
      scope    <- ZIO.scope
      protocol <- ZIO.service[CallbackProtocol]
    } yield new Live(scope, protocol)

  val live: ZLayer[CallbackProtocol, Nothing, SubscriptionManager] = ZLayer.scoped(ZIO.parallelFinalizers(make))

  private final class Live(scope: Scope, protocol: CallbackProtocol) extends SubscriptionManager {
    def start(config: CallbackConfig)(events: Events): IO[CalibanError, Unit] =
      check(config).mapError(error =>
        CalibanError.ExecutionError("Protocol check failed", innerThrowable = Some(error))
      ) *> run(config, events).forkIn(scope).unit

    private def check(config: CallbackConfig): Task[Unit] =
      protocol.send(config.callbackUrl, CallbackMessage.Check(config.subscriptionId, config.verifier))

    private def run(config: CallbackConfig, events: Events): IO[Option[NonEmptyChunk[CalibanError]], Unit] = {
      // A failure is `None` when the router ended the subscription, in which case it expects no other message.
      val source    = events
        .mapError(Some(_))
        .runForeach(payload =>
          protocol
            .send(config.callbackUrl, CallbackMessage.Next(config.subscriptionId, config.verifier, payload))
            .orElseFail(None)
        )
      // Checks go out twice per interval, so that a slow one still reaches the router in time.
      val heartbeat = config.heartbeatInterval.fold[IO[None.type, Nothing]](ZIO.never)(interval =>
        check(config).orElseFail(None).delay(interval.dividedBy(2L)).forever
      )

      source.raceFirst(heartbeat).onExit {
        case Exit.Success(_)     => complete(config, Nil)
        case Exit.Failure(cause) =>
          cause.failureOption match {
            case Some(Some(errors))              => complete(config, errors.toList)
            case Some(None)                      => ZIO.unit
            case None if cause.isInterruptedOnly => complete(config, InterruptedError :: Nil)
            case None                            => complete(config, DefectError :: Nil)
          }
      }
    }

    private def complete(config: CallbackConfig, errors: List[CalibanError]): UIO[Unit] =
      protocol
        .send(config.callbackUrl, CallbackMessage.Complete(config.subscriptionId, config.verifier, errors))
        .interruptible
        .timeout(CompleteTimeout)
        .ignore
  }

  private val InterruptedError = CalibanError.ExecutionError("Subscription interrupted")
  private val DefectError      = CalibanError.ExecutionError("Effect failure")

  // The completion is sent while the subscription is being released, so it must not delay a shutdown for long.
  private val CompleteTimeout = 5.seconds
}
