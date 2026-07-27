package caliban.wrappers

import caliban.wrappers.SubscriptionManager.CallbackProtocol
import caliban.{ CalibanError, GraphQLResponse }
import zio._

/**
 * A [[CallbackProtocol]] that records every message it is asked to emit, so that tests can assert on the exchange
 * without standing up an HTTP endpoint. The config each message was emitted with is captured too, which makes the
 * config parsed out of the request extensions observable.
 */
final class TestCallbackProtocol private (
  queue: Queue[TestCallbackProtocol.Message],
  recorded: Ref[Chunk[TestCallbackProtocol.Message]],
  checkSucceeds: Ref[Boolean],
  nextError: Ref[Option[CalibanError]]
) extends CallbackProtocol {
  import TestCallbackProtocol.Message

  private def record(message: Message): UIO[Unit] =
    recorded.update(_ :+ message) *> queue.offer(message).unit

  def check(implicit config: CallbackConfig): IO[Unit, Unit] =
    record(Message.Check(config)) *> ZIO.unlessZIODiscard(checkSucceeds.get)(ZIO.fail(()))

  def next(response: GraphQLResponse[CalibanError])(implicit config: CallbackConfig): IO[CalibanError, Unit] =
    record(Message.Next(config, response)) *> nextError.get.flatMap {
      case Some(error) => ZIO.fail(error)
      case None        => ZIO.unit
    }

  def complete(errors: Option[List[CalibanError]])(implicit config: CallbackConfig): UIO[Unit] =
    record(Message.Complete(config, errors))

  /** All messages recorded so far, in emission order. */
  def messages: UIO[Chunk[Message]] = recorded.get

  /** Semantically blocks until `n` further messages have been emitted, and returns them. */
  def awaitMessages(n: Int): UIO[Chunk[Message]] = queue.takeBetween(n, n)

  /** Semantically blocks until one further message has been emitted. */
  def awaitMessage: UIO[Message] = queue.take

  /** Makes every subsequent `check` fail, as a router would once it no longer knows the subscription. */
  def failChecks: UIO[Unit] = checkSucceeds.set(false)

  /** Makes every subsequent `next` fail with `error`. */
  def failNextWith(error: CalibanError): UIO[Unit] = nextError.set(Some(error))
}

object TestCallbackProtocol {

  sealed trait Message extends Product with Serializable
  object Message {
    final case class Check(config: CallbackConfig)                                        extends Message
    final case class Next(config: CallbackConfig, payload: GraphQLResponse[CalibanError]) extends Message
    final case class Complete(config: CallbackConfig, errors: Option[List[CalibanError]]) extends Message
  }

  val make: UIO[TestCallbackProtocol] =
    for {
      queue    <- Queue.unbounded[Message]
      recorded <- Ref.make(Chunk.empty[Message])
      check    <- Ref.make(true)
      nextErr  <- Ref.make(Option.empty[CalibanError])
    } yield new TestCallbackProtocol(queue, recorded, check, nextErr)

  /**
   * Builds a [[SubscriptionManager]] backed by `protocol` and runs `f` with it, inside a scope that is closed once `f`
   * completes. Mirrors how an adapter would build the manager once for the lifetime of the server.
   */
  def withManager[E, A](
    protocol: CallbackProtocol
  )(f: SubscriptionManager => ZIO[Any, E, A]): ZIO[Any, E, A] =
    ZIO.scoped[Any] {
      SubscriptionManager.make
        .provideSomeEnvironment[Scope](_.add[CallbackProtocol](protocol))
        .flatMap(f)
    }
}
