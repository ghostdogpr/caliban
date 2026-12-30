package caliban.wrappers

import caliban.wrappers.SubscriptionManager.CallbackProtocol
import zio._

import java.net.URI

/**
 * A [[SubscriptionManager.CallbackProtocol]] that records every message it is asked to send, so that tests can assert
 * on the exchange without an HTTP endpoint.
 */
final class TestCallbackProtocol private (
  queue: Queue[CallbackMessage],
  recorded: Ref[Chunk[(URI, CallbackMessage)]],
  rejected: Ref[CallbackMessage => Boolean]
) extends CallbackProtocol {

  def send(url: URI, message: CallbackMessage): Task[Unit] =
    recorded.update(_ :+ (url -> message)) *> queue.offer(message) *>
      ZIO.whenZIO(rejected.get.map(_(message)))(ZIO.fail(new RuntimeException("rejected"))).unit

  /** All messages recorded so far, in emission order. */
  def messages: UIO[Chunk[CallbackMessage]] = recorded.get.map(_.map(_._2))

  /** The URLs that received a message. */
  def urls: UIO[Set[URI]] = recorded.get.map(_.map(_._1).toSet)

  /** Semantically blocks until `n` further messages have been emitted, and returns them. */
  def awaitMessages(n: Int): UIO[Chunk[CallbackMessage]] = queue.takeBetween(n, n)

  /** Semantically blocks until one further message has been emitted. */
  def awaitMessage: UIO[CallbackMessage] = queue.take

  /** Rejects the matching messages from now on, as a router does once it no longer knows the subscription. */
  def reject(messages: PartialFunction[CallbackMessage, Unit]): UIO[Unit] = rejected.set(messages.isDefinedAt)
}

object TestCallbackProtocol {

  val make: UIO[TestCallbackProtocol] =
    for {
      queue    <- Queue.unbounded[CallbackMessage]
      recorded <- Ref.make(Chunk.empty[(URI, CallbackMessage)])
      rejected <- Ref.make[CallbackMessage => Boolean](_ => false)
    } yield new TestCallbackProtocol(queue, recorded, rejected)

  /**
   * Builds a [[SubscriptionManager]] backed by `protocol` and runs `f` with it, inside a scope that is closed once `f`
   * completes. Mirrors how a server would build the manager once for its lifetime.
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
