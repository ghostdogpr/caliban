package caliban.wrappers

import caliban.CalibanError.ExecutionError
import caliban.Value.StringValue
import caliban.wrappers.CallbackMessage.{ Check, Complete, Next }
import caliban.wrappers.SubscriptionManager.CallbackProtocol
import caliban.wrappers.TestCallbackProtocol.withManager
import zio._
import zio.stream.ZStream
import zio.test.TestAspect.timeout
import zio.test._

import java.net.URI

object SubscriptionManagerSpec extends ZIOSpecDefault {

  private val id       = "c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945"
  private val verifier = "XXX"
  private val config   = CallbackConfig(new URI(s"http://localhost:4000/callback/$id"), id, verifier, None)

  private val heartbeatInterval = 5.seconds
  private val heartbeatConfig   = config.copy(heartbeatInterval = Some(heartbeatInterval))

  private val check                                   = Check(id, verifier)
  private def next(value: String)                     = Next(id, verifier, StringValue(value))
  private def complete(errors: caliban.CalibanError*) = Complete(id, verifier, errors.toList)

  private def startedManager(protocol: TestCallbackProtocol, scope: Scope) =
    SubscriptionManager.make.provideEnvironment(ZEnvironment[Scope, CallbackProtocol](scope, protocol))

  /** Waits until no subscription is attached to the manager's scope. */
  private def awaitEnd(scope: Scope.Closeable): UIO[Unit] =
    ZIO.succeed(scope.size).repeatUntil(_ == 0).unit

  override def spec = suite("SubscriptionManagerSpec")(
    test("checks the callback URL, then sends every event in order and completes") {
      for {
        protocol <- TestCallbackProtocol.make
        messages <- withManager(protocol)(
                      _.start(config)(ZStream(StringValue("a"), StringValue("b"))) *> protocol.awaitMessages(4)
                    )
        urls     <- protocol.urls
      } yield assertTrue(
        messages == Chunk(check, next("a"), next("b"), complete()),
        urls == Set(config.callbackUrl)
      )
    },
    test("fails without running the subscription when the check fails") {
      for {
        protocol <- TestCallbackProtocol.make
        _        <- protocol.reject { case _: Check => () }
        ran      <- Ref.make(false)
        result   <- withManager(protocol)(_.start(config)(ZStream.execute(ran.set(true)))).either
        didRun   <- ran.get
        messages <- protocol.messages
      } yield assertTrue(
        result.left.toOption.map(_.msg).contains("Protocol check failed"),
        !didRun,
        messages == Chunk(check)
      )
    },
    test("returns as soon as the check passes, leaving the subscription running in the background") {
      for {
        protocol     <- TestCallbackProtocol.make
        release      <- Promise.make[Nothing, Unit]
        stillRunning <- withManager(protocol) { manager =>
                          for {
                            _        <- manager.start(config)(ZStream.execute(release.await))
                            messages <- protocol.messages
                            _        <- release.succeed(())
                            _        <- protocol.awaitMessages(2)
                          } yield messages == Chunk(check)
                        }
      } yield assertTrue(stillRunning)
    },
    test("reports every error of a failing subscription") {
      val first  = ExecutionError("first")
      val second = ExecutionError("second")
      for {
        protocol <- TestCallbackProtocol.make
        messages <- withManager(protocol)(
                      _.start(config)(
                        ZStream(StringValue("a")) ++ ZStream.fail(NonEmptyChunk(first, second))
                      ) *> protocol.awaitMessages(3)
                    )
      } yield assertTrue(messages == Chunk(check, next("a"), complete(first, second)))
    },
    test("hides the details of defects") {
      for {
        protocol <- TestCallbackProtocol.make
        messages <- withManager(protocol)(
                      _.start(config)(ZStream.die(new RuntimeException("secret"))) *> protocol.awaitMessages(2)
                    )
      } yield assertTrue(messages == Chunk(check, complete(ExecutionError("Effect failure"))))
    },
    test("stops the subscription without another message when the router rejects an event") {
      for {
        protocol <- TestCallbackProtocol.make
        _        <- protocol.reject { case _: Next => () }
        scope    <- Scope.make
        manager  <- startedManager(protocol, scope)
        _        <- manager.start(config)(ZStream(StringValue("a"), StringValue("b")) ++ ZStream.never)
        _        <- awaitEnd(scope)
        messages <- protocol.messages
      } yield assertTrue(messages == Chunk(check, next("a")))
    },
    test("interrupts running subscriptions and tells the router when the manager's scope is closed") {
      for {
        protocol    <- TestCallbackProtocol.make
        started     <- Promise.make[Nothing, Unit]
        interrupted <- Ref.make(false)
        scope       <- Scope.make
        manager     <- startedManager(protocol, scope)
        _           <- manager.start(config)(
                         ZStream.execute((started.succeed(()) *> ZIO.never).onInterrupt(interrupted.set(true)))
                       )
        _           <- started.await
        _           <- scope.close(Exit.unit)
        stopped     <- interrupted.get
        messages    <- protocol.messages
      } yield assertTrue(stopped, messages == Chunk(check, complete(ExecutionError("Subscription interrupted"))))
    },
    test("a finished subscription is not retained by the manager's scope") {
      for {
        protocol <- TestCallbackProtocol.make
        release  <- Promise.make[Nothing, Unit]
        scope    <- Scope.make
        manager  <- startedManager(protocol, scope)
        _        <- manager.start(config)(ZStream.execute(release.await))
        running   = scope.size
        _        <- release.succeed(())
        _        <- awaitEnd(scope)
      } yield assertTrue(running == 1)
    },
    suite("heartbeats")(
      test("sends checks more often than the interval while the subscription is running") {
        for {
          protocol <- TestCallbackProtocol.make
          messages <- withManager(protocol)(
                        _.start(heartbeatConfig)(ZStream.never) *> protocol.awaitMessage *>
                          (TestClock.adjust(heartbeatInterval.dividedBy(2L)) *> protocol.awaitMessage)
                            .replicateZIO(3)
                      )
        } yield assertTrue(messages.forall(_ == check))
      },
      test("sends no heartbeats when no interval is configured") {
        for {
          protocol <- TestCallbackProtocol.make
          messages <- withManager(protocol)(
                        _.start(config)(ZStream.never) *> TestClock.adjust(1.hour) *> protocol.messages
                      )
        } yield assertTrue(messages == Chunk(check))
      },
      test("stops the subscription without another message once a heartbeat is rejected") {
        for {
          protocol <- TestCallbackProtocol.make
          scope    <- Scope.make
          manager  <- startedManager(protocol, scope)
          _        <- manager.start(heartbeatConfig)(ZStream.never)
          _        <- protocol.reject { case _: Check => () }
          _        <- TestClock.adjust(heartbeatInterval)
          _        <- awaitEnd(scope)
          messages <- protocol.messages
        } yield assertTrue(messages == Chunk(check, check))
      }
    )
  ) @@ timeout(30.seconds)
}
