package caliban.wrappers

import caliban.ResponseValue.ObjectValue
import caliban.Value.StringValue
import caliban.wrappers.SubscriptionManager.CallbackProtocol
import caliban.wrappers.TestCallbackProtocol.{ withManager, Message }
import caliban.{ CalibanError, GraphQLResponse }
import zio._
import zio.test.TestAspect.{ timeout, withLiveClock }
import zio.test._

object SubscriptionManagerSpec extends ZIOSpecDefault {

  private val config = CallbackConfig(
    callbackUrl = "http://localhost:4000/callback/c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945",
    subscriptionId = "c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945",
    verifier = "XXX",
    heartbeatIntervalMs = None
  )

  private val heartbeatInterval = 100.millis
  private val heartbeatConfig   = config.copy(heartbeatIntervalMs = Some(heartbeatInterval))

  private def executionErrorMessages[E](exit: Either[E, Any]): Option[String] =
    exit.swap.toOption.collect { case e: CalibanError.ExecutionError => e.msg }

  override def spec = suite("SubscriptionManagerSpec")(
    test("checks the callback endpoint before running the subscription") {
      for {
        protocol <- TestCallbackProtocol.make
        latch    <- Promise.make[Nothing, Unit]
        messages <- withManager(protocol) { manager =>
                      manager.start(config)(_ => latch.succeed(()).unit) *>
                        latch.await *> protocol.messages
                    }
      } yield assertTrue(messages == Chunk(Message.Check(config)))
    },
    test("fails without running the subscription when the check fails") {
      for {
        protocol <- TestCallbackProtocol.make
        _        <- protocol.failChecks
        ran      <- Ref.make(false)
        result   <- withManager(protocol)(_.start(config)(_ => ran.set(true))).either
        didRun   <- ran.get
        messages <- protocol.messages
      } yield assertTrue(
        executionErrorMessages(result).contains("Protocol check failed"),
        !didRun,
        messages == Chunk(Message.Check(config))
      )
    },
    test("returns as soon as the check passes, leaving the subscription running in the background") {
      for {
        protocol <- TestCallbackProtocol.make
        release  <- Promise.make[Nothing, Unit]
        finished <- Promise.make[Nothing, Unit]
        result   <- withManager(protocol) { manager =>
                      for {
                        _            <- manager.start(config)(_ => release.await *> finished.succeed(()).unit)
                        stillRunning <- finished.isDone.map(!_)
                        _            <- release.succeed(())
                        _            <- finished.await
                      } yield stillRunning
                    }
      } yield assertTrue(result)
    },
    test("emitter.next nests the payload under the subscription field name") {
      for {
        protocol <- TestCallbackProtocol.make
        messages <- withManager(protocol) { manager =>
                      manager.start(config)(_.next("characterDeleted", StringValue("Amos Burton"))) *>
                        protocol.awaitMessages(2)
                    }
      } yield assertTrue(
        messages == Chunk(
          Message.Check(config),
          Message.Next(
            config,
            GraphQLResponse(ObjectValue(List("characterDeleted" -> StringValue("Amos Burton"))), Nil)
          )
        )
      )
    },
    test("emitter.complete forwards the errors it is given") {
      val error = CalibanError.ExecutionError("Something went wrong")
      for {
        protocol <- TestCallbackProtocol.make
        messages <- withManager(protocol) { manager =>
                      manager.start(config)(_.complete(Some(List(error)))) *> protocol.awaitMessages(2)
                    }
      } yield assertTrue(messages(1) == Message.Complete(config, Some(List(error))))
    },
    test("emitter.complete without errors signals a successful termination") {
      for {
        protocol <- TestCallbackProtocol.make
        messages <- withManager(protocol) { manager =>
                      manager.start(config)(_.complete()) *> protocol.awaitMessages(2)
                    }
      } yield assertTrue(messages(1) == Message.Complete(config, None))
    },
    test("interrupts in-flight subscriptions when the manager's scope is closed") {
      for {
        protocol    <- TestCallbackProtocol.make
        started     <- Promise.make[Nothing, Unit]
        interrupted <- Promise.make[Nothing, Unit]
        scope       <- Scope.make
        manager     <- SubscriptionManager.make
                         .provideEnvironment(ZEnvironment[Scope, CallbackProtocol](scope, protocol))
        _           <- manager.start(config)(_ => started.succeed(()) *> ZIO.never.onInterrupt(interrupted.succeed(())))
        _           <- started.await
        wasRunning  <- interrupted.isDone.map(!_)
        _           <- scope.close(Exit.unit)
        _           <- interrupted.await
      } yield assertTrue(wasRunning)
    },
    suite("heartbeats")(
      test("sends periodic check messages while the subscription is running") {
        for {
          protocol <- TestCallbackProtocol.make
          messages <- withManager(protocol) { manager =>
                        manager.start(heartbeatConfig)(_ => ZIO.never) *> protocol.awaitMessages(4)
                      }
        } yield assertTrue(messages.forall(_ == Message.Check(heartbeatConfig)))
      },
      test("sends no heartbeats when no interval is configured") {
        for {
          protocol <- TestCallbackProtocol.make
          messages <- withManager(protocol) { manager =>
                        manager.start(config)(_ => ZIO.never) *>
                          protocol.awaitMessage *>
                          ZIO.sleep(heartbeatInterval * 5) *>
                          protocol.messages
                      }
        } yield assertTrue(messages == Chunk(Message.Check(config)))
      },
      test("interrupts the subscription once a heartbeat check fails") {
        for {
          protocol    <- TestCallbackProtocol.make
          started     <- Promise.make[Nothing, Unit]
          interrupted <- Promise.make[Nothing, Unit]
          _           <- withManager(protocol) { manager =>
                           for {
                             _ <- manager.start(heartbeatConfig)(_ =>
                                    started.succeed(()) *> ZIO.never.onInterrupt(interrupted.succeed(()))
                                  )
                             _ <- started.await
                             _ <- protocol.awaitMessages(2)
                             _ <- protocol.failChecks
                             _ <- interrupted.await
                           } yield ()
                         }
        } yield assertCompletes
      }
    ) @@ withLiveClock @@ timeout(30.seconds)
  )
}
