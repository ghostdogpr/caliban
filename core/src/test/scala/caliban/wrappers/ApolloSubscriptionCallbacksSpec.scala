package caliban.wrappers

import caliban.InputValue.ObjectValue
import caliban.ResponseValue.StreamValue
import caliban.Value.{ IntValue, NullValue, StringValue }
import caliban._
import caliban.schema.ArgBuilder.auto._
import caliban.schema.Schema.auto._
import caliban.wrappers.TestCallbackProtocol.{ withManager, Message }
import zio._
import zio.stream.ZStream
import zio.test.TestAspect.{ timeout, withLiveClock }
import zio.test._

object ApolloSubscriptionCallbacksSpec extends ZIOSpecDefault {

  private case class Query(hello: String)
  private case class EchoArgs(id: String)
  private case class Subscriptions(
    characterDeleted: ZStream[Any, Throwable, String],
    echo: EchoArgs => ZStream[Any, Throwable, String]
  )

  private val callbackUrl    = "http://localhost:4000/callback/c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945"
  private val subscriptionId = "c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945"

  private def config(
    id: String = subscriptionId,
    verifier: String = "XXX",
    heartbeat: Option[Duration] = None
  ) = CallbackConfig(callbackUrl, id, verifier, heartbeat)

  /** The `extensions.subscription` object the Apollo Router sends on the initial subscription request. */
  private def callbackExtensions(
    id: String = subscriptionId,
    verifier: String = "XXX",
    heartbeatIntervalMs: Option[Int] = None,
    omit: Set[String] = Set.empty
  ): Map[String, InputValue] = {
    val fields = Map[String, InputValue](
      "callbackUrl"    -> StringValue(callbackUrl),
      "subscriptionId" -> StringValue(id),
      "verifier"       -> StringValue(verifier)
    ) ++ heartbeatIntervalMs.map(ms => "heartbeatIntervalMs" -> IntValue(ms))
    Map("subscription" -> ObjectValue(fields -- omit))
  }

  private def interpreterFor(subscriptions: Subscriptions) =
    (graphQL(RootResolver(Some(Query("world")), Option.empty[Unit], Some(subscriptions)))
      @@ ApolloSubscriptionCallbacks.wrapper).interpreter.orDie

  private val stringStream = Subscriptions(
    characterDeleted = ZStream("Amos Burton", "Alex Kamal"),
    echo = args => ZStream.succeed(args.id)
  )

  private def run(
    interpreter: GraphQLInterpreter[SubscriptionManager, CalibanError],
    manager: SubscriptionManager,
    query: String,
    extensions: Option[Map[String, InputValue]]
  ) =
    interpreter
      .executeRequest(GraphQLRequest(query = Some(query), extensions = extensions))
      .provideEnvironment(ZEnvironment(manager))

  private val subscriptionQuery = "subscription { characterDeleted }"

  private def nextMessage(value: String) =
    Message.Next(
      config(),
      GraphQLResponse(ResponseValue.ObjectValue(List("characterDeleted" -> StringValue(value))), Nil)
    )

  override def spec = suite("ApolloSubscriptionCallbacksSpec")(
    test("emits the subscription values to the callback endpoint and returns a null payload") {
      for {
        protocol    <- TestCallbackProtocol.make
        interpreter <- interpreterFor(stringStream)
        response    <- withManager(protocol) { manager =>
                         run(interpreter, manager, subscriptionQuery, Some(callbackExtensions())) <*
                           protocol.awaitMessages(4)
                       }
        messages    <- protocol.messages
      } yield assertTrue(
        response.data == NullValue,
        response.errors.isEmpty,
        messages == Chunk(
          Message.Check(config()),
          nextMessage("Amos Burton"),
          nextMessage("Alex Kamal"),
          Message.Complete(config(), None)
        )
      )
    },
    test("reports a failed check to the client instead of running the subscription") {
      for {
        protocol    <- TestCallbackProtocol.make
        _           <- protocol.failChecks
        interpreter <- interpreterFor(stringStream)
        response    <- withManager(protocol)(run(interpreter, _, subscriptionQuery, Some(callbackExtensions())))
        messages    <- protocol.messages
      } yield assertTrue(
        response.data == NullValue,
        response.errors.collect { case e: CalibanError.ExecutionError => e.msg } == List("Protocol check failed"),
        messages == Chunk(Message.Check(config()))
      )
    },
    test("reports a failing subscription stream through a complete message") {
      for {
        protocol    <- TestCallbackProtocol.make
        interpreter <- interpreterFor(
                         stringStream.copy(characterDeleted =
                           ZStream("Amos Burton") ++ ZStream.fail(new RuntimeException("stream boom"))
                         )
                       )
        _           <- withManager(protocol) { manager =>
                         run(interpreter, manager, subscriptionQuery, Some(callbackExtensions())) <*
                           protocol.awaitMessages(3)
                       }
        messages    <- protocol.messages
      } yield assertTrue(
        messages(1) == nextMessage("Amos Burton"),
        // the executor has already wrapped the stream failure, and the wrapper forwards it with its cause intact
        messages(2) match {
          case Message.Complete(_, Some(errors)) =>
            errors.exists {
              case e: CalibanError.ExecutionError => e.innerThrowable.exists(_.getMessage == "stream boom")
              case _                              => false
            }
          case _                                 => false
        }
      )
    },
    test("propagates a failing next message as a complete with errors") {
      val error = CalibanError.ExecutionError("callback endpoint rejected the message")
      for {
        protocol    <- TestCallbackProtocol.make
        _           <- protocol.failNextWith(error)
        interpreter <- interpreterFor(stringStream)
        _           <- withManager(protocol) { manager =>
                         run(interpreter, manager, subscriptionQuery, Some(callbackExtensions())) <*
                           protocol.awaitMessages(3)
                       }
        messages    <- protocol.messages
      } yield assertTrue(
        messages(1) == nextMessage("Amos Burton"),
        messages(2) == Message.Complete(config(), Some(List(error)))
      )
    },
    suite("extensions parsing")(
      test("a positive heartbeatIntervalMs is turned into a duration") {
        for {
          protocol    <- TestCallbackProtocol.make
          interpreter <- interpreterFor(stringStream)
          _           <- withManager(protocol) { manager =>
                           run(
                             interpreter,
                             manager,
                             subscriptionQuery,
                             Some(callbackExtensions(heartbeatIntervalMs = Some(5000)))
                           ) <* protocol.awaitMessage
                         }
          messages    <- protocol.messages
        } yield assertTrue(messages.head == Message.Check(config(heartbeat = Some(5.seconds))))
      },
      test("a non-positive heartbeatIntervalMs disables heartbeats") {
        for {
          protocol    <- TestCallbackProtocol.make
          interpreter <- interpreterFor(stringStream)
          _           <- withManager(protocol) { manager =>
                           run(
                             interpreter,
                             manager,
                             subscriptionQuery,
                             Some(callbackExtensions(heartbeatIntervalMs = Some(0)))
                           ) <* protocol.awaitMessage
                         }
          messages    <- protocol.messages
        } yield assertTrue(messages.head == Message.Check(config(heartbeat = None)))
      },
      test("an incomplete subscription object leaves the subscription running over the response stream") {
        def test_(missingField: String) =
          for {
            protocol    <- TestCallbackProtocol.make
            interpreter <- interpreterFor(stringStream)
            response    <- withManager(protocol)(
                             run(interpreter, _, subscriptionQuery, Some(callbackExtensions(omit = Set(missingField))))
                           )
            messages    <- protocol.messages
          } yield assertTrue(
            messages.isEmpty,
            response.data match {
              case ResponseValue.ObjectValue(("characterDeleted", StreamValue(_)) :: Nil) => true
              case _                                                                      => false
            }
          )

        test_("callbackUrl") && test_("subscriptionId") && test_("verifier")
      },
      test("a request without extensions is executed as a normal subscription") {
        for {
          protocol    <- TestCallbackProtocol.make
          interpreter <- interpreterFor(stringStream)
          response    <- withManager(protocol)(run(interpreter, _, subscriptionQuery, None))
          messages    <- protocol.messages
        } yield assertTrue(
          messages.isEmpty,
          response.data match {
            case ResponseValue.ObjectValue(("characterDeleted", StreamValue(_)) :: Nil) => true
            case _                                                                      => false
          }
        )
      },
      test("queries are never intercepted, even when callback extensions are present") {
        for {
          protocol    <- TestCallbackProtocol.make
          interpreter <- interpreterFor(stringStream)
          response    <- withManager(protocol)(run(interpreter, _, "{ hello }", Some(callbackExtensions())))
          messages    <- protocol.messages
        } yield assertTrue(
          messages.isEmpty,
          response.data.toString == """{"hello":"world"}"""
        )
      }
    ),
    test("keeps the callback configuration isolated between concurrent requests") {
      val ids = (1 to 20).map(_.toString).toList
      for {
        protocol    <- TestCallbackProtocol.make
        interpreter <- interpreterFor(stringStream)
        _           <- withManager(protocol) { manager =>
                         // interleave callback requests with plain ones, which reset the shared config to `None`
                         ZIO.foreachParDiscard(ids) { id =>
                           run(interpreter, manager, s"""subscription { echo(id: "$id") }""", None) *>
                             run(
                               interpreter,
                               manager,
                               s"""subscription { echo(id: "$id") }""",
                               Some(callbackExtensions(id = s"sub-$id", verifier = s"verifier-$id"))
                             )
                         } <* protocol.awaitMessages(ids.size * 3)
                       }
        messages    <- protocol.messages
        emitted      = messages.collect { case Message.Next(cfg, response) =>
                         (cfg.subscriptionId, cfg.verifier, response.data)
                       }
        expected     = ids.map { id =>
                         val data: ResponseValue = ResponseValue.ObjectValue(List("echo" -> StringValue(id)))
                         (s"sub-$id", s"verifier-$id", data)
                       }
      } yield assertTrue(
        emitted.size == ids.size,
        emitted.toSet == expected.toSet
      )
    }
  ) @@ withLiveClock @@ timeout(60.seconds)
}
