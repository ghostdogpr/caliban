package caliban.wrappers

import caliban.CalibanError.ExecutionError
import caliban.InputValue.ObjectValue
import caliban.ResponseValue.StreamValue
import caliban.Value.{ IntValue, NullValue, StringValue }
import caliban._
import caliban.schema.ArgBuilder.auto._
import caliban.schema.Schema.auto._
import caliban.wrappers.CallbackMessage.{ Check, Complete, Next }
import caliban.wrappers.TestCallbackProtocol.withManager
import zio._
import zio.stream.ZStream
import zio.test.TestAspect.timeout
import zio.test._

import java.net.URI

object ApolloSubscriptionCallbacksSpec extends ZIOSpecDefault {

  private case class Query(hello: String)
  private case class EchoArgs(id: String)
  private case class Subscriptions(
    characterDeleted: ZStream[Any, Throwable, String],
    echo: EchoArgs => ZStream[Any, Throwable, String]
  )

  private val callbackUrl    = "http://localhost:4000/callback/c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945"
  private val subscriptionId = "c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945"

  /** The `extensions.subscription` object the Apollo Router sends on the initial subscription request. */
  private def callbackExtensions(
    id: String = subscriptionId,
    verifier: String = "XXX",
    overrides: Map[String, InputValue] = Map.empty,
    omit: Set[String] = Set.empty
  ): Map[String, InputValue] = {
    val fields = Map[String, InputValue](
      "callbackUrl"         -> StringValue(callbackUrl),
      "subscriptionId"      -> StringValue(id),
      "verifier"            -> StringValue(verifier),
      "heartbeatIntervalMs" -> IntValue(0)
    )
    Map("subscription" -> ObjectValue((fields ++ overrides) -- omit))
  }

  private def apiFor(subscriptions: Subscriptions) =
    graphQL(RootResolver(Some(Query("world")), Option.empty[Unit], Some(subscriptions)))

  private def interpreterFor(subscriptions: Subscriptions) =
    (apiFor(subscriptions) @@ ApolloSubscriptionCallbacks.wrapper).interpreter.orDie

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

  private val check                           = Check(subscriptionId, "XXX")
  private def complete(errors: CalibanError*) = Complete(subscriptionId, "XXX", errors.toList)

  private def next(field: String, value: String, id: String = subscriptionId, verifier: String = "XXX") =
    Next(
      id,
      verifier,
      GraphQLResponse(ResponseValue.ObjectValue(List(field -> StringValue(value))), Nil).toResponseValue
    )

  private def isStreamed(response: GraphQLResponse[CalibanError]) =
    response.data match {
      case ResponseValue.ObjectValue(("characterDeleted", StreamValue(_)) :: Nil) => true
      case _                                                                      => false
    }

  override def spec = suite("ApolloSubscriptionCallbacksSpec")(
    test("sends the subscription events to the callback URL and returns a null payload") {
      for {
        protocol    <- TestCallbackProtocol.make
        interpreter <- interpreterFor(stringStream)
        response    <- withManager(protocol)(manager =>
                         run(interpreter, manager, subscriptionQuery, Some(callbackExtensions())) <*
                           protocol.awaitMessages(4)
                       )
        messages    <- protocol.messages
        urls        <- protocol.urls
      } yield assertTrue(
        response == GraphQLResponse(NullValue, Nil),
        urls == Set(new URI(callbackUrl)),
        messages == Chunk(
          check,
          next("characterDeleted", "Amos Burton"),
          next("characterDeleted", "Alex Kamal"),
          complete()
        )
      )
    },
    test("rejects the request instead of running the subscription when the check fails") {
      for {
        protocol    <- TestCallbackProtocol.make
        _           <- protocol.reject { case _: Check => () }
        interpreter <- interpreterFor(stringStream)
        result      <- withManager(protocol)(manager =>
                         GraphQLResponseContext.capture(
                           run(interpreter, manager, subscriptionQuery, Some(callbackExtensions()))
                         )((_, _))
                       )
        messages    <- protocol.messages
      } yield {
        val (response, outcome) = result
        val statuses            = List(HttpUtils.ResponseEncoding.Json, HttpUtils.ResponseEncoding.GraphQLJson)
          .map(HttpUtils.httpStatus(response, outcome, _).code)
        assertTrue(
          response.data == NullValue,
          response.errors.map(_.msg) == List("Protocol check failed"),
          statuses == List(400, 400),
          messages == Chunk(check)
        )
      }
    },
    test("reports a failing subscription stream in the complete message") {
      val failing = stringStream.copy(characterDeleted =
        ZStream("Amos Burton") ++ ZStream.fail(new RuntimeException("stream boom"))
      )
      for {
        protocol    <- TestCallbackProtocol.make
        interpreter <- interpreterFor(failing)
        messages    <- withManager(protocol)(manager =>
                         run(interpreter, manager, subscriptionQuery, Some(callbackExtensions())) *>
                           protocol.awaitMessages(3)
                       )
      } yield assertTrue(
        messages(1) == next("characterDeleted", "Amos Burton"),
        messages(2) match {
          case Complete(_, _, (error: ExecutionError) :: Nil) =>
            error.innerThrowable.exists(_.getMessage == "stream boom")
          case _                                              => false
        }
      )
    },
    test("reports every error of a subscription that fails before it has a stream") {
      val errors  = List(ExecutionError("first"), ExecutionError("second"))
      val failing = new Wrapper.ExecutionWrapper[Any] {
        // Runs closer to the execution than the callback wrapper.
        override val priority: Int = -1
        def wrap[R](
          f: execution.ExecutionRequest => ZIO[R, Nothing, GraphQLResponse[CalibanError]]
        ): execution.ExecutionRequest => ZIO[R, Nothing, GraphQLResponse[CalibanError]] =
          _ => ZIO.succeed(GraphQLResponse(NullValue, errors))
      }
      for {
        protocol    <- TestCallbackProtocol.make
        interpreter <- (apiFor(stringStream) @@ failing @@ ApolloSubscriptionCallbacks.wrapper).interpreter.orDie
        messages    <- withManager(protocol)(manager =>
                         run(interpreter, manager, subscriptionQuery, Some(callbackExtensions())) *>
                           protocol.awaitMessages(2)
                       )
      } yield assertTrue(messages == Chunk(check, complete(errors: _*)))
    },
    suite("extensions parsing")(
      test("reads the callback configuration") {
        def heartbeat(value: Long) =
          CallbackConfig
            .fromExtensions(callbackExtensions(overrides = Map("heartbeatIntervalMs" -> IntValue(value))))
            .map(_.heartbeatInterval)

        assertTrue(
          CallbackConfig
            .fromExtensions(callbackExtensions(omit = Set("heartbeatIntervalMs")))
            .contains(CallbackConfig(new URI(callbackUrl), subscriptionId, "XXX", None)),
          heartbeat(5000L).contains(Some(5.seconds)),
          heartbeat(0L).contains(None),
          heartbeat(-1L).contains(None)
        )
      },
      test("reads the extensions written from a callback configuration") {
        val config                                         = CallbackConfig(new URI(callbackUrl), subscriptionId, "XXX", None)
        def roundTrip(heartbeatInterval: Option[Duration]) =
          CallbackConfig
            .fromExtensions(config.copy(heartbeatInterval = heartbeatInterval).toExtensions)
            .map(_.heartbeatInterval)

        assertTrue(
          CallbackConfig.fromExtensions(config.toExtensions).contains(config),
          roundTrip(Some(5.seconds)).contains(Some(5.seconds)),
          roundTrip(Some(1.nano)).contains(Some(1.milli))
        )
      },
      test("rejects incomplete extensions and invalid callback URLs") {
        val incomplete =
          List("callbackUrl", "subscriptionId", "verifier").map(field => callbackExtensions(omit = Set(field)))
        val invalid    =
          List("", "not a url", "/callback", "localhost:4000", "file:///etc/passwd", "http:callback").map(url =>
            callbackExtensions(overrides = Map("callbackUrl" -> StringValue(url)))
          )
        assertTrue(
          incomplete.flatMap(CallbackConfig.fromExtensions).isEmpty,
          invalid.flatMap(CallbackConfig.fromExtensions).isEmpty,
          CallbackConfig
            .fromExtensions(callbackExtensions(overrides = Map("callbackUrl" -> StringValue("HTTPS://my_router/a"))))
            .nonEmpty
        )
      }
    ),
    test("streams the subscription in the response when the callback extension is missing or invalid") {
      ZIO
        .foreach(List(None, Some(callbackExtensions(omit = Set("verifier"))))) { extensions =>
          for {
            protocol    <- TestCallbackProtocol.make
            interpreter <- interpreterFor(stringStream)
            response    <- withManager(protocol)(run(interpreter, _, subscriptionQuery, extensions))
            messages    <- protocol.messages
          } yield assertTrue(messages.isEmpty, isStreamed(response))
        }
        .map(_.reduce(_ && _))
    },
    test("queries are never intercepted, even when callback extensions are present") {
      for {
        protocol    <- TestCallbackProtocol.make
        interpreter <- interpreterFor(stringStream)
        response    <- withManager(protocol)(run(interpreter, _, "{ hello }", Some(callbackExtensions())))
        messages    <- protocol.messages
      } yield assertTrue(messages.isEmpty, response.data.toString == """{"hello":"world"}""")
    },
    test("keeps the callback configuration isolated between concurrent requests") {
      val ids = (1 to 20).map(_.toString).toList
      for {
        protocol    <- TestCallbackProtocol.make
        interpreter <- interpreterFor(stringStream)
        _           <- withManager(protocol) { manager =>
                         // interleave callback requests with plain ones, which have no callback configuration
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
        emitted      = messages.collect { case message: Next => message }
      } yield assertTrue(
        emitted.size == ids.size,
        emitted.toSet == ids.map(id => next("echo", id, s"sub-$id", s"verifier-$id")).toSet
      )
    }
  ) @@ timeout(60.seconds)
}
