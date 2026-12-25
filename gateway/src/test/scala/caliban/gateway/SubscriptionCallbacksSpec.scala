package caliban.gateway

import caliban._
import caliban.Value.{ IntValue, NullValue, StringValue }
import caliban.federation.subgraph.SttpCallbackProtocol
import caliban.gateway.GatewayTestSupport._
import caliban.gateway.internal.SubscriptionTermination
import caliban.wrappers.CallbackMessage.{ Check, Complete, Next }
import caliban.wrappers.{ ApolloSubscriptionCallbacks, CallbackConfig, CallbackMessage, SubscriptionManager }
import com.github.plokhotnyuk.jsoniter_scala.core.{ readFromString, writeToString }
import sttp.client4.httpclient.zio.HttpClientZioBackend
import zio._
import zio.http._
import zio.stream.ZStream
import zio.test._

object SubscriptionCallbacksSpec extends ZIOSpecDefault {

  private type Env = Server with Ref[Int] with Scope

  private val schema  = "type Query { value: String } type Subscription { event: Int }"
  private val request = GraphQLRequest(query = Some("subscription { event }"))

  private val accepted = graphQLResponse("""{"data":null}""", mediaType = "application/json")

  // The time after which a silent subgraph fails the subscription, with the default configuration.
  private val heartbeatLimit = 45.seconds

  private val makeCallbacks: URIO[Env, SubscriptionCallbacks] =
    for {
      // The server only has a port once routes are installed, and the callbacks need their URL first.
      publicUrl <- routesEndpoint("callback")(_ => Routes.empty)
      callbacks <- SubscriptionCallbacks.make(publicUrl)
      _         <- ZIO.serviceWithZIO[Server](_.install(callbacks.routes(publicUrl.path.encode)))
    } yield callbacks

  private def callbackConfig(callbacks: SubscriptionCallbacks): RemoteGraphQLConfig[Any] =
    RemoteGraphQLConfig.default.withSubscription(_.withTransport(RemoteSubscriptionConfig.Callback(callbacks)))

  /** Sends a callback without going through the network. */
  private def post(callbacks: SubscriptionCallbacks, id: String, body: String): UIO[Response] =
    ZIO.scoped(callbacks.routes("/callback").runZIO(Request.post(url"/callback".addPath(id), Body.fromString(body))))

  private def send(callbacks: SubscriptionCallbacks, message: CallbackMessage): UIO[Status] =
    post(callbacks, message.id, writeToString(message)).map(_.status)

  private def check(config: CallbackConfig) = Check(config.subscriptionId, config.verifier)

  private def next(config: CallbackConfig, event: Int) =
    Next(
      config.subscriptionId,
      config.verifier,
      ResponseValue.ObjectValue(List("data" -> ResponseValue.ObjectValue(List("event" -> IntValue(event)))))
    )

  private def complete(config: CallbackConfig, errors: CalibanError*) =
    Complete(config.subscriptionId, config.verifier, errors.toList)

  /** A subgraph that answers each subscription with `respond`. */
  private def subgraph(respond: CallbackConfig => UIO[Response]): URIO[Env, URL] =
    postEndpoint("callback-subgraph")(request =>
      request.body.asString.orDie.flatMap { body =>
        CallbackConfig.fromExtensions(readFromString[GraphQLRequest](body).extensions.getOrElse(Map.empty)) match {
          case Some(callback) => respond(callback)
          case None           => ZIO.succeed(Response.badRequest)
        }
      }
    )

  private def gateway(
    callbacks: SubscriptionCallbacks,
    config: RemoteGraphQLConfig[Any] => RemoteGraphQLConfig[Any] = identity
  )(respond: CallbackConfig => UIO[Response]): ZIO[Env, GatewayBuildError, GatewayInterpreter[Any]] =
    subgraph(respond).flatMap(endpoint =>
      remoteGateway(endpoint, schema, config(callbackConfig(callbacks))).interpreter
    )

  /** Runs a subscription in the background, once the gateway accepted the check of its subgraph. */
  private def subscribe(
    callbacks: SubscriptionCallbacks,
    config: RemoteGraphQLConfig[Any] => RemoteGraphQLConfig[Any] = identity
  ): ZIO[Env, GatewayBuildError, (CallbackConfig, Fiber[Throwable, List[String]])] =
    for {
      started <- Promise.make[Nothing, CallbackConfig]
      runtime <- gateway(callbacks, config)(callback =>
                   send(callbacks, check(callback)) *> started.succeed(callback).as(accepted)
                 )
      fiber   <- events(runtime).forkScoped
      config  <- started.await
    } yield (config, fiber)

  private def events(runtime: GatewayInterpreter[Any]): Task[List[String]] =
    runtime.executeStream(request).map(_.data.toString).runCollect.map(_.toList)

  private def failure[A](exit: Exit[Throwable, A]): Option[Throwable] =
    exit.causeOption.flatMap(_.failureOption)

  def spec = suite("SubscriptionCallbacksSpec")(
    test("streams events in order, including those sent before the subgraph replies") {
      for {
        callbacks <- makeCallbacks
        statuses  <- Ref.make(List.empty[Status])
        runtime   <- gateway(callbacks) { config =>
                       def sendAll(messages: CallbackMessage*) =
                         ZIO.foreachDiscard(messages)(send(callbacks, _).flatMap(s => statuses.update(s :: _)))
                       sendAll(check(config), next(config, 1)) *>
                         sendAll(next(config, 2), check(config), next(config, 3), complete(config)).forkDaemon
                           .as(accepted)
                     }
        values    <- events(runtime)
        statuses  <- statuses.get
      } yield assertTrue(
        values == List("""{"event":1}""", """{"event":2}""", """{"event":3}"""),
        statuses.forall(_ == Status.NoContent)
      )
    },
    test("sends the callback details instead of the client's extensions") {
      for {
        callbacks <- makeCallbacks
        received  <- Promise.make[Nothing, (Headers, GraphQLRequest)]
        endpoint  <- postEndpoint("callback-request")(request =>
                       request.body.asString.orDie.flatMap(body =>
                         received.succeed(request.headers -> readFromString[GraphQLRequest](body))
                       ) *> ZIO.succeed(accepted)
                     )
        runtime   <- remoteGateway(endpoint, schema, callbackConfig(callbacks)).interpreter
        _         <- runtime
                       .executeStream(request.copy(extensions = Some(Map("client" -> StringValue("secret")))))
                       .runDrain
                       .exit
        result    <- received.await
        extensions = result._2.extensions.getOrElse(Map.empty)
        config     = CallbackConfig.fromExtensions(extensions)
      } yield assertTrue(
        extensions.keySet == Set("subscription"),
        config.exists(c => c.callbackUrl == callbacks.publicUrl.addPath(c.subscriptionId).toJavaURI),
        config.exists(c => c.verifier.nonEmpty && c.verifier != c.subscriptionId),
        config.flatMap(_.heartbeatInterval).contains(15.seconds),
        result._1.get("Accept").exists(_.startsWith("application/json;callbackSpec=1.0"))
      )
    },
    test("answers each callback according to the protocol") {
      for {
        callbacks      <- makeCallbacks
        started        <- subscribe(callbacks)
        (config, fiber) = started
        id              = config.subscriptionId
        valid           = writeToString[CallbackMessage](check(config))
        invalid        <- ZIO.foreach(
                            List(
                              "unknown" -> valid,
                              id        -> "{",
                              id        -> valid.replace("\"check\"", "\"other\""),
                              id        -> valid.replace("\"check\"", "\"next\""),
                              id        -> writeToString[CallbackMessage](check(config).copy(id = "other")),
                              id        -> ("[" * 200 + "]" * 200),
                              id        -> writeToString[CallbackMessage](check(config).copy(verifier = "other"))
                            )
                          ) { case (id, body) => post(callbacks, id, body) }
        accepted       <- ZIO.foreach(List(check(config), next(config, 1), complete(config)))(message =>
                            post(callbacks, id, writeToString[CallbackMessage](message))
                          )
        ended          <- post(callbacks, id, valid)
        values         <- fiber.join
        responses       = invalid ::: accepted ::: ended :: Nil
      } yield assertTrue(
        invalid.map(_.status.code) == List(404, 400, 400, 400, 400, 400, 401),
        accepted.map(_.status.code) == List(204, 204, 204),
        ended.status.code == 404,
        responses.forall(_.headers.get("subscription-protocol").contains("callback/1.0")),
        values == List("""{"event":1}""")
      )
    },
    test("ends the subscription when a callback exceeds the response limit") {
      for {
        callbacks      <- makeCallbacks
        started        <- subscribe(callbacks, _.withExecution(_.withMaxResponseBytes(1024)))
        (config, fiber) = started
        response       <- post(callbacks, config.subscriptionId, " " * 1025)
        exit           <- fiber.await
        ended          <- send(callbacks, check(config))
      } yield assertTrue(
        response.status == Status.RequestEntityTooLarge,
        failure(exit).contains(SubscriptionTermination.TooLarge),
        ended == Status.NotFound
      )
    },
    test("fails to start when the subgraph doesn't confirm the subscription") {
      def start(respond: (SubscriptionCallbacks, CallbackConfig) => UIO[Response]) =
        for {
          callbacks <- makeCallbacks
          config    <- Promise.make[Nothing, CallbackConfig]
          runtime   <- gateway(callbacks)(callback => config.succeed(callback) *> respond(callbacks, callback))
          exit      <- events(runtime).exit
          ended     <- config.await.flatMap(callback => send(callbacks, check(callback)))
        } yield (failure(exit), ended)
      val rejected                                                                 =
        """{"data":null,"errors":[{"message":"secret","extensions":{"code":"REJECTED","detail":"secret"}}]}"""
      for {
        unchecked  <- start((_, _) => ZIO.succeed(accepted))
        failed     <- start((callbacks, config) => send(callbacks, check(config)).as(Response.internalServerError))
        withErrors <- start((_, _) => ZIO.succeed(graphQLResponse(rejected, Status.BadRequest)))
      } yield assertTrue(
        unchecked._1.contains(SubscriptionTermination.Source),
        failed._1.contains(SubscriptionTermination.Source),
        withErrors._1.collect { case error: CalibanError => codeOf(error) }.flatten.contains("REJECTED"),
        withErrors._1.exists(error => !error.toString.contains("secret")),
        List(unchecked, failed, withErrors).forall(_._2 == Status.NotFound)
      )
    },
    test("fails with the first error of the complete message") {
      for {
        callbacks      <- makeCallbacks
        started        <- subscribe(callbacks)
        (config, fiber) = started
        extensions      = ResponseValue.ObjectValue(List("code" -> StringValue("FIRST"), "detail" -> StringValue("secret")))
        _              <- send(
                            callbacks,
                            complete(
                              config,
                              CalibanError.ExecutionError(
                                "secret",
                                path = List(PathValue.Key("event")),
                                extensions = Some(extensions)
                              ),
                              CalibanError.ExecutionError("second")
                            )
                          )
        exit           <- fiber.await
      } yield assertTrue(
        failure(exit).collect { case error: CalibanError => codeOf(error) }.flatten.contains("FIRST"),
        failure(exit).exists(error => !error.toString.contains("secret"))
      )
    },
    test("fails once the subgraph misses its heartbeats") {
      for {
        callbacks      <- makeCallbacks
        started        <- subscribe(callbacks)
        (config, fiber) = started
        _              <- awaitPoll(heartbeatLimit)
        _              <- TestClock.adjust(30.seconds)
        _              <- send(callbacks, check(config))
        _              <- awaitPoll(heartbeatLimit)
        _              <- TestClock.adjust(30.seconds)
        active         <- send(callbacks, check(config))
        _              <- awaitPoll(heartbeatLimit)
        _              <- TestClock.adjust(heartbeatLimit)
        exit           <- fiber.await
        ended          <- send(callbacks, check(config))
      } yield assertTrue(
        active == Status.NoContent,
        failure(exit).contains(SubscriptionTermination.Source),
        ended == Status.NotFound
      )
    },
    test("rejects callbacks once the client cancels") {
      for {
        callbacks      <- makeCallbacks
        started        <- subscribe(callbacks)
        (config, fiber) = started
        active         <- send(callbacks, check(config))
        _              <- fiber.interrupt
        ended          <- send(callbacks, next(config, 1))
      } yield assertTrue(active == Status.NoContent, ended == Status.NotFound)
    },
    test("holds a callback while the buffer is full and releases it when the subscription ends") {
      for {
        callbacks    <- makeCallbacks
        scope        <- Scope.make
        subscription <- scope.extend[Any](callbacks.register(15.seconds, 1024, _ => true))
        config        = subscription.config
        _            <- send(callbacks, next(config, 0)).repeatUntilZIO(_ => subscription.messages.isFull.commit)
        drained      <- send(callbacks, next(config, 1)).fork
        _            <- subscription.messages.take.commit
        drained      <- drained.join
        held         <- send(callbacks, next(config, 2)).fork
        waiting      <- held.poll
        _            <- scope.close(Exit.unit)
        released     <- held.join
      } yield assertTrue(drained == Status.NoContent, waiting.isEmpty, released == Status.NotFound)
    },
    test("keeps accepting callbacks after a schema reload") {
      for {
        callbacks <- makeCallbacks
        started   <- Queue.unbounded[CallbackConfig]
        endpoint  <- subgraph(config => send(callbacks, check(config)) *> started.offer(config).as(accepted))
        polled    <- Ref.make(serviceResponse("type Query { polled: String }"))
        other     <- stubByRequestZIO(_ => polled.get)
        runtime   <- Gateway
                       .compose(
                         Subgraph.federation("polled", other.endpoint),
                         Subgraph.graphql("remote", endpoint, schema, callbackConfig(callbacks))
                       )
                       .reloadableForTest
        before    <- events(runtime).exit.forkScoped
        first     <- started.take
        _         <- polled.set(serviceResponse("type Query { polled: String added: String }"))
        _         <- poll(runtime)
        stopped   <- before.join
        ended     <- send(callbacks, check(first))
        after     <- events(runtime).forkScoped
        second    <- started.take
        statuses  <- ZIO.foreach(List(next(second, 1), complete(second)))(send(callbacks, _))
        values    <- after.join
      } yield assertTrue(
        failure(stopped).contains(SubscriptionTermination.Reload),
        ended == Status.NotFound,
        statuses.forall(_ == Status.NoContent),
        values == List("""{"event":1}""")
      )
    },
    test("requires an absolute HTTP callback URL") {
      ZIO
        .foreach(List(url"/callback", url"ws://localhost/callback")) { publicUrl =>
          SubscriptionCallbacks
            .make(publicUrl)
            .flatMap(callbacks =>
              compositionDiagnostics(remoteGateway(unreachableEndpoint, schema, callbackConfig(callbacks)))
            )
        }
        .map(diagnostics => assertTrue(diagnostics.forall(_.exists(_.contains("callback URL")))))
    },
    suite("with a Caliban subgraph")(
      test("receives the events of the subscription") {
        for {
          runtime <- calibanSubgraph(ZStream(1, 2))
          values  <- events(runtime)
        } yield assertTrue(values == List("""{"event":1}""", """{"event":2}"""))
      },
      test("stops the subgraph's source after the client cancels") {
        for {
          source  <- Queue.unbounded[Int]
          stopped <- Promise.make[Nothing, Unit]
          runtime <- calibanSubgraph(ZStream.fromQueue(source).ensuring(stopped.succeed(())))
          _       <- source.offer(1)
          first   <- runtime.executeStream(request).runHead
          _       <- source.offer(2)
          _       <- stopped.await
        } yield assertTrue(first.exists(_.data.toString == """{"event":1}"""))
      },
      test("reports the failure of the subscription") {
        for {
          runtime <- calibanSubgraph(ZStream(1) ++ ZStream.fail(new RuntimeException("secret")))
          values  <- Ref.make(List.empty[ResponseValue])
          exit    <- runtime.executeStream(request).runForeach(event => values.update(event.data :: _)).exit
          values  <- values.get
        } yield assertTrue(
          values.map(_.toString) == List("""{"event":1}"""),
          failure(exit).exists(error => !error.toString.contains("secret"))
        )
      }
    )
  ).provideSomeLayerShared[Scope](testServer ++ stubIds) @@ TestAspect.timeout(30.seconds) @@ TestAspect.sequential

  /** A gateway in front of a Caliban server that sends its events with sttp. */
  private def calibanSubgraph(
    source: ZStream[Any, Throwable, Int]
  ): ZIO[Env, Throwable, GatewayInterpreter[Any]] = {
    val api = subscriptionGraph(source) @@ ApolloSubscriptionCallbacks.wrapper
    for {
      callbacks   <- makeCallbacks
      manager     <- (HttpClientZioBackend.layer() >>> SttpCallbackProtocol.live >>> SubscriptionManager.live).build
      interpreter <- api.interpreter
      endpoint    <- routesEndpoint("caliban-subgraph")(path =>
                       QuickAdapter(interpreter).routes(s"/$path").provideEnvironment(manager)
                     )
      runtime     <- remoteGateway(endpoint, api.render, callbackConfig(callbacks)).interpreter
    } yield runtime
  }
}
