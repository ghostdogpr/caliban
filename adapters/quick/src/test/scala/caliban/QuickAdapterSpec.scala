package caliban

import caliban.interop.tapir.TestData.sampleCharacters
import caliban.interop.tapir.{ TapirAdapterSpec, TestApi, TestService }
import caliban.uploads.Uploads
import sttp.client4.httpclient.zio.HttpClientZioBackend
import sttp.client4.{ asStringAlways, basicRequest, multipart, DuplicateHeaderBehavior, UriContext }
import zio._
import zio.http._
import zio.stream.{ ZPipeline, ZStream }
import zio.test.{ assertTrue, suite, test, Live, ZIOSpecDefault }

object QuickAdapterSpec extends ZIOSpecDefault {
  import caliban.quick._

  private val envLayer = TestService.make(sampleCharacters) ++ Uploads.empty

  private val auth = Middleware.intercept { case (req, resp) =>
    if (req.headers.get("X-Invalid").nonEmpty)
      Response(Status.Unauthorized, body = Body.fromString("You are unauthorized!"))
    else resp
  }

  private val apiLayer = envLayer >>> ZLayer.fromZIO {
    for {
      routes  <- TestApi.api.interpreter.map { interpreter =>
                   val coded         = interpreter.mapError {
                     case e: CalibanError.ValidationError =>
                       e.copy(extensions =
                         Some(ResponseValue.ObjectValue(List("code" -> Value.StringValue("BAD_REQUEST"))))
                       )
                     case e                               => e
                   }
                   val default       = QuickAdapter(coded).configureSse(SseConfig(Some(1.second)))
                   val existing      = default.configureHttp(HttpConfig.default.withMaxRequestBodyBytes(Int.MaxValue - 2))
                   val smallResponse = default.configureHttp(HttpConfig.default.withMaxResponseBodyBytes(64))
                   val rebuilt       = QuickAdapter(
                     coded.wrapExecutionWith[TestService with Uploads, CalibanError](
                       _.map(r => GraphQLResponse(r.data, r.errors, r.extensions))
                     )
                   )

                   (existing.routes(
                     "/api/graphql",
                     uploadPath = Some("/upload/graphql"),
                     webSocketPath = Some("/ws/graphql")
                   ) ++
                     default.routes(
                       "/api/graphql-default",
                       uploadPath = Some("/upload/graphql-default")
                     ) ++
                     smallResponse.routes("/api/graphql-small-response") ++
                     rebuilt.routes("/api/graphql-rebuilt")) @@ auth
                 }
      _       <- Server.install(routes)
      service <- ZIO.service[TestService]
    } yield service
  }

  override def spec = suite("ZIO Http Quick") {
    val adapterSuite = TapirAdapterSpec.makeSuite(
      "QuickAdapterSpec",
      uri"http://localhost:8090/api/graphql",
      wsUri = Some(uri"ws://localhost:8090/ws/graphql"),
      uploadUri = Some(uri"http://localhost:8090/upload/graphql"),
      sseHeartbeats = true
    )
    suite("Quick regressions")(adapterSuite, regressionSuite).provideShared(
      apiLayer,
      Scope.default,
      Server.defaultWith(_.port(8090).enableRequestStreaming.responseCompression())
    )
  }

  private val regressionSuite = suite("HTTP compatibility and limits")(
    test("negotiates the response media type from Accept like an absent Accept header") {
      val json     = "application/json"
      val expected = List(
        "*/*"                                                  -> json,
        "*/*;charset=utf-8"                                    -> json,
        "text/plain, */*"                                      -> json,
        "application/json, text/plain, */*"                    -> json,
        "text/event-stream, */*"                               -> "text/event-stream",
        "multipart/mixed;deferSpec=20220824, application/json" -> json,
        "application/json; charset=utf-8"                      -> json,
        "application/json; charset=UTF8"                       -> json,
        "application/json; charset=iso-8859-1"                 -> json,
        "application/json; profile=custom"                     -> json,
        "application/json;q=.0"                                -> json,
        "application/json;q=\"0\""                             -> json
      )
      for {
        absent     <- execute(postQuery(apiUri))
        negotiated <- ZIO.foreach(expected) { case (accept, _) =>
                        execute(postQuery(apiUri).header("Accept", accept)).map(r => (r.code.code, r.contentType))
                      }
        split      <- execute(
                        postQuery(apiUri)
                          .header("Accept", "text/html")
                          .header("Accept", json, DuplicateHeaderBehavior.Add)
                      )
      } yield assertTrue(
        split.is200,
        absent.is200,
        absent.contentType.contains(json),
        absent.body.contains("\"data\""),
        absent.header("Cache-Control").nonEmpty,
        !absent.body.contains("cacheControl"),
        negotiated == expected.map { case (_, mediaType) => (200, Some(mediaType)) }
      )
    },
    test(
      "rejects text/plain or no media type and decodes other request media types, including legacy graphql+json, as JSON"
    ) {
      val expected = List(
        "application/graphql+json"          -> 200,
        "text/plain;charset=UTF-8"          -> 415,
        "application/x-www-form-urlencoded" -> 200,
        "Application/JSON"                  -> 200
      )
      val untyped  = postQuery(apiUri)
      for {
        responses <- ZIO.foreach(expected) { case (contentType, _) => execute(postQuery(apiUri, contentType)) }
        missing   <- execute(untyped.withHeaders(untyped.headers.filterNot(_.is("Content-Type"))))
      } yield assertTrue(
        responses.map(_.code.code) == expected.map(_._2),
        responses.filter(_.is200).forall(_.body.contains("\"data\"")),
        missing.code.code == 415
      )
    },
    test("accepts a known-length JSON body within the configured limit") {
      for {
        response <- execute(
                      postQuery(defaultUri)
                        .contentLength(CharactersQuery.getBytes.length.toLong)
                    )
      } yield assertTrue(response.is200, response.body.contains("\"data\""))
    },
    test("responds 406 for an upload route with an unacceptable response type") {
      for {
        response <- execute(
                      basicRequest
                        .post(uri"http://localhost:8090/upload/graphql")
                        .header("Accept", "text/plain")
                        .multipartBody(uploadParts("content".getBytes))
                        .response(asStringAlways)
                    )
      } yield assertTrue(response.code.code == 406)
    },
    test("decodes an upload whose media type is only in the Content-Type header") {
      val boundary = Boundary("caliban")
      val form     = Form(FormField.simpleField("operations", CharactersQuery), FormField.simpleField("map", "{}"))
      for {
        bytes    <- Body.fromMultipartForm(form, boundary).asChunk
        response <- respond(
                      ZIO.succeed(GraphQLResponse(Value.StringValue("ok"), Nil)),
                      "application/json",
                      body = Body.fromChunk(bytes),
                      contentType = Header.ContentType(MediaType.multipart.`form-data`, Some(boundary))
                    )
      } yield assertTrue(response.status == Status.Ok)
    },
    test("does not apply the one-megabyte JSON default to uploads") {
      val largeFile = Array.fill[Byte](1024 * 1024 + 1)('x'.toByte)

      for {
        response <- execute(
                      basicRequest
                        .post(uri"http://localhost:8090/upload/graphql-default")
                        .multipartBody(uploadParts(largeFile))
                        .response(asStringAlways)
                    )
      } yield assertTrue(response.is200)
    },
    test("uses query parameters for POST when query is present") {
      val query    = "{ characters { name } }"
      val endpoint = uri"http://localhost:8090/api/graphql?query=$query"

      for {
        response <- execute(basicRequest.post(endpoint).response(asStringAlways))
      } yield assertTrue(response.is200, response.body.contains("\"data\""))
    },
    test("keeps 405 for a mutation over GET when mapError rewrites the error") {
      val query = """mutation{ deleteCharacter(name: "Amos Burton") }"""
      for {
        response <- execute(basicRequest.get(uri"$defaultUri?query=$query").response(asStringAlways))
      } yield assertTrue(response.code.code == 405, response.header("Allow").contains("POST"))
    },
    test("returns an observable error, or an SSE error event, when response encoding exceeds its limit") {
      for {
        json   <- execute(postQuery(smallResponseUri))
        strict <- execute(postQuery(smallResponseUri).header("Accept", "application/graphql-response+json"))
        sse    <- execute(postQuery(smallResponseUri).header("Accept", "text/event-stream"))
      } yield assertTrue(
        json.code.code == 500,
        json.contentType.contains("application/json"),
        json.body.contains("\"data\":null") && json.body.contains("exceeds the configured limit"),
        strict.code.code == 500,
        strict.contentType.contains("application/graphql-response+json"),
        !strict.body.contains("\"data\"") && strict.body.contains("exceeds the configured limit"),
        sse.code.code == 200,
        sse.body.contains("event: next"),
        sse.body.contains("exceeds the configured limit")
      )
    },
    test("ends an @defer response after a payload exceeds the response limit") {
      val query =
        """{ characters { ... on Character @defer(label: "character") { name ... @defer(label: "nicknames") { labels } } } }"""
      for {
        response <-
          execute(
            basicRequest.post(smallResponseUri).contentType("application/graphql").body(query).response(asStringAlways)
          )
      } yield assertTrue(
        response.body.split("exceeds the configured limit", -1).length == 2,
        !response.body.contains("incremental")
      )
    },
    test("rejects a subscription over JSON with a GraphQL error response") {
      def reject(response: UIO[GraphQLResponse[CalibanError]]) =
        for {
          response <- respond(response, "application/json")
          body     <- response.body.asString
        } yield assertTrue(
          response.status == Status.BadRequest,
          response.headers.get(Header.ContentType).exists(_.mediaType == MediaType.application.json),
          body == """{"data":null,"errors":[{"message":"Subscriptions require text/event-stream or WebSocket."}]}"""
        )
      val stream                                               = ResponseValue.StreamValue(zio.stream.ZStream.empty)
      (reject(GraphQLResponseContext.markSubscribed.as(GraphQLResponse(stream, Nil))) <*>
        reject(ZIO.succeed(GraphQLResponse(ResponseValue.ObjectValue(List("characterDeleted" -> stream)), Nil)))).map {
        case (a, b) => a && b
      }
    },
    test("answers a rejected subscription callback with a 400, whichever media type is negotiated") {
      val rejected = GraphQLResponse(Value.NullValue, List(CalibanError.ExecutionError("Protocol check failed")))
      val callback = "application/json;callbackSpec=1.0"
      ZIO
        .foreach(List(callback, s"$callback, application/json, application/graphql-response+json")) { accept =>
          respond(GraphQLResponseContext.markCallbackRejected.as(rejected), accept).map(response =>
            response.status -> response.headers.get(Header.ContentType).map(_.mediaType.fullType)
          )
        }
        .map(responses =>
          assertTrue(
            responses == List(
              Status.BadRequest -> Some("application/json"),
              Status.BadRequest -> Some("application/graphql-response+json")
            )
          )
        )
    },
    test("uses 294 and full status codes for application/json clients only when configured") {
      val gql                          = "application/graphql-response+json"
      val json                         = "application/json"
      val partial                      = GraphQLResponse[CalibanError](
        ResponseValue.ObjectValue(List("name" -> Value.StringValue("Amos"))),
        List(CalibanError.ExecutionError("failed"))
      )
      val invalid                      = GraphQLResponse[CalibanError](Value.NullValue, List(CalibanError.ValidationError("invalid", "")))
      val cases                        = List(partial -> gql, partial -> json, invalid -> json)
      def statuses(config: HttpConfig) =
        ZIO.foreach(cases) { case (response, accept) =>
          respond(ZIO.succeed(response), accept, config).flatMap { r =>
            r.body.asString.map(body =>
              (r.status.code, r.headers.get(Header.ContentType).map(_.mediaType.fullType), body.contains("\"data\""))
            )
          }
        }
      for {
        defaults <- statuses(HttpConfig.default)
        spec     <- statuses(HttpConfig.default.withPartialSuccessStatus(true).withJsonClientStatusCodes(true))
        tooLarge <- respond(
                      ZIO.succeed(partial),
                      json,
                      HttpConfig.default.withJsonClientStatusCodes(true).withMaxResponseBodyBytes(1)
                    )
      } yield assertTrue(
        defaults == List((200, Some(gql), true), (200, Some(json), true), (200, Some(json), true)),
        spec == List((294, Some(gql), true), (200, Some(json), true), (422, Some(gql), false)),
        tooLarge.status.code == 500,
        tooLarge.headers.get(Header.ContentType).map(_.mediaType.fullType).contains(gql)
      )
    },
    test("negotiates each result kind separately for urql's default Accept header") {
      val accept                          =
        "application/graphql-response+json, application/graphql+json, application/json, text/event-stream, multipart/mixed"
      def negotiated(data: ResponseValue) =
        respond(ZIO.succeed(GraphQLResponse(data, Nil)), accept).map { response =>
          (response.status, response.headers.get(Header.ContentType).map(_.mediaType.fullType))
        }
      val subscription                    = ResponseValue.ObjectValue(
        List("characterDeleted" -> ResponseValue.StreamValue(zio.stream.ZStream.empty))
      )
      for {
        single <- negotiated(ResponseValue.ObjectValue(List("name" -> Value.StringValue("Amos"))))
        stream <- negotiated(subscription)
      } yield assertTrue(
        single == ((Status.Ok, Some("application/graphql-response+json"))),
        stream == ((Status.Ok, Some("text/event-stream")))
      )
    },
    test("keeps @defer on multipart when a wrapper rebuilds the response without hasNext") {
      val query =
        """{ characters { ... on Character @defer(label: "character") { name ... @defer(label: "nicknames") { labels } } } }"""
      for {
        response <- execute(
                      basicRequest
                        .post(uri"http://localhost:8090/api/graphql-rebuilt")
                        .contentType("application/graphql")
                        .header("Accept", "text/event-stream, multipart/mixed")
                        .body(query)
                        .response(asStringAlways)
                    )
      } yield assertTrue(
        response.is200,
        response.contentType.exists(_.startsWith("multipart/mixed")),
        response.body.contains("incremental")
      )
    },
    test("flushes an @defer part with its closing boundary before the next part resolves") {
      val slow                                = ResponseValue.ObjectValue(
        List(
          "incremental" -> ResponseValue.ListValue(
            List(
              ResponseValue.ObjectValue(
                List(
                  "data" -> ResponseValue.ObjectValue(List("slow" -> Value.StringValue("s"))),
                  "path" -> ResponseValue.ListValue(Nil)
                )
              )
            )
          ),
          "hasNext"     -> Value.BooleanValue(false)
        )
      )
      // A part only reaches a multipart parser together with the boundary that follows it.
      def initialPartClosed(received: String) = received.split("\r\n---", -1).length >= 3
      for {
        gate     <- Promise.make[Nothing, Unit]
        parts     = ZStream.succeed(ResponseValue.ObjectValue(List("fast" -> Value.StringValue("f")))) ++
                      ZStream.fromZIO(gate.await.as(slow))
        response <- respond(
                      ZIO.succeed(GraphQLResponse(ResponseValue.StreamValue(parts), Nil, hasNext = Some(true))),
                      "multipart/mixed"
                    )
        early    <- Live.live(
                      response.body.asStream
                        .via(ZPipeline.utf8Decode)
                        .scan("")(_ + _)
                        .takeUntil(initialPartClosed)
                        .runLast
                        .timeout(1.second)
                    )
        _        <- gate.succeed(())
      } yield assertTrue(
        early.flatten.exists(initialPartClosed),
        early.flatten.exists(_.contains(""""fast":"f"""")),
        !early.flatten.exists(_.contains("slow"))
      )
    },
    test("closes a single response sent as multipart with the end boundary") {
      for {
        response <-
          respond(
            ZIO.succeed(GraphQLResponse(ResponseValue.ObjectValue(List("name" -> Value.StringValue("Amos"))), Nil)),
            "multipart/mixed"
          )
        body     <- response.body.asString
      } yield assertTrue(
        response.headers.get(Header.ContentType).exists(_.mediaType.fullType == "multipart/mixed"),
        body.contains(""""name":"Amos""""),
        body.endsWith("\r\n-----\r\n")
      )
    },
    test("closes the multipart body on completion, whatever the last part announces") {
      import HttpUtils.DeferMultipart._
      def body(parts: ZStream[Any, Throwable, ResponseValue]) =
        respond(
          ZIO.succeed(GraphQLResponse(ResponseValue.StreamValue(parts), Nil, hasNext = Some(true))),
          "multipart/mixed"
        ).flatMap(_.body.asString)
      val stillMore                                           = ResponseValue.ObjectValue(List("hasNext" -> Value.BooleanValue(true)))
      for {
        unterminated <- body(ZStream(ResponseValue.ObjectValue(List("fast" -> Value.StringValue("f"))), stillMore))
      } yield assertTrue(
        unterminated.startsWith(InnerBoundary),
        unterminated.endsWith(stillMore.toString + EndBoundary),
        unterminated.split(PartDelimiter, -1).length == 4,
        !unterminated.contains(PartHeader + PartDelimiter)
      )
    },
    test("keeps GraphQL request errors on an SSE response at status 200") {
      for {
        response <- execute(
                      basicRequest
                        .get(uri"http://localhost:8090/api/graphql?query=%7B")
                        .header("Accept", "text/event-stream")
                        .response(asStringAlways)
                    )
      } yield assertTrue(
        response.code.code == 200,
        response.body.contains("event: next"),
        response.body.contains("errors")
      )
    }
  )

  private val CharactersQuery  = """{"query":"{ characters { name } }"}"""
  private val apiUri           = uri"http://localhost:8090/api/graphql"
  private val smallResponseUri = uri"http://localhost:8090/api/graphql-small-response"
  private val defaultUri       = uri"http://localhost:8090/api/graphql-default"

  private def postQuery(endpoint: sttp.model.Uri, contentType: String = "application/json") =
    basicRequest.post(endpoint).contentType(contentType).body(CharactersQuery).response(asStringAlways)

  private def respond(
    response: UIO[GraphQLResponse[CalibanError]],
    accept: String,
    httpConfig: HttpConfig = HttpConfig.default,
    body: Body = Body.fromString(CharactersQuery),
    contentType: Header.ContentType = Header.ContentType(MediaType.application.json)
  ) = {
    val interpreter = new GraphQLInterpreter[Any, CalibanError] {
      def check(query: String)(implicit trace: Trace)                    = ZIO.unit
      def executeRequest(request: GraphQLRequest)(implicit trace: Trace) = response
    }
    QuickAdapter(interpreter)
      .configureHttp(httpConfig)
      .handlers
      .api
      .runZIO(
        Request
          .post(URL.empty, body)
          .addHeader(contentType)
          .addHeader(Header.Custom("Accept", accept))
      )
  }

  private def execute[T](request: sttp.client4.Request[T]): Task[sttp.client4.Response[T]] =
    ZIO.scoped[Any](HttpClientZioBackend.scoped().flatMap(request.send(_)))

  private def uploadParts(file: Array[Byte]) = {
    val operations =
      """{"query":"mutation ($files: [Upload!]!) { uploadFiles(files: $files) { filename } }","variables":{"files":[null]}}"""
    List(
      multipart("operations", operations.getBytes).contentType(sttp.model.MediaType.ApplicationJson),
      multipart("map", """{"0":["variables.files.0"]}""".getBytes),
      multipart("0", file).contentType(sttp.model.MediaType.TextPlain).fileName("large.txt")
    )
  }
}
