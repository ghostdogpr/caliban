package caliban.interop.tapir

import caliban._
import caliban.interop.tapir.TapirAdapterSpec.FakeServerRequest
import sttp.model.{ Header, HeaderNames, MediaType, Method, StatusCode, Uri }
import zio.{ Task, Trace, UIO, ZIO }
import zio.stream.ZStream
import zio.test._

import java.nio.charset.StandardCharsets.UTF_8

object BuildHttpResponseSpec extends ZIOSpecDefault {

  import StreamConstructor.zioStreams

  private val graphqlResponseJson = MediaType("application", "graphql-response+json")
  private val uri                 = Uri.unsafeParse("http://localhost/api/graphql")

  private def responseOf[E](accept: Header, response: GraphQLResponse[E]) = {
    val req = FakeServerRequest(Method.POST, uri, List(accept))
    TapirAdapter.buildHttpResponse[E, ZStream[Any, Throwable, Byte]](req)(response)
  }

  private def executed[E](accept: List[Header], response: UIO[GraphQLResponse[E]]) = {
    val interpreter = new GraphQLInterpreter[Any, E] {
      def check(query: String)(implicit trace: Trace)                    = ZIO.unit
      def executeRequest(request: GraphQLRequest)(implicit trace: Trace) = response
    }
    val req         = FakeServerRequest(Method.POST, uri, accept)
    TapirAdapter
      .executeHttpRequest[Any, E, ZStream[Any, Throwable, Byte]](interpreter, GraphQLRequest(), req)
      .mapError(r => new RuntimeException(r.toString))
  }

  private def encoded[E](accept: MediaType, response: UIO[GraphQLResponse[E]]): Task[(MediaType, String)] =
    executed(List(Header.accept(accept)), response).flatMap { case (media, _, _, body) =>
      ZIO
        .fromEither(body.left.map(_ => new RuntimeException("expected a streamed body")))
        .flatMap(_.runCollect)
        .map(bytes => media -> new String(bytes.toArray, UTF_8))
    }

  private def subscribed[E](data: ResponseValue) =
    GraphQLResponseContext.markSubscribed.as(GraphQLResponse[E](data, Nil))

  private def mediaTypeOf[E](accept: Header, response: GraphQLResponse[E]): MediaType =
    responseOf(accept, response)._1

  private val subscriptionResponse =
    GraphQLResponse[Nothing](
      ResponseValue.ObjectValue(List("characterDeleted" -> ResponseValue.StreamValue(ZStream.empty))),
      Nil
    )

  private val queryResponse =
    GraphQLResponse[Nothing](ResponseValue.ObjectValue(List("hello" -> Value.StringValue("world"))), Nil)

  private val callbackSpecAccept = Header.accept("application/json;callbackSpec=1.0")

  /** What `ApolloSubscriptionCallbacks` returns once it has taken the subscription over the callback channel. */
  private val callbackAckResponse = GraphQLResponse[Nothing](Value.NullValue, Nil)

  override def spec = suite("BuildHttpResponseSpec")(
    test("complete-envelope subscriptions use SSE and preserve per-event errors") {
      val first    = GraphQLResponse(Value.NullValue, List(CalibanError.ExecutionError("event failed")))
      val next     = GraphQLResponse(ResponseValue.ObjectValue(List("event" -> Value.IntValue(2))), Nil)
      val response =
        subscribed[CalibanError](ResponseValue.StreamValue(ZStream(first.toResponseValue, next.toResponseValue)))
      encoded(MediaType.TextEventStream, response).map { case (media, text) =>
        assertTrue(
          media == MediaType.TextEventStream,
          text.contains("event failed"),
          text.contains("\"event\":2"),
          text.contains("event: complete")
        )
      }
    },
    test("incremental delivery keeps multipart framing and its initial envelope") {
      val response = GraphQLResponse(ResponseValue.StreamValue(ZStream(queryResponse.data)), Nil, hasNext = Some(true))
      encoded(MediaType.TextEventStream, ZIO.succeed(response)).map { case (media, text) =>
        assertTrue(
          media.mainType == "multipart",
          media.subType == "mixed",
          text.contains("\"hasNext\":true"),
          text.contains("\"data\":{\"hello\":\"world\"}")
        )
      }
    },
    test("JSON rejects a subscription without consuming its source") {
      val json                                              = Header.accept(MediaType.ApplicationJson)
      val accept                                            = List(json)
      def statusOf(response: UIO[GraphQLResponse[Nothing]]) = executed(accept, response).map(_._2)
      for {
        topLevel <- statusOf(subscribed(ResponseValue.StreamValue(ZStream.dieMessage("must not be consumed"))))
        field    <- statusOf(ZIO.succeed(subscriptionResponse))
        split    <- executed(List(Header.accept(MediaType.TextHtml), json), ZIO.succeed(queryResponse))
      } yield assertTrue(
        topLevel == StatusCode.BadRequest,
        field == StatusCode.BadRequest,
        split._1 == MediaType.ApplicationJson
      )
    },
    test("answers a mutation over GET with 405 and an Allow header") {
      val req      = FakeServerRequest(Method.GET, uri, List(Header.accept(graphqlResponseJson)))
      val response = GraphQLResponse[CalibanError](Value.NullValue, List(HttpUtils.MutationOverGetError))
      val built    = TapirAdapter.buildHttpResponse[CalibanError, ZStream[Any, Throwable, Byte]](req)(response)
      assertTrue(
        built._2 == StatusCode.MethodNotAllowed,
        built._3 == List(Header(HeaderNames.Allow, "POST"))
      )
    },
    test("uses graphql-response+json when SSE is not accepted") {
      assertTrue(mediaTypeOf(Header.accept(graphqlResponseJson), queryResponse) == graphqlResponseJson)
    },
    test("picks graphql-response+json for a query and SSE for a subscription with urql's default Accept header") {
      val accept = Header(
        "Accept",
        "application/graphql-response+json, application/graphql+json, application/json, text/event-stream, multipart/mixed"
      )
      assertTrue(
        mediaTypeOf(accept, queryResponse) == graphqlResponseJson,
        mediaTypeOf(accept, subscriptionResponse) == MediaType.TextEventStream
      )
    },
    test("a top-level stream is incremental unless marked as a subscription, whatever hasNext says") {
      val response = GraphQLResponse(ResponseValue.StreamValue(ZStream(queryResponse.data)), Nil)
      assertTrue(mediaTypeOf(Header.accept(MediaType.TextEventStream), response).subType == "mixed")
    },
    suite("Apollo subscription callback protocol")(
      test("answers the initial subscription request with application/json and a 200") {
        val (mediaType, status, _, _) = responseOf(callbackSpecAccept, callbackAckResponse)
        assertTrue(mediaType == MediaType.ApplicationJson, status == StatusCode.Ok)
      },
      test("prefers graphql-response+json when the router also accepts it") {
        val accept = Header(HeaderNames.Accept, "application/graphql-response+json, application/json;callbackSpec=1.0")
        assertTrue(mediaTypeOf(accept, queryResponse) == graphqlResponseJson)
      },
      test("answers a rejected callback with a 400, whichever media type is negotiated") {
        val rejected = GraphQLResponse(Value.NullValue, List(CalibanError.ExecutionError("Protocol check failed")))
        val response = GraphQLResponseContext.markCallbackRejected.as(rejected)
        val router   = Header(HeaderNames.Accept, "application/json, application/graphql-response+json")
        for {
          json <- executed(List(callbackSpecAccept), response)
          both <- executed(List(callbackSpecAccept, router), response)
        } yield assertTrue(
          json._1 == MediaType.ApplicationJson,
          json._2 == StatusCode.BadRequest,
          both._1 == graphqlResponseJson,
          both._2 == StatusCode.BadRequest
        )
      },
      test("prefers SSE when the router also accepts it") {
        val accept = Header(HeaderNames.Accept, "text/event-stream, application/json;callbackSpec=1.0")
        assertTrue(mediaTypeOf(accept, queryResponse) == MediaType.TextEventStream)
      }
    )
  )
}
