package caliban.interop.tapir

import caliban.GraphQLResponseContext.Outcome
import caliban.HttpUtils.{ Delivery, ResponseEncoding }
import caliban._
import caliban.wrappers.Caching
import sttp.capabilities.zio.ZioStreams
import sttp.capabilities.{ Streams, WebSockets }
import sttp.model.sse.ServerSentEvent
import sttp.model.{ headers => _, _ }
import sttp.monad.MonadError
import sttp.shared.Identity
import MaxCharBufSizeJsonJsoniter._
import sttp.tapir.model.ServerRequest
import sttp.tapir.server.ServerEndpoint
import sttp.tapir.ztapir.ZioServerSentEvents
import sttp.tapir.{ headers, _ }
import zio._
import zio.stream.ZStream

import java.nio.charset.StandardCharsets
import scala.concurrent.Future

object TapirAdapter {
  import JsonCodecs.responseCodec

  type CalibanPipe   = caliban.ws.CalibanPipe
  type UploadRequest = (Seq[Part[Array[Byte]]], ServerRequest)
  type ZioWebSockets = ZioStreams with WebSockets

  /**
   * An interceptor is a layer that takes an environment R1 and a server request,
   * and that either fails with a TapirResponse or returns a new environment R
   */
  type Interceptor[-R1, +R] = ZLayer[R1 & ServerRequest, TapirResponse, R]

  /**
   * A configurator is an effect that can be run in the scope of a request and returns Unit.
   * It is usually used to change the value of a configuration fiber ref (see the Configurator object).
   */
  type Configurator[-R] = URIO[R & ServerRequest & Scope, Unit]

  object CalibanBody {
    type Single     = Left[ResponseValue, Nothing]
    type Stream[BS] = Right[Nothing, BS]
  }

  private type CalibanBody[BS]   = Either[ResponseValue, BS]
  type CalibanResponse[BS]       = (MediaType, StatusCode, List[Header], CalibanBody[BS])
  type CalibanEndpoint[R, BS, S] =
    ServerEndpoint.Full[Unit, Unit, (GraphQLRequest, ServerRequest), TapirResponse, CalibanResponse[BS], S, RIO[R, *]]

  type CalibanUploadsEndpoint[R, BS, S] =
    ServerEndpoint.Full[Unit, Unit, UploadRequest, TapirResponse, CalibanResponse[BS], S, RIO[R, *]]

  case class TapirResponse(
    code: StatusCode,
    body: String = "",
    headers: List[Header] = Nil
  ) {
    def withBody(body: String): TapirResponse =
      copy(body = body)

    def withHeader(key: String, value: String): TapirResponse =
      copy(headers = Header(key, value) :: headers)

    def withHeaders(_headers: List[Header]): TapirResponse =
      copy(headers = _headers ++ headers)
  }

  object TapirResponse {

    val ok: TapirResponse                             = TapirResponse(StatusCode.Ok)
    def status(statusCode: StatusCode): TapirResponse = TapirResponse(statusCode)
  }

  private val responseMapping = Mapping.from[(StatusCode, String, List[Header]), TapirResponse](
    (TapirResponse.apply _).tupled
  )(resp => (resp.code, resp.body, resp.headers))

  val errorBody = statusCode.and(stringBody).and(headers).map(responseMapping)

  def outputBody[S](stream: Streams[S]): EndpointOutput[CalibanBody[stream.BinaryStream]] =
    oneOf[CalibanBody[stream.BinaryStream]](
      oneOfVariantValueMatcher[CalibanBody.Single](customCodecJsonBody[ResponseValue].map(Left(_)) { case Left(value) =>
        value
      }) { case Left(_) => true },
      oneOfVariantValueMatcher[CalibanBody.Single]({
        stringBodyUtf8AnyFormat(responseCodec.format(GraphqlResponseJson)).map(Left(_)) { case Left(value) => value }
      }) { case Left(_) => true },
      oneOfVariantValueMatcher[CalibanBody.Stream[stream.BinaryStream]](
        streamTextBody(stream)(CodecFormat.Json(), Some(StandardCharsets.UTF_8)).toEndpointIO
          .map(Right(_)) { case Right(value) => value }
      ) { case Right(_) => true },
      oneOfVariantValueMatcher[CalibanBody.Stream[stream.BinaryStream]](
        streamBinaryBody(stream)(CodecFormat.TextEventStream()).toEndpointIO
          .map(Right(_)) { case Right(value) => value }
      ) { case Right(_) => true },
      oneOfVariantValueMatcher[CalibanBody.Single]({
        stringBodyUtf8AnyFormat(responseCodec.format(CallbackSpecJson)).map(Left(_)) { case Left(value) => value }
      }) { case Left(_) => true }
    )

  def buildHttpResponse[E, BS](
    request: ServerRequest
  )(
    response: GraphQLResponse[E]
  )(implicit
    streamConstructor: StreamConstructor[BS]
  ): CalibanResponse[BS] =
    buildHttpResponse(
      request,
      ResponseEncoding.negotiate(request.headers(HeaderNames.Accept)).getOrElse(ResponseEncoding.Json),
      response,
      GraphQLResponseContext.outcome(response)
    )

  private[tapir] def executeHttpRequest[R, E, BS](
    interpreter: GraphQLInterpreter[R, E],
    request: GraphQLRequest,
    serverRequest: ServerRequest
  )(implicit streamConstructor: StreamConstructor[BS]): ZIO[R, TapirResponse, CalibanResponse[BS]] =
    ResponseEncoding.negotiate(serverRequest.headers(HeaderNames.Accept)) match {
      case None           => ZIO.fail(notAcceptable)
      case Some(encoding) =>
        IncomingRequestHeaders.locally(headerValues(serverRequest))(
          GraphQLResponseContext.capture(interpreter.executeRequest(request))(
            buildHttpResponse[E, BS](serverRequest, encoding, _, _)
          )
        )
    }

  private val notAcceptable =
    TapirResponse(StatusCode.NotAcceptable, "None of the media types in the Accept header are supported.")

  private def buildHttpResponse[E, BS](
    request: ServerRequest,
    encoding: ResponseEncoding,
    response: GraphQLResponse[E],
    outcome: Outcome
  )(implicit streamConstructor: StreamConstructor[BS]): CalibanResponse[BS] = {
    val cacheDirective = response.extensions.flatMap(HttpUtils.computeCacheDirective)
    val httpStatus     = HttpUtils.httpStatus(response, outcome, encoding)
    val status         = StatusCode(httpStatus.code)
    val allow          = if (outcome == Outcome.MutationOverGet) AllowPost else Nil
    val headers        = cacheDirective.fold(allow)(Header(HeaderNames.CacheControl, _) :: allow)

    def sse(events: ZStream[Any, Nothing, ResponseValue]) =
      (MediaType.TextEventStream, status, allow, encodeTextEventStreamResponse(events))

    def single(mediaType: MediaType) =
      (
        mediaType,
        status,
        headers,
        Left(
          response.toResponseValue(
            keepDataOnErrors = httpStatus.keepDataOnErrors,
            excludeExtensions = cacheDirective.map(_ => Set(Caching.DirectiveName))
          )
        )
      )

    HttpUtils.delivery(response, outcome) match {
      case Delivery.Incremental(responses)     =>
        (deferMultipartMediaType, StatusCode.Ok, Nil, encodeMultipartMixedResponse(responses))
      case subscription: Delivery.Subscription =>
        if (ResponseEncoding.acceptsEventStream(request.headers(HeaderNames.Accept))) sse(subscription.recovered)
        else (MediaType.ApplicationJson, StatusCode.BadRequest, Nil, Left(HttpUtils.SubscriptionOverJsonError))
      case _                                   =>
        httpStatus.encoding match {
          case ResponseEncoding.GraphQLJson => single(GraphqlResponseJson.mediaType)
          case ResponseEncoding.Json        => single(MediaType.ApplicationJson)
          case ResponseEncoding.EventStream => sse(ZStream.succeed(response.toResponseValue))
          case ResponseEncoding.Multipart   =>
            (
              deferMultipartMediaType,
              status,
              headers,
              encodeMultipartMixedResponse(ZStream.succeed(response.toResponseValue(httpStatus.keepDataOnErrors)))
            )
        }
    }
  }

  private val CompleteSse = ServerSentEvent(None, Some("complete"))

  private val AllowPost: List[Header] = List(Header(HeaderNames.Allow, "POST"))

  private val deferMultipartMediaType: MediaType =
    MediaType.MultipartMixed.copy(otherParameters = HttpUtils.DeferMultipart.DeferHeaderParams)

  private object GraphqlResponseJson extends CodecFormat {
    override val mediaType: MediaType = MediaType("application", "graphql-response+json")
  }

  /**
   * The media type the Apollo Router accepts when it initiates a subscription over the callback protocol. It is only
   * declared so that tapir's content negotiation doesn't reject the request with a 406: the response is encoded by the
   * plain `application/json` variant, and `buildHttpResponse` sets the content type header.
   */
  private object CallbackSpecJson extends CodecFormat {
    override val mediaType: MediaType =
      MediaType.ApplicationJson.copy(otherParameters = Map("callbackspec" -> "1.0"))
  }

  private def encodeMultipartMixedResponse[BS](
    responses: ZStream[Any, Throwable, ResponseValue]
  )(implicit streamConstructor: StreamConstructor[BS]): CalibanBody[BS] = {
    import HttpUtils.DeferMultipart._

    // Send the delimiter with the part it ends: a multipart parser cannot surface a part before its
    // delimiter, so the initial payload would otherwise wait for the first deferred one.
    Right(
      streamConstructor(
        (ZStream.succeed(PartDelimiter) ++
          responses.map(rv => PartHeader + responseCodec.encode(rv) + PartDelimiter) ++
          ZStream.succeed(CloseDelimiter))
          .mapConcat(_.getBytes(StandardCharsets.UTF_8))
      )
    )
  }

  private def encodeTextEventStreamResponse[BS](
    events: ZStream[Any, Nothing, ResponseValue]
  )(implicit streamConstructor: StreamConstructor[BS]): CalibanBody[BS] = {
    val response = HttpUtils.ServerSentEvents.fromEvents(
      events,
      v => ServerSentEvent(Some(responseCodec.encode(v)), Some("next")),
      CompleteSse,
      None
    )
    Right(streamConstructor(ZioServerSentEvents.serialiseSSEToBytes(response)))
  }

  private val rightUnit: Right[Nothing, Unit] = Right(())

  private[caliban] def convertHttpEndpointToFuture[R, BS, S, I](
    endpoint: ServerEndpoint.Full[Unit, Unit, I, TapirResponse, CalibanResponse[BS], S, RIO[R, *]]
  )(implicit runtime: Runtime[R]): ServerEndpoint[S, Future] =
    ServerEndpoint[Unit, Unit, I, TapirResponse, CalibanResponse[BS], S, Future](
      endpoint.endpoint,
      _ => _ => Future.successful(rightUnit),
      _ =>
        _ =>
          req => Unsafe.unsafe(implicit u => runtime.unsafe.runToFuture(endpoint.logic(zioMonadError)(())(req)).future)
    )

  private[caliban] def convertHttpEndpointToIdentity[R, BS, S, I](
    endpoint: ServerEndpoint.Full[Unit, Unit, I, TapirResponse, CalibanResponse[BS], S, RIO[R, *]]
  )(implicit runtime: Runtime[R]): ServerEndpoint[S, Identity] =
    ServerEndpoint[Unit, Unit, I, TapirResponse, CalibanResponse[BS], S, Identity](
      endpoint.endpoint,
      _ => _ => rightUnit,
      _ =>
        _ => req => Unsafe.unsafe(implicit u => runtime.unsafe.run(endpoint.logic(zioMonadError)(())(req)).getOrThrow())
    )

  def zioMonadError[R]: MonadError[RIO[R, *]] = new MonadError[RIO[R, *]] {
    override def unit[T](t: T): RIO[R, T]                                                                            = ZIO.succeed(t)
    override def map[T, T2](fa: RIO[R, T])(f: T => T2): RIO[R, T2]                                                   = fa.map(f)
    override def flatMap[T, T2](fa: RIO[R, T])(f: T => RIO[R, T2]): RIO[R, T2]                                       = fa.flatMap(f)
    override def error[T](t: Throwable): RIO[R, T]                                                                   = ZIO.fail(t)
    override protected def handleWrappedError[T](rt: RIO[R, T])(h: PartialFunction[Throwable, RIO[R, T]]): RIO[R, T] =
      rt.catchSome(h)
    override def eval[T](t: => T): RIO[R, T]                                                                         = ZIO.attempt(t)
    override def suspend[T](t: => RIO[R, T]): RIO[R, T]                                                              = ZIO.suspend(t)
    override def flatten[T](ffa: RIO[R, RIO[R, T]]): RIO[R, T]                                                       = ffa.flatten
    override def ensure[T](f: RIO[R, T], e: => RIO[R, Unit]): RIO[R, T]                                              = f.ensuring(e.ignore)
  }

  private[tapir] def pathPrefix(path: List[String]): Option[EndpointInput[Unit]] =
    path.map(stringToPath(_): EndpointInput[Unit]).reduceOption(_ / _)

  def isFtv1Header(r: Header): Boolean =
    r.is(GraphQLRequest.`apollo-federation-include-trace`) && r.value == GraphQLRequest.ftv1

  private[tapir] def headerValues(request: ServerRequest): List[(String, String)] =
    request.headers.map(header => header.name -> header.value).toList

}
