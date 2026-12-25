package caliban.wrappers

import caliban.HttpUtils.Delivery
import caliban.Value.NullValue
import caliban._
import caliban.execution.ExecutionRequest
import caliban.parsing.adt.OperationType
import caliban.wrappers.Wrapper.{ ExecutionWrapper, OverallWrapper }
import zio.stream.ZStream
import zio.{ NonEmptyChunk, ZIO }

import java.util.concurrent.atomic.AtomicReference

/**
 * Implementation of the https://www.apollographql.com/docs/graphos/routing/operations/subscriptions/callback-protocol
 */
object ApolloSubscriptionCallbacks {

  /**
   * Returns a wrapper that sends the events of a subscription to the callback URL given in the request extensions,
   * instead of streaming them in the response. Other requests are executed as usual.
   *
   * The callback URL is supplied by the caller, so only the router should be able to reach the subgraph.
   */
  val wrapper: Wrapper[SubscriptionManager] = Wrapper.suspend {
    val ref = new AtomicReference[Option[CallbackConfig]](None)
    overallWrapper(ref) |+| executionWrapper(ref)
  }

  private def overallWrapper(configVar: AtomicReference[Option[CallbackConfig]]): OverallWrapper[Any] =
    new OverallWrapper[Any] {
      def wrap[R1 <: Any](
        f: GraphQLRequest => ZIO[R1, Nothing, GraphQLResponse[CalibanError]]
      ): GraphQLRequest => ZIO[R1, Nothing, GraphQLResponse[CalibanError]] =
        (request: GraphQLRequest) =>
          ZIO.suspendSucceed {
            configVar.set(request.extensions.flatMap(CallbackConfig.fromExtensions))
            f(request)
          }
    }

  private def executionWrapper(
    configVar: AtomicReference[Option[CallbackConfig]]
  ): ExecutionWrapper[SubscriptionManager] =
    new ExecutionWrapper[SubscriptionManager] {
      def wrap[R1 <: SubscriptionManager](
        f: ExecutionRequest => ZIO[R1, Nothing, GraphQLResponse[CalibanError]]
      ): ExecutionRequest => ZIO[R1, Nothing, GraphQLResponse[CalibanError]] =
        (request: ExecutionRequest) =>
          configVar.get match {
            case Some(config) if request.operationType == OperationType.Subscription =>
              ZIO.environmentWithZIO[R1] { env =>
                env
                  .get[SubscriptionManager]
                  .start(config)(ZStream.unwrap(f(request).map(events)).provideEnvironment(env))
                  .foldZIO(
                    error => GraphQLResponseContext.markCallbackRejected.as(GraphQLResponse(NullValue, List(error))),
                    _ => ZIO.succeed(GraphQLResponse(NullValue, Nil))
                  )
              }
            case _                                                                   => f(request)
          }
    }

  private def events(response: GraphQLResponse[CalibanError]): SubscriptionManager.Events =
    HttpUtils.delivery(response, GraphQLResponseContext.Outcome.Subscribed) match {
      case Delivery.Subscription(events, _) => events.mapError(error => NonEmptyChunk(toCalibanError(error)))
      case _                                =>
        NonEmptyChunk.fromIterableOption(response.errors) match {
          case Some(errors) => ZStream.fail(errors)
          case None         => ZStream.succeed(response.toResponseValue)
        }
    }

  private def toCalibanError(error: Throwable): CalibanError =
    error match {
      case error: CalibanError => error
      case error               => CalibanError.ExecutionError("Effect failure", innerThrowable = Some(error))
    }
}
