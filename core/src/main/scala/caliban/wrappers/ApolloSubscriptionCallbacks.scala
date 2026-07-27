package caliban.wrappers

import caliban.Value.NullValue
import caliban._
import caliban.execution.ExecutionRequest
import caliban.parsing.adt.OperationType
import caliban.wrappers.Wrapper.{ ExecutionWrapper, OverallWrapper }
import zio.{ Duration, ZIO }

import java.util.concurrent.atomic.AtomicReference

case class CallbackConfig(
  callbackUrl: String,
  subscriptionId: String,
  verifier: String,
  heartbeatIntervalMs: Option[Duration]
)

/**
 * Implementation of the https://www.apollographql.com/docs/graphos/routing/operations/subscriptions/callback-protocol
 */
object ApolloSubscriptionCallbacks {

  val wrapper: Wrapper[SubscriptionManager] = Wrapper.suspend {
    val ref = new AtomicReference[Option[CallbackConfig]](None)
    overallWrapper(ref) |+| executionWrapper(ref)
  }

  private def executionWrapper[R <: SubscriptionManager](
    configVar: AtomicReference[Option[CallbackConfig]]
  ): ExecutionWrapper[R] =
    new ExecutionWrapper[R] {
      def wrap[R1 <: R](
        f: ExecutionRequest => ZIO[R1, Nothing, GraphQLResponse[CalibanError]]
      ): ExecutionRequest => ZIO[R1, Nothing, GraphQLResponse[CalibanError]] = (req: ExecutionRequest) =>
        (req.operationType, configVar.get) match {
          case (OperationType.Subscription, Some(config)) =>
            (for {
              env     <- ZIO.environment[R1]
              manager <- ZIO.service[SubscriptionManager]
              payload <-
                manager
                  .start(config)(emitter =>
                    f(req)
                      .flatMap[R1, Throwable, Unit](_.data match {
                        case ResponseValue.ObjectValue((fieldName, ResponseValue.StreamValue(stream)) :: Nil) =>
                          stream.foreach(emitter.next(fieldName, _))
                        case ResponseValue.ObjectValue((fieldName, value) :: Nil)                             =>
                          emitter.next(fieldName, value)
                        case _                                                                                =>
                          ZIO.unit
                      })
                      .foldCauseZIO(
                        _.failureOrCause match {
                          case Left(e: CalibanError) => emitter.complete(Some(List(e)))
                          case Left(other)           =>
                            emitter.complete(
                              Some(List(CalibanError.ExecutionError(other.getMessage, innerThrowable = Some(other))))
                            )
                          case Right(_)              =>
                            emitter.complete(Some(List(CalibanError.ExecutionError("Effect failure"))))
                        },
                        _ => emitter.complete()
                      )
                      .provideEnvironment(env)
                  )
                  .either
            } yield payload match {
              case Right(_)    => GraphQLResponse(NullValue, Nil, None)
              case Left(error) => GraphQLResponse(NullValue, List(error), None)
            })

          case _ => f(req)
        }
    }

  private def overallWrapper[R](configVar: AtomicReference[Option[CallbackConfig]]): OverallWrapper[R] =
    new OverallWrapper[R] {
      def wrap[R1 <: R](
        f: GraphQLRequest => ZIO[R1, Nothing, GraphQLResponse[CalibanError]]
      ): GraphQLRequest => ZIO[R1, Nothing, GraphQLResponse[CalibanError]] = { case req =>
        // {
        //  "query": "subscription { userWasCreated { name reviews { body } } }",
        //  "extensions": {
        //    "subscription": {
        //      "callbackUrl": "http://localhost:4000/callback/c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945",
        //      "subscriptionId": "c4a9d1b8-dc57-44ab-9e5a-6e6189b2b945",
        //      "verifier": "XXX",
        //      "heartbeatIntervalMs": 5000
        //    }
        //  }
        // }
        // We need to extract the subscriptions object from the extensions
        val subscription = for {
          extensions         <- req.extensions
          subscription       <- extensions.get("subscription").collect { case obj: InputValue.ObjectValue => obj }
          callbackUrl        <- subscription.fields.get("callbackUrl").collect { case Value.StringValue(value) => value }
          subscriptionId     <- subscription.fields.get("subscriptionId").collect { case Value.StringValue(value) => value }
          verifier           <- subscription.fields.get("verifier").collect { case Value.StringValue(value) => value }
          heartbeatIntervalMs =
            subscription.fields.get("heartbeatIntervalMs").collect {
              case v: Value.IntValue if v.toInt > 0 =>
                Duration.fromMillis(v.toInt)
            }
        } yield CallbackConfig(callbackUrl, subscriptionId, verifier, heartbeatIntervalMs)

        configVar.set(subscription)
        f(req)
      }
    }
}
