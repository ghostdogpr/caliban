package caliban.wrappers

import caliban.ResponseValue.ObjectValue
import caliban.{ CalibanError, GraphQLResponse, ResponseValue }
import zio.{ IO, Schedule, Scope, UIO, ZIO }

trait SubscriptionManager {

  def start(config: CallbackConfig)(
    f: SubscriptionManager.Emitter => ZIO[Any, Throwable, Unit]
  ): ZIO[Any, CalibanError, Unit]

}

object SubscriptionManager {

  val make: ZIO[Scope with CallbackProtocol, Nothing, SubscriptionManager] = ZIO.fromFunction(Impl(_, _))

  trait CallbackProtocol {
    def check(implicit config: CallbackConfig): IO[Unit, Unit]
    def next(response: GraphQLResponse[CalibanError])(implicit config: CallbackConfig): IO[CalibanError, Unit]
    def complete(errors: Option[List[CalibanError]] = None)(implicit config: CallbackConfig): UIO[Unit]
  }

  /**
   * Interface for the emitter of the subscription messages, this is responsible for serializing and sending the messages
   * to the client
   */
  trait Emitter {
    def next(fieldName: String, payload: ResponseValue): IO[CalibanError, Unit]
    def complete(errors: Option[List[CalibanError]] = None): UIO[Unit]
  }

  object Emitter {
    def fromProtocol(protocol: CallbackProtocol)(implicit config: CallbackConfig): Emitter = new Emitter {
      def next(fieldName: String, payload: ResponseValue): IO[CalibanError, Unit] =
        protocol.next(GraphQLResponse(ObjectValue(List(fieldName -> payload)), Nil))
      def complete(errors: Option[List[CalibanError]] = None): UIO[Unit]          =
        protocol.complete(errors)
    }
  }

  private final case class Impl(outer: Scope, protocol: CallbackProtocol) extends SubscriptionManager {
    def start(config: CallbackConfig)(f: Emitter => ZIO[Any, Throwable, Unit]): ZIO[Any, CalibanError, Unit] = {
      implicit val implicitConfig: CallbackConfig = config
      for {
        _     <- ZIO.unlessZIODiscard(protocol.check(config).isSuccess)(
                   ZIO.fail(CalibanError.ExecutionError("Protocol check failed"))
                 )
        scope <- outer.fork
        runner = f(Emitter.fromProtocol(protocol)).raceFirst(startHeartbeatInterval(config))
        _     <- scope.extend(runner.forkScoped)
      } yield ()
    }

    private def startHeartbeatInterval(
      config: CallbackConfig
    ) =
      config.heartbeatIntervalMs match {
        case Some(heartbeat) =>
          ZIO
            .unlessZIODiscard(protocol.check(config).isSuccess)(
              ZIO.fail(CalibanError.ExecutionError("Protocol check failed"))
            )
            .schedule(Schedule.windowed(heartbeat))
            .unit
        case None            => ZIO.never
      }
  }

}
