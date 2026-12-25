package caliban.reporting

import caliban.client.CalibanClientError.CommunicationError
import caliban.reporting.ReportingError.{ ClientError, RetryableError, SchemaError }
import caliban.schema.Schema.auto._
import caliban._
import zio.test.{ assertTrue, TestClock, ZIOSpecDefault }
import zio._

object ReportingDaemonSpec extends ZIOSpecDefault {
  case class User(id: Int, name: Option[String])
  case class Query(
    a: String,
    user: UIO[User]
  )

  val api = graphQL(
    RootResolver(
      Query(
        "hello",
        ZIO.succeed(User(42, Some("bar")))
      )
    )
  )

  case class Invocation(ref: SchemaReportingRef[?], withSchema: Boolean)

  class FakeSchemaReporter private (
    _invocations: Ref[List[Invocation]],
    respond: Ref[(SchemaReportingRef[?], Boolean, List[Invocation]) => IO[ReportingError, ReportingResponse]]
  ) extends SchemaReporter {
    override def report[A](
      ref: SchemaReportingRef[A],
      withCoreSchema: Boolean
    ): IO[ReportingError, ReportingResponse] = for {
      r    <- respond.get
      resp <- _invocations.modify(inv => (r(ref, withCoreSchema, inv), Invocation(ref, withCoreSchema) :: inv)).flatten
    } yield resp

    def invocations: UIO[List[Invocation]] = _invocations.get

    def whenReport(
      f: (SchemaReportingRef[?], Boolean, List[Invocation]) => IO[ReportingError, ReportingResponse]
    ): UIO[Unit] =
      respond.set(f)
  }

  object FakeSchemaReporter {

    def whenReport(
      f: (SchemaReportingRef[?], Boolean, List[Invocation]) => IO[ReportingError, ReportingResponse]
    ): URIO[FakeSchemaReporter, Unit] =
      ZIO.serviceWithZIO(_.whenReport(f))

    val defaultResponse: (SchemaReportingRef[?], Boolean, List[Invocation]) => IO[ReportingError, ReportingResponse] =
      (_, _, _) => ZIO.succeed(ReportingResponse(false, 0.seconds))

    val live: ZLayer[Any, Nothing, FakeSchemaReporter with SchemaReporter] = ZLayer.fromZIOEnvironment {
      for {
        _invocations <- Ref.make[List[Invocation]](Nil)
        r            <- Ref.make(defaultResponse)
      } yield {
        val reporter = new FakeSchemaReporter(_invocations, r)

        ZEnvironment[FakeSchemaReporter, SchemaReporter](reporter, reporter)
      }
    }

    def invocations: URIO[FakeSchemaReporter, List[Invocation]] =
      ZIO.serviceWithZIO(_.invocations)

  }

  def fakeReport(effect: IO[ReportingError, ReportingResponse]) =
    FakeSchemaReporter.whenReport((_, _, _) => effect)

  val schemaRef = SchemaReportingRef.make(api, "test@test")

  override def spec = suite("SchemaReporting")(
    test("non-2xx response should retry after 20 seconds")(
      for {
        ref   <- schemaRef
        latch <- Promise.make[Nothing, Unit]
        _     <- fakeReport(ZIO.fail(RetryableError(CommunicationError("404"))))
        _     <- ZIO.scoped(ReportingDaemon.register(ref) *> latch.await).fork
        _     <- TestClock.adjust(1.minute)
        _     <- latch.succeed(())
        c     <- FakeSchemaReporter.invocations
      } yield assertTrue(c.size == 4)
    ),
    test("Receiving a client error should halt the process")(
      for {
        ref   <- schemaRef
        latch <- Promise.make[Nothing, Unit]
        _     <- fakeReport(ZIO.fail(ClientError(CommunicationError("404"))))
        _     <- ZIO.scoped(ReportingDaemon.register(ref) *> latch.await).fork
        _     <- TestClock.adjust(1.minute) *> latch.succeed(())
        c     <- FakeSchemaReporter.invocations
      } yield assertTrue(c.size == 1)
    ),
    test("Receiving a schema error should retry with the requested schema setting")(
      for {
        ref   <- schemaRef
        latch <- Promise.make[Nothing, Unit]
        _     <- FakeSchemaReporter.whenReport {
                   case (_, _, prev) if prev.isEmpty =>
                     ZIO.fail(
                       SchemaError(withCoreSchema = true, code = "RETRY", message = "try again", inSeconds = 10.seconds)
                     )
                   case _                            => ZIO.succeed(ReportingResponse(false, 60.seconds))
                 }
        _     <- ZIO.scoped(ReportingDaemon.register(ref) *> latch.await).fork
        c1    <- TestClock.adjust(5.seconds) *> FakeSchemaReporter.invocations
        _     <- TestClock.adjust(10.seconds)
        c2    <- FakeSchemaReporter.invocations
        _     <- latch.succeed(())
      } yield assertTrue(c1.size == 1) &&
        assertTrue(c2.size == 2) &&
        assertTrue(c2.head.withSchema)
    ),
    suite("The response decides whether the next request sends the schema")(
      List(true, false).map { withSchema =>
        test(withSchema.toString)(
          for {
            ref   <- schemaRef
            latch <- Promise.make[Nothing, Unit]
            _     <- FakeSchemaReporter.whenReport {
                       case (_, _, prev) if prev.isEmpty => ZIO.succeed(ReportingResponse(withSchema, 10.seconds))
                       case _                            => ZIO.succeed(ReportingResponse(false, 60.seconds))
                     }
            _     <- ZIO.scoped(ReportingDaemon.register(ref) *> latch.await).fork
            c1    <- TestClock.adjust(5.seconds) *> FakeSchemaReporter.invocations
            _     <- TestClock.adjust(1.minute) *> latch.succeed(())
            c2    <- FakeSchemaReporter.invocations
          } yield assertTrue(c1.size == 1, c2.size == 2, c2.headOption.map(_.withSchema).contains(withSchema))
        )
      }
    )
  ).provideLayer(FakeSchemaReporter.live >+> ReportingDaemon.live)
}
