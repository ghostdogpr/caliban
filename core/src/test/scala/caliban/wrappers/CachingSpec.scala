package caliban.wrappers

import caliban.Value.{ IntValue, StringValue }
import caliban.schema.Schema
import caliban.wrappers.Caching.{ CacheHint, CacheScope, GQLCacheControl }
import caliban.{ graphQL, ResponseValue, RootResolver, TestUtils }
import zio.test.{ assertTrue, TestAspect, ZIOSpecDefault }
import zio.{ durationInt, UIO, ZIO }

object CachingSpec extends ZIOSpecDefault {
  import Fixture._

  val spec = suite("CachingWrapperSpec")(
    test("publicly cached type") {
      checkHeader("""query { publicCachedType { field } }""", "max-age=60, public")
    },
    test("privately cached type") {
      checkHeader("""query { privateCachedType { field } }""", "max-age=60, private")
    },
    test("publicly cached type with field override") {
      checkHeader("""query { publicCachedOverrideField { field } }""", "max-age=30, public")
    },
    test("privately cached type with field override") {
      checkHeader("""query { privateCachedOverrideField { field } }""", "max-age=30, private")
    },
    test("most restrictive field wins") {
      checkHeader("""query { mostRestrictiveField { field field2 } }""", "max-age=30, private")
    },
    test("most restrictive nested field wins") {
      checkHeader("""query { mostRestrictiveNestedField { field { field } } }""", "max-age=30, public")
    },
    test("override field") {
      checkHeader("""query { overrideField { field } }""", "max-age=10, private")
    },
    test("disable caching") {
      checkHeader("""query { disableCaching { field } }""", "no-store")
    },
    test("inherited fields") {
      checkHeader("""query { inheritedField { field { field } } }""", "max-age=60, public")
    },
    test("fragments spread inside fragments") {
      for {
        res <- (TestUtils.nestedApi @@ Caching.extension()).interpreter.flatMap(_.execute(TestUtils.nestedSpreads(30)))
      } yield assertTrue(res.data.toString == TestUtils.nestedResult(30))
    } @@ TestAspect.timeout(30.seconds)
  )

  private def checkHeader(query: String, header: String) =
    api.interpreter.flatMap(_.execute(query)).map { response =>
      val expected = ResponseValue.ObjectValue(List("version" -> IntValue(2), "httpHeader" -> StringValue(header)))
      assertTrue(response.extensions.map(_.fields).contains(List("cacheControl" -> expected)))
    }

  object Fixture {
    import Schema.auto._
    @GQLCacheControl(maxAge = Some(1.minute), scope = Some(CacheScope.Public))
    case class PublicCachedType(
      field: UIO[String]
    )

    @GQLCacheControl(maxAge = Some(1.minute), scope = Some(CacheScope.Private))
    case class PrivateCachedType(
      field: UIO[String]
    )

    @GQLCacheControl(maxAge = Some(1.minute), scope = Some(CacheScope.Public))
    case class PublicCachedOverrideField(
      @GQLCacheControl(maxAge = Some(30.seconds)) field: UIO[String]
    )

    @GQLCacheControl(maxAge = Some(1.minute), scope = Some(CacheScope.Private))
    case class PrivateCachedOverrideField(
      @GQLCacheControl(maxAge = Some(30.seconds), scope = Some(CacheScope.Private)) field: UIO[String]
    )

    case class MostRestrictiveField(
      @GQLCacheControl(maxAge = Some(1.minute), scope = Some(CacheScope.Public)) field: UIO[String],
      @GQLCacheControl(maxAge = Some(30.seconds), scope = Some(CacheScope.Private)) field2: UIO[String]
    )

    case class NestedField(
      @GQLCacheControl(maxAge = Some(30.seconds)) field: UIO[String]
    )

    case class MostRestrictiveNestedField(
      @GQLCacheControl(maxAge = Some(1.minute), scope = Some(CacheScope.Public)) field: UIO[NestedField]
    )

    case class NestedInheritedField(
      @GQLCacheControl(None, None, inheritMaxAge = true) field: UIO[String]
    )

    case class InheritedField(
      @GQLCacheControl(None, None, inheritMaxAge = true) field: UIO[NestedInheritedField]
    )

    @GQLCacheControl(maxAge = Some(1.minute), scope = Some(CacheScope.Public))
    case class Query(
      publicCachedType: PublicCachedType,
      privateCachedType: PrivateCachedType,
      publicCachedOverrideField: PublicCachedOverrideField,
      privateCachedOverrideField: PrivateCachedOverrideField,
      mostRestrictiveField: MostRestrictiveField,
      mostRestrictiveNestedField: MostRestrictiveNestedField,
      overrideField: UIO[PublicCachedType],
      disableCaching: UIO[PublicCachedType],
      inheritedField: InheritedField
    )

    implicit val querySchema: Schema[Any, Query] = Schema.auto.genAll[Any, Query]

    val api = graphQL(
      RootResolver(
        Query(
          PublicCachedType(ZIO.succeed("publicCachedType")),
          PrivateCachedType(ZIO.succeed("privateCachedType")),
          PublicCachedOverrideField(ZIO.succeed("publicCachedOverrideField")),
          PrivateCachedOverrideField(ZIO.succeed("privateCachedOverrideField")),
          MostRestrictiveField(ZIO.succeed("mostRestrictiveField"), ZIO.succeed("mostRestrictiveField2")),
          MostRestrictiveNestedField(ZIO.succeed(NestedField(ZIO.succeed("mostRestrictiveNestedField")))),
          Caching.setCacheHint(CacheHint(Some(10.second), scope = Some(CacheScope.Private))) as PublicCachedType(
            ZIO.succeed("overrideField")
          ),
          Caching.disableCaching as PublicCachedType(ZIO.succeed("disableCaching")),
          InheritedField(ZIO.succeed(NestedInheritedField(ZIO.succeed("inheritedField"))))
        )
      )
    ) @@ Caching.extension()

  }
}
