package caliban.federation.v2x

import caliban.federation.EntityResolver
import caliban.{ graphQL, GraphQL, RootResolver }
import caliban.schema.{ ArgBuilder, Extended, Schema }
import zio.{ Random, UIO }

import java.util.UUID

private[v2x] object Fixture {
  import caliban.federation.v2_3._

  @GQLKey("id")
  @GQLShareable
  case class User(
    id: UUID
  )

  case class Query(
    hello: String,
    user: User
  )

  implicit val userSchema: Schema[Any, User]   = Schema.gen
  implicit val querySchema: Schema[Any, Query] = Schema.gen

  val api = graphQL(
    RootResolver(
      Query(hello = "Hello World!", user = User(UUID.randomUUID()))
    )
  )
}

private[v2x] object Fixture2_12 {
  import caliban.federation.v2_12._

  @GQLKey("id")
  @GQLCacheTag(format = "user-{$key.id}")
  case class User(
    id: String
  )

  case class UserByIdArgs(id: String)

  case class Query(
    @GQLCacheTag("profile") user: UIO[Extended[User]]
  )

  implicit val userSchema: Schema[Any, User]                 = Schema.gen
  implicit val userByIdArgsSchema: Schema[Any, UserByIdArgs] = Schema.gen
  implicit val userByIdArgBuilder: ArgBuilder[UserByIdArgs]  = ArgBuilder.gen
  implicit val querySchema: Schema[Any, Query]               = Schema.gen

  private val randomUser = Random.nextUUID.map(_.toString).map(User.apply)

  val userMap = List(User("1"), User("2")).map(u => u.id -> u).toMap

  val api = graphQL(
    RootResolver(
      Query(
        user = randomUser.map(cacheField(_)(List("top-level-user")))
      )
    )
  )

  def buildApi(resolver: EntityResolver[Any]): GraphQL[Any] =
    api @@ federated(resolver)
}
