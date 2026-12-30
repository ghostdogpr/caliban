# Federation

**Federation** is an optional module which can be included in your configuration to enroll with a federated schema.

To combine Federation subgraphs into one API, see [Caliban Gateway](gateway/subgraphs.md#federation-subgraphs).

## Dependencies

`caliban-federation` only depends on `caliban-core` and is very unobtrusive.

To use, add the following dependency to your `build.sbt` file:

```scala
"com.github.ghostdogpr" %% "caliban-federation" % "@VERSION@"
```

## Federating

Federation allows graphs to become part of a larger graph without having to share models or create brittle
schema stitching code at the gateway level.

You can read more about federation and why it may be useful in [Introduction to Apollo Federation](https://www.apollographql.com/docs/graphos/schema-design/federated-schemas/federation).

Federation creates a wrapper over your existing schema so that it can add the necessary hooks to support
interaction with the gateway.

If you already have a graph you can add federation simply by adding the `federated` annotation:

```scala
import caliban.federation.v1._

val schema: GraphQL[R] = graphQL(RootResolver(Queries(
  characters = List(Character("Amos"))
)))

val federatedSchema: GraphQL[R] = schema @@ federated
```

This will wrap the bare minimum schema additions around your API so that the gateway will recognize your schema.
To actually enable entity resolution you will need to do a bit of leg work.

First, any types that will be "resolvable" need to be annotated with a `@key` directive. You can use a helper function found
in the `federation` package to help with that. 

```scala
@GQLKey("name")
case class Character(name: String)
```

The `"name"` field is a field selector minus the outer braces. 

If you need to extend a type from another service, you will need to define a stub version of it in the current service
and annotate it with the `@extends` annotation

```scala
@GQLKey("season episode") 
@GQLExtend
case class Episode(@GQLExternal season: Int, @GQLExternal episode: Int, cast: List[Character])
```

Note the additional annotations we needed in this case. `Extend` is needed to tell the gateway that this type is defined within
another service, while the `External` flags these fields as being owned by the other service (there are several other annotations
available that you are encouraged to read about).

Once you have annotated your types, you need to tell `Federation` how to resolve those types. Federation uses a slightly
different mechanism in resolving types from a standard GraphQL query, so for each type that you wish to support, you will
need to add an `EntityResolver`:

```scala
EntityResolver[CharacterService, CharacterArgs, Character](args => 
  ZQuery.fromZIO(characters.getCharacter(args.name))
)  
```

`EntityResolvers` like normal field resolvers also supports a "metadata" variant which can be used to inspect the requested
fields and potentially optimize the resulting query. You can use the provided helper method if you need to access the metadata field:

```scala
EntityResolver.fromMetadata[CharacterArgs](field => args => {
  if (field.fields.forall(_.name == "name")) ZQuery.succeed(Character(args.name, Nil, None))
  else ZQuery.fromZIO(characters.getCharacter(args.name))
})
```

In the above we need to define an resolver which takes an `R` environment type,
an `A` which has an implicit `ArgBuilder` and an `Option[Out]` where `Out` has an implicit
`Schema[R, Out]` available. Creating the above we can now add these resolvers to our federated schema like so:

```scala
schema @@ federated(aResolver, additionalResolvers:_*)
```

You can now use the resulting `GraphQL[R]` to start querying. You can also see the [full scala/example/federation code](https://github.com/ghostdogpr/caliban/tree/series/3.x/examples/src/main/scala/example/federation)


### Federation v2.12 cache tags

Federation `v2.12` adds `@cacheTag` support (Apollo Connect `v0.3`). In Caliban this is exposed by importing `caliban.federation.v2_12._`.

You can apply cache tags at schema level with `@GQLCacheTag`, and at runtime by returning `Extended[A]` with `cacheField`.

```scala
import caliban.federation.v2_12._

@GQLKey("id")
@GQLCacheTag(format = "user-{$key.id}")
case class User(id: String)

case class Query(
  @GQLCacheTag("profile") user: UIO[Extended[User]],
  @GQLCacheTag("users-list") users: UIO[List[User]]
)
```

For dynamic field-level tags, wrap values with `cacheField`:

```scala
import caliban.federation.v2_12._

val query = Query(
  user = ZIO.succeed(cacheField(User("1"))(List("top-level-user"))),
  users = ZIO.succeed(List(User("1"), User("2")))
)
```

For entity resolution, use cached entity resolvers (for example `fromCachedOption`, `fromCachedEither`, `fromCachedZIO`, `fromCachedQuery`) and return both the entity result and the computed tags:

```scala
import caliban.federation.EntityResolver
import caliban.federation.v2_12._

val resolver =
  EntityResolver.fromCachedOption[UserByIdArgs, User](args =>
    userMap.get(args.id) -> List(s"user-${args.id}")
  )

val federatedApi = api @@ federated(resolver)
```

When present, tags are emitted in GraphQL `extensions` under `apolloEntityCacheTags`, which can then be consumed by a gateway cache policy.

If you need to proactively evict cache tags, see [Stitching cache invalidation](./stitching.md#cache-invalidation).

## Tracing

Federated tracing is slightly different from standard apollo-tracing thus it comes with its own wrapper defined in the `caliban-federation` module.

```scala
import caliban.federation.tracing.ApolloFederatedTracing


val api = schema @@ federated(resolver, additionalResolvers: _*) @@ ApolloFederatedTracing.wrapper()
```
In federated tracing the gateway communicates with the implementing service via a header `apollo-federation-include-trace`,
for now the only value it can send is `ftv1`. Thus if you detect this header then you should enable tracing otherwise you can disable it.

If you are using one of the wrappers you are done, they will automatically detect when the gateway
enables tracing on a request. However, if you are calling the `interpreter.execute` independently or you have some other custom
set up you will need to add one more step to enable tracing.

If you wish to enable it manually (after detecting the header with your preferred framework) you can call: `request.withFederatedTracing` which will return a new `GraphQLRequest` that informs the wrapper
that it should include tracing data as part of the response extensions.

## Subscription callbacks

The Apollo Router can receive subscription events through its [HTTP callback protocol](https://www.apollographql.com/docs/graphos/routing/operations/subscriptions/callback-protocol) instead of keeping a connection open to each subgraph. The router sends the subscription with a callback URL, and the subgraph posts the events to that URL.

The wrapper that implements the subgraph side is in `caliban-core`. The HTTP client that posts the events uses sttp and is in `caliban-stitching`:

```scala
"com.github.ghostdogpr" %% "caliban-stitching" % "@VERSION@"
```

Add the wrapper to your API, then provide a `SubscriptionManager`:

```scala
import caliban.federation.subgraph.SttpCallbackProtocol
import caliban.wrappers.{ ApolloSubscriptionCallbacks, SubscriptionManager }
import sttp.client4.httpclient.zio.HttpClientZioBackend

val api = schema @@ federated(resolver, additionalResolvers: _*) @@ ApolloSubscriptionCallbacks.wrapper

val subscriptionManager =
  HttpClientZioBackend.layer() >>> SttpCallbackProtocol.live >>> SubscriptionManager.live
```

Create the `SubscriptionManager` once for the lifetime of the server. Subscriptions run in the background until they complete, the router ends them, or the manager is released. When the manager is released, it tells the router that the running subscriptions were interrupted.

The wrapper only handles subscriptions that contain the callback extension. Other clients can still use WebSocket or SSE.

- Before the subscription starts, the subgraph asks the router to confirm it. If the router doesn't confirm, the request fails with a `400` status.
- If the router asks for heartbeats, the subgraph sends them twice per interval.
- If the router rejects an event or a heartbeat, or can't be reached, the subscription stops. Events are not sent again. To retry failed calls, add retries to the sttp backend.

::: warning
The subgraph posts events to the URL found in the request. Make sure that only the router can reach the subgraph, otherwise a client could make it send requests to a URL of its choice.
:::

## Federation V2

Caliban can support the v2 federation specification as well. If your gateway supports the [Federation V2 specification](https://www.apollographql.com/docs/federation/federation-spec), you can specify the supported feature set
by using `caliban.federation.v2_x` where `x` is the minor version of the specification you wish to use.

| Directive           | Caliban Type          | Version | Caliban package           |
| ------------------- | --------------------- | ------- | ------------------------- |
| `@shareable`        | `@GQLShareable`       | v2.0    | `caliban.federation.v2_0` |
| `@inaccessible`     | `@GQLInaccessible`    | v2.0    | `caliban.federation.v2_0` |
| `@override`         | `@GQLOverride`        | v2.0    | `caliban.federation.v2_0` |
| `@override(label:)` | `@GQLProgressiveOverride` | v2.7 | `caliban.federation.v2_7` |
| `@tag`              | `@GQLTag`             | v2.0    | `caliban.federation.v2_0` |
| `@composeDirective` | `ComposeDirective`    | v2.1    | `caliban.federation.v2_1` |
| `@interfaceObject`  | `@GQLInterfaceObject` | v2.3    | `caliban.federation.v2_3` |
| `@cost`             | `@GQLCost`            | v2.9    | `caliban.federation.v2_9` |
| `@listSize`         | `@GQLListSize`        | v2.9    | `caliban.federation.v2_9` |

The `GQLKey` field now also supports the `resolvable` argument. 

Using the new `federated` aspect from any v2_x package will automatically make your graph available as a v2 schema,
even if you aren't using the new directives.

For more information see the [Federation V2 specification](https://www.apollographql.com/docs/federation/federation-2/new-in-federation-2/).

### Customizing Federation

Federation 2.1 introduced a new schema level directive called `@composeDirective` which allows you to specify custom directives that should
be visible to clients of the gateway (by default all directives are hidden to clients of the gateway)

GraphQL federation is an evolving specification and not all routers support all features.
Caliban provides support for `v2.0`, `v2.1` and `v2.3` of the specification. If you need to use
an earlier version or you need to customize some aspect of the federation directives (for instance by providing your own `@composeDirective`s) you can do so by simply extending the `FederationV2` class.

```scala
// With a package object but you can also create a normal object
package object myFederation extends FederationV2(
  Versions.v2_3 :: 
    Link("https://myspecs.dev/myDirective/v1.0", List(
      Import("@myDirective"),
      Import("@anotherDirective", as = Some("@hello"))
    )) :: 
      ComposeDirective("@myDirective") :: 
      ComposeDirective("@hello") :: Nil
    )
 with FederationDirectivesV2_3

// Then import your new federation object instead of `caliban.federation.v2_3`
import myFederation._
```
