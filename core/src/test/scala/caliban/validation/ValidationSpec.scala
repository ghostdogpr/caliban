package caliban.validation

import caliban._
import caliban.CalibanError.{ ExecutionError, ValidationError }
import caliban.InputValue.ObjectValue
import caliban.Macros.gqldoc
import caliban.TestUtils._
import caliban.Value.{ BooleanValue, IntValue, NullValue, StringValue }
import caliban.introspection.adt.{ __Directive, __DirectiveLocation, __InputValue }
import caliban.schema.Annotations.{ GQLDefault, GQLOneOfInput }
import caliban.schema.{ ArgBuilder, Schema, Types }
import zio.{ durationInt, IO, UIO, ZIO }
import zio.test.Assertion._
import zio.test._

object ValidationSpec extends ZIOSpecDefault {
  private val gql         = graphQL(resolverWithSubscription)
  private val interpreter = gql.interpreter

  def execute(
    query: String,
    variables: Map[String, InputValue] = Map.empty
  ): IO[ValidationError, Option[CalibanError]] =
    interpreter.flatMap(_.execute(query, variables = variables)).map(_.errors.headOption)

  def check(
    query: String,
    expectedMessage: String,
    variables: Map[String, InputValue] = Map.empty
  ): IO[ValidationError, TestResult] = {
    val io = execute(query, variables)
    io.map(assert(_)(isSome(hasField[CalibanError, String]("msg", _.msg, equalTo(expectedMessage)))))
  }

  override def spec =
    suite("ValidationSpec")(
      test("operation name uniqueness") {
        val query = gqldoc("""
             query a {
               characters {
                 name
               }
             }

             query a {
               characters {
                 name
               }
              }""")
        check(query, "Multiple operations have the same name: a.")
      },
      test("subscription has only one root") {
        val query = gqldoc("""
             subscription s {
               characters {
                 name
               }
               character(name: "Amos Burton") {
                 name
               }
              }""")
        check(query, "Subscription 's' has more than one root field.") &&
        check("subscription s {}", "Subscription 's' has no root field.")
      },
      test("all subscription operations have only one root") {
        val query = gqldoc("""
             subscription First {
               characters {
                 name
               }
             }

             subscription Second {
               characters {
                 name
               }
               character(name: "Amos Burton") {
                 name
               }
              }""")
        check(query, "Subscription 'Second' has more than one root field.")
      },
      test("subscription doesn't have a __typename field") {
        val query = gqldoc("""
             subscription s {
               __typename
              }""")
        check(query, "Subscription 's' has a field named '__typename'.")
      },
      test("subscription root selection set doesn't use @skip or @include") {
        val error   = "Subscription 's' uses @skip or @include on its root selection set."
        val queries = List(
          """subscription s($skip: Boolean!) { deleteCharacters @skip(if: $skip) }""",
          """subscription s { ...f } fragment f on SubscriptionIO { deleteCharacters @include(if: true) }""",
          """subscription s { ... { deleteCharacters @skip(if: false) } }""",
          """subscription s { ...f @include(if: true) } fragment f on SubscriptionIO { deleteCharacters }"""
        )
        ZIO
          .foreach(queries)(check(_, error, Map("skip" -> BooleanValue(false))))
          .map(_.reduce(_ && _)) &&
        check(
          "subscription { deleteCharacters @skip(if: true) }",
          "Subscription uses @skip or @include on its root selection set."
        )
      },
      test("subscription root selection set check visits shared fragments once") {
        val depth     = 30
        val fragments = (0 until depth).map(i => s"fragment f$i on SubscriptionIO { ...f${i + 1} ...f${i + 1} }")
        val query     =
          (s"subscription s { ...f0 }" +: fragments :+ s"fragment f$depth on SubscriptionIO { deleteCharacters }")
            .mkString("\n")
        execute(query).map(assert(_)(isNone))
      } @@ TestAspect.timeout(10.seconds),
      test("invalid field") {
        val query = gqldoc("""
             {
               characters {
                 unknown
               }
              }""")
        check(query, "Field 'unknown' does not exist on type 'Character'.")
      },
      test("invalid field in fragment") {
        val query = gqldoc("""
             query {
               characters {
                 ...f
               }
             }

             fragment f on Character {
               unknown
              }""")
        check(query, "Field 'unknown' does not exist on type 'Character'.")
      },
      test("field selection on enum or scalar") {
        ZIO
          .foreach(
            List(
              "{ characters { origin { __typename } } }" -> "Origin",
              "{ characters { origin {} } }"             -> "Origin",
              "{ characters { name {} } }"               -> "String",
              "{ characters { __typename {} } }"         -> "String"
            )
          ) { case (query, typeName) => check(query, s"Field selection is impossible on type '$typeName'.") }
          .map(_.reduce(_ && _))
      },
      test("missing field on object") {
        val query = gqldoc("""
             {
               characters
              }""")
        check(query, "Field selection is mandatory on type 'Character'.")
      },
      test("invalid argument") {
        val query = gqldoc("""
             {
               characters(arg: 1) {
                 name
               }
              }""")
        check(query, "Argument 'arg' is not defined on field 'characters' of type 'Query'.")
      },
      test("missing argument") {
        val query = gqldoc("""
             {
               character(name: null) {
                 name
               }
              }""")
        check(query, "Required argument 'name' is null or missing on field 'character' of type 'Query'.")
      },
      test("duplicated fragment name") {
        val query = gqldoc("""
             query {
               characters {
                 ...f
               }
             }

             fragment f on Character {
               name
             }
             fragment f on Character {
               name
              }""")
        check(query, "Fragment 'f' is defined more than once.")
      },
      test("fragment on invalid type") {
        val query = gqldoc("""
             query {
               characters {
                 name
                 ... on Boolean {
                    name
                 }
               }
              }""")
        check(
          query,
          "Inline fragment is defined on invalid type 'Boolean'"
        )
      },
      test("fragment on impossible type") {
        val query = gqldoc("""
             query {
               characters {
                 name
                 ... on Role {
                    name
                 }
               }
              }""")
        check(
          query,
          "Inline fragment spread is not possible: possible types are 'Character' and possible fragment types are 'Captain, Engineer, Mechanic, Pilot'."
        )
      },
      test("fragment unused") {
        val query = gqldoc("""
             query {
               characters {
                 name
               }
             }

             fragment f on Character {
               name
              }""")
        check(query, "Fragment 'f' is not used in any spread.")
      },
      test("fragment spreads not defined") {
        val query = gqldoc("""
             query {
               characters {
                 ...f
               }
              }""")
        check(query, "Fragment spread 'f' is not defined.")
      },
      test("fragment cycle") {
        val query = gqldoc("""
             query {
               characters {
                 ...f1
               }
             }

             fragment f1 on Character {
               ...f2
             }
             fragment f2 on Character {
               ...f1
              }""")
        check(query, "Fragment 'f2' forms a cycle.")
      },
      test("unsupported directive") {
        val query = gqldoc("""
             query {
               characters {
                 name @yolo()
               }
              }""")
        check(query, "Directive 'yolo' is not supported.")
      },
      test("directive missing required argument") {
        val query = gqldoc("""
             query {
               characters {
                 name @include
               }
              }""")
        execute(query).map(e =>
          assertTrue(
            e.exists(_.msg.contains("Required argument 'if' is null or missing on directive 'include'"))
          )
        )
      },
      test("variable defined twice") {
        val query = gqldoc("""
             query($name: String, $name: String) {
               characters {
                 name
               }
              }""")
        check(query, "Variable 'name' is defined more than once.")
      },
      test("invalid variable") {
        val query = gqldoc("""
             query($x: Character) {
               characters {
                 name
               }
              }""")
        check(query, "Type of variable 'x' is not a valid input type.")
      },
      test("variable not defined") {
        val query = gqldoc("""
             query {
               character(name: $x) {
                 name
               }
              }""")
        check(query, "Variable 'x' is not defined.")
      },
      test("variable not used") {
        val query = gqldoc("""
             query($x: String) {
               characters {
                 name
               }
              }""")
        check(query, "Variable 'x' is not used.")
      },
      test("variable used in list") {
        val query = gqldoc("""
             query($x: String) {
               charactersIn(names: [$x]){
                 name
               }
              }""")
        execute(query, Map("x" -> StringValue("y"))).map { errors =>
          assertTrue(errors.isEmpty)
        }
      },
      test("variable used in object") {
        val query = gqldoc("""
             query($x: String!) {
               exists(character: { name: $x, nicknames: [], origin: EARTH })
              }""")
        execute(query, Map("x" -> StringValue("y"))).map { errors =>
          assertTrue(errors.isEmpty)
        }
      },
      test("explicit null is rejected for a non-null variable") {
        val query = gqldoc("""
             query($o: Origin!) {
               characters(origin: $o) {
                 name
               }
              }""")
        execute(query, Map("o" -> NullValue)).map { errors =>
          assertTrue(errors.exists(_.msg.contains("is null")))
        }
      },
      test("explicit null list item is rejected for a non-null item type") {
        val query = gqldoc("""
             query($names: [String!]!) {
               charactersIn(names: $names) {
                 name
               }
              }""")
        execute(query, Map("names" -> InputValue.ListValue(List(StringValue("Amos Burton"), NullValue)))).map {
          errors =>
            assertTrue(errors.exists(_.msg.contains("is null")))
        }
      },
      test("variable used only in an operation directive is not flagged as unused") {
        val logDirective = __Directive(
          name = "log",
          description = None,
          locations = Set(__DirectiveLocation.QUERY),
          args = _ => List(__InputValue("level", None, () => Types.string, None)),
          isRepeatable = false
        )
        val interpreter  = graphQL(resolver, List(logDirective)).interpreter
        val query        = gqldoc("""
             query Q($lvl: String!) @log(level: $lvl) {
               characters {
                 name
               }
              }""")
        interpreter.flatMap(_.execute(query, variables = Map("lvl" -> StringValue("info")))).map { response =>
          assertTrue(response.errors.isEmpty)
        }
      },
      test("invalid input field") {
        val query = gqldoc("""
             query {
               exists(character: { unknown: "" })
             }""")
        check(query, "Input field 'unknown' is not defined on type 'CharacterInput'.")
      },
      test("required input field not defined") {
        val query = gqldoc("""
             query {
               exists(character: { name: "name" })
             }""")
        check(query, "Required field 'nicknames' on object 'CharacterInput' was not provided.")
      },
      test("reject unknown input field inside a list argument") {
        import caliban.schema.Schema.auto._
        import caliban.schema.ArgBuilder.auto._

        case class MyInput(a: Int)
        case class Args(items: List[MyInput])
        case class Query(field: Args => Int)

        val gql   = graphQL(RootResolver(Query(_.items.size)))
        val query = gqldoc("""query { field(items: [{ a: 1, bogus: 2 }]) }""")
        for {
          int <- gql.interpreter
          res <- int.execute(query)
        } yield assertTrue(
          res.errors.collectFirst { case e: ValidationError => e.msg }
            .exists(_.contains("Input field 'bogus' is not defined"))
        )
      },
      test("directive used in wrong location") {
        val query = gqldoc("""
             query @skip(if: true) {
               characters {
                 name
               }
             }""")
        check(query, "Directive 'skip' is used in invalid location 'QUERY'.")
      },
      test("directive on a variable definition is validated") {
        val query = gqldoc("""
             query($x: String @skip(if: true)) {
               characters {
                 name
               }
             }""")
        check(query, "Directive 'skip' is used in invalid location 'VARIABLE_DEFINITION'.")
      },
      test("directive used twice on a variable definition") {
        val query = gqldoc("""
             query($x: String @skip(if: true) @skip(if: true)) {
               characters {
                 name
               }
             }""")
        check(query, "Directive 'skip' is defined more than once.")
      },
      test("directive used twice") {
        val query = gqldoc("""
             query {
               characters {
                 name @skip(if: true) @skip(if: true)
               }
             }""")
        check(query, "Directive 'skip' is defined more than once.")
      },
      test("variable types don't match") {
        val query = gqldoc("""
             query($x: Int!) {
               exists(character: { name: $x, nicknames: [], origin: EARTH })
              }""")
        check(
          query,
          "Variable 'x' usage is not allowed because its type doesn't match the schema (Int instead of String).",
          Map(
            "x" -> IntValue(1)
          )
        )
      },
      test("variable cardinality is the same") {
        val query = gqldoc("""
             query($x: [String]!) {
               exists(character: { name: $x, nicknames: [], origin: EARTH })
              }""")
        check(
          query,
          "Variable 'x' usage is not allowed because it is a list but it should not be.",
          Map(
            "x" -> InputValue.ListValue(List())
          )
        )
      },
      test("variable nullability is the same") {
        val query = gqldoc("""
             query($x: String) {
               exists(character: { name: $x, nicknames: [], origin: EARTH })
              }""")
        check(query, "Variable 'x' usage is not allowed because it is nullable and doesn't have a default value.")
      },
      test("variable nullability with default") {
        val query = gqldoc("""
             query($x: String = "test") {
               exists(character: { name: $x, nicknames: [], origin: EARTH })
              }""")
        execute(query).map { errors =>
          assertTrue(errors.isEmpty)
        }
      },
      test("variables used in directives on multiple spreads of same fragment") {
        val query = gqldoc("""
             query($x: Boolean!, $y: Boolean!) {
               characters {
                 ...q @include(if: $x)
                 ...q @include(if: $y)
               }
              }

              fragment q on Character {
                __typename
                name
              }
              """)
        execute(query, Map("x" -> BooleanValue(true), "y" -> BooleanValue(true))).map { errors =>
          assertTrue(errors.isEmpty)
        }
      },
      test("directive with variable of the wrong type") {
        val query = gqldoc("""
             query($x: String!) {
               characters {
                 name @skip(if: $x)
               }
             }""")
        check(
          query,
          "Variable 'x' usage is not allowed because its type doesn't match the schema (String instead of Boolean).",
          Map(
            "x" -> StringValue("foo")
          )
        )
      },
      test("directive with variable of the right type") {
        val query = gqldoc("""
             query($x: Boolean!) {
               characters {
                 name @skip(if: $x)
               }
             }""")
        execute(query, Map("x" -> BooleanValue(true))).map { errors =>
          assertTrue(errors.isEmpty)
        }
      },
      test("validation works when a non-nullable field is missing but we have a default value") {
        import caliban.schema.ArgBuilder.auto._
        import caliban.schema.Schema.auto._

        case class Foo(inner: Boolean)
        case class Outer(bar: String, @GQLDefault("""{inner: true}""") foo: Foo)
        case class GetFooArgs(outer: Outer)
        case class Queries(example: GetFooArgs => UIO[String])

        val queries = Queries(example = _ => ZIO.succeed("Done"))

        val api = graphQL(RootResolver(queries))

        val query = gqldoc("""{ example(outer: { bar: "bar" }) }""")
        api.interpreter.flatMap(_.execute(query)).map { response =>
          assertTrue(response.errors.isEmpty)
        }
      },
      suite("OneOf input objects") {
        import caliban.schema.Schema.auto._
        import caliban.schema.ArgBuilder.auto._

        @GQLOneOfInput
        sealed trait Foo
        object Foo {
          case class FooString(fooString: String) extends Foo
          case class FooInt(fooInt: IntObj)       extends Foo
          case class Wrapper(fooInput: Foo)
          case class WrapperOpt(fooInput: Option[Foo])
        }

        case class IntObj(intValue: Int)
        case class Bar(foo2: Foo => String)
        case class Queries(
          foo: Foo.Wrapper => String,
          foos: List[Foo] => String,
          fooOpt: Foo.WrapperOpt => Option[String],
          fooUnwrapped: Foo => String,
          bar: Bar
        )

        implicit val intObjAb: ArgBuilder[IntObj]           = ArgBuilder.gen
        implicit val fooStringAb: ArgBuilder[Foo.FooString] = ArgBuilder.gen
        implicit val fooIntAb: ArgBuilder[Foo.FooInt]       = ArgBuilder.gen
        implicit val fooAb: ArgBuilder[Foo]                 = ArgBuilder.gen
        implicit val barSchema: Schema[Any, Bar]            = Schema.gen
        implicit val schema: Schema[Any, Queries]           = Schema.gen

        val api: GraphQL[Any] = graphQL(
          RootResolver(
            Queries(
              _.fooInput.toString,
              _.map(_.toString).mkString(","),
              _.fooInput.map(_.toString),
              _.toString,
              Bar(_.toString)
            )
          )
        )

        def argumentsQuery(
          arg1: ObjectValue,
          arg2: ObjectValue,
          arg3: ObjectValue,
          arg4: ObjectValue,
          arg5: ObjectValue
        ) =
          s"""
             |{
             |  foo(fooInput: ${arg1.toInputString})
             |
             |  foos(value: [${arg2.toInputString}])
             |
             |  fooOpt(fooInput: null)
             |
             |  fooOptSome: fooOpt(fooInput: ${arg3.toInputString})
             |
             |  fooUnwrapped(value: ${arg4.toInputString})
             |
             |  bar {
             |    foo2(value: ${arg5.toInputString} )
             |  }
             |}
             |""".stripMargin

        val variablesQuery =
          """
            |query Foo($args1: FooInput!, $args2: [FooInput!]!, $args3: FooInput!, $args4: FooInput!, $args5: FooInput!) {
            |  foo(fooInput: $args1)
            |
            |  foos(value: $args2)
            |
            |  fooOpt(fooInput: $args3)
            |
            |  fooUnwrapped(value: $args4)
            |
            |  bar {
            |    foo2(value: $args5)
            |  }
            |}
            |""".stripMargin

        val validInputs = List(
          Map("fooString" -> StringValue("hello")),
          Map("fooInt"    -> ObjectValue(Map("intValue" -> IntValue(42))))
        ).map(ObjectValue(_))

        val invalidInputs = List(
          Map.empty[String, InputValue],
          Map("fooString" -> NullValue),
          Map("fooString" -> StringValue("foo"), "fooInt" -> NullValue),
          Map("fooString" -> StringValue("foo"), "fooInt" -> ObjectValue(Map("intValue" -> IntValue(42))))
        ).map(ObjectValue(_))

        val validVariablesCases = validInputs.map { arg =>
          Map(
            "args1" -> arg,
            "args2" -> InputValue.ListValue(List(arg)),
            "args3" -> arg,
            "args4" -> arg,
            "args5" -> arg
          )
        }

        List(
          test("valid field arguments") {
            val cases = validInputs.map(v => argumentsQuery(v, v, v, v, v))
            ZIO.foldLeft(cases)(assertCompletes) { case (acc, query) =>
              api.interpreter
                .flatMap(_.execute(query))
                .map(resp => acc && assertTrue(resp.errors.isEmpty))
            }
          },
          test("valid variables") {
            ZIO.foldLeft(validVariablesCases)(assertCompletes) { case (acc, variables) =>
              api.interpreter
                .flatMap(_.execute(variablesQuery, variables = variables))
                .map(resp => acc && assertTrue(resp.errors.isEmpty))
            }
          },
          test("invalid field arguments") {
            val cases = for {
              invalid <- invalidInputs
              valid    = validInputs.head
              _case   <- List(
                           argumentsQuery(invalid, valid, valid, valid, valid),
                           argumentsQuery(valid, invalid, valid, valid, valid),
                           argumentsQuery(valid, valid, invalid, valid, valid),
                           argumentsQuery(valid, valid, valid, invalid, valid),
                           argumentsQuery(valid, valid, valid, valid, invalid)
                         )
            } yield _case

            ZIO.foldLeft(cases)(assertCompletes) { case (acc, query) =>
              api.interpreter
                .flatMap(_.execute(query))
                .map(resp =>
                  acc && assertTrue(
                    resp.errors.nonEmpty && resp.errors.forall {
                      case ValidationError(msg, _, _, _) => msg.contains("is not a valid OneOf Input Object")
                      case _                             => false
                    }
                  )
                )
            }
          },
          test("unknown field nested in a oneOf input inside a list argument") {
            val query = gqldoc("""query { foos(value: [{ fooInt: { bogus: 42 } }]) }""")
            api.interpreter
              .flatMap(_.execute(query))
              .map(resp =>
                assertTrue(
                  resp.errors.collectFirst { case e: ValidationError => e.msg }
                    .exists(_.contains("Input field 'bogus' is not defined on type 'IntObjInput'."))
                )
              )
          },
          test("missing required field nested in a oneOf input inside a list argument") {
            val query = gqldoc("""query { foos(value: [{ fooInt: {} }]) }""")
            api.interpreter
              .flatMap(_.execute(query))
              .map(resp =>
                assertTrue(
                  resp.errors.collectFirst { case e: ValidationError => e.msg }
                    .exists(_.contains("Field intValue in Field fooInt in List item in"))
                )
              )
          },
          test("invalid variables") {
            val cases = for {
              argName <- validVariablesCases.head.keys
              invalid <- invalidInputs
            } yield validVariablesCases.head.updated(argName, invalid)

            ZIO.foldLeft(cases)(assertCompletes) { case (acc, variables) =>
              api.interpreter
                .flatMap(_.execute(variablesQuery, variables = variables))
                .map { resp =>
                  acc && assertTrue(
                    // Variable value validation now happens at coercion/execution time, not validation time.
                    // Per spec note on "Values of Correct Type": variable values are checked during coercion.
                    resp.errors.nonEmpty && resp.errors.forall {
                      case ValidationError(msg, _, _, _)   =>
                        msg.endsWith("is not a valid OneOf Input Object")
                      case ExecutionError(msg, _, _, _, _) =>
                        msg == "Can't build an instance of 'String' from 'null'" ||
                        msg == "Exactly one key must be specified for oneOf inputs"
                      case _                               => false
                    }
                  )
                }
            }
          },
          suite("nullable variables")(
            test("required") {
              val query =
                """
                  |query Foo($args1: FooInput){
                  |  foo(fooInput: $args1)
                  |}
                  |""".stripMargin

              api.interpreter
                .flatMap(_.execute(query, variables = Map("args1" -> validInputs.head)))
                .map(resp =>
                  assertTrue(
                    resp.errors.nonEmpty,
                    resp.errors.forall {
                      case ValidationError(
                            "Variable 'args1' usage is not allowed because it is nullable and doesn't have a default value.",
                            _,
                            _,
                            _
                          ) =>
                        true
                      case _ => false
                    }
                  )
                )
            },
            test("null") {
              val query =
                """
                  |query Foo($args1: FooInput){
                  |  fooOpt(fooInput: $args1)
                  |}
                  |""".stripMargin

              api.interpreter
                .flatMap(_.execute(query, variables = Map("args1" -> NullValue)))
                .map(resp =>
                  assertTrue(
                    resp.errors.isEmpty,
                    resp.data == ResponseValue.ObjectValue(List(("fooOpt", NullValue)))
                  )
                )
            },
            test("value") {
              val query =
                """
                  |query Foo($args1: FooInput){
                  |  fooOpt(fooInput: $args1)
                  |}
                  |""".stripMargin

              api.interpreter
                .flatMap(_.execute(query, variables = Map("args1" -> validInputs.head)))
                .map(resp =>
                  assertTrue(
                    resp.errors.isEmpty,
                    resp.data == ResponseValue.ObjectValue(List(("fooOpt", StringValue("FooString(hello)"))))
                  )
                )
            }
          ),
          test("schema is valid") {
            api.validateRootSchema.map(_ => assertCompletes)
          }
        )
      }
    )
}
