package caliban.validation

import caliban.CalibanError.ValidationError
import caliban._
import caliban.TestUtils._
import caliban.TestUtils.InvalidSchemas._
import caliban.introspection.adt._
import caliban.schema.Annotations.{ GQLDefault, GQLOneOfInput }
import caliban.schema.{ ArgBuilder, RootType, Schema, Types }
import caliban.schema.Schema.auto._
import caliban.schema.ArgBuilder.auto._
import caliban.{ GraphQL, RootResolver }
import zio.{ IO, ZIO }
import zio.test.Assertion._
import zio.test._

object ValidationSchemaSpec extends ZIOSpecDefault {

  def check(gql: GraphQL[Any], expectedMessage: String): IO[ValidationError, TestResult] =
    gql.interpreter.exit.map(assert(_)(fails[ValidationError](hasField("msg", _.msg, equalTo(expectedMessage)))))

  def checkTypeError(t: __Type, expectedMessage: String): IO[ValidationError, TestResult] =
    ZIO
      .fromEither(SchemaValidator.validateType(t))
      .exit
      .map(assert(_)(fails(hasField("msg", _.msg, equalTo(expectedMessage)))))

  override def spec =
    suite("ValidationSchemaSpec")(
      suite("Enum")(
        test("non-empty enum is ok") {
          val res = SchemaValidator.validateType(
            Types.makeEnum(
              name = Some("nonEmptyEnum"),
              description = None,
              values = List(__EnumValue("A", None, false, None, None)),
              origin = None
            )
          )
          assert(res)(isRight)
        },
        test("must be non-empty") {
          checkTypeError(
            Types.makeEnum(
              name = Some("EmptyEnum"),
              description = None,
              values = Nil,
              origin = None,
              directives = None
            ),
            "Enum EmptyEnum doesn't contain any values"
          )
        }
      ),
      suite("Union")(
        test("union containing object types is ok") {
          val res = SchemaValidator.validateType(
            Types.makeUnion(
              name = Some("GoodUnion"),
              description = None,
              subTypes = List(__Type(kind = __TypeKind.OBJECT))
            )
          )
          assert(res)(isRight)
        },
        test("must be non-empty") {
          val expectedMessage = "Union EmptyUnion doesn't contain any type."
          checkTypeError(
            Types.makeUnion(
              name = Some("EmptyUnion"),
              description = None,
              subTypes = Nil
            ),
            expectedMessage
          )
        }
      ),
      suite("Directives")(
        test("name on a type can't start with '__'") {
          check(
            graphQL(resolverWrongDirectiveName),
            "Directive '@__name' on 'TestWrongDirectiveName' can't start with '__'"
          )
        },
        test("name on a field type can't start with '__'") {
          check(
            graphQL(resolverWrongFieldDirectiveName),
            "Directive '@__name' on 'TestWrongFieldDirectiveName.field' can't start with '__'"
          )
        },
        test("name on a inputValue on a type can't start with '__'") {
          check(
            graphQL(resolverWrongInputFieldDirectiveName),
            "Directive '@__name' on 'WrongDirectiveNameInput.inputValue' can't start with '__'"
          )
        },
        test("name on a inputValue on a field type can't start with '__'") {
          check(
            graphQL(resolverWrongFieldArgDirectiveName),
            "Directive '@__name' on 'TestWrongFieldArgDirectiveName.field(inputValue:)' can't start with '__'"
          )
        },
        test("argument name can't start with '__'") {
          check(
            graphQL(resolverWrongArgumentDirectiveName),
            "Argument '__name' of Directive '@name' on 'TestWrongArgumentDirectiveName.field' can't start with '__'"
          )
        }
      ),
      suite("InputObjects")(
        test("must define one or more fields") {
          checkTypeError(
            Types.makeInputObject(
              name = Some("EmptyInputObject"),
              description = None,
              fields = Nil
            ),
            "InputObject 'EmptyInputObject' does not have fields"
          )
        },
        test("no two input fields may share the same name") {
          checkTypeError(
            Types.makeInputObject(
              name = Some("DuplicateNamesInputObject"),
              description = None,
              fields = List.fill(2)(
                __InputValue("A", None, `type` = () => Types.string, None)
              )
            ),
            "InputObject 'DuplicateNamesInputObject' has repeated fields: A"
          )
        },
        test("name can't start with '__'") {
          check(
            graphQL(resolverWrongMutationUnderscore),
            "Input field 'DoubleUnderscoreArgInput.__name' can't start with '__'"
          )
        },
        test("should only contain types for which IsInputType(type) is true") {
          check(
            graphQL(resolverWrongMutationUnion),
            "UnionInput of Input field 'UnionArgInput.union' is of kind UNION, must be an InputType"
          )
        },
        test("must not reference itself through an unbroken chain of non-null fields") {
          case class Next(next: Next)
          case class Queries(next: Next => String)

          implicit lazy val ab: ArgBuilder[Next]          = ArgBuilder.gen
          implicit lazy val nextSchema: Schema[Any, Next] = Schema.gen
          implicit val schema: Schema[Any, Queries]       = Schema.gen

          check(
            graphQL(RootResolver(Queries(_.toString))),
            "InputObject 'NextInput' has an unbreakable cycle and cannot have a finite value"
          )
        }
      ), {
        import InvalidSchemas.Interface._
        suite("Interface")(
          test("must define one or more fields") {
            check(
              graphQL(resolverEmptyInterface),
              "Interface 'InterfaceEmpty' does not have fields"
            )
          },
          test("must include every field and transitive interface of the interfaces it implements, but not itself") {
            val interfaceC                    = Types.makeInterface(Some("InterfaceC"), None, () => Object.makeFields("a"), Nil)
            lazy val selfImplementing: __Type = interfaceC.copy(interfaces = () => Some(List(selfImplementing)))
            val interfaceAB                   = Object.interfaceA.copy(interfaces = () => Some(List(Object.interfaceB)))
            for {
              missingField     <- checkTypeError(
                                    interfaceC.copy(interfaces = () => Some(List(Object.interfaceA, Object.interfaceB))),
                                    "Interface 'InterfaceC' is missing field(s): b"
                                  )
              self             <- checkTypeError(selfImplementing, "Interface 'InterfaceC' must not implement itself")
              missingInterface <- checkTypeError(
                                    interfaceC.copy(interfaces = () => Some(List(interfaceAB))),
                                    "Interface 'InterfaceC' must also implement InterfaceB"
                                  )
            } yield missingField && self && missingInterface
          },
          test("field names must be unique") {
            checkTypeError(
              Types.makeInterface(
                name = Some("DuplicateNamesInterface"),
                description = None,
                fields = () =>
                  List(
                    __Field("A", None, _ => Nil, `type` = () => __Type(__TypeKind.SCALAR)),
                    __Field("A", None, _ => Nil, `type` = () => __Type(__TypeKind.SCALAR))
                  ),
                subTypes = Nil
              ),
              "Interface 'DuplicateNamesInterface' has repeated fields: A"
            )
          },
          test("field name can't start with '__'") {
            check(
              graphQL(resolverInterfaceWrongFieldName),
              "Field 'InterfaceWrongFieldName.__name' can't start with '__'"
            )
          },
          test("field can't be input type") {
            checkTypeError(
              Types.makeInterface(
                name = Some("InputTypeFieldInterface"),
                description = None,
                fields = () =>
                  List(
                    __Field(
                      "InputField",
                      None,
                      _ => Nil,
                      `type` = () => __Type(name = Some("InputType"), kind = __TypeKind.INPUT_OBJECT)
                    )
                  ),
                subTypes = Nil
              ),
              "InputType of Field 'InputTypeFieldInterface.InputField' is of kind INPUT_OBJECT, must be an OutputType"
            )
          },
          test("field argument name can't start with '__'") {
            check(
              graphQL(resolverInterfaceWrongArgumentName),
              "Argument 'InterfaceWrongArgumentName.x(__name:)' can't start with '__'"
            )
          },
          test("field argument can't be output type") {
            check(
              graphQL(resolverInterfaceWrongArgumentInputType),
              "UnionInput of Input field 'UnionArgInput.union' is of kind UNION, must be an InputType"
            )
          },
          test("clashing input and object types") {
            check(
              graphQL(resolverClashingObjects),
              "Type 'ClashingObjectInput' is defined multiple times (INPUT_OBJECT in caliban.TestUtils.InvalidSchemas.Interface.ClashingObject, OBJECT in caliban.TestUtils.InvalidSchemas.Interface.ClashingObjectInput)."
            )
          },
          test("clashing names from different packages") {
            check(
              graphQL(resolverClashingNames),
              "Type 'C' is defined multiple times (OBJECT in caliban.TestUtils.InvalidSchemas.Interface.A.C, OBJECT in caliban.TestUtils.InvalidSchemas.Interface.B.C)."
            )
          },
          test("missing root query") {
            check(
              graphQL(RootResolver[Unit, Unit, Unit](None, None, None)),
              "The query root operation is missing."
            )
          }
        )
      }, {
        import Object._
        suite("Object")(
          test("must define one or more fields") {
            check(
              graphQL(resolverEmpty),
              "Object 'EmptyObject' does not have fields"
            )
          },
          test("field name can't start with '__'") {
            check(
              graphQL(resolverWrongFieldName),
              "Field 'ObjectWrongFieldName.__name' can't start with '__'"
            )
          },
          test("field argument name can't start with '__'") {
            check(
              graphQL(resolverWrongArgumentName),
              "Argument 'ObjectWrongArgumentName.x(__name:)' can't start with '__'"
            )
          },
          test("field argument can't be output type") {
            check(
              graphQL(resolverWrongArgumentInputType),
              "UnionInput of Input field 'UnionArgInput.union' is of kind UNION, must be an InputType"
            )
          },
          test("may declare that it implements one or more unique interfaces") {
            graphQL(resolverTwoInterfaces).interpreter.exit.map(assert(_)(succeeds(anything)))
          },
          test("must include a field of the same name for every field defined in an interface") {
            ZIO
              .collectAll(
                List(
                  checkTypeError(objectWithFields("a"), "Object 'FieldsA' is missing field(s): b"),
                  checkTypeError(objectWithFields("b"), "Object 'FieldsB' is missing field(s): a"),
                  checkTypeError(objectWithFields("c"), "Object 'FieldsC' is missing field(s): a, b"),
                  checkTypeError(objectWithFields("a", "c"), "Object 'FieldsAC' is missing field(s): b")
                )
              )
              .map(_.reduce(_ && _))
          },
          test("field type when equal to interface field type is a valid sub-type") {
            graphQL(resolverTwoInterfaces).interpreter.exit.map(assert(_)(succeeds(anything)))
          },
          test("field type in the possible types of an interface or union is a valid sub-type") {
            for {
              a <- graphQL(resolverUnionSubtype).interpreter.exit.map(assert(_)(succeeds(anything)))
              b <- graphQL(resolverFieldObject).interpreter.exit.map(assert(_)(succeeds(anything)))
            } yield a && b
          },
          test("field type with the same name but not equal to or a subtype of an interface field is invalid") {
            checkTypeError(
              objectWrongInterfaceFieldType,
              "Field 'ObjectWrongInterfaceFieldType.a' is an invalid subtype"
            )
          },
          test("field type that is a valid list item subtype is valid") {
            val strings = Types.string.list
            val parent  =
              Types.makeInterface(Some("Parent"), None, () => List(Types.makeField("a", None, Nil, () => strings)), Nil)
            val child   = Types
              .makeInterface(
                Some("Child"),
                None,
                () => List(Types.makeField("a", None, Nil, () => strings.nonNull)),
                Nil
              )
              .copy(interfaces = () => Some(List(parent)))
            val both    = Types.makeObject(
              Some("Both"),
              None,
              List(Types.makeField("a", None, Nil, () => strings)),
              Nil,
              interfaces = () => Some(List(parent, child))
            )
            for {
              a <- graphQL(resolverListUnionSubtype).interpreter.exit.map(assert(_)(succeeds(anything)))
              b <- graphQL(resolverListInterfaceSubtype).interpreter.exit.map(assert(_)(succeeds(anything)))
            } yield a && b && assert(SchemaValidator.validateType(child))(isRight) &&
              assert(SchemaValidator.validateType(both))(isLeft)
          },
          test("field type that is an invalid list item subtype is invalid") {
            checkTypeError(
              objectWrongListItemSubtype,
              "Field 'ObjectWrongListItemSubtype.a' is an invalid list item subtype"
            )
          },
          test("field type that is a Non-Null variant of a valid interface field type is valid") {
            graphQL(resolverNonNullableSubtype).interpreter.exit.map(assert(_)(succeeds(anything)))
          },
          test(
            "non-null object field is a valid sub-type of a non-null interface field that the object's type implements"
          ) {
            // Covariantly narrowed sub-type: interface field `species: Species!` and object field `species: Mammalia!`
            // where Mammalia implements Species. See https://spec.graphql.org/October2021/#IsValidImplementationFieldType()
            assert(SchemaValidator.validateType(narrowedMammalObject))(isRight)
          },
          test("subtype check terminates when the implementer's interfaces() graph is cyclic") {
            // Defensive: a malformed schema where two interfaces list each other should not hang validation.
            lazy val cycleA: __Type        =
              Types.makeInterface(Some("CycleA"), None, () => Nil, Nil).copy(interfaces = () => Some(List(cycleB)))
            lazy val cycleB: __Type        =
              Types.makeInterface(Some("CycleB"), None, () => Nil, Nil).copy(interfaces = () => Some(List(cycleA)))
            val unrelatedInterface: __Type = Types.makeInterface(
              Some("Unrelated"),
              None,
              () => List(__Field("f", None, _ => Nil, () => Types.makeInterface(Some("Other"), None, () => Nil, Nil))),
              Nil
            )
            val cyclicObject: __Type       = __Type(
              kind = __TypeKind.OBJECT,
              name = Some("CyclicObject"),
              interfaces = () => Some(List(unrelatedInterface)),
              fields = _ =>
                Some(
                  List(
                    __Field(
                      "f",
                      None,
                      _ => Nil,
                      () =>
                        __Type(
                          kind = __TypeKind.OBJECT,
                          name = Some("Impl"),
                          interfaces = () => Some(List(cycleA)),
                          fields = _ => Some(Nil)
                        )
                    )
                  )
                )
            )
            assert(SchemaValidator.validateType(cyclicObject))(isLeft)
          },
          test("fields including arguments of the same name and type defined in an interface are valid") {
            for {
              same    <- graphQL(resolverFieldWithArg).interpreter.exit
              renamed <- graphQL(resolverRenamedArg).interpreter.exit
            } yield assert(same)(succeeds(anything)) && assert(renamed)(succeeds(anything))
          },
          test("fields with additional nullable args are valid") {
            assert(SchemaValidator.validateType(nullableExtraArgsObject))(isRight)
          },
          test("fields with additional non-nullable args or without an interface arg of the same type are invalid") {
            def withArgs(args: __InputValue*) =
              nullableExtraArgsObject.copy(fields =
                _ => Some(List(__Field("fieldWithArg", None, _ => args.toList, () => Types.string)))
              )
            val missingArg                    =
              "Field 'NullableExtraArgsObject.fieldWithArg' must declare argument(s) 'arg' of the interface field"
            for {
              extra   <-
                checkTypeError(
                  nonNullableExtraArgsObject,
                  "Field 'NonNullableExtraArgsObject.fieldWithArg' with extra non-nullable arg(s) 'extraArg' is invalid"
                )
              missing <- checkTypeError(withArgs(), missingArg)
              changed <- checkTypeError(withArgs(__InputValue("arg", None, () => Types.int, None)), missingArg)
            } yield extra && missing && changed
          },
          test("wrong type name is invalid") {
            check(
              graphQL(resolverBadTypeName),
              "Type 'Foo { str: String }\ntype Bar' is not a valid name."
            )
          },
          test("wrong field name is invalid") {
            check(
              graphQL(resolverBadFieldName),
              "Field 'WrongFieldName.bool: Boolean\n  num' is not a valid name."
            )
          },
          test("query root type not an object") {
            check(
              graphQL(resolverQueryNoObject),
              "The query root operation is not an object type."
            )
          },
          test("subscription root type not an object") {
            val rootType = RootType(objectWithFields("a", "b"), None, Some(Types.string))
            assertTrue(
              SchemaValidator.validateRootType(rootType).left.map(_.msg) ==
                Left("The subscription root operation is not an object type.")
            )
          },
          test("input field is deprecated and non null with no default value") {
            check(
              graphQL(resolverQueryInputDeprecated),
              "Argument 'QueryInputDeprecated.test(a:)' has no default value, is non-null and deprecated."
            )
          }
        )
      },
      suite("OneOf input objects")(
        test("must have at least one input field") {
          @GQLOneOfInput
          sealed trait Foo
          case object ArgA extends Foo
          case class Queries(foo: Foo => String)

          implicit val ab: ArgBuilder[Foo]          = ArgBuilder.gen
          implicit val schema: Schema[Any, Queries] = Schema.gen

          check(
            graphQL(RootResolver(Queries(_.toString))),
            "OneOf InputObject 'FooInput' does not have fields"
          )
        },
        test("case classes extending OneOf sealed traits must have a single argument") {
          @GQLOneOfInput
          sealed trait Foo
          case class ArgA(foo: String, bar: String) extends Foo
          case class ArgB(baz: String)              extends Foo
          case class Queries(foo: Foo => String)

          implicit val ab: ArgBuilder[Foo]          = ArgBuilder.gen
          implicit val schema: Schema[Any, Queries] = Schema.gen

          check(
            graphQL(RootResolver(Queries(_.toString))),
            "OneOf InputObject 'FooInput' is extended by a case class with multiple arguments: caliban.validation.ValidationSchemaSpec.spec.ArgA"
          )
        },
        test("cannot have default values") {
          @GQLOneOfInput
          sealed trait Foo
          case class ArgA(@GQLDefault("foo") foo: String) extends Foo
          case class ArgB(bar: String)                    extends Foo
          case class Queries(foo: Foo => String)

          implicit val ab: ArgBuilder[Foo]          = ArgBuilder.gen
          implicit val schema: Schema[Any, Queries] = Schema.gen

          check(
            graphQL(RootResolver(Queries(_.toString))),
            "OneOf Input field 'FooInput.foo' has a default value"
          )
        },
        test("must have unique field names") {
          @GQLOneOfInput
          sealed trait Foo
          case class ArgA(foo: Int)    extends Foo
          case class ArgB(foo: String) extends Foo
          case class Queries(foo: Foo => String)

          implicit val ab: ArgBuilder[Foo]          = ArgBuilder.gen
          implicit val schema: Schema[Any, Queries] = Schema.gen

          check(
            graphQL(RootResolver(Queries(_.toString))),
            "OneOf InputObject 'FooInput' has repeated fields: foo"
          )
        }
      )
    )
}
