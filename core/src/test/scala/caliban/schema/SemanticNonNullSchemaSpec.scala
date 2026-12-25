package caliban.schema

import caliban.introspection.adt.__TypeKind
import caliban.schema.Annotations._
import zio._
import zio.test._

object SemanticNonNullSchema extends SchemaDerivation[Any] {
  override def config = DerivationConfig(enableSemanticNonNull = true)
}

object SemanticNonNullSchemaSpec extends ZIOSpecDefault {
  override def spec =
    suite("SemanticNonNullSchemaSpec")(
      test("effectful field as semanticNonNull") {
        checkField(effectfulFieldObjectSchema, 0, semanticNonNull = true, __TypeKind.SCALAR)
      },
      test("effectful field as non-nullable") {
        checkField(effectfulFieldObjectSchema, 1, semanticNonNull = false, __TypeKind.NON_NULL)
      },
      test("nullable effectful field") {
        checkField(nullableEffectfulFieldObjectSchema, 0, semanticNonNull = false, __TypeKind.SCALAR)
      },
      test("nullable effectful field as non-nullable") {
        checkField(nullableEffectfulFieldObjectSchema, 1, semanticNonNull = false, __TypeKind.NON_NULL)
      },
      test("infallible effectful field") {
        checkField(infallibleEffectfulFieldSchema, 0, semanticNonNull = false, __TypeKind.NON_NULL)
      },
      test("infallible effectful field as nullable") {
        checkField(infallibleEffectfulFieldSchema, 1, semanticNonNull = false, __TypeKind.SCALAR)
      }
    )

  private def checkField(schema: Schema[Any, ?], index: Int, semanticNonNull: Boolean, kind: __TypeKind) = {
    val field = schema.toType_().allFields.lift(index)
    assertTrue(
      field.map(_._type.kind).contains(kind),
      field.flatMap(_.directives) == (if (semanticNonNull) Some(List(SchemaUtils.SemanticNonNull)) else None)
    )
  }

  case class EffectfulFieldObject(q: Task[Int], @GQLNonNullable qAnnotated: Task[Int])
  case class NullableEffectfulFieldObject(q: Task[Option[String]], @GQLNonNullable qAnnotated: Task[Option[String]])
  case class InfallibleFieldObject(q: UIO[Int], @GQLNullable qAnnotated: UIO[Int])

  implicit val effectfulFieldObjectSchema: Schema[Any, EffectfulFieldObject]                 =
    SemanticNonNullSchema.gen[Any, EffectfulFieldObject]
  implicit val nullableEffectfulFieldObjectSchema: Schema[Any, NullableEffectfulFieldObject] =
    SemanticNonNullSchema.gen[Any, NullableEffectfulFieldObject]
  implicit val infallibleEffectfulFieldSchema: Schema[Any, InfallibleFieldObject]            =
    SemanticNonNullSchema.gen[Any, InfallibleFieldObject]
}
