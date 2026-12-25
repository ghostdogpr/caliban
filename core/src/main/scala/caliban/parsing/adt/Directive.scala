package caliban.parsing.adt

import caliban.{ InputValue, Value }

case class Directive(
  name: String,
  arguments: Map[String, InputValue] = Map.empty,
  index: Int = 0,
  isIntrospectable: Boolean = true
)

object Directives {

  final val Defer               = "defer"
  final val DeprecatedDirective = "deprecated"
  final val LazyDirective       = "lazy"
  final val NewtypeDirective    = "newtype"
  final val OneOf               = "oneOf"
  final val Stream              = "stream"

  final val DefaultDeprecationReason = "No longer supported"

  def isDeprecated(directives: List[Directive]): Boolean =
    directives.exists(_.name == DeprecatedDirective)

  def deprecationReason(directives: List[Directive]): Option[String] =
    directives.collectFirst {
      case d if d.name == DeprecatedDirective =>
        d.arguments.get("reason") match {
          case Some(Value.StringValue(value)) => Some(value)
          case None                           => Some(DefaultDeprecationReason)
          case _                              => None
        }
    }.flatten

  private[caliban] def deprecation(isDeprecated: Boolean, reason: Option[String]): List[Directive] =
    if (isDeprecated) List(Directive(DeprecatedDirective, reason.map("reason" -> Value.StringValue(_)).toMap)) else Nil

  def isNewType(directives: List[Directive]): Boolean =
    directives.exists(_.name == NewtypeDirective)

  def newTypeName(directives: List[Directive]): Option[String] =
    directives.collectFirst {
      case d if d.name == NewtypeDirective => d.arguments.get("name").collect { case Value.StringValue(name) => name }
    }.flatten

  def isOneOf(directives: List[Directive]): Boolean =
    directives.exists(_.name == OneOf)

}
