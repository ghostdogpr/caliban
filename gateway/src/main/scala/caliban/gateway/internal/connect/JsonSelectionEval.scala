package caliban.gateway.internal.connect

import caliban.ResponseValue.{ ListValue, ObjectValue, StreamValue }
import caliban.Value._
import caliban.gateway.internal.connect.JsonSelection.LitExpr._
import caliban.gateway.internal.connect.JsonSelection._
import caliban.{ PathValue, ResponseValue }

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer

/**
 * A problem found while applying a mapping, such as a missing property. The gateway reports these to logs and hooks,
 * never to clients. `path` locates the value that was being read, from the input or from a variable such as `$args`.
 */
private[gateway] final case class ApplyError(message: String, path: List[PathValue])

private[gateway] object JsonSelectionEval {

  /**
   * Applies a mapping to `input`. `vars` holds the connect variables that the mapping may read, such as `$args`. The
   * result is `None` when the mapping produces no value at all, which differs from `null`.
   */
  def apply(
    selection: JsonSelection,
    vars: Map[Namespace, ResponseValue],
    input: ResponseValue
  ): (Option[ResponseValue], List[ApplyError]) = {
    val evaluation = new Evaluation
    val scope      = Scope(input, Nil, vars, Map.empty)
    val result     = selection match {
      case sub: SubSelection => Some(evaluation.selection(sub, input, scope, Nil))
      case expr: LitExpr     => evaluation.expr(expr, input, scope, Nil)
    }
    (result, evaluation.errors)
  }

  /**
   * What a mapping can see besides the value it applies to. `$` is the value of the innermost enclosing selection,
   * `vars` holds the connect variables, and `locals` the variables that `->as` binds. Paths are kept in reverse.
   */
  final case class Scope(
    dollar: ResponseValue,
    dollarPath: List[PathValue],
    vars: Map[Namespace, ResponseValue],
    locals: Map[String, ResponseValue]
  )

  /** One evaluation, which collects errors as it goes. */
  final class Evaluation {
    private val collected = ArrayBuffer.empty[ApplyError]

    /** Identical errors are reported once, as a method that runs per element can repeat the same error. */
    def errors: List[ApplyError] = collected.distinct.toList

    def report(message: String, reversedPath: List[PathValue]): Unit =
      collected += ApplyError(message, reversedPath.reverse)

    def fail(message: String, reversedPath: List[PathValue]): None.type = {
      report(message, reversedPath)
      None
    }

    /**
     * Applies a selection the way a selection after a path does: over each element of an array, and otherwise with `$`
     * bound to the value. A primitive that yields no fields stays as it is.
     */
    def selection(sub: SubSelection, data: ResponseValue, scope: Scope, path: List[PathValue]): ResponseValue =
      data match {
        case ListValue(values) =>
          mapElements(values, path)((element, elementPath) => Some(selection(sub, element, scope, elementPath)))
        case _                 =>
          val output = fields(sub, data, scope.copy(dollar = data, dollarPath = path), path)
          (output, data) match {
            case (ObjectValue(Nil), _: ObjectValue) => output
            case (ObjectValue(Nil), _)              => data
            case _                                  => output
          }
      }

    /**
     * Applies a selection to `data` without rebinding `$`. A path that names no output gives its own value, or an
     * empty object when it has none.
     */
    def fields(sub: SubSelection, data: ResponseValue, scope: Scope, path: List[PathValue]): ResponseValue =
      sub match {
        case SubSelection.Anonymous(selected) =>
          pathSelection(selected, data, scope, path).getOrElse(ObjectValue.empty)
        case SubSelection.Named(selections)   =>
          val output = new Output(path)
          selections.foreach {
            case NamedSelection.Key(name, optional, selected) =>
              keyPath(name, optional, Nil, selected, scope).foreach(output.addField(name, _))
            case NamedSelection.Field(name, value)            => expr(value, data, scope, path).foreach(output.addField(name, _))
            case NamedSelection.Group(name, selected)         => output.addField(name, selection(selected, data, scope, path))
            case NamedSelection.Fragment(spread)              =>
              // A spread without a value adds nothing. Its path has reported why, unless a `?` asked for quiet.
              pathSelection(spread, data, scope, path) match {
                case Some(ObjectValue(fields)) => fields.foreach { case (name, value) => output.addField(name, value) }
                case Some(NullValue)           => output.nullify()
                case Some(other)               => report(s"Cannot spread a ${typeName(other)}", path)
                case None                      => ()
              }
          }
          output.result
      }

    /**
     * The fields of a list of named selections, merged as if `merge` combined the outputs one at a time. Fields are
     * kept by key, so `merge` runs only when a key repeats, which keeps a selection of many fields linear. Spreading
     * null makes the whole result null, as merging with null would.
     */
    private final class Output(path: List[PathValue]) {
      private val byKey  = mutable.LinkedHashMap.empty[String, ResponseValue]
      private var isNull = false

      def addField(name: String, value: ResponseValue): Unit =
        if (!isNull) byKey.update(name, byKey.get(name).fold(value)(merge(_, value, path)))

      def nullify(): Unit = isNull = true

      def result: ResponseValue = if (isNull) NullValue else ObjectValue(byKey.toList)
    }

    def expr(expression: LitExpr, data: ResponseValue, scope: Scope, path: List[PathValue]): Option[ResponseValue] =
      expression match {
        case LitString(value)            => Some(StringValue(value))
        case LitInt(value)               => Some(intValue(value))
        case LitFloat(value)             => Some(FloatValue(value))
        case LitBoolean(value)           => Some(BooleanValue(value))
        case LitNull                     => Some(NullValue)
        case LitArray(values)            =>
          Some(ListValue(values.map(expr(_, data, scope, path).getOrElse(NullValue))))
        case LitObject(selected)         => Some(fields(selected, data, scope, path))
        case LitOpChain(op, first, rest) => chain(op, first :: rest, data, scope, path)
        case selectedPath: PathSelection => pathSelection(selectedPath, data, scope, path)
      }

    /**
     * `??` returns the first operand that is neither null nor missing, and `?!` the first that is not missing. Once an
     * operand succeeds, the errors of the operands before it are dropped, because producing nothing is what the
     * fallback is for. A `??` chain that ends with null returns null without errors.
     */
    private def chain(
      op: LitOp,
      operands: List[Operand],
      data: ResponseValue,
      scope: Scope,
      path: List[PathValue]
    ): Option[ResponseValue] = {
      val start                                                                       = collected.length
      def dropFrom(end: Int): Unit                                                    = collected.remove(start, end - start)
      def loop(remaining: List[Operand], lastWasNull: Boolean): Option[ResponseValue] =
        remaining match {
          case Nil             =>
            if (lastWasNull) {
              dropFrom(collected.length)
              Some(NullValue)
            } else None
          case operand :: tail =>
            val before = collected.length
            expr(operand, data, scope, path) match {
              case None                                             => loop(tail, lastWasNull = false)
              case Some(NullValue) if op == LitOp.NullishCoalescing => loop(tail, lastWasNull = true)
              case value                                            =>
                dropFrom(before)
                value
            }
        }
      loop(operands, lastWasNull = false)
    }

    /** A key path reads from `$`; every other path starts from its own start value. */
    def pathSelection(
      selected: PathSelection,
      data: ResponseValue,
      scope: Scope,
      path: List[PathValue]
    ): Option[ResponseValue] = {
      def continue(value: ResponseValue, valuePath: List[PathValue]): Option[ResponseValue] =
        steps(value, selected.optional, selected.steps, selected.selection, scope, valuePath)

      def variable(value: Option[ResponseValue], name: String): Option[ResponseValue] =
        value match {
          case Some(value) => continue(value, List(PathValue.Key("$" + name)))
          case None        => fail(s"The variable $$$name has no value", path)
        }

      selected.start match {
        case PathStart.Key(name)      => keyPath(name, selected.optional, selected.steps, selected.selection, scope)
        case PathStart.Dollar         => continue(scope.dollar, scope.dollarPath)
        case PathStart.At             => continue(data, path)
        case PathStart.Var(namespace) => variable(scope.vars.get(namespace), namespace.name)
        // A local has no value when the value that its `->as` was given had none.
        case PathStart.Local(name)    => variable(scope.locals.get(name), name)
        case PathStart.Expr(e)        => expr(e, data, scope, path).flatMap(continue(_, path))
      }
    }

    /** Reads the property `name` of `$`, then applies the rest of the path. */
    private def keyPath(
      name: String,
      optional: Boolean,
      remaining: List[PathStep],
      selected: Option[SubSelection],
      scope: Scope
    ): Option[ResponseValue] =
      key(name, scope.dollar, scope.dollarPath, missingIsQuiet = optional)
        .flatMap(steps(_, optional, remaining, selected, scope, PathValue.Key(name) :: scope.dollarPath))

    /**
     * Applies what follows a path's start or a step to its `value`: an optional `?`, which turns null into no value,
     * then the remaining steps, then the selection, if any.
     */
    private def steps(
      value: ResponseValue,
      optional: Boolean,
      remaining: List[PathStep],
      selected: Option[SubSelection],
      scope: Scope,
      path: List[PathValue]
    ): Option[ResponseValue] =
      if (optional && value == NullValue) None
      else
        remaining match {
          case Nil                                               => Some(selected.fold(value)(selection(_, value, scope, path)))
          case PathStep.Key(name, keyOptional) :: rest           =>
            key(name, value, path, missingIsQuiet = keyOptional)
              .flatMap(steps(_, keyOptional, rest, selected, scope, PathValue.Key(name) :: path))
          case PathStep.Call(method, args, callOptional) :: rest =>
            JsonSelectionMethods(method, args, value, scope, path, this)
              .flatMap(steps(_, callOptional, rest, selected, scope, path))
          case PathStep.Bind(name, bound, bindOptional) :: rest  =>
            val local =
              bound.fold[Option[ResponseValue]](Some(value))(expr(_, value, scope, PathValue.Key("->as") :: path))
            val inner = local.fold(scope)(v => scope.copy(locals = scope.locals.updated(name, v)))
            steps(value, bindOptional, rest, selected, inner, path)
        }

    /**
     * Reads the property `name` of `value`. On an array, the property is read from each element. A missing property is
     * an error, unless a `?` follows it.
     */
    private def key(
      name: String,
      value: ResponseValue,
      path: List[PathValue],
      missingIsQuiet: Boolean
    ): Option[ResponseValue] =
      value match {
        case ListValue(values)   =>
          Some(
            mapElements(values, path)((element, elementPath) => key(name, element, elementPath, missingIsQuiet = false))
          )
        case fields: ObjectValue =>
          Option(fields.getOrNull(name)) match {
            case None if missingIsQuiet => None
            case None                   => fail(s"Missing property $name", PathValue.Key(name) :: path)
            case child                  => child
          }
        case other               =>
          fail(s"Cannot read property $name of a value of type ${typeName(other)}", PathValue.Key(name) :: path)
      }

    /** Applies `f` to each element with its index in the path. An array has no holes, so a missing result is null. */
    def mapElements(values: List[ResponseValue], path: List[PathValue])(
      f: (ResponseValue, List[PathValue]) => Option[ResponseValue]
    ): ResponseValue = {
      val mapped = List.newBuilder[ResponseValue]
      var index  = 0
      values.foreach { value =>
        mapped += f(value, PathValue.Index(index) :: path).getOrElse(NullValue)
        index += 1
      }
      ListValue(mapped.result())
    }

    /**
     * Merges two outputs for the same key. Objects merge key by key and arrays index by index; null on either side
     * wins; otherwise the newer value replaces the older one.
     */
    private def merge(older: ResponseValue, newer: ResponseValue, path: List[PathValue]): ResponseValue =
      (older, newer) match {
        case (ObjectValue(olderFields), ObjectValue(newerFields)) =>
          val newerByKey = newerFields.toMap
          val merged     = olderFields.map { case (k, v) => k -> newerByKey.get(k).fold(v)(merge(v, _, path)) }
          val olderKeys  = olderFields.iterator.map(_._1).toSet
          ObjectValue(merged ++ newerFields.filterNot { case (k, _) => olderKeys.contains(k) })
        case (ListValue(olderValues), ListValue(newerValues))     =>
          val common = olderValues.zip(newerValues).map { case (o, n) => merge(o, n, path) }
          ListValue(common ++ olderValues.drop(common.size) ++ newerValues.drop(common.size))
        case (NullValue, _) | (_, NullValue)                      => NullValue
        case _                                                    =>
          if (typeName(older) != typeName(newer))
            report(s"Merging replaced a value of type ${typeName(older)} with one of type ${typeName(newer)}", path)
          newer
      }
  }

  def intValue(value: BigInt): IntValue =
    if (value.isValidInt) IntValue(value.toInt)
    else if (value.isValidLong) IntValue(value.toLong)
    else IntValue(value)

  def typeName(value: ResponseValue): String =
    value match {
      case _: ObjectValue                => "object"
      case _: ListValue                  => "array"
      case _: StringValue | _: EnumValue => "string"
      case _: IntValue | _: FloatValue   => "number"
      case _: BooleanValue               => "boolean"
      case NullValue                     => "null"
      case _: StreamValue                => "stream"
    }
}
