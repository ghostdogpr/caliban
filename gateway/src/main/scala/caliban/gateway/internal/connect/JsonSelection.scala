package caliban.gateway.internal.connect

/**
 * A connect v0.4 mapping, as written in the `selection`, `body`, `path`, `queryParams`, `isSuccess` and `errors`
 * arguments of `@connect` and `@source`.
 */
private[gateway] sealed trait JsonSelection

private[gateway] object JsonSelection {

  /** Parses a mapping, or returns a message that says where and why it is invalid. */
  def parse(input: String): Either[String, JsonSelection] = JsonSelectionParser.parse(input)

  /** The body of `{ ... }`, which is also the form of a top-level selection such as `id name`. */
  sealed trait SubSelection extends JsonSelection
  object SubSelection {

    /** Named selections, whose outputs merge into one object. */
    final case class Named(selections: List[NamedSelection]) extends SubSelection

    /**
     * A single path that names no output, such as `$.a` in `x { $.a }`. The result is the path's value, so a path
     * like this cannot share its list with other items.
     */
    final case class Anonymous(path: PathSelection) extends SubSelection
  }

  sealed trait NamedSelection
  object NamedSelection {

    /** `name`, `name?` or `name { ... }` reads the property `name` of `$` into a field of the same name. */
    final case class Key(name: String, optional: Boolean, selection: Option[SubSelection]) extends NamedSelection

    /** `name: expr`. */
    final case class Field(name: String, value: LitExpr) extends NamedSelection

    /**
     * `name: { ... }` applies the selection to the current value, like the selection after a path does: it maps over
     * an array and rebinds `$`. An object literal elsewhere does neither.
     */
    final case class Group(name: String, selection: SubSelection) extends NamedSelection

    /**
     * `... path` merges the fields of the object that `path` yields into the enclosing object. A path that is not a
     * single key and ends with `{ ... }` is a spread as well, written without `...`.
     */
    final case class Fragment(path: PathSelection) extends NamedSelection
  }

  sealed trait LitExpr extends JsonSelection
  object LitExpr {

    /** Every expression except an operator chain, which is what `??` and `?!` combine. */
    sealed trait Operand extends LitExpr

    sealed trait LitPrimitive                    extends Operand
    final case class LitString(value: String)    extends LitPrimitive
    // `1` and `1.0` stay distinct, as in JSON, so outputs and arithmetic keep the number's type.
    final case class LitInt(value: BigInt)       extends LitPrimitive
    final case class LitFloat(value: BigDecimal) extends LitPrimitive
    final case class LitBoolean(value: Boolean)  extends LitPrimitive
    case object LitNull                          extends LitPrimitive

    final case class LitArray(values: List[LitExpr])    extends Operand
    final case class LitObject(selection: SubSelection) extends Operand

    /**
     * `a ?? b ?? c` or `a ?! b ?! c`. A chain uses a single operator, and grouping a chain inside another one takes
     * `$(...)`, which makes it a path operand.
     */
    final case class LitOpChain(op: LitOp, first: Operand, rest: ::[Operand]) extends LitExpr
  }

  sealed trait LitOp
  object LitOp {
    case object NullishCoalescing extends LitOp // `??`: skips null and missing values
    case object NoneCoalescing    extends LitOp // `?!`: skips missing values only
  }

  /** `start? step? step? ... { ... }`. `optional` records a `?` right after the start. */
  final case class PathSelection(
    start: PathStart,
    optional: Boolean,
    steps: List[PathStep],
    selection: Option[SubSelection]
  ) extends LitExpr.Operand

  sealed trait PathStart
  object PathStart {
    case object Dollar                         extends PathStart // `$`
    case object At                             extends PathStart // `@`
    final case class Var(namespace: Namespace) extends PathStart // `$args` and the other connect variables
    final case class Local(name: String)       extends PathStart // `$name`, bound by an earlier `->as($name)`
    final case class Key(name: String)         extends PathStart // `name` or `"quoted name"`

    /**
     * `$(expr)`. A literal followed by a path, such as `"abc"->slice(1)` (the grammar's LitPath), means the same as
     * `$("abc")->slice(1)` and is represented this way.
     */
    final case class Expr(value: LitExpr) extends PathStart
  }

  /** The variables that connect provides to a mapping. Which of them a mapping may read depends on where it is used. */
  sealed abstract class Namespace(val name: String)
  object Namespace {
    case object Args     extends Namespace("args")
    case object Batch    extends Namespace("batch")
    case object Config   extends Namespace("config")
    case object Context  extends Namespace("context")
    case object Env      extends Namespace("env")
    case object Request  extends Namespace("request")
    case object Response extends Namespace("response")
    case object Status   extends Namespace("status")
    case object This     extends Namespace("this")

    val values: List[Namespace] = List(Args, Batch, Config, Context, Env, Request, Response, Status, This)

    val byName: scala.collection.immutable.Map[String, Namespace] = values.map(ns => ns.name -> ns).toMap
  }

  sealed trait PathStep

  object PathStep {
    final case class Key(name: String, optional: Boolean)                         extends PathStep // `.name`
    final case class Call(method: Method, args: List[LitExpr], optional: Boolean) extends PathStep // `->method(args)`

    /**
     * `->as($name)` binds the current value to `$name`, and `->as($name, value)` binds `value`, in which `@` is the
     * current value. The binding holds for the rest of the path, its arguments and its selection, and the path
     * continues with the current value.
     */
    final case class Bind(name: String, value: Option[LitExpr], optional: Boolean) extends PathStep
  }

  /**
   * The methods a path can call with `->`. This is the public set of Apollo Router 2.19, without `withWarning` and
   * `withError`, whose messages go to response extensions that the gateway does not produce. `->as` is a
   * [[PathStep.Bind]] instead, because it binds a variable rather than computing a value.
   */
  sealed abstract class Method(val name: String)
  object Method {
    case object Echo                extends Method("echo")
    case object Map                 extends Method("map")
    case object Match               extends Method("match")
    case object First               extends Method("first")
    case object Last                extends Method("last")
    case object Slice               extends Method("slice")
    case object Size                extends Method("size")
    case object Entries             extends Method("entries")
    case object JsonStringify       extends Method("jsonStringify")
    case object JsonParse           extends Method("jsonParse")
    case object JoinNotNull         extends Method("joinNotNull")
    case object Filter              extends Method("filter")
    case object Find                extends Method("find")
    case object Get                 extends Method("get")
    case object Eq                  extends Method("eq")
    case object Ne                  extends Method("ne")
    case object Gt                  extends Method("gt")
    case object Gte                 extends Method("gte")
    case object Lt                  extends Method("lt")
    case object Lte                 extends Method("lte")
    case object And                 extends Method("and")
    case object Or                  extends Method("or")
    case object Not                 extends Method("not")
    case object In                  extends Method("in")
    case object Contains            extends Method("contains")
    case object ToString            extends Method("toString")
    case object ParseInt            extends Method("parseInt")
    case object Add                 extends Method("add")
    case object Sub                 extends Method("sub")
    case object Mul                 extends Method("mul")
    case object Div                 extends Method("div")
    case object Mod                 extends Method("mod")
    case object KeysToCamelCase     extends Method("keysToCamelCase")
    case object KeysToCamelCaseDeep extends Method("keysToCamelCaseDeep")
    case object Split               extends Method("split")
    case object Trim                extends Method("trim")
    case object TrimStart           extends Method("trimStart")
    case object TrimEnd             extends Method("trimEnd")

    val values: List[Method] = List(
      Echo,
      Map,
      Match,
      First,
      Last,
      Slice,
      Size,
      Entries,
      JsonStringify,
      JsonParse,
      JoinNotNull,
      Filter,
      Find,
      Get,
      Eq,
      Ne,
      Gt,
      Gte,
      Lt,
      Lte,
      And,
      Or,
      Not,
      In,
      Contains,
      ToString,
      ParseInt,
      Add,
      Sub,
      Mul,
      Div,
      Mod,
      KeysToCamelCase,
      KeysToCamelCaseDeep,
      Split,
      Trim,
      TrimStart,
      TrimEnd
    )

    val byName: scala.collection.immutable.Map[String, Method] = values.map(method => method.name -> method).toMap
  }
}
