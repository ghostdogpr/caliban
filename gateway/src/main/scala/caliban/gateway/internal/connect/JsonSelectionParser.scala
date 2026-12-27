package caliban.gateway.internal.connect

import caliban.gateway.internal.connect.JsonSelection._
import caliban.gateway.internal.connect.JsonSelection.LitExpr._
import fastparse._
import fastparse.ScriptWhitespace._

/**
 * Parses connect v0.4 mappings. Spaces, tabs, line breaks and `#` comments may appear between tokens, but commas are
 * separators, unlike in GraphQL.
 */
private[connect] object JsonSelectionParser {

  /**
   * A mapping is a single expression, such as `$.a.b` or `"x"`, or else a list of named selections, such as `id name`.
   * A single key like `a` or `a { b }` is the list form. Each form is a separate parse run, so that a cut while trying
   * the expression form cannot prevent the list form. An expression followed by more input means a list, so only the
   * list's error counts then. When the expression itself fails, the error comes from the run that got further.
   */
  def parse(input: String): Either[String, JsonSelection] = {
    val parsed = fastparse.parse(input, expressionOnly(_), verboseFailures = true) match {
      case Parsed.Success((path: PathSelection, true), _) if singleKey(path).isDefined => parseList(input, None)
      case Parsed.Success((expression, true), _)                                       => Right(expression)
      case Parsed.Success(_, _)                                                        => parseList(input, None)
      case failure: Parsed.Failure                                                     => parseList(input, Some(failure))
    }
    parsed.flatMap { selection =>
      Unbound.in(selection, Set.empty) match {
        case Some(name) =>
          Left(s"$$$name is not a connect variable such as $$args, and no earlier ->as in its path binds it")
        case None       => Right(selection)
      }
    }
  }

  /** The name of a path's output in a selection, when the path is a single key such as `a`, `a?` or `a { b }`. */
  private def singleKey(path: PathSelection): Option[String] =
    path.start match {
      case PathStart.Key(name) if path.steps.isEmpty => Some(name)
      case _                                         => None
    }

  private def parseList(input: String, expressionFailure: Option[Parsed.Failure]): Either[String, JsonSelection] =
    fastparse.parse(input, listOnly(_), verboseFailures = true) match {
      case Parsed.Success(list, _)     => Right(list)
      case listFailure: Parsed.Failure =>
        Left(expressionFailure.filter(_.index > listFailure.index).getOrElse(listFailure).msg)
    }

  private def expressionOnly(implicit ev: P[Any]): P[(LitExpr, Boolean)] =
    Start ~ litExpr ~ (End ~~ Pass(true) | Pass(false))
  private def listOnly(implicit ev: P[Any]): P[SubSelection]             = Start ~ namedSelectionList ~ End

  // Tokens. Their characters are adjacent, so they use `~~` and `repX`, which skip no whitespace.

  private def identifierChar(implicit ev: P[Any]): P[Unit] = CharIn("a-zA-Z0-9_")
  private def identifier(implicit ev: P[Any]): P[String]   = (CharIn("a-zA-Z_") ~~ CharsWhileIn("a-zA-Z0-9_", 0)).!
  private def keyStart(implicit ev: P[Any]): P[Unit]       = CharIn("a-zA-Z_'\"")

  // A backslash keeps the character after it, except that `\n` is a line break.
  private def escape(implicit ev: P[Any]): P[String]              = "\\" ~~ AnyChar.!.map(c => if (c == "n") "\n" else c)
  private def quoted(quote: Char)(implicit ev: P[Any]): P[String] =
    CharPred(_ == quote) ~~ (CharsWhile(c => c != quote && c != '\\').! | escape).repX.map(_.mkString) ~~
      CharPred(_ == quote)
  private def string(implicit ev: P[Any]): P[String]              = (quoted('\'') | quoted('"')).opaque("a string")
  private def key(implicit ev: P[Any]): P[String]                 = identifier | string

  private def digits(implicit ev: P[Any]): P[String]       = CharsWhileIn("0-9").!
  // `1.` is the float 1.0, but in `1.foo` the dot starts a path step.
  // A dot that starts a `...` spread is not a fraction either, so `x: 1 ...a` is a literal followed by a spread.
  private def fraction(implicit ev: P[Any]): P[String]     = "." ~ (digits | (!(keyStart | ".")).map(_ => ""))
  private def number(implicit ev: P[Any]): P[LitPrimitive] =
    ("-".!.? ~ (digits ~ fraction.? | ("." ~ digits).map(fractionDigits =>
      ("0", Some(fractionDigits))
    )) ~~ !identifierChar).map { case (sign, (integer, fractionDigits)) =>
      val text = sign.getOrElse("") + integer
      fractionDigits match {
        case Some(digits) => LitFloat(BigDecimal(text + "." + (if (digits.isEmpty) "0" else digits)))
        case None         => LitInt(BigInt(text))
      }
    }.opaque("a number")

  private def keyword(implicit ev: P[Any]): P[LitPrimitive] =
    ("true" ~~ !identifierChar ~~ Pass(LitBoolean(true))) |
      ("false" ~~ !identifierChar ~~ Pass(LitBoolean(false))) |
      ("null" ~~ !identifierChar ~~ Pass(LitNull))

  private def primitive(implicit ev: P[Any]): P[LitPrimitive] = string.map(LitString(_)) | number | keyword

  // Paths

  // Whether a `?` marks the preceding start or step optional. A `?` followed by `?` or `!` starts an operator instead.
  private def question(implicit ev: P[Any]): P[Boolean] = ("?" ~~ !CharIn("?!")).!.?.map(_.isDefined)

  private def method(implicit ev: P[Any]): P[Method] =
    identifier
      .flatMapX(name =>
        Method.byName.get(name).fold[P[Method]](Fail("a supported method name"))(method => Pass(method))
      )
      .opaque("a supported method name")

  // Comma-separated expressions with an optional trailing comma, for method arguments and arrays.
  private def expressions(implicit ev: P[Any]): P[List[LitExpr]] =
    (litExpr.rep(1, sep = ",") ~ ",".?).?.map(_.fold(List.empty[LitExpr])(_.toList))

  private def arguments(implicit ev: P[Any]): P[List[LitExpr]] = "(" ~/ expressions ~ ")"

  private def keyStep(implicit ev: P[Any]): P[PathStep]  =
    ("." ~ key ~ question).map { case (name, optional) => PathStep.Key(name, optional) }
  private def callStep(implicit ev: P[Any]): P[PathStep] =
    ("->" ~/ (bind | call) ~ question).map { case (step, optional) => step(optional) }

  private def call(implicit ev: P[Any]): P[Boolean => PathStep] =
    (method ~ arguments.?).map { case (method, args) => PathStep.Call(method, args.getOrElse(Nil), _) }

  /** `->as($name)` or `->as($name, value)`, with an optional trailing comma. */
  private def bind(implicit ev: P[Any]): P[Boolean => PathStep] =
    ("as" ~~ !identifierChar ~/ "(" ~ "$" ~~ localName ~ ("," ~ litExpr).? ~ ",".? ~ ")").map { case (name, value) =>
      PathStep.Bind(name, value, _)
    }

  private def localName(implicit ev: P[Any]): P[String] =
    identifier
      .flatMapX(name => if (Namespace.byName.contains(name)) Fail("a name") else Pass(name))
      .opaque("a variable name that is not a connect variable such as $args")
  private def step(implicit ev: P[Any]): P[PathStep]    = keyStep | callStep

  private def subSelection(implicit ev: P[Any]): P[SubSelection] = "{" ~/ namedSelectionList ~ "}"

  private def exprStart(implicit ev: P[Any]): P[PathStart]    = ("$(" ~/ litExpr ~ ")").map(PathStart.Expr(_))
  private def varStart(implicit ev: P[Any]): P[PathStart]     =
    ("$" ~~ identifier.?).map {
      case Some(name) => Namespace.byName.get(name).fold[PathStart](PathStart.Local(name))(PathStart.Var(_))
      case None       => PathStart.Dollar
    }
  private def atStart(implicit ev: P[Any]): P[PathStart]      = "@" ~~ Pass(PathStart.At)
  private def keyPathStart(implicit ev: P[Any]): P[PathStart] = key.map(PathStart.Key(_))
  private def pathStart(implicit ev: P[Any]): P[PathStart]    = exprStart | varStart | atStart | keyPathStart

  private def pathSelection(implicit ev: P[Any]): P[PathSelection] =
    (pathStart ~ question ~ step.rep ~ subSelection.?).map { case (start, optional, steps, selection) =>
      PathSelection(start, optional, steps.toList, selection)
    }

  // Expressions

  private def objectLiteral(implicit ev: P[Any]): P[Operand] = subSelection.map(LitObject(_))
  private def arrayLiteral(implicit ev: P[Any]): P[Operand]  =
    ("[" ~/ expressions ~ "]").map(LitArray(_))

  /**
   * A literal may continue as a path, such as `"abc"->slice(1)`. A string or keyword followed directly by `{ ... }` is
   * a key with a selection instead, as it would be in a list.
   */
  private def literalOperand(implicit ev: P[Any]): P[Operand] =
    ((primitive | objectLiteral | arrayLiteral) ~ question ~ step.rep ~ subSelection.?).flatMapX {
      case (literal, optional, steps, selection) => continueLiteral(literal, optional, steps.toList, selection)
    }

  private def continueLiteral(
    literal: Operand,
    optional: Boolean,
    steps: List[PathStep],
    selection: Option[SubSelection]
  )(implicit ev: P[Any]): P[Operand] =
    (optional, steps, selection, literal) match {
      case (false, Nil, None, _)                        => Pass(literal)
      case (false, Nil, Some(selection), LitString(s))  => Pass(keyWith(s, selection))
      case (false, Nil, Some(selection), LitBoolean(b)) => Pass(keyWith(b.toString, selection))
      case (false, Nil, Some(selection), LitNull)       => Pass(keyWith("null", selection))
      case (false, Nil, Some(_), _)                     => Fail("a key before the selection")
      case _                                            => Pass(PathSelection(PathStart.Expr(literal), optional, steps, selection))
    }

  private def keyWith(name: String, selection: SubSelection): PathSelection =
    PathSelection(PathStart.Key(name), optional = false, Nil, Some(selection))

  private def operand(implicit ev: P[Any]): P[Operand] = literalOperand | pathSelection

  private def chain(implicit ev: P[Any]): P[(LitOp, ::[Operand])] =
    (("??" ~/ operand) ~ ("??" ~/ operand).rep).map { case (second, rest) =>
      (LitOp.NullishCoalescing: LitOp, ::(second, rest.toList))
    } |
      (("?!" ~/ operand) ~ ("?!" ~/ operand).rep).map { case (second, rest) =>
        (LitOp.NoneCoalescing: LitOp, ::(second, rest.toList))
      }

  private def litExpr(implicit ev: P[Any]): P[LitExpr] =
    (operand ~ chain.?).map {
      case (first, None)                 => first
      case (first, Some((op, operands))) => LitOpChain(op, first, operands)
    }

  // Named selections

  private def spread(implicit ev: P[Any]): P[NamedSelection] = ("..." ~/ pathSelection).map(NamedSelection.Fragment(_))

  private def alias(implicit ev: P[Any]): P[NamedSelection] =
    (key ~ ":" ~/ (subSelection.map(Left(_)) | litExpr.map(Right(_)))).map {
      case (name, Left(selection)) => NamedSelection.Group(name, selection)
      case (name, Right(value))    => NamedSelection.Field(name, value)
    }

  /** A bare path is a named key, a spread, or, on the left, a path that names no output. */
  private def bare(implicit ev: P[Any]): P[Either[PathSelection, NamedSelection]] =
    pathSelection.map { path =>
      singleKey(path) match {
        case Some(name)                       => Right(NamedSelection.Key(name, path.optional, path.selection))
        case None if path.selection.isDefined => Right(NamedSelection.Fragment(path))
        case None                             => Left(path)
      }
    }

  private def namedSelection(implicit ev: P[Any]): P[Either[PathSelection, NamedSelection]] =
    spread.map(Right(_)) | alias.map(Right(_)) | bare

  private final case class Item(index: Int, selection: Either[PathSelection, NamedSelection])

  private def item(implicit ev: P[Any]): P[Item] = (Index ~~ namedSelection).map { case (index, selection) =>
    Item(index, selection)
  }

  /**
   * Items are separated by commas, with an optional trailing comma, or by whitespace alone, never a mix. A path that
   * names no output must be the only item.
   */
  private def namedSelectionList(implicit ev: P[Any]): P[SubSelection] = items.flatMapX(checkNames)

  private def items(implicit ev: P[Any]): P[List[Item]] =
    (item ~ (commaSeparated | item.rep)).?.map {
      case Some((first, rest)) => first :: rest.toList
      case None                => Nil
    }

  private def commaSeparated(implicit ev: P[Any]): P[Seq[Item]] =
    ("," ~ (item.rep(1, sep = ",") ~ ",".?).?).map(_.getOrElse(Nil))

  private def checkNames(items: List[Item])(implicit ev: P[Any]): P[SubSelection] =
    items match {
      case Item(_, Left(path)) :: Nil => Pass(SubSelection.Anonymous(path))
      case _                          =>
        items.collectFirst { case Item(index, Left(_)) => index } match {
          case Some(index) =>
            failAt(index, "an alias for this path, because a path that is not a single key must be the only item")
          case None        => Pass(SubSelection.Named(items.collect { case Item(_, Right(named)) => named }))
        }
    }

  // Fails at an earlier index without backtracking, as a cut would.
  private def failAt(index: Int, message: String)(implicit ev: P[Any]): P[Nothing] = {
    val failure = ev.freshFailure(index)
    if (ev.verboseFailures) ev.reportTerminalMsg(index, () => message)
    ev.cut = true
    failure
  }

  /**
   * Finds a local variable that no `->as` binds. A binding holds for the rest of its path, including the arguments of
   * later steps and the path's selection, so the bound names grow along each path and never leak out of it.
   */
  private object Unbound {
    def in(selection: JsonSelection, bound: Set[String]): Option[String] =
      selection match {
        case sub: SubSelection => inSub(sub, bound)
        case expr: LitExpr     => inExpr(expr, bound)
      }

    private def inSub(sub: SubSelection, bound: Set[String]): Option[String] =
      sub match {
        case SubSelection.Named(selections) => first(selections)(inNamed(_, bound))
        case SubSelection.Anonymous(path)   => inPath(path, bound)
      }

    private def inNamed(named: NamedSelection, bound: Set[String]): Option[String] =
      named match {
        case NamedSelection.Key(_, _, selection) => selection.flatMap(inSub(_, bound))
        case NamedSelection.Field(_, value)      => inExpr(value, bound)
        case NamedSelection.Group(_, selection)  => inSub(selection, bound)
        case NamedSelection.Fragment(path)       => inPath(path, bound)
      }

    private def inExpr(expr: LitExpr, bound: Set[String]): Option[String] =
      expr match {
        case _: LitPrimitive           => None
        case LitArray(values)          => first(values)(inExpr(_, bound))
        case LitObject(selection)      => inSub(selection, bound)
        case LitOpChain(_, head, tail) => first(head :: tail)(inExpr(_, bound))
        case path: PathSelection       => inPath(path, bound)
      }

    private def inPath(path: PathSelection, bound: Set[String]): Option[String] = {
      val start = path.start match {
        case PathStart.Local(name) if !bound.contains(name) => Some(name)
        case PathStart.Expr(value)                          => inExpr(value, bound)
        case _                                              => None
      }
      start.orElse(inSteps(path.steps, path.selection, bound))
    }

    private def inSteps(steps: List[PathStep], selection: Option[SubSelection], bound: Set[String]): Option[String] =
      steps match {
        case Nil                                   => selection.flatMap(inSub(_, bound))
        case PathStep.Key(_, _) :: rest            => inSteps(rest, selection, bound)
        case PathStep.Call(_, args, _) :: rest     => first(args)(inExpr(_, bound)).orElse(inSteps(rest, selection, bound))
        case PathStep.Bind(name, value, _) :: rest =>
          value.flatMap(inExpr(_, bound)).orElse(inSteps(rest, selection, bound + name))
      }

    private def first[A](values: List[A])(f: A => Option[String]): Option[String] =
      values.iterator.map(f).collectFirst { case Some(name) => name }
  }
}
