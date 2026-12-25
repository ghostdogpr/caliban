package caliban.gateway.internal.connect

import caliban.ResponseValue.{ ListValue, ObjectValue }
import caliban.Value._
import caliban.gateway.internal.connect.JsonSelection.LitExpr.LitArray
import caliban.gateway.internal.connect.JsonSelection._
import caliban.gateway.internal.connect.JsonSelectionEval.{ intValue, typeName, Evaluation, Scope }
import caliban.gateway.traverseOption
import caliban.{ PathValue, ResponseValue }
import com.github.plokhotnyuk.jsoniter_scala.core._

import java.util.Locale
import scala.collection.mutable

/**
 * The arrow methods of connect v0.4, such as `->map` and `->eq`. A method receives its arguments unevaluated, so it
 * decides when and how often to evaluate them. Inside an argument, `@` is the method's input, or the current element
 * for the methods that loop over an array.
 */
private[connect] object JsonSelectionMethods {

  def apply(
    method: Method,
    args: List[LitExpr],
    input: ResponseValue,
    scope: Scope,
    inputPath: List[PathValue],
    evaluation: Evaluation
  ): Option[ResponseValue] =
    new Call(method, args, input, scope, inputPath, evaluation).result

  private final class Call(
    method: Method,
    args: List[LitExpr],
    input: ResponseValue,
    scope: Scope,
    inputPath: List[PathValue],
    evaluation: Evaluation
  ) {
    private val path = PathValue.Key("->" + method.name) :: inputPath

    def result: Option[ResponseValue] = method match {
      case Method.Echo                => oneValue(Some(_))
      case Method.Map                 => mapElements
      case Method.Match               => matchPair
      case Method.First               => end(first = true)
      case Method.Last                => end(first = false)
      case Method.Slice               => slice
      case Method.Size                => size
      case Method.Entries             => entries
      case Method.JsonStringify       => noArguments(jsonText(input).map(StringValue(_)))
      case Method.JsonParse           => jsonParse
      case Method.JoinNotNull         => joinNotNull
      case Method.Filter              => filter
      case Method.Find                => find
      case Method.Get                 => get
      case Method.Eq                  => equal(expected = true)
      case Method.Ne                  => equal(expected = false)
      case Method.Gt                  => compare(_ > 0)
      case Method.Gte                 => compare(_ >= 0)
      case Method.Lt                  => compare(_ < 0)
      case Method.Lte                 => compare(_ <= 0)
      case Method.And                 => logic(isAnd = true)
      case Method.Or                  => logic(isAnd = false)
      case Method.Not                 => negate
      case Method.In                  => isIn
      case Method.Contains            => containsValue
      case Method.ToString            => toText
      case Method.ParseInt            => parseInt
      case Method.Add                 => arithmetic((a, b) => Some(Left(a + b)), _ + _)
      case Method.Sub                 => arithmetic((a, b) => Some(Left(a - b)), _ - _)
      case Method.Mul                 => arithmetic((a, b) => Some(Left(a * b)), _ * _)
      case Method.Div                 => arithmetic((a, b) => Some(Right(a.toDouble / b.toDouble)), _ / _)
      case Method.Mod                 =>
        arithmetic((a, b) => if (b.signum == 0) None else Some(Left(a % b)), _ % _)
      case Method.KeysToCamelCase     => camelKeys(deep = false)
      case Method.KeysToCamelCaseDeep => camelKeys(deep = true)
      case Method.Split               => split
      case Method.Trim                => trim(start = true, end = true)
      case Method.TrimStart           => trim(start = true, end = false)
      case Method.TrimEnd             => trim(start = false, end = true)
    }

    private def report(message: String, at: List[PathValue] = path): Unit =
      evaluation.report(s"->${method.name}: $message", at)

    private def fail(message: String, at: List[PathValue] = path): None.type = {
      report(message, at)
      None
    }

    private def argument(arg: LitExpr): Option[ResponseValue] = evaluation.expr(arg, input, scope, path)

    private def elementPath(index: Int): List[PathValue] = PathValue.Index(index) :: path

    private def noArguments(result: => Option[ResponseValue]): Option[ResponseValue] =
      if (args.isEmpty) result else fail(s"takes no arguments, got ${args.size}")

    private def oneArgument(f: LitExpr => Option[ResponseValue]): Option[ResponseValue] =
      args match {
        case arg :: Nil => f(arg)
        case _          => fail(s"takes one argument, got ${args.size}")
      }

    /** For the methods that evaluate their single argument once, against the input. */
    private def oneValue(f: ResponseValue => Option[ResponseValue]): Option[ResponseValue] =
      oneArgument(argument(_).flatMap(f))

    private def expects(what: String): None.type = fail(s"expects $what, got ${typeName(input)}")

    private def mapElements: Option[ResponseValue] =
      oneArgument { f =>
        input match {
          case ListValue(values) =>
            Some(evaluation.mapElements(values, path)((value, at) => evaluation.expr(f, value, scope, at)))
          case _                 => argument(f).map(value => ListValue(List(value)))
        }
      }

    /** Returns the value of the first `[pattern, value]` pair whose pattern equals the input. `@` matches anything. */
    private def matchPair: Option[ResponseValue] = {
      val pairs = args.collect { case LitArray(pattern :: value :: Nil) => (pattern, value) }
      if (pairs.lengthCompare(args.size) != 0) fail("takes only [pattern, value] pairs")
      else
        pairs.find { case (pattern, _) => argument(pattern).exists(sameJson(_, input, numeric = false)) } match {
          case Some((_, value)) => argument(value)
          case None             => fail("found no pair whose pattern equals the input")
        }
    }

    /** On a wrong input type, `->first` and `->last` report it and keep the input. */
    private def end(first: Boolean): Option[ResponseValue] =
      noArguments {
        input match {
          case ListValue(values) => if (first) values.headOption else values.lastOption
          case Text(text)        =>
            if (text.isEmpty) None
            else if (first) Some(StringValue(text.substring(0, text.offsetByCodePoints(0, 1))))
            else Some(StringValue(text.substring(text.offsetByCodePoints(text.length, -1))))
          case _                 =>
            expects("an array or a string")
            Some(input)
        }
      }

    /** Bounds are clamped to the input, and any bound that is not an integer takes its default. */
    private def slice: Option[ResponseValue] = {
      def bounds(length: Int): (Int, Int) = {
        def bound(index: Int, default: Int): Int =
          args.lift(index).flatMap(argument).collect { case i: IntValue => i.toBigInt } match {
            case Some(n) => n.max(BigInt(0)).min(BigInt(length)).toInt
            case None    => default
          }
        val from                                 = bound(0, 0)
        (from, bound(1, length).max(from))
      }
      if (args.lengthCompare(2) > 0) fail(s"takes at most two arguments, got ${args.size}")
      else
        input match {
          case ListValue(values) =>
            val (from, until) = bounds(values.size)
            Some(ListValue(values.slice(from, until)))
          case Text(text)        =>
            val (from, until) = bounds(text.codePointCount(0, text.length))
            val start         = text.offsetByCodePoints(0, from)
            Some(StringValue(text.substring(start, text.offsetByCodePoints(start, until - from))))
          case _                 => expects("an array or a string")
        }
    }

    private def size: Option[ResponseValue] =
      noArguments {
        input match {
          case ListValue(values)   => Some(IntValue(values.size))
          case Text(text)          => Some(IntValue(text.codePointCount(0, text.length)))
          case ObjectValue(fields) => Some(IntValue(fields.size))
          case _                   => expects("an array, a string or an object")
        }
      }

    private def entries: Option[ResponseValue] =
      noArguments {
        input match {
          case ObjectValue(fields) =>
            Some(ListValue(fields.map { case (key, value) =>
              ObjectValue(List("key" -> StringValue(key), "value" -> value))
            }))
          case _                   => expects("an object")
        }
      }

    private def jsonParse: Option[ResponseValue] =
      noArguments {
        input match {
          case Text(text) =>
            try Some(readFromString[ResponseValue](text, readerConfig))
            catch { case e: JsonReaderException => fail(s"cannot parse the input as JSON: ${e.getMessage}") }
          case _          => expects("a string")
        }
      }

    /** Joins strings, numbers and booleans with the separator, and skips nulls. */
    private def joinNotNull: Option[ResponseValue] =
      oneValue {
        case Text(separator) =>
          input match {
            case ListValue(values) =>
              traverseOption(values.filterNot(_ == NullValue))(scalarText) match {
                case Some(texts) => Some(StringValue(texts.mkString(separator)))
                case None        => expects("an array of strings, numbers, booleans or nulls")
              }
            case other             =>
              insertedText(other).map(StringValue(_)).orElse(fail(s"cannot join a value of type ${typeName(other)}"))
          }
        case other           => fail(s"needs a string separator, got ${typeName(other)}")
      }

    /** A condition must give `true` or `false`; anything else is reported, and also counts as no answer. */
    private def condition(test: LitExpr, value: ResponseValue, at: List[PathValue]): Option[Boolean] =
      evaluation.expr(test, value, scope, at) match {
        case Some(BooleanValue(result)) => Some(result)
        case _                          => fail("the condition must give true or false", at)
      }

    /** Keeps the elements that pass. Any element without an answer makes the whole result missing. */
    private def filter: Option[ResponseValue] =
      oneArgument { test =>
        input match {
          case ListValue(values) =>
            val kept     = List.newBuilder[ResponseValue]
            var answered = true
            var index    = 0
            values.foreach { value =>
              condition(test, value, elementPath(index)) match {
                case Some(true)  => kept += value
                case Some(false) => ()
                case None        => answered = false
              }
              index += 1
            }
            if (answered) Some(ListValue(kept.result())) else None
          case _                 => condition(test, input, path).map(keep => ListValue(if (keep) List(input) else Nil))
        }
      }

    /** Returns the first element that passes, and stops at the first element without an answer. */
    private def find: Option[ResponseValue] =
      oneArgument { test =>
        input match {
          case ListValue(values) =>
            def loop(remaining: List[ResponseValue], index: Int): Option[ResponseValue] =
              remaining match {
                case value :: rest =>
                  condition(test, value, elementPath(index)) match {
                    case Some(true)  => Some(value)
                    case Some(false) => loop(rest, index + 1)
                    case None        => None
                  }
                case Nil           => None
              }
            loop(values, 0)
          case _                 => condition(test, input, path).collect { case true => input }
        }
      }

    /** Reads an array element or a character by index, where a negative index counts from the end, or a property. */
    private def get: Option[ResponseValue] =
      oneArgument { indexArg =>
        input match {
          case ListValue(values)   => argument(indexArg).flatMap(position(_, values.size)).flatMap(values.lift)
          case Text(text)          =>
            argument(indexArg).flatMap(position(_, text.codePointCount(0, text.length))).map { index =>
              val start = text.offsetByCodePoints(0, index)
              StringValue(text.substring(start, text.offsetByCodePoints(start, 1)))
            }
          case fields: ObjectValue =>
            argument(indexArg).flatMap {
              case Text(key) => Option(fields.getOrNull(key)).orElse(fail(s"found no property $key"))
              case other     => fail(s"needs a string key for an object, got ${typeName(other)}")
            }
          case _                   => expects("an array, a string or an object")
        }
      }

    private def position(index: ResponseValue, length: Int): Option[Int] =
      index match {
        case i: IntValue =>
          val n        = i.toBigInt
          val absolute = if (n.signum < 0) n + BigInt(length) else n
          if (absolute.signum >= 0 && absolute < BigInt(length)) Some(absolute.toInt)
          else fail(s"index $n is out of range for length $length")
        case other       => fail(s"needs an integer index, got ${typeName(other)}")
      }

    private def equal(expected: Boolean): Option[ResponseValue] =
      oneValue(value => Some(BooleanValue(sameJson(input, value, numeric = true) == expected)))

    private def compare(holds: Int => Boolean): Option[ResponseValue] =
      oneValue { value =>
        (input, value) match {
          case (Text(left), Text(right)) => Some(BooleanValue(holds(compareCodePoints(left, right))))
          case _                         =>
            (decimal(input), decimal(value)) match {
              case (Some(left), Some(right)) => Some(BooleanValue(holds(left.compare(right))))
              case _                         =>
                fail(s"compares two numbers or two strings, got ${typeName(input)} and ${typeName(value)}")
            }
        }
      }

    /** `->and` and `->or` stop at the first argument that decides the result, so later arguments are not evaluated. */
    private def logic(isAnd: Boolean): Option[ResponseValue] =
      input match {
        case BooleanValue(start) =>
          def loop(result: Boolean, remaining: List[LitExpr]): Option[ResponseValue] =
            remaining match {
              case arg :: rest if result == isAnd =>
                argument(arg) match {
                  case Some(BooleanValue(next)) => loop(next, rest)
                  case Some(other)              =>
                    report(s"accepts only true or false, got ${typeName(other)}")
                    loop(result, rest)
                  case None                     => None
                }
              case _                              => Some(BooleanValue(result))
            }
          if (args.isEmpty) fail("needs at least one argument") else loop(start, args)
        case _                   => expects("true or false")
      }

    private def negate: Option[ResponseValue] =
      noArguments {
        input match {
          case BooleanValue(value) => Some(BooleanValue(!value))
          case _                   => expects("true or false")
        }
      }

    private def isIn: Option[ResponseValue] =
      oneValue {
        case ListValue(values) => Some(BooleanValue(values.exists(sameJson(input, _, numeric = true))))
        case other             => fail(s"needs an array argument, got ${typeName(other)}")
      }

    private def containsValue: Option[ResponseValue] =
      oneValue { value =>
        input match {
          case ListValue(values) => Some(BooleanValue(values.exists(sameJson(_, value, numeric = true))))
          case _                 => expects("an array")
        }
      }

    private def toText: Option[ResponseValue] =
      noArguments {
        insertedText(input)
          .map(StringValue(_))
          .orElse(fail("cannot turn an array or an object into a string; use ->jsonStringify or ->joinNotNull"))
      }

    /** Parses a string, or a number truncated to an integer, in base 10 or the given base. */
    private def parseInt: Option[ResponseValue] = {
      val text = input match {
        case Text(text) => Some(text)
        case other      =>
          decimal(other)
            .map(_.setScale(0, BigDecimal.RoundingMode.DOWN).toBigInt.toString)
            .orElse(expects("a string or a number"))
      }
      text.flatMap { text =>
        val radix = args match {
          case Nil        => Some(10)
          case arg :: Nil =>
            argument(arg).flatMap {
              case i: IntValue if i.toBigInt >= BigInt(2) && i.toBigInt <= BigInt(36) => Some(i.toInt)
              case other                                                              => fail(s"needs a base from 2 to 36, got $other")
            }
          case _          => fail(s"takes at most one argument, the base, got ${args.size}")
        }
        radix.flatMap { radix =>
          parseInteger(text, radix).map(intValue).orElse(fail(s"cannot parse $text as an integer in base $radix"))
        }
      }
    }

    /**
     * Folds the arguments into the input from left to right. Integers stay exact, except that `->div` always gives a
     * float, and a float on either side makes the step a float operation. A step without a finite result fails.
     */
    private def arithmetic(
      integer: (BigInt, BigInt) => Option[Either[BigInt, Double]],
      float: (Double, Double) => Double
    ): Option[ResponseValue] =
      number(input) match {
        case None                    => expects("a number")
        case Some(_) if args.isEmpty => fail("needs at least one argument")
        case Some(start)             =>
          args
            .foldLeft[Option[Either[BigInt, Double]]](Some(start)) { (total, arg) =>
              total.flatMap { left =>
                argument(arg).flatMap { value =>
                  number(value) match {
                    case Some(right) =>
                      val result = (left, right) match {
                        case (Left(a), Left(b)) => integer(a, b)
                        case _                  => Some(Right(float(toDouble(left), toDouble(right))))
                      }
                      result
                        .filter(_.fold(_ => true, java.lang.Double.isFinite(_)))
                        .orElse(fail(s"has no finite result with the argument $value"))
                    case None        => fail(s"needs numeric arguments, got ${typeName(value)}")
                  }
                }
              }
            }
            .map(_.fold[ResponseValue](intValue, FloatValue(_)))
      }

    /** The objects of a response mostly repeat the same keys, so each key is converted once per call. */
    private def camelKeys(deep: Boolean): Option[ResponseValue] =
      noArguments {
        input match {
          case ObjectValue(fields) => Some(camelObject(fields, deep, mutable.HashMap.empty))
          case _                   => expects("an object")
        }
      }

    /** When two keys become the same, the later value wins and the key keeps its first position. */
    private def camelObject(
      fields: List[(String, ResponseValue)],
      deep: Boolean,
      names: mutable.Map[String, String]
    ): ObjectValue = {
      val renamed = mutable.LinkedHashMap.empty[String, (String, ResponseValue)]
      fields.foreach { case (key, value) =>
        val converted = if (deep) camelDeep(value, names) else value
        val camel     = names.getOrElseUpdate(key, lowerCamelCase(key))
        renamed.get(camel) match {
          case Some((first, _)) =>
            report(s"""turns both "$first" and "$key" into "$camel", and keeps the later value""")
            renamed.update(camel, (first, converted))
          case None             => renamed.update(camel, (key, converted))
        }
      }
      ObjectValue(renamed.iterator.map { case (camel, (_, value)) => camel -> value }.toList)
    }

    private def camelDeep(value: ResponseValue, names: mutable.Map[String, String]): ResponseValue =
      value match {
        case ObjectValue(fields) => camelObject(fields, deep = true, names)
        case ListValue(values)   => ListValue(values.map(camelDeep(_, names)))
        case other               => other
      }

    /** Splits on every occurrence of the separator, or into characters when it is empty, and keeps empty pieces. */
    private def split: Option[ResponseValue] =
      args match {
        case separatorArg :: rest if rest.lengthCompare(1) <= 0 =>
          argument(separatorArg).flatMap {
            case Text(separator) =>
              def pieces(limit: Option[Int]) = input match {
                case Text(text) =>
                  val all = splitText(text, separator)
                  Some(ListValue(limit.fold(all)(all.take).map(StringValue(_))))
                case _          => expects("a string")
              }
              rest.headOption.flatMap(argument) match {
                case None                                                => pieces(None)
                case Some(limit: IntValue) if limit.toBigInt.signum >= 0 =>
                  pieces(Some(if (limit.toBigInt.isValidInt) limit.toInt else Int.MaxValue))
                case Some(other)                                         => fail(s"needs a non-negative integer limit, got $other")
              }
            case other           => fail(s"needs a string separator, got ${typeName(other)}")
          }
        case Nil                                                => fail("needs a separator")
        case _                                                  =>
          fail(s"takes a separator and an optional limit, got ${args.size} arguments")
      }

    private def trim(start: Boolean, end: Boolean): Option[ResponseValue] =
      noArguments {
        input match {
          case Text(text) =>
            var from  = 0
            var until = text.length
            if (start) while (from < until && isWhiteSpace(text.charAt(from))) from += 1
            if (end) while (until > from && isWhiteSpace(text.charAt(until - 1))) until -= 1
            Some(StringValue(text.substring(from, until)))
          case _          => expects("a string")
        }
      }
  }

  private val readerConfig = ReaderConfig.withAppendHexDumpToParseException(false)

  /** Strings and enum values are both text. */
  private object Text {
    def unapply(value: ResponseValue): Option[String] = value match {
      case StringValue(text) => Some(text)
      case EnumValue(text)   => Some(text)
      case _                 => None
    }
  }

  private def jsonText(value: ResponseValue): Option[String] =
    try Some(writeToString(value))
    catch { case _: JsonWriterException => None }

  /** The text that a value inserts into a string: nothing for null, and the text of a string, number or boolean. */
  private[connect] def insertedText(value: ResponseValue): Option[String] =
    if (value == NullValue) Some("") else scalarText(value)

  /** The text of a string, number or boolean. */
  private def scalarText(value: ResponseValue): Option[String] =
    value match {
      case Text(text)                  => Some(text)
      case BooleanValue(bool)          => Some(bool.toString)
      case _: IntValue | _: FloatValue => jsonText(value)
      case _                           => None
    }

  private def decimal(value: ResponseValue): Option[BigDecimal] =
    value match {
      case i: IntValue                    => Some(BigDecimal(i.toBigInt))
      case FloatValue.BigDecimalNumber(d) => Some(d)
      case f: FloatValue                  => if (java.lang.Double.isFinite(f.toDouble)) Some(f.toBigDecimal) else None
      case _                              => None
    }

  /** An integer on the left, a float on the right. */
  private def number(value: ResponseValue): Option[Either[BigInt, Double]] =
    value match {
      case i: IntValue   => Some(Left(i.toBigInt))
      case f: FloatValue => Some(Right(f.toDouble))
      case _             => None
    }

  private def toDouble(number: Either[BigInt, Double]): Double = number.fold(_.toDouble, identity)

  /**
   * Compares JSON values by content, ignoring the order of object keys. Integers and floats are different values,
   * except at the top level when `numeric` is set, which is how `->eq` treats `1` and `1.0` as equal.
   */
  private def sameJson(a: ResponseValue, b: ResponseValue, numeric: Boolean): Boolean =
    (a, b) match {
      case (x: IntValue, y: IntValue)                                  => x.toBigInt == y.toBigInt
      case (_: FloatValue, _: FloatValue)                              => decimal(a) == decimal(b)
      case (_: IntValue, _: FloatValue) | (_: FloatValue, _: IntValue) => numeric && decimal(a) == decimal(b)
      case (Text(x), Text(y))                                          => x == y
      case (ListValue(xs), ListValue(ys))                              =>
        xs.lengthCompare(ys.size) == 0 && xs.zip(ys).forall { case (x, y) => sameJson(x, y, numeric = false) }
      case (ObjectValue(xs), ObjectValue(ys))                          =>
        val byKey = ys.toMap
        xs.lengthCompare(ys.size) == 0 && xs.forall { case (key, x) =>
          byKey.get(key).exists(sameJson(x, _, numeric = false))
        }
      case _                                                           => a == b
    }

  /** Orders strings by code point, which differs from `String.compareTo` for characters outside the BMP. */
  private def compareCodePoints(a: String, b: String): Int = {
    var i      = 0
    var j      = 0
    var result = 0
    while (result == 0 && i < a.length && j < b.length) {
      val x = a.codePointAt(i)
      val y = b.codePointAt(j)
      result = Integer.compare(x, y)
      i += Character.charCount(x)
      j += Character.charCount(y)
    }
    if (result != 0) result else Integer.compare(a.length - i, b.length - j)
  }

  /**
   * Parses an optional sign followed by ASCII digits of the radix, within the range of a 64-bit integer. The text can
   * come from a client, so parsing stops as soon as the value is out of range instead of growing a huge number.
   */
  private def parseInteger(text: String, radix: Int): Option[BigInt] = {
    val (negative, digits)          =
      if (text.startsWith("-")) (true, text.substring(1))
      else if (text.startsWith("+")) (false, text.substring(1))
      else (false, text)
    def digit(c: Char): Option[Int] = {
      val value =
        if (c >= '0' && c <= '9') c - '0'
        else if (c >= 'a' && c <= 'z') c - 'a' + 10
        else if (c >= 'A' && c <= 'Z') c - 'A' + 10
        else radix
      if (value < radix) Some(value) else None
    }
    if (digits.isEmpty) None
    else
      digits
        .foldLeft[Option[BigInt]](Some(BigInt(0))) { (total, c) =>
          total.filter(_.bitLength <= 64).flatMap(n => digit(c).map(n * radix + _))
        }
        .map(n => if (negative) -n else n)
        .filter(_.isValidLong)
  }

  private def splitText(text: String, separator: String): List[String] =
    if (separator.isEmpty) {
      val pieces = List.newBuilder[String]
      var i      = 0
      while (i < text.length) {
        val next = text.offsetByCodePoints(i, 1)
        pieces += text.substring(i, next)
        i = next
      }
      pieces.result()
    } else {
      val pieces = List.newBuilder[String]
      var start  = 0
      var found  = text.indexOf(separator)
      while (found >= 0) {
        pieces += text.substring(start, found)
        start = found + separator.length
        found = text.indexOf(separator, start)
      }
      pieces += text.substring(start)
      pieces.result()
    }

  /** The Unicode White_Space characters, which all lie in the Basic Multilingual Plane. */
  private def isWhiteSpace(c: Char): Boolean = {
    val code = c.toInt
    (code >= 0x09 && code <= 0x0d) || code == 0x20 || code == 0x85 || code == 0xa0 || code == 0x1680 ||
    (code >= 0x2000 && code <= 0x200a) || code == 0x2028 || code == 0x2029 || code == 0x202f || code == 0x205f ||
    code == 0x3000
  }

  /**
   * Converts a key to lower camel case the way the Rust crate heck does, which is what `->keysToCamelCase` follows:
   * characters that are not letters or digits separate words, and so do case changes such as `aB` and the `HTTPS` of
   * `HTTPServer`.
   */
  private[connect] def lowerCamelCase(key: String): String =
    segments(key).flatMap(words) match {
      case first :: rest =>
        (first.toLowerCase(Locale.ROOT) :: rest.map { word =>
          val split = word.offsetByCodePoints(0, 1)
          word.substring(0, split).toUpperCase(Locale.ROOT) + word.substring(split).toLowerCase(Locale.ROOT)
        }).mkString
      case Nil           => ""
    }

  private def segments(key: String): List[String] = {
    val result  = List.newBuilder[String]
    val current = new java.lang.StringBuilder
    var i       = 0
    while (i < key.length) {
      val c = key.codePointAt(i)
      if (Character.isAlphabetic(c) || isNumeric(c)) current.appendCodePoint(c)
      else if (current.length > 0) {
        result += current.toString
        current.setLength(0)
      }
      i += Character.charCount(c)
    }
    if (current.length > 0) result += current.toString
    result.result()
  }

  private def isNumeric(c: Int): Boolean = {
    val kind = Character.getType(c)
    kind == Character.DECIMAL_DIGIT_NUMBER || kind == Character.LETTER_NUMBER || kind == Character.OTHER_NUMBER
  }

  private final val Boundary  = 0
  private final val Lowercase = 1
  private final val Uppercase = 2

  /** Splits a run of letters and digits where the case changes. Digits continue the case of the letter before them. */
  private def words(segment: String): List[String] = {
    val result = List.newBuilder[String]
    var start  = 0
    var mode   = Boundary
    var i      = 0
    while (i < segment.length) {
      val c    = segment.codePointAt(i)
      val next = i + Character.charCount(c)
      if (next < segment.length) {
        val following = segment.codePointAt(next)
        val nextMode  =
          if (Character.isLowerCase(c)) Lowercase else if (Character.isUpperCase(c)) Uppercase else mode
        if (nextMode == Lowercase && Character.isUpperCase(following)) {
          result += segment.substring(start, next)
          start = next
          mode = Boundary
        } else if (mode == Uppercase && Character.isUpperCase(c) && Character.isLowerCase(following)) {
          result += segment.substring(start, i)
          start = i
          mode = Boundary
        } else mode = nextMode
      } else result += segment.substring(start)
      i = next
    }
    result.result()
  }
}
