package caliban.gateway.internal.connect

import caliban.ResponseValue
import caliban.Value.NullValue
import caliban.gateway.internal.connect.JsonSelection.Namespace
import caliban.gateway.internal.connect.StringTemplate.Part

import java.nio.charset.StandardCharsets
import scala.annotation.tailrec
import scala.collection.mutable.ListBuffer

/**
 * Text with mappings in braces, such as `/users/{$args.id}`, as written in connector URLs and header values. Tabs, line
 * breaks and form feeds outside the braces only lay the template out, so parsing drops them.
 */
private[gateway] final case class StringTemplate(parts: List[Part]) {

  /**
   * Renders a header value, inserting each expression's text as it is. A control character such as a line break could
   * end the header and start another, so the result cannot contain one.
   */
  def render(vars: Map[Namespace, ResponseValue]): Either[String, (String, List[ApplyError])] =
    renderWith(vars, identity, identity).filterOrElse(
      { case (text, _) => !text.exists(StringTemplate.isControl) },
      "A header value cannot contain control characters, such as a line break."
    )

  /**
   * Renders a URL. Inserted values are fully percent-encoded, so a value can never add a path segment or a query
   * parameter. The author's own text keeps its URL syntax, including `%` escapes, and only characters that are never
   * valid in a URL are encoded.
   */
  def renderUrl(vars: Map[Namespace, ResponseValue]): Either[String, (String, List[ApplyError])] =
    renderWith(vars, StringTemplate.encodeTrusted, StringTemplate.encode)

  private def renderWith(
    vars: Map[Namespace, ResponseValue],
    text: String => String,
    value: String => String
  ): Either[String, (String, List[ApplyError])] = {
    val output = new StringBuilder
    val errors = ListBuffer.empty[ApplyError]

    @tailrec
    def loop(remaining: List[Part]): Either[String, (String, List[ApplyError])] =
      remaining match {
        case Nil                                => Right((output.toString, errors.toList))
        case Part.Text(constant) :: rest        =>
          output ++= text(constant)
          loop(rest)
        case Part.Expression(selection) :: rest =>
          val (result, applyErrors) = JsonSelectionEval(selection, vars, NullValue)
          errors ++= applyErrors
          StringTemplate.insertable(result.getOrElse(NullValue), "a template") match {
            case Right(inserted) =>
              output ++= value(inserted)
              loop(rest)
            case Left(message)   => Left(message)
          }
      }

    loop(parts)
  }
}

private[gateway] object StringTemplate {

  sealed trait Part
  object Part {
    final case class Text(text: String)                   extends Part
    final case class Expression(selection: JsonSelection) extends Part
  }

  /** Parses a template, or returns a message that says where and why it is invalid. */
  def parse(input: String): Either[String, StringTemplate] = {
    val parts                 = List.newBuilder[Part]
    val text                  = new StringBuilder
    var error: Option[String] = None
    var i                     = 0

    def flushText(): Unit =
      if (text.nonEmpty) {
        parts += Part.Text(text.toString)
        text.clear()
      }

    while (error.isEmpty && i < input.length) {
      val c = input.charAt(i)
      if (c == '{') {
        closingBrace(input, i + 1) match {
          case None      => error = Some(s"The expression at offset $i has no closing brace.")
          case Some(end) =>
            JsonSelection.parse(input.substring(i + 1, end)) match {
              case Right(selection) =>
                flushText()
                parts += Part.Expression(selection)
                i = end + 1
              case Left(message)    => error = Some(s"The expression at offset $i is invalid: $message")
            }
        }
      } else {
        if (!isLayout(c)) text += c
        i += 1
      }
    }
    flushText()
    error.toLeft(StringTemplate(parts.result()))
  }

  /**
   * The text that a value inserts into a template, URL path or query parameter. An array or object has no single text
   * form, so it is an error.
   */
  def insertable(value: ResponseValue, place: String): Either[String, String] =
    JsonSelectionMethods.insertedText(value).toRight {
      val found = JsonSelectionEval.typeName(value)
      s"Only a string, number, boolean or null can be inserted into $place, but the value has type $found."
    }

  /** Percent-encodes everything but the unreserved characters of RFC 3986, as UTF-8. */
  def encode(text: String): String = percentEncode(text, isUnreserved)

  private def encodeTrusted(text: String): String =
    percentEncode(text, c => isUnreserved(c) || UrlSyntax.indexOf(c.toInt) >= 0)

  /**
   * The reserved characters of RFC 3986 and `%`. Authors use them to structure a URL and to write their own escapes, and
   * encoding `%` again would change what such an escape means.
   */
  private val UrlSyntax = ":/?#[]@!$&'()*+,;=%"

  private val Hex = "0123456789ABCDEF"

  private def isUnreserved(c: Char): Boolean =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '-' || c == '.' || c == '_' ||
      c == '~'

  private def percentEncode(text: String, keep: Char => Boolean): String = {
    val output = new StringBuilder(text.length)
    text.getBytes(StandardCharsets.UTF_8).foreach { byte =>
      val c = (byte & 0xff).toChar
      if (keep(c)) output += c
      else output += '%' += Hex.charAt(c >> 4) += Hex.charAt(c & 0xf)
    }
    output.toString
  }

  private def isLayout(c: Char): Boolean = c == '\t' || c == '\n' || c == '\f' || c == '\r'

  /** The C0 controls other than tab, and DEL, which header values cannot contain. */
  private def isControl(c: Char): Boolean = (c < ' ' && c != '\t') || c.toInt == 0x7f

  /**
   * Finds the `}` that ends the expression starting at `start`. Braces of nested selections are counted. Braces inside
   * string literals, where a backslash escapes the next character, are not. A `#` comment runs to the end of the line,
   * and quotes inside it start no string, but its braces still count, as in the router.
   */
  private def closingBrace(input: String, start: Int): Option[Int] = {
    var depth            = 0
    var quote            = Option.empty[Char]
    var escaped          = false
    var comment          = false
    var end: Option[Int] = None
    var i                = start
    while (end.isEmpty && i < input.length) {
      val c = input.charAt(i)
      quote match {
        case Some(q) =>
          if (escaped) escaped = false
          else if (c == '\\') escaped = true
          else if (c == q) quote = None
        case None    =>
          c match {
            case '\n' if comment        => comment = false
            case '\'' | '"' if !comment => quote = Some(c)
            case '#'                    => comment = true
            case '{'                    => depth += 1
            case '}' if depth == 0      => end = Some(i)
            case '}'                    => depth -= 1
            case _                      => ()
          }
      }
      i += 1
    }
    end
  }
}
