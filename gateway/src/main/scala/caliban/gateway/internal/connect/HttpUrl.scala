package caliban.gateway.internal.connect

import caliban.ResponseValue
import caliban.ResponseValue.{ ListValue, ObjectValue }
import caliban.Value.NullValue
import caliban.gateway.internal.connect.HttpUrl.Location
import caliban.gateway.internal.connect.JsonSelection.Namespace
import caliban.gateway.traverseEither

import scala.collection.mutable.ListBuffer

/**
 * The URL of a connector's requests. When the connector names a source, its own URL is relative and the source's
 * `baseURL` gives the scheme and host. Paths and query strings are joined in this order: the source URL, the source's
 * `path` and `queryParams`, the connector URL, then the connector's `path` and `queryParams`.
 */
private[gateway] final case class HttpUrl(source: Option[Location], connect: Location) {

  /** Renders the URL, percent-encoded and without a fragment, or returns why it cannot be built. */
  def render(vars: Map[Namespace, ResponseValue]): Either[String, (String, List[ApplyError])] = {
    val errors = ListBuffer.empty[ApplyError]

    def evaluate(mapping: Option[JsonSelection]): Option[ResponseValue] =
      mapping.flatMap { selection =>
        val (value, applyErrors) = JsonSelectionEval(selection, vars, ObjectValue(Nil))
        errors ++= applyErrors
        value
      }

    /** Renders a location's URL and extends it with the location's own `path` and `queryParams`. */
    def rendered(location: Location): Either[String, HttpUrl.Parts] =
      location.url.renderUrl(vars).flatMap { case (url, applyErrors) =>
        errors ++= applyErrors
        for {
          parts <- HttpUrl.parts(url)
          path  <- HttpUrl.segments(parts.path, evaluate(location.path))
          query <- HttpUrl.parameters(parts.query, evaluate(location.queryParams))
        } yield parts.copy(path = path, query = query)
      }

    for {
      base   <- source.fold[Either[String, Option[HttpUrl.Parts]]](Right(None))(rendered(_).map(Some(_)))
      own    <- rendered(connect)
      origin <- base.fold(own.origin.toRight("A connector without a source must have an absolute URL."))(
                  _.origin.toRight("The source's baseURL must be an absolute URL.")
                )
      path   <- HttpUrl.withoutDotSegments(base.fold(own.path)(b => HttpUrl.joinPath(b.path, own.path)))
    } yield {
      val query = base.fold(own.query)(b => HttpUrl.joinQuery(b.query, own.query))
      (origin + path + (if (query.isEmpty) "" else "?" + query), errors.toList)
    }
  }
}

private[gateway] object HttpUrl {

  /**
   * A URL template and the mappings that extend it. `path` must produce an array of path segments, and `queryParams` an
   * object of query parameters.
   */
  final case class Location(url: StringTemplate, path: Option[JsonSelection], queryParams: Option[JsonSelection])

  /**
   * A rendered URL template. `origin` holds the scheme and host of an absolute URL. `path` always starts with `/`, and
   * `query` leaves out the `?`.
   */
  private final case class Parts(origin: Option[String], path: String, query: String)

  private val Absolute = "([A-Za-z][A-Za-z0-9+.-]*)://([^/?]*)(.*)".r

  private def parts(url: String): Either[String, Parts] = {
    val withoutFragment = url.indexOf('#') match {
      case -1    => url
      case index => url.substring(0, index)
    }
    withoutFragment match {
      case Absolute(scheme, host, rest) =>
        val lowerScheme = scheme.toLowerCase
        if (lowerScheme != "http" && lowerScheme != "https") Left(s"The URL scheme must be http or https, not $scheme.")
        else if (host.isEmpty) Left(s"The URL $withoutFragment has no host.")
        else Right(pathAndQuery(Some(s"$scheme://$host"), rest))
      case relative                     => Right(pathAndQuery(None, relative))
    }
  }

  private def pathAndQuery(origin: Option[String], rest: String): Parts = {
    val (path, query) = rest.indexOf('?') match {
      case -1    => (rest, "")
      case index => (rest.substring(0, index), rest.substring(index + 1))
    }
    Parts(origin, if (path.startsWith("/")) path else "/" + path, query)
  }

  /** A bare `/` adds nothing, so that `baseURL: "https://host/v1"` with `GET: "/"` keeps its path as written. */
  private def joinPath(path: String, next: String): String =
    if (next == "/") path
    else if (path.endsWith("/")) path + next.dropWhile(_ == '/')
    else path + next

  private def joinQuery(query: String, next: String): String =
    if (next.isEmpty) query
    else if (query.isEmpty || query.endsWith("&")) query + next
    else query + "&" + next

  /**
   * A `.` or `..` segment would make the server or a proxy resolve the URL to another path, so a value such as `..`
   * could reach an endpoint the author never wrote. Inserted values keep dots unencoded, so the check is on the result.
   */
  private def withoutDotSegments(path: String): Either[String, String] =
    if (path.split('/').exists(segment => segment == "." || segment == ".."))
      Left("The URL path cannot have a segment that is . or .., because it would lead to another path.")
    else Right(path)

  /** A null element adds no segment. */
  private def segments(path: String, value: Option[ResponseValue]): Either[String, String] =
    value match {
      case None                    => Right(path)
      case Some(ListValue(values)) =>
        traverseEither(values.filterNot(_ == NullValue))(StringTemplate.insertable(_, "a URL path"))
          .map(_.foldLeft(path) { (current, text) =>
            (if (current.endsWith("/")) current else current + "/") + StringTemplate.encode(text)
          })
      case Some(other)             =>
        Left(s"The path mapping must produce an array, not a value of type ${JsonSelectionEval.typeName(other)}.")
    }

  /** A parameter whose value is null is left out, and an array value repeats the parameter once per element. */
  private def parameters(query: String, value: Option[ResponseValue]): Either[String, String] =
    value match {
      case None                      => Right(query)
      case Some(ObjectValue(fields)) =>
        val pairs = fields.flatMap {
          case (_, NullValue)          => Nil
          case (name, ListValue(list)) => list.map(name -> _)
          case pair                    => List(pair)
        }
        traverseEither(pairs) { case (name, value) =>
          StringTemplate
            .insertable(value, s"the query parameter $name")
            .map(text => StringTemplate.encode(name) + "=" + StringTemplate.encode(text))
        }.map(_.foldLeft(query)(joinQuery))
      case Some(other)               =>
        Left(
          s"The queryParams mapping must produce an object, not a value of type ${JsonSelectionEval.typeName(other)}."
        )
    }
}
