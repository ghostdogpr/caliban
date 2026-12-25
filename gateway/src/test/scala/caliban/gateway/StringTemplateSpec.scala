package caliban.gateway

import caliban.ResponseValue
import caliban.gateway.internal.connect.JsonSelection.Namespace
import caliban.gateway.internal.connect.StringTemplate.Part
import caliban.gateway.internal.connect.{ HttpUrl, JsonSelection, StringTemplate }
import com.github.plokhotnyuk.jsoniter_scala.core.readFromString
import zio.test._

object StringTemplateSpec extends ZIOSpecDefault {

  private def variables(entries: Seq[(Namespace, String)]): Map[Namespace, ResponseValue] =
    entries.map { case (name, json) => name -> readFromString[ResponseValue](json) }.toMap

  private def expression(text: String): Either[String, Part] = JsonSelection.parse(text).map(Part.Expression(_))

  private def header(template: String, vars: (Namespace, String)*): Either[String, String] =
    StringTemplate.parse(template).flatMap(_.render(variables(vars))).map(_._1)

  private def url(template: String, vars: (Namespace, String)*): Either[String, String] =
    StringTemplate.parse(template).flatMap(_.renderUrl(variables(vars))).map(_._1)

  private def errorCount(template: String, vars: (Namespace, String)*): Either[String, Int] =
    StringTemplate.parse(template).flatMap(_.render(variables(vars))).map(_._2.size)

  private def location(url: String, path: String = "", queryParams: String = ""): Either[String, HttpUrl.Location] = {
    def mapping(text: String): Either[String, Option[JsonSelection]] =
      if (text.isEmpty) Right(None) else JsonSelection.parse(text).map(Some(_))
    for {
      template    <- StringTemplate.parse(url)
      path        <- mapping(path)
      queryParams <- mapping(queryParams)
    } yield HttpUrl.Location(template, path, queryParams)
  }

  private def rendered(
    source: Option[Either[String, HttpUrl.Location]],
    connect: Either[String, HttpUrl.Location],
    vars: (Namespace, String)*
  ): Either[String, String] =
    for {
      source  <- source.fold[Either[String, Option[HttpUrl.Location]]](Right(None))(_.map(Some(_)))
      connect <- connect
      url     <- HttpUrl(source, connect).render(variables(vars))
    } yield url._1

  private def joined(base: String, connect: String): Either[String, String] =
    rendered(Some(location(base)), location(connect))

  def spec = suite("StringTemplateSpec")(templates, urls)

  private def templates = suite("templates")(
    suite("parsing")(
      test("text outside braces is constant, and each braced expression is a mapping") {
        assertTrue(
          StringTemplate.parse("plain") == Right(StringTemplate(List(Part.Text("plain")))),
          StringTemplate.parse("/items/{$args.id}/tags") ==
            expression("$args.id").map(id => StringTemplate(List(Part.Text("/items/"), id, Part.Text("/tags")))),
          StringTemplate.parse("{$config.a}{$config.b}") ==
            (for { a <- expression("$config.a"); b <- expression("$config.b") } yield StringTemplate(List(a, b)))
        )
      },
      test("nested selections, quoted braces and comments stay inside the expression") {
        assertTrue(
          StringTemplate.parse("{$args.filter { kind }}x") ==
            expression("$args.filter { kind }").map(e => StringTemplate(List(e, Part.Text("x")))),
          StringTemplate.parse("""{$("}")}""") == expression("""$("}")""").map(e => StringTemplate(List(e))),
          StringTemplate.parse("""{$('a\'}')}""") == expression("""$('a\'}')""").map(e => StringTemplate(List(e))),
          StringTemplate.parse("{$args.id # it's\n}") == expression("$args.id # it's\n").map(e =>
            StringTemplate(List(e))
          ),
          StringTemplate.parse("{$args.id # }\n}") ==
            expression("$args.id # ").map(e => StringTemplate(List(e, Part.Text("}"))))
        )
      },
      test("tabs and line breaks outside braces are dropped, and spaces are kept") {
        assertTrue(
          StringTemplate.parse("https://api.test\n  /v1\t/items\r\n") ==
            Right(StringTemplate(List(Part.Text("https://api.test  /v1/items"))))
        )
      },
      test("an unclosed or invalid expression is an error that gives its offset") {
        assertTrue(
          StringTemplate.parse("/x/{$args.id").left.exists(_.contains("offset 3")),
          StringTemplate.parse("/x/{$args.}").left.exists(_.contains("offset 3"))
        )
      }
    ),
    suite("rendering")(
      test("scalars insert their text, and null or a missing value inserts nothing") {
        assertTrue(
          header("Bearer {$config.token}", Namespace.Config -> """{"token":"a b/c"}""") == Right("Bearer a b/c"),
          header("{$args.n}-{$args.f}-{$args.b}", Namespace.Args -> """{"n":3,"f":1.5,"b":true}""") == Right(
            "3-1.5-true"
          ),
          header("[{$args.none}][{$args.gone?}]", Namespace.Args -> """{"none":null}""") == Right("[][]")
        )
      },
      test("mapping problems are returned with the text") {
        assertTrue(
          errorCount("{$args.gone}", Namespace.Args -> "{}") == Right(1),
          errorCount("{$args.gone?}", Namespace.Args -> "{}") == Right(0)
        )
      },
      test("a header value cannot contain control characters, but may contain tabs") {
        assertTrue(
          header("a {$args.x}", Namespace.Args -> """{"x":"1\r\nX-Other: 2"}""").left.exists(_.contains("control")),
          header("a {$args.x}", Namespace.Args -> """{"x":"1\t2"}""") == Right("a 1\t2")
        )
      },
      test("an array or object cannot be inserted") {
        assertTrue(
          header("{$args.list}", Namespace.Args -> """{"list":[1]}""").left.exists(_.contains("array")),
          header("{$args}", Namespace.Args -> "{}").left.exists(_.contains("object"))
        )
      },
      test("a URL encodes inserted values fully, as UTF-8") {
        assertTrue(
          url("/search/{$args.q}", Namespace.Args -> """{"q":"a b/c?d&e#f%"}""") == Right(
            "/search/a%20b%2Fc%3Fd%26e%23f%25"
          ),
          url("/{$args.q}", Namespace.Args -> """{"q":"café"}""") == Right("/caf%C3%A9"),
          url("/{$args.q}", Namespace.Args -> """{"q":"A-z_0.9~"}""") == Right("/A-z_0.9~")
        )
      },
      test("a URL keeps the author's own URL syntax and escapes, and encodes only invalid characters") {
        assertTrue(
          url("/a b/{$args.x}?k=v&j=%20|", Namespace.Args -> """{"x":1}""") == Right("/a%20b/1?k=v&j=%20%7C"),
          url("/p;q=(1)/@x:y!*$+,'") == Right("/p;q=(1)/@x:y!*$+,'")
        )
      }
    )
  )

  private def urls = suite("urls")(
    test("source and connector paths are joined with exactly one slash") {
      assertTrue(
        joined("http://api.test/v2", "/items") == Right("http://api.test/v2/items"),
        joined("http://api.test/v2/", "items") == Right("http://api.test/v2/items"),
        joined("http://api.test/v2", "items") == Right("http://api.test/v2/items"),
        joined("http://api.test/v2/", "/items") == Right("http://api.test/v2/items")
      )
    },
    test("a trailing slash is kept, and a bare slash adds nothing") {
      assertTrue(
        joined("http://api.test/v2", "/items/") == Right("http://api.test/v2/items/"),
        joined("http://api.test/v2/", "/") == Right("http://api.test/v2/"),
        joined("http://api.test/v2", "/") == Right("http://api.test/v2")
      )
    },
    test("query strings are joined, source first, and repeated names are kept") {
      assertTrue(
        joined("http://api.test/v2?key=1", "/items?page=2") == Right("http://api.test/v2/items?key=1&page=2"),
        joined("http://api.test/v2?a=1", "?a=2") == Right("http://api.test/v2?a=1&a=2"),
        joined("http://api.test/v2", "?page=2") == Right("http://api.test/v2?page=2")
      )
    },
    test("fragments are dropped, and existing escapes are not encoded again") {
      assertTrue(
        joined("http://api.test/v2?x=1#top", "/items?y=2#end") == Right("http://api.test/v2/items?x=1&y=2"),
        joined("http://api.test/a%20b?q=c%20d", "/e%20f") == Right("http://api.test/a%20b/e%20f?q=c%20d")
      )
    },
    test("without a source, the connector URL is used as it is") {
      assertTrue(
        rendered(None, location("https://api.test")) == Right("https://api.test/"),
        rendered(None, location("https://api.test/items/{$args.id}"), Namespace.Args -> """{"id":"a/b"}""") ==
          Right("https://api.test/items/a%2Fb"),
        rendered(None, location("https://api.test?x=1")) == Right("https://api.test/?x=1")
      )
    },
    test("path segments come from the source URL, the source path, the connector URL and the connector path") {
      assertTrue(
        rendered(
          Some(location("http://api.test/v1", path = "$(['s', 1])")),
          location("/c/{$args.id}", path = "$args.tail"),
          Namespace.Args -> """{"id":7,"tail":["x y",null,"z"]}"""
        ) == Right("http://api.test/v1/s/1/c/7/x%20y/z"),
        rendered(None, location("http://api.test/", path = "$(['a'])")) == Right("http://api.test/a"),
        rendered(None, location("http://api.test/", path = "$(['a', null])")) == Right("http://api.test/a")
      )
    },
    test("a path segment that is . or .. is an error, wherever it comes from") {
      def withId(id: String, template: String = "https://api.test/users/{$args.id}/x") =
        rendered(None, location(template), Namespace.Args -> s"""{"id":"$id"}""")
      assertTrue(
        withId("..").isLeft,
        withId(".").isLeft,
        rendered(
          None,
          location("https://api.test/users", path = "$args.p"),
          Namespace.Args -> """{"p":[".."]}"""
        ).isLeft,
        rendered(None, location("https://api.test/a/../b")).isLeft,
        withId("a..") == Right("https://api.test/users/a../x"),
        withId("..", "https://api.test/x?q={$args.id}") == Right("https://api.test/x?q=..")
      )
    },
    test("query parameters come in the same order, skip nulls and repeat for arrays") {
      assertTrue(
        rendered(
          Some(location("http://api.test?a=1", queryParams = "b: 2")),
          location("/x?c=3", queryParams = "d: $args.d"),
          Namespace.Args -> """{"d":["4","5"]}"""
        ) == Right("http://api.test/x?a=1&b=2&c=3&d=4&d=5"),
        rendered(None, location("http://api.test/", queryParams = "skip: $(null) 'a b': 'c&d'")) ==
          Right("http://api.test/?a%20b=c%26d"),
        rendered(None, location("http://api.test/", queryParams = "skip: $(null)")) == Right("http://api.test/")
      )
    },
    test("a mapping without a value adds nothing") {
      assertTrue(
        rendered(
          None,
          location("http://api.test/x", path = "$args.gone?", queryParams = "$args.none?"),
          Namespace.Args -> "{}"
        ) ==
          Right("http://api.test/x")
      )
    },
    test("the source URL may insert configuration into the host") {
      assertTrue(
        rendered(
          Some(location("https://{$config.region}.api.test:{$config.port}/v1")),
          location("/items"),
          Namespace.Config -> """{"region":"eu","port":8443}"""
        ) == Right("https://eu.api.test:8443/v1/items")
      )
    },
    test("mappings of the wrong shape are errors") {
      assertTrue(
        rendered(None, location("http://api.test", path = "$('x')")).left.exists(_.contains("array")),
        rendered(None, location("http://api.test", queryParams = "$([1])")).left.exists(_.contains("object")),
        rendered(None, location("http://api.test", path = "$([{ a: 1 }])")).left.exists(_.contains("object")),
        rendered(None, location("http://api.test", queryParams = "a: $({ b: 1 })")).left
          .exists(_.contains("query parameter a"))
      )
    },
    test("the scheme and host must come from an absolute http or https URL") {
      assertTrue(
        rendered(None, location("/items")).isLeft,
        rendered(Some(location("/base")), location("/items")).isLeft,
        rendered(None, location("ftp://api.test/items")).left.exists(_.contains("ftp")),
        rendered(None, location("http:///items")).left.exists(_.contains("no host"))
      )
    }
  )
}
