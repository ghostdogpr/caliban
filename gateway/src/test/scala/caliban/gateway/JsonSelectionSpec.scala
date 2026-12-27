package caliban.gateway

import caliban.gateway.internal.connect.JsonSelection.LitExpr._
import caliban.gateway.internal.connect.JsonSelection._
import caliban.gateway.internal.connect.{ JsonSelection, JsonSelectionEval }
import caliban.{ PathValue, ResponseValue }
import com.github.plokhotnyuk.jsoniter_scala.core.{ readFromString, writeToString }
import zio.test._

object JsonSelectionSpec extends ZIOSpecDefault {

  private def parse(input: String): Either[String, JsonSelection] = JsonSelection.parse(input)

  private def list(items: NamedSelection*): SubSelection                                    = SubSelection.Named(items.toList)
  private def path(start: PathStart, steps: PathStep*): PathSelection                       =
    PathSelection(start, optional = false, steps.toList, None)
  private def key(name: String): PathSelection                                              = path(PathStart.Key(name))
  private def keyWith(name: String, selection: SubSelection)                                =
    PathSelection(PathStart.Key(name), optional = false, Nil, Some(selection))
  private def named(name: String): NamedSelection                                           = NamedSelection.Key(name, optional = false, None)
  private def namedWith(name: String, selection: SubSelection): NamedSelection              =
    NamedSelection.Key(name, optional = false, Some(selection))
  private def dot(name: String): PathStep                                                   = PathStep.Key(name, optional = false)
  private def call(method: Method, args: LitExpr*): PathStep                                = PathStep.Call(method, args.toList, optional = false)
  private def field(name: String, value: LitExpr): SubSelection                             = list(NamedSelection.Field(name, value))
  private def chain(op: LitOp, first: Operand, second: Operand, rest: Operand*): LitOpChain =
    LitOpChain(op, first, ::(second, rest.toList))

  private def fails(inputs: String*) = assertTrue(inputs.forall(parse(_).isLeft))

  def spec = suite("JsonSelectionSpec")(parsing, evaluation)

  private def parsing = suite("parsing")(
    suite("top level")(
      test("names and single keys are a list") {
        assertTrue(
          parse("id name") == Right(list(named("id"), named("name"))),
          parse("a") == Right(list(named("a"))),
          parse("a?") == Right(list(NamedSelection.Key("a", optional = true, None))),
          parse("a { b }") == Right(list(namedWith("a", list(named("b")))))
        )
      },
      test("any other single expression is a value") {
        assertTrue(
          parse("$") == Right(path(PathStart.Dollar)),
          parse("a.b") == Right(path(PathStart.Key("a"), dot("b"))),
          parse("$.a { b }") == Right(
            PathSelection(PathStart.Dollar, optional = false, List(dot("a")), Some(list(named("b"))))
          ),
          parse("a ?? b") == Right(chain(LitOp.NullishCoalescing, key("a"), key("b"))),
          parse("\"abc\"") == Right(LitString("abc")),
          parse("null") == Right(LitNull),
          parse("[1, \"a\", true]") == Right(LitArray(List(LitInt(1), LitString("a"), LitBoolean(true))))
        )
      },
      test("empty input and comments are an empty list") {
        assertTrue(
          parse("") == Right(list()),
          parse("  # nothing here\n  ") == Right(list()),
          parse("a # first\n b") == Right(list(named("a"), named("b")))
        )
      }
    ),
    suite("keys and literals")(
      test("a quoted string is a key in a selection and a literal in an expression") {
        assertTrue(
          parse("{ \"abc\" }") == Right(LitObject(list(named("abc")))),
          parse("x: \"abc\"") == Right(field("x", LitString("abc"))),
          parse("x: \"abc\" { y }") == Right(field("x", keyWith("abc", list(named("y"))))),
          parse("x: \"abc\".size") == Right(field("x", path(PathStart.Expr(LitString("abc")), dot("size")))),
          parse("\"a b\": c") == Right(field("a b", key("c")))
        )
      },
      test("keywords are literals only where an expression is expected") {
        assertTrue(
          parse("x: null") == Right(field("x", LitNull)),
          parse("x: false") == Right(field("x", LitBoolean(false))),
          parse("{ null }") == Right(LitObject(list(named("null")))),
          parse("x: nullFoo") == Right(field("x", key("nullFoo"))),
          parse("x: true { a }") == Right(field("x", keyWith("true", list(named("a"))))),
          parse("x: null?") == Right(field("x", PathSelection(PathStart.Expr(LitNull), optional = true, Nil, None)))
        )
      },
      test("numbers keep integers and floats apart") {
        assertTrue(
          parse("x: 1") == Right(field("x", LitInt(1))),
          parse("x: -12") == Right(field("x", LitInt(-12))),
          parse("x: 007") == Right(field("x", LitInt(7))),
          parse("x: 1.5") == Right(field("x", LitFloat(BigDecimal("1.5")))),
          parse("x: 1.") == Right(field("x", LitFloat(BigDecimal("1.0")))),
          parse("x: .5") == Right(field("x", LitFloat(BigDecimal("0.5")))),
          parse("x: 1.foo") == Right(field("x", path(PathStart.Expr(LitInt(1)), dot("foo")))),
          parse("x: 1 ...a") == Right(list(NamedSelection.Field("x", LitInt(1)), NamedSelection.Fragment(key("a"))))
        ) && fails("x: 1abc", "x: 1e5", "x: 1 { a }")
      },
      test("strings unescape every backslash pair, and \\n is a line break") {
        assertTrue(
          parse("x: 'it\\'s'") == Right(field("x", LitString("it's"))),
          parse("x: \"a\\nb\"") == Right(field("x", LitString("a\nb"))),
          parse("x: \"a\\tb\"") == Right(field("x", LitString("atb"))),
          parse("x: 'say \"hi\"'") == Right(field("x", LitString("say \"hi\""))),
          parse("x: \"a#b\"") == Right(field("x", LitString("a#b"))),
          parse("\"a#b\": c") == Right(field("a#b", key("c")))
        ) && fails("x: \"abc", "x: 'abc")
      },
      test("arrays and object literals") {
        assertTrue(
          parse("x: []") == Right(field("x", LitArray(Nil))),
          parse("x: [1, 2,]") == Right(field("x", LitArray(List(LitInt(1), LitInt(2))))),
          parse("x: [{ a: 1 }]") == Right(field("x", LitArray(List(LitObject(field("a", LitInt(1)))))))
        ) && fails("x: [,]", "x: [1 2]")
      }
    ),
    suite("paths")(
      test("variables, @ and expressions start a path") {
        assertTrue(
          parse("x: $args.id") == Right(field("x", path(PathStart.Var(Namespace.Args), dot("id")))),
          parse("x: $config") == Right(field("x", path(PathStart.Var(Namespace.Config)))),
          parse("x: @") == Right(field("x", path(PathStart.At))),
          parse("x: $(1)") == Right(field("x", path(PathStart.Expr(LitInt(1))))),
          parse("x: $ args") == Right(list(NamedSelection.Field("x", path(PathStart.Dollar)), named("args")))
        ) && fails(".a", "->first", "x: .a")
      },
      test("->as binds a local variable for the rest of its path, its arguments and its selection") {
        val local = path(PathStart.Local("v"))
        assertTrue(
          parse("x: a->as($v)") == Right(
            field("x", path(PathStart.Key("a"), PathStep.Bind("v", None, optional = false)))
          ),
          parse("x: a->as($v, @.b,)->echo($v)") == Right(
            field(
              "x",
              path(
                PathStart.Key("a"),
                PathStep.Bind("v", Some(path(PathStart.At, dot("b"))), optional = false),
                call(Method.Echo, local)
              )
            )
          ),
          parse("x: a->as($v)? { y: $v }") == Right(
            field(
              "x",
              PathSelection(
                PathStart.Key("a"),
                optional = false,
                List(PathStep.Bind("v", None, optional = true)),
                Some(list(NamedSelection.Field("y", local)))
              )
            )
          ),
          parse("x: $v").left.exists(_.contains("$v"))
        ) && fails(
          "x: $v",
          "x: $v->as($v)",
          "x: a->as($v) y: $v",
          "x: a->as($v, $v)",
          "x: [a->as($v), $v]",
          "x: a->as(1)",
          "x: a->as($args)",
          "x: a->as($v.b)",
          "x: a->as($v, 1, 2)",
          "x: a->as"
        )
      },
      test("method calls") {
        assertTrue(
          parse("x: $this.items->map(@.id)->first") == Right(
            field(
              "x",
              path(
                PathStart.Var(Namespace.This),
                dot("items"),
                call(Method.Map, path(PathStart.At, dot("id"))),
                call(Method.First)
              )
            )
          ),
          parse("x: a->first()") == parse("x: a->first"),
          parse("x: a -> slice(1, 2,)") == Right(
            field("x", path(PathStart.Key("a"), call(Method.Slice, LitInt(1), LitInt(2))))
          )
        ) && fails("x: a->unknown", "x: a->withError('no')", "x: a->withWarning('no')", "x: a->", "x: a->first(,)")
      },
      test("? marks a step optional unless it starts an operator") {
        assertTrue(
          parse("x: a?.b?") == Right(
            field(
              "x",
              PathSelection(PathStart.Key("a"), optional = true, List(PathStep.Key("b", optional = true)), None)
            )
          ),
          parse("x: a? ?? b") == Right(
            field(
              "x",
              chain(LitOp.NullishCoalescing, PathSelection(PathStart.Key("a"), optional = true, Nil, None), key("b"))
            )
          ),
          parse("x: a??b") == Right(field("x", chain(LitOp.NullishCoalescing, key("a"), key("b"))))
        )
      }
    ),
    suite("operators")(
      test("a chain uses one operator, and $(...) groups another chain") {
        assertTrue(
          parse("x: a ?? b ?? c") == Right(field("x", chain(LitOp.NullishCoalescing, key("a"), key("b"), key("c")))),
          parse("x: a ?! b") == Right(field("x", chain(LitOp.NoneCoalescing, key("a"), key("b")))),
          parse("x: $(a ?? b) ?! c") == Right(
            field(
              "x",
              chain(
                LitOp.NoneCoalescing,
                path(PathStart.Expr(chain(LitOp.NullishCoalescing, key("a"), key("b")))),
                key("c")
              )
            )
          )
        ) && fails("x: a ?? b ?! c", "x: a ??", "a ?? ")
      }
    ),
    suite("named selections")(
      test("items are separated by commas or by whitespace, never both") {
        assertTrue(
          parse("a, b") == Right(list(named("a"), named("b"))),
          parse("a, b,") == Right(list(named("a"), named("b"))),
          parse("a,") == Right(list(named("a"))),
          parse("x { a, }") == Right(list(namedWith("x", list(named("a")))))
        ) && fails("a, b c", "a b, c", "a b,", "x { , }", "a,,b")
      },
      test("an alias names any expression, and an alias with a selection is a group") {
        assertTrue(
          parse("x: a.b") == Right(field("x", path(PathStart.Key("a"), dot("b")))),
          parse("x: { a b }") == Right(list(NamedSelection.Group("x", list(named("a"), named("b"))))),
          parse("x: $({ a })") == Right(field("x", path(PathStart.Expr(LitObject(list(named("a")))))))
        ) && fails("x:", "x: { a }.b")
      },
      test("a spread is ... before a path, or a path that is not a single key with a selection") {
        val dollarA = PathSelection(PathStart.Dollar, optional = false, List(dot("a")), Some(list(named("c"))))
        assertTrue(
          parse("...a.b") == Right(list(NamedSelection.Fragment(path(PathStart.Key("a"), dot("b"))))),
          parse("a ...$.b") == Right(list(named("a"), NamedSelection.Fragment(path(PathStart.Dollar, dot("b"))))),
          parse("$.a { c } b") == Right(list(NamedSelection.Fragment(dollarA), named("b")))
        ) && fails("...{ a }", "... 1")
      },
      test("a path that names no output must be the only item, and the list is then anonymous") {
        assertTrue(
          parse("x { $.a }") == Right(list(namedWith("x", SubSelection.Anonymous(path(PathStart.Dollar, dot("a")))))),
          parse("x: $({ $.a })") == Right(
            field("x", path(PathStart.Expr(LitObject(SubSelection.Anonymous(path(PathStart.Dollar, dot("a")))))))
          )
        ) &&
        fails("a.b c", "$ b", "$foo b", "x { a $.b }", "x { @ b }") &&
        assertTrue(parse("a.b c").left.exists(_.contains("alias")))
      }
    ),
    test("errors report the position of the failure") {
      assertTrue(
        parse("x { a: }").left.exists(_.contains("1:8")),
        parse("$.a ?? ").left.exists(_.contains("1:8"))
      )
    },
    test("every method has a distinct name") {
      assertTrue(
        Method.byName.size == Method.values.size,
        Method.values.size == 38,
        Namespace.byName.size == Namespace.values.size
      )
    }
  )

  private def json(text: String): ResponseValue = readFromString[ResponseValue](text)

  private def evaluate(selection: String, input: String, vars: (Namespace, String)*) =
    parse(selection).map(
      JsonSelectionEval(_, vars.map { case (name, value) => name -> json(value) }.toMap, json(input))
    )

  private def output(
    selection: String,
    input: String,
    vars: (Namespace, String)*
  ): Either[String, Option[ResponseValue]] =
    evaluate(selection, input, vars: _*).map(_._1)

  private def errorPaths(
    selection: String,
    input: String,
    vars: (Namespace, String)*
  ): Either[String, List[List[PathValue]]] =
    evaluate(selection, input, vars: _*).map(_._2.map(_.path))

  private def some(text: String) = Right(Some(json(text)))

  /** The result rendered as compact JSON, so that `3.0` is the same value however it is stored. */
  private def value(expression: String, input: String): Either[String, Option[String]] =
    output(expression, input).map(_.map(writeToString(_)))

  private def errorCount(expression: String, input: String): Either[String, Int] =
    evaluate(expression, input).map(_._2.size)

  private def is(text: String)                        = Right(Some(text))
  private val missing: Either[String, Option[String]] = Right(None)

  private def keyAt(name: String): PathValue = PathValue.Key(name)
  private def indexAt(i: Int): PathValue     = PathValue.Index(i)

  private def evaluation = suite("evaluation")(
    suite("selections")(
      test("named selections pick fields, and a list applies to every element of an array") {
        assertTrue(
          output("id name", """{"id": 1, "name": "a", "other": 2}""") == some("""{"id": 1, "name": "a"}"""),
          output("id", """[{"id": 1}, {"id": 2}]""") == some("""[{"id": 1}, {"id": 2}]"""),
          output("items { id }", """{"items": [{"id": 1, "x": 0}, {"id": 2}]}""") == some(
            """{"items": [{"id": 1}, {"id": 2}]}"""
          ),
          output("", """{"a": 1}""") == some("{}"),
          output("\"a b\" id", """{"a b": 1, "id": 2}""") == some("""{"a b": 1, "id": 2}""")
        )
      },
      test("a missing property is left out and reported, unless ? follows it") {
        assertTrue(
          output("id missing", """{"id": 1}""") == some("""{"id": 1}"""),
          errorPaths("id missing", """{"id": 1}""") == Right(List(List(keyAt("missing")))),
          output("id missing?", """{"id": 1}""") == some("""{"id": 1}"""),
          errorPaths("id missing?", """{"id": 1}""") == Right(Nil),
          output("x: a?.b", """{"a": null}""") == some("{}"),
          errorPaths("x: a?.b", """{"a": null}""") == Right(Nil),
          errorPaths("x: a.b", """{"a": null}""") == Right(List(List(keyAt("a"), keyAt("b"))))
        )
      },
      test("an alias names any expression") {
        assertTrue(
          output("currency: \"USD\" n: 1.5 i: 2 t: true z: null", "{}") ==
            some("""{"currency": "USD", "n": 1.5, "i": 2, "t": true, "z": null}"""),
          output("x: a.b", """{"a": {"b": 1}}""") == some("""{"x": 1}"""),
          output("g: { a b }", """{"a": 1, "b": 2, "c": 3}""") == some("""{"g": {"a": 1, "b": 2}}""")
        )
      },
      test("a selection on a primitive keeps the primitive") {
        assertTrue(output("name { x }", """{"name": "abc"}""") == some("""{"name": "abc"}"""))
      },
      test("a path that names no output gives its own value, or an empty object when it has none") {
        assertTrue(
          output("x { $.a }", """{"x": {"a": [1, 2]}}""") == some("""{"x": [1, 2]}"""),
          errorPaths("x { $.a }", """{"x": {"a": [1, 2]}}""") == Right(Nil),
          output("x { $.missing? }", """{"x": {}}""") == some("""{"x": {}}"""),
          errorPaths("x { $.missing? }", """{"x": {}}""") == Right(Nil)
        )
      },
      test("sibling outputs merge deeply") {
        assertTrue(
          output("a { x } a { y }", """{"a": {"x": 1, "y": 2, "z": 3}}""") == some("""{"a": {"x": 1, "y": 2}}""")
        )
      }
    ),
    suite("paths")(
      test("a key on an array reads it from every element, and later steps apply to the whole array") {
        assertTrue(
          output("x: items.id", """{"items": [{"id": 1}, {"id": 2}]}""") == some("""{"x": [1, 2]}"""),
          output("x: items.id", """{"items": [{"id": 1}, {}]}""") == some("""{"x": [1, null]}"""),
          errorPaths("x: items.id", """{"items": [{"id": 1}, {}]}""") == Right(
            List(List(keyAt("items"), indexAt(1), keyAt("id")))
          ),
          output("x: a.b", """{"a": [[{"b": 1}], [{"b": 2}]]}""") == some("""{"x": [[1], [2]]}""")
        )
      },
      test("$ is the value of the enclosing selection, and variables are read by name") {
        assertTrue(
          output("items { id: $.id }", """{"items": [{"id": 1}]}""") == some("""{"items": [{"id": 1}]}"""),
          output("x: $args.id", "{}", Namespace.Args -> """{"id": 7}""") == some("""{"x": 7}"""),
          output("x: $this", "{}") == some("{}"),
          errorPaths("x: $this", "{}") == Right(List(Nil)),
          output("x: @.a", """{"a": 1}""") == some("""{"x": 1}""")
        )
      },
      test("a single expression at the top level is the result itself") {
        assertTrue(
          output("$.a", """{"a": [1, 2]}""") == some("[1, 2]"),
          output("$args.id", "{}", Namespace.Args -> """{"id": "7"}""") == some("\"7\""),
          output("\"abc\"", "{}") == some("\"abc\"")
        )
      },
      test("expressions and literals can start a path") {
        assertTrue(
          output("x: $(\"abc\")", "{}") == some("""{"x": "abc"}"""),
          output("x: $({ a: 1, b: b })", """{"b": 2}""") == some("""{"x": {"a": 1, "b": 2}}"""),
          errorPaths("x: \"abc\".size", "{}") == Right(List(List(keyAt("size"))))
        )
      }
    ),
    suite("spreads")(
      test("a spread merges the fields of an object into the enclosing object") {
        assertTrue(
          output("... a z", """{"a": {"x": 1, "y": 2}, "z": 3}""") == some("""{"x": 1, "y": 2, "z": 3}"""),
          output("$.a { x } z", """{"a": {"x": 1, "y": 2}, "z": 3}""") == some("""{"x": 1, "z": 3}""")
        )
      },
      test("spreading null makes the whole object null, and spreading anything else is an error") {
        assertTrue(
          output("z ... a", """{"a": null, "z": 1}""") == some("null"),
          output("z ... a", """{"a": "s", "z": 1}""") == some("""{"z": 1}"""),
          errorPaths("z ... a", """{"a": "s", "z": 1}""").map(_.size) == Right(1)
        )
      },
      test("a spread without a value adds nothing, and only its path reports why") {
        assertTrue(
          output("z ... a?", """{"z": 1}""") == some("""{"z": 1}"""),
          errorPaths("z ... a?", """{"z": 1}""") == Right(Nil),
          errorPaths("z ... a", """{"z": 1}""") == Right(List(List(keyAt("a"))))
        )
      }
    ),
    suite("literals and operators")(
      test("array literals put null where an element has no value") {
        assertTrue(
          output("x: [a, missing]", """{"a": 1}""") == some("""{"x": [1, null]}"""),
          errorPaths("x: [a, missing]", """{"a": 1}""").map(_.size) == Right(1)
        )
      },
      test("?? skips null and missing values, and drops the errors of the operands it skipped") {
        assertTrue(
          output("x: a ?? b", """{"a": null, "b": 1}""") == some("""{"x": 1}"""),
          output("x: missing ?? b", """{"b": 1}""") == some("""{"x": 1}"""),
          errorPaths("x: missing ?? b", """{"b": 1}""") == Right(Nil),
          output("x: missing ?? null", "{}") == some("""{"x": null}"""),
          errorPaths("x: missing ?? null", "{}") == Right(Nil),
          output("x: missing ?? other", "{}") == some("{}"),
          errorPaths("x: missing ?? other", "{}").map(_.size) == Right(2)
        )
      },
      test("?! skips only missing values") {
        assertTrue(
          output("x: a ?! b", """{"a": null, "b": 1}""") == some("""{"x": null}"""),
          output("x: missing ?! b", """{"b": 1}""") == some("""{"x": 1}""")
        )
      }
    ),
    suite("methods")(
      test("->as binds a variable for the rest of its path, which continues with the input") {
        val person = """{"person": {"id": 1, "name": "A"}}"""
        assertTrue(
          value("$.person->as($p, @.name)->echo([@.id, $p])", person) == is("""[1,"A"]"""),
          value("person->as($p) { n: $p.name i: id }", person) == is("""{"n":"A","i":1}"""),
          value("$->as($v, 1)->as($v, 2)->echo($v)", "0") == is("2"),
          value("$->as($v, @.missing)->echo($v)", "{}") == missing,
          errorPaths("$->as($v, @.missing)->echo($v)", "{}") ==
            Right(List(List(keyAt("->as"), keyAt("missing")), List(keyAt("->echo"))))
        )
      },
      test("->map applies its argument to each element, and later steps see the whole array") {
        assertTrue(
          value("$.items->map(@.id)", """{"items": [{"id": 1}, {}]}""") == is("[1,null]"),
          value("$->map(@->add(1))", "2") == is("[3]"),
          value("$.items.id->first", """{"items": [{"id": 1}, {"id": 2}]}""") == is("1"),
          value("$.xs->filter(@->eq(limit))", """{"xs": [1, 2], "limit": 2}""") == is("[2]")
        )
      },
      test("->match returns the value of the first pair whose pattern equals the input") {
        assertTrue(
          value("""$->match(["a", 1], [@, 2])""", "\"a\"") == is("1"),
          value("""$->match(["a", 1], [@, 2])""", "\"z\"") == is("2"),
          value("""$->match([1, "int"])""", "1.0") == missing,
          errorCount("""$->match([1, "int"])""", "1.0") == Right(1)
        )
      },
      test("->first, ->last, ->slice, ->size and ->get count characters as code points") {
        assertTrue(
          value("$->first", "[]") == missing,
          errorCount("$->first", "[]") == Right(0),
          value("$->first", "\"\uD83D\uDE42x\"") == is("\"\uD83D\uDE42\""),
          value("$->last", "5") == is("5"),
          errorCount("$->last", "5") == Right(1),
          value("$->slice(1, 3)", "[1, 2, 3, 4]") == is("[2,3]"),
          value("$->slice(1)", "\"\u00e9\uD83D\uDE42\"") == is("\"\uD83D\uDE42\""),
          value("$->slice(-5, 99)", "\"abc\"") == is("\"abc\""),
          value("$->slice(2, 1)", "[1, 2, 3]") == is("[]"),
          value("$->size", "\"\u00e9\uD83D\uDE42x\"") == is("3"),
          value("$->size", """{"a": 1}""") == is("1"),
          value("$->size", "1") == missing,
          value("$->get(-1)", "[10, 20, 30]") == is("30"),
          value("$->get(3)", "[10, 20, 30]") == missing,
          value("$->get(1)", "\"a\uD83D\uDE00b\"") == is("\"\uD83D\uDE00\""),
          value("""$->get("k")""", """{"k": "v"}""") == is("\"v\"")
        )
      },
      test("->entries, ->jsonStringify and ->jsonParse") {
        assertTrue(
          value("$->entries", """{"a": 1, "b": "two"}""") == is(
            """[{"key":"a","value":1},{"key":"b","value":"two"}]"""
          ),
          value("$->jsonStringify", """{"a": [1, "x", null]}""") == is(""""{\"a\":[1,\"x\",null]}""""),
          value("$->jsonParse", "\" [1, 2.5] \"") == is("[1,2.5]"),
          value("$->jsonParse", "\"{oops\"") == missing,
          errorCount("$->jsonParse", "\"{oops\"") == Right(1)
        )
      },
      test("->joinNotNull and ->toString turn scalars into text") {
        assertTrue(
          value("""$->joinNotNull(", ")""", """[null, "a", 1, true]""") == is("\"a, 1, true\""),
          value("""$->joinNotNull(", ")""", "[[1]]") == missing,
          value("$->toString", "null") == is("\"\""),
          value("$->toString", "1.5") == is("\"1.5\""),
          value("$->toString", "true") == is("\"true\""),
          value("$->toString", "[1]") == missing
        )
      },
      test("->filter and ->find need a boolean condition") {
        assertTrue(
          value("$->filter(@->gt(1))", "[1, 2, 3]") == is("[2,3]"),
          value("$->find(@->gt(1))", "[1, 2, 3]") == is("2"),
          value("$->find(@->gt(5))", "[1, 2, 3]") == missing,
          errorCount("$->find(@->gt(5))", "[1, 2, 3]") == Right(0),
          value("$->filter(@)", "[true, 1]") == missing,
          errorCount("$->filter(@)", "[true, 1]") == Right(1),
          value("$->filter(@->eq(2))", "2") == is("[2]")
        )
      },
      test("->eq, ->in and ->contains treat 1 and 1.0 as equal only at the top level") {
        assertTrue(
          value("$->eq(1)", "1.0") == is("true"),
          value("$->ne(2)", "1") == is("true"),
          value("""$->eq({ "b": 2, "a": 1 })""", """{"a": 1, "b": 2}""") == is("true"),
          value("$->eq([1.0])", "[1]") == is("false"),
          value("$->in([1, 2])", "2.0") == is("true"),
          value("""$->contains("b")""", """["a", "b"]""") == is("true"),
          value("""$->contains("b")""", "\"abc\"") == missing
        )
      },
      test("->gt and friends compare two numbers or two strings") {
        assertTrue(
          value("$->gt(9.5)", "10") == is("true"),
          value("$->lte(9)", "9") == is("true"),
          value("""$->lt("b")""", "\"a\"") == is("true"),
          value("""$->gt("1")""", "1") == missing,
          errorCount("""$->gt("1")""", "1") == Right(1)
        )
      },
      test("->and and ->or stop at the deciding argument, and ->not negates") {
        assertTrue(
          value("$->and(false, $.missing)", "true") == is("false"),
          errorCount("$->and(false, $.missing)", "true") == Right(0),
          value("$->or(1)", "false") == is("false"),
          errorCount("$->or(1)", "false") == Right(1),
          value("$->or(true)", "false") == is("true"),
          value("$->not", "true") == is("false"),
          value("$->not", "0") == missing
        )
      },
      test("->parseInt reads strict integers in a base") {
        assertTrue(
          value("""$->parseInt(16)""", "\"ff\"") == is("255"),
          value("$->parseInt", "\"-7\"") == is("-7"),
          value("$->parseInt", "12.7") == is("12"),
          value("$->parseInt", "\"42abc\"") == missing,
          value("$->parseInt", "\" 42\"") == missing,
          value("$->parseInt(37)", "\"1\"") == missing,
          value("$->parseInt", "\"-9223372036854775808\"") == is("-9223372036854775808"),
          value("$->parseInt", "\"9223372036854775808\"") == missing,
          value("$->parseInt", "\"" + "9" * 200000 + "\"") == missing
        )
      },
      test("arithmetic keeps integers exact, and ->div gives a float") {
        assertTrue(
          value("$->add(1, 2)", "3") == is("6"),
          value("$->sub(10)", "5") == is("-5"),
          value("$->mul(2.5)", "4") == is("10.0"),
          value("$->div(2)", "6") == is("3.0"),
          value("$->mod(3)", "-7") == is("-1"),
          value("$->add(1)", "9223372036854775807") == is("9223372036854775808"),
          value("$->div(0)", "1") == missing,
          errorCount("$->div(0)", "1") == Right(1),
          value("$->mod(0)", "1") == missing,
          value("$->add(1)", "\"1\"") == missing
        )
      },
      test("->keysToCamelCase renames keys, and the deep form renames nested keys too") {
        val keys =
          """{"getHTTPResponse": 0, "v2API": 0, "a_b_c": 0, "_private": 0, "1st_place": 0, "x2Y": 0, "user-id": 0}"""
        assertTrue(
          value("$->keysToCamelCase", keys) ==
            is("""{"getHttpResponse":0,"v2Api":0,"aBC":0,"private":0,"1stPlace":0,"x2Y":0,"userId":0}"""),
          value("$->keysToCamelCase", """{"user_id": {"inner_key": [{"deep_key": 1}]}}""") ==
            is("""{"userId":{"inner_key":[{"deep_key":1}]}}"""),
          value("$->keysToCamelCaseDeep", """{"user_id": {"inner_key": [{"deep_key": 1}]}}""") ==
            is("""{"userId":{"innerKey":[{"deepKey":1}]}}"""),
          value("$->keysToCamelCase", """{"foo_bar": 1, "fooBar": 2}""") == is("""{"fooBar":2}"""),
          errorCount("$->keysToCamelCase", """{"foo_bar": 1, "fooBar": 2}""") == Right(1)
        )
      },
      test("->split keeps empty pieces, and ->trim removes Unicode white space") {
        assertTrue(
          value("""$->split(",")""", "\",a,,\"") == is("""["","a","",""]"""),
          value("""$->split("")""", "\"\u00e9\uD83D\uDE42\"") == is("[\"\u00e9\",\"\uD83D\uDE42\"]"),
          value("""$->split(",", 1)""", "\"a,b\"") == is("""["a"]"""),
          value("$->trim", "\"\\u00a0 a b \\u2003\"") == is("\"a b\""),
          value("$->trimStart", "\" a \"") == is("\"a \""),
          value("$->trimEnd", "\" a \"") == is("\" a\"")
        )
      }
    )
  )
}
