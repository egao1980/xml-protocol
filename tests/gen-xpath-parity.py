"""Freeze lxml XPath 1.0 results as tests/xpath-parity.sexp.

    uv run --with lxml python tests/gen-xpath-parity.py

Node-sets become descriptors (same scheme as tests/xpath-test.lisp):
  R              root node
  E/1/2          element, 1-based XPath child positions from the root
  T/… C/… P/…    text / comment / processing-instruction
  A/1/2@{uri}n   attribute
  N:p=uri        namespace node (lxml gives no parent)
SPEC holds the few cases where libxml2 departs from XPath 1.0; the test
expects the spec value there and counts them as lxml disagreements.
"""
import os
import sys
from lxml import etree

DOCS = {
    "lib": """<?xml version="1.0"?>
<!--top-->
<library xmlns:x="urn:x" open="yes">
  <shelf id="s1" floor="1">
    <book id="b1" year="1999" lang="en"><title>Lisp in Small Pieces</title><price>59.5</price><author>Queinnec</author></book>
    <book id="b2" year="2005"><title>Practical Common Lisp</title><price>40</price><author>Seibel</author><author>Guest</author></book>
    <!--gap-->
    <book id="b3" year="1990"><title>On Lisp</title><price>0</price><author>Graham</author></book>
  </shelf>
  <shelf id="s2" floor="2">
    <book id="b4" year="2012"><title>Land of  Lisp</title><price>39.95</price><author>Barski</author></book>
    <?note keep this?>
    <x:extra x:kind="k">tail &amp; more</x:extra>
  </shelf>
  <empty/>
</library>
<?trailer end?>""",
    "ns": """<r xmlns="urn:d" xmlns:a="urn:a" xmlns:b="urn:b" xml:lang="en-GB">
  <item a:k="1" k="2">one</item>
  <a:item b:k="3">two</a:item>
  <b:item xmlns:b="urn:b2" xml:lang="fr">three</b:item>
  <sub xmlns=""><item>four</item><item xml:id="i5">five</item></sub>
</r>""",
    "mix": """<doc><p>Hello <b>big</b> world<![CDATA[ <raw> ]]>end</p><p>  spaced   out
 text  </p><n>3</n><n>4.5</n><n>-2</n><n>abc</n><n> 7 </n><e/><q xml:id="q1" ref="q2 q3"/><q xml:id="q2"/><q xml:id="q3" ref="q1"/></doc>""",
}

NS = {"x": "urn:x", "d": "urn:d", "a": "urn:a", "b": "urn:b", "b2": "urn:b2"}

# (doc, expr, context-expr or None, vars or None)
CASES = []


def add(doc, exprs, context=None, variables=None):
    for e in exprs:
        CASES.append((doc, e, context, variables))


# --- node sets, axes, node tests ---------------------------------------------
add("lib", [
    "/library", "/library/shelf", "shelf", "//book", "//book/title", "/*", "/*/*",
    "//shelf/book[1]", "//shelf/book[last()]", "(//book)[last()]", "(//book)[2]",
    "//book[@year > 2000]", "//book[price > 39.95]", "//book[author = 'Seibel']",
    "//book[count(author) = 2]", "//book[title][price]", "//book[2][@id]",
    "//book[@id='b3']/preceding-sibling::*", "//book[@id='b3']/preceding-sibling::node()",
    "//book[@id='b1']/following-sibling::*", "//book[@id='b1']/following-sibling::book[1]",
    "//book[@id='b2']/following::*", "//book[@id='b2']/following::title",
    "//book[@id='b3']/preceding::book", "//book[@id='b3']/preceding::*[1]",
    "//book[@id='b3']/preceding::book[1]", "//book[@id='b3']/preceding::book[last()]",
    "//title[. = 'On Lisp']/ancestor::*", "//title[. = 'On Lisp']/ancestor::*[1]",
    "//title[. = 'On Lisp']/ancestor-or-self::*", "//title[. = 'On Lisp']/ancestor::*[last()]",
    "//author/..", "//author/parent::book", "//price/self::price", "//price/self::title",
    "/library/descendant::author", "/library/descendant::*[3]", "//shelf/descendant-or-self::shelf",
    "/descendant-or-self::node()[self::comment()]", "//comment()", "/comment()",
    "//processing-instruction()", "//processing-instruction('note')", "/processing-instruction('trailer')",
    "//text()", "//shelf/text()", "//book/title/text()", "//node()[not(self::*)][not(self::text())]",
    "//@*", "//@id", "//book/@*", "//@year[. < 2000]", "//book[@lang]/@lang",
    "//@id/..", "//@id/parent::*[@year=1999]", "//@id/ancestor::shelf",
    "//book[@id='b2']/@year/following::*[1]", "//book[@id='b2']/@year/preceding::*",
    "//book[@id='b2']/@year/following-sibling::node()", "//shelf[1]/@floor/following::author",
    "//x:extra", "//x:*", "//x:extra/@x:kind", "//@x:*", "//*[local-name()='extra']",
    "/library/namespace::*", "//x:extra/namespace::x", "/library/namespace::xml",
    "//book | //shelf", "//title | //title", "//book[1] | //book[last()]",
    "(//book | //title)[3]", "//author[. = 'Guest'] | //@open", "//nosuch", "//book[0]",
    "//book[position() = last() - 1]", "//book[position() mod 2 = 1]",
    "//book[position() < 3][last()]", "//shelf/book[position() > 1]",
    "//*[starts-with(name(), 'sh')]", "//book[contains(title, 'Common')]",
    "//book[not(@lang)]", "//book[@year = //book[@id='b1']/@year]",
    "//book[price = 0]", "//book[price != 0]", "//book[sum(price) > 40]",
    "//empty/*", "//empty/node()", "//*[not(node())]", "//*[not(*)][text()]",
    ".", "..", "/", "/..", "//shelf[2]/book/following::node()",
    "//shelf[2]/preceding::comment()", "//*[@*]",
    "id('b2')", "/library/shelf[@id='s2']/*[2]",
    "//book/title[string-length() > 12]", "//book[title = 'Land of  Lisp']",
    "//book[normalize-space(title) = 'Land of Lisp']",
])
add("lib", ["preceding::*", "following::*", "ancestor::node()", "ancestor-or-self::node()",
            "preceding-sibling::node()", "following-sibling::node()", "..", "../..", "*",
            "@*", "descendant::text()", "self::book"],
    context="//book[@id='b2']")
# attribute / text context: lxml only takes element contexts, so spell the path out
add("lib", ["//book[@id='b2']/@year/" + e for e in
            ["..", "following::node()[1]", "preceding::node()[1]", "parent::*", "ancestor::*",
             "self::node()", "following-sibling::node()", "preceding-sibling::node()",
             "descendant::node()", "child::node()", "attribute::*", "namespace::*"]])
add("lib", ["name(//book[@id='b2']/@year)", "string(//book[@id='b2']/@year)"])
add("mix", ["//p[1]/text()[2]/" + e for e in
            ["..", "following::node()", "preceding::node()", "following-sibling::node()",
             "preceding-sibling::*", "ancestor::*", "self::text()", "self::*"]])

add("ns", [
    "/d:r", "/r", "//d:item", "//item", "//a:item", "//b:item", "//b2:item", "//*[local-name()='item']",
    "//@a:k", "//@k", "//@b:k", "//sub/item", "//sub/d:item", "//d:*", "//a:*",
    "//*/namespace::*", "/d:r/namespace::*", "//b2:item/namespace::*", "//sub/namespace::*",
    "//sub/item/namespace::*", "//namespace::b", "//*[lang('en')]", "//*[lang('fr')]",
    "//*[lang('EN-gb')]", "//d:item[lang('en')]", "//*[lang('de')]", "id('i5')",
    "//*[namespace-uri() = 'urn:b2']", "//*[name() = 'a:item']",
])

add("mix", [
    "//p/text()", "//p[1]/node()", "//p[1]/text()[2]", "//b/following-sibling::text()",
    "//n[. > 3]", "//n[. = 3]", "//n[number(.) = number(.)]", "//n[. != 'abc']",
    "//q[@ref]", "id('q1')", "id('q2 q3 nope')", "id(//q[1]/@ref)", "id(//q/@ref)",
    "//e/following::*", "//text()[normalize-space() = '']",
])

# --- strings -------------------------------------------------------------------
add("lib", [
    "string(/library/shelf/book/title)", "string(//book[2]/@year)", "string(//nosuch)",
    "string(//book[1])", "string(/)", "string(//shelf[2])", "string(//x:extra)",
    "concat('a', 'b')", "concat(//book[1]/@id, '-', //book[2]/@id, '-', 3)",
    "substring('12345', 2, 3)", "substring('12345', 2)", "substring('12345', 1.5, 2.6)",
    "substring('12345', 0, 3)", "substring('12345', 0 div 0, 3)", "substring('12345', 1, 0 div 0)",
    "substring('12345', -42, 1 div 0)", "substring('12345', -1 div 0, 1 div 0)",
    "substring('12345', -1)", "substring('', 1, 2)",
    "substring-before('1999/04/01', '/')", "substring-after('1999/04/01', '/')",
    "substring-before('abc', 'z')", "substring-after('abc', 'z')", "substring-after('abc', '')",
    "substring-before('abc', '')",
    "normalize-space('  a   b \t c\n ')", "normalize-space('')", "normalize-space(//book[4]/title)",
    "translate('bar', 'abc', 'ABC')", "translate('--aaa--', 'abc-', 'ABC')", "translate('abc', '', 'x')",
    "translate('aaa', 'aa', 'xy')",
    "name(/*)", "name(//x:extra)", "name(//x:extra/@x:kind)", "name()", "name(//nosuch)",
    "local-name(//x:extra)", "local-name(//@x:kind)", "local-name(//comment())",
    "local-name(//processing-instruction())", "name(//processing-instruction())",
    "namespace-uri(//x:extra)", "namespace-uri(//@x:kind)", "namespace-uri(/*)",
    "string(true())", "string(false())", "string(1 = 1)", "string('x')",
    "string(//book[1]/price)", "string(//comment())", "string(//processing-instruction())",
    "string(//book/@year)", "string(//@open)",
], context="/library")
add("ns", ["name(//a:item)", "name(//b2:item)", "local-name(//b2:item)",
           "namespace-uri(//b2:item)", "namespace-uri(//sub/item)", "name(//@a:k)",
           "name(/d:r/namespace::a)", "local-name(/d:r/namespace::a)", "string(/d:r/namespace::a)",
           "namespace-uri(/d:r/namespace::a)", "string(//@b:k)", "string(/)"])
add("mix", ["string(//p[1])", "string(//p[2])", "normalize-space(//p[2])", "string(//p[1]/text()[3])",
            "string-length(//p[1])", "string-length('')", "string-length('héllo')",
            "concat(//n[1], //n[2])", "string(//b)"])

# --- numbers -------------------------------------------------------------------
add("lib", [
    "count(//book)", "count(//author)", "count(//@*)", "count(//node())", "count(/)",
    "count(//text())", "count(//namespace::*)", "count(//book/following::*)",
    "count(//book/preceding::*)", "count(//*/ancestor::*)",
    "sum(//price)", "sum(//book/@year)", "sum(//nosuch)", "sum(//title)",
    "1 + 2", "7 - 10", "3 * 4", "10 div 4", "10 mod 3", "-10 mod 3", "10 mod -3", "5.5 mod 2",
    "1 div 0", "-1 div 0", "0 div 0", "-(1 div 0)", "1 div (-1 div 0)",
    "2 + 3 * 4", "(2 + 3) * 4", "- 5", "--5", "-(-5)", "1 - -1", "10 div 4 * 2",
    "number('42')", "number('  3.25  ')", "number('-7')", "number('.5')", "number('5.')",
    "number('abc')", "number('')", "number('1 2')", "number('+1')", "number(true())",
    "number(false())", "number(//book[1]/price)", "number(//book/title)", "number(//nosuch)",
    "floor(2.7)", "floor(-2.7)", "ceiling(2.1)", "ceiling(-2.1)", "round(2.5)", "round(-2.5)",
    "round(2.4999)", "round(-0.4)", "round(1 div 0)", "round(0 div 0)", "floor(0 div 0)",
    "string-length(//book[1]/title)", "string-length()", "position()", "last()",
    "count(//book[position() > 1])", "//book[1]/price * 2", "//price[1] + //price[2]",
    "sum(//price) div count(//price)", "number('0.1') + number('0.2')", "1 div 4", "1 div 8",
    "0.5", "123456789", "1000000", "100000000000", "0.001", "0.0000123", "-0.25", "3.0",
    "1 div 3", "2 div 3", "12345678901234567890",
    "string(1 div 0)", "string(0 div 0)", "string(-1 div 0)", "string(-0)", "string(0.5)",
    "string(100)", "string(-100.25)", "string(1 div 4)",
    "string(100000000000)", "string(0.000001)", "string(1 div 3)", "string(0.1 + 0.2)",
], context="/library")

# --- booleans ------------------------------------------------------------------
add("lib", [
    "true()", "false()", "not(true())", "boolean(//book)", "boolean(//nosuch)",
    "boolean('')", "boolean('false')", "boolean(0)", "boolean(-0)", "boolean(0 div 0)",
    "boolean(2)", "boolean(1 div 0)", "1 = 1", "1 = 2", "1 != 2", "'a' = 'a'", "'a' = 'b'",
    "1 < 2", "2 <= 2", "3 > 4", "3 >= 3", "'10' < '9'", "'abc' < 1", "true() = 1",
    "false() = ''", "1 = '1'", "1 = '1.0'", "'1' = '1.0'", "true() = 'x'", "0 div 0 = 0 div 0",
    "0 div 0 != 0 div 0", "0 div 0 < 1", "1 div 0 > 1000000",
    "//book/@year = 2005", "//book/@year != 2005", "//book/@year > 2010", "//book/@year < 1980",
    "//book/@year = '1999'", "//title = 'On Lisp'", "//title != 'On Lisp'", "//nosuch = 'x'",
    "//nosuch != 'x'", "//nosuch = //nosuch", "//book/@year = //book/@year",
    "//book[1]/@year = //book[2]/@year", "//book[1]/@year < //book[2]/@year",
    "//book/@year < //book/@year", "//nosuch = false()", "//book = true()", "//nosuch = 0",
    "//price = 0", "//price > 59", "//price >= 59.5", "//title < 5", "2 > //price",
    "1 = 1 and 2 = 2", "1 = 1 and 1 = 2", "1 = 2 or 2 = 2", "1 = 2 or 2 = 3",
    "not(//nosuch)", "starts-with('lisp', 'li')", "starts-with('lisp', 'is')",
    "starts-with('a', '')", "contains('lisp', 'is')", "contains('lisp', '')", "contains('', 'a')",
    "lang('en')", "//book[1]/title = 'Lisp in Small Pieces' and count(//book) = 4",
    "1 < 2 < 3", "3 > 2 > 1", "1 = 1 = 1", "1 + 1 = 2 = true()",
], context="/library")
add("ns", ["lang('en')", "lang('en-gb')", "lang('fr')"], context="//b2:item")
add("ns", ["//b2:item/text()[lang('fr')]", "//text()[lang('en')]", "//@*[lang('fr')]"])
add("ns", ["lang('en')"], context="//sub/item[1]")

# --- variables -------------------------------------------------------------------
VARS = {"s": ("string", "Lisp"), "n": ("number", 2.0), "t": ("boolean", True),
        "f": ("boolean", False), "books": ("xpath", "//book"), "first": ("xpath", "//book[1]")}
add("lib", [
    "$s", "$n", "$t", "$f", "$books", "count($books)", "$books[$n]", "$books[@year > 2000]",
    "$books/title", "$first/following-sibling::book", "concat($s, '!')", "$n * $n",
    "//book[contains(title, $s)]", "$books[position() = $n]/@id", "$books | $first",
    "$t and $f", "not($f)", "$books = $first", "$s = 'Lisp'", "$n = 2",
    "string($books)", "$first/title = //title", "(//book)[$n]/title", "//book[$n]",
], context="/library", variables=VARS)


def lisp_str(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def xchildren(node):
    """XPath children of an lxml element, or of the document for None."""
    if node is None:
        root = DOC_ROOT
        before = list(reversed(list(root.itersiblings(preceding=True))))
        after = list(root.itersiblings())
        return before + [root] + after
    out = []
    if node.text:
        out.append(("text", node))
    for c in node:
        out.append(c)
        if c.tail:
            out.append(("tail", c))
    return out


def index_of(seq, item):
    for i, x in enumerate(seq):
        if isinstance(item, tuple):
            if isinstance(x, tuple) and x[0] == item[0] and x[1] is item[1]:
                return i + 1
        elif x is item:
            return i + 1
    raise ValueError("not found")


def path_of(el):
    parts = []
    while True:
        parent = el.getparent()
        parts.append(index_of(xchildren(parent), el))
        if parent is None:
            break
        el = parent
    return "".join("/%d" % p for p in reversed(parts))


def describe(n):
    if isinstance(n, tuple):
        return "N:%s=%s" % (n[0] or "", n[1])
    if isinstance(n, etree._Element):
        if isinstance(n, etree._Comment):
            k = "C"
        elif isinstance(n, etree._ProcessingInstruction):
            k = "P"
        else:
            k = "E"
        return k + path_of(n)
    # smart string
    parent = n.getparent()
    if n.is_attribute:
        name = n.attrname
        if not name.startswith("{"):
            name = "{}" + name
        return "A" + path_of(parent) + "@" + name
    if n.is_text:
        return "T" + path_of(parent) + "/1"
    if n.is_tail:
        gp = parent.getparent()
        base = path_of(gp) if gp is not None else ""
        return "T" + base + "/%d" % index_of(xchildren(gp), ("tail", parent))
    raise ValueError("unknown node %r" % (n,))


def fmt_number(x):
    if x != x:
        return "NaN"
    if x in (float("inf"), float("-inf")):
        return "Infinity" if x > 0 else "-Infinity"
    return repr(float(x))


def encode(v, ctx, expr, kw):
    if isinstance(v, bool):
        return ":boolean " + ("t" if v else "nil")
    if isinstance(v, float):
        return ":number " + lisp_str(fmt_number(v))
    if isinstance(v, str):
        return ":string " + lisp_str(str(v))
    if isinstance(v, list):
        descs = [describe(n) for n in v]
        total = ctx.xpath("count(%s)" % expr, namespaces=NS, **kw)
        if int(total) == len(descs) + 1:  # lxml drops the root node
            descs.insert(0, "R")
        return ":node-set (" + " ".join(lisp_str(d) for d in descs) + ")"
    raise TypeError(repr(v))


def nodes(*descs):
    return ":node-set (" + " ".join(lisp_str(d) for d in descs) + ")"


def drop_empty_ns(res):
    return res.replace(' "N:="', "").replace('("N:=" ', "(")


FOLLOWING = ("XPath 1.0 2.2: an attribute's following axis holds its element's "
             "descendants; libxml2 skips them")
EMPTY_NS = "XPath 1.0 5.4: xmlns=\"\" undeclares; libxml2 returns an empty-URI namespace node"
NUMFMT = ("XPath 1.0 4.2: decimal form, no exponent, as many digits as tell the "
          "double apart; libxml2 uses %g-style 15 digits")
# (doc, expr) → (XPath 1.0 result or a fix on the lxml text, why) where libxml2 departs.
SPEC = {
    ("lib", "//book[@id='b2']/@year/following::*[1]"): (nodes("E/2/2/4/1"), FOLLOWING),
    ("lib", "//book[@id='b2']/@year/following::node()[1]"): (nodes("E/2/2/4/1"), FOLLOWING),
    ("lib", "//shelf[1]/@floor/following::author"):
        (nodes("E/2/2/2/3", "E/2/2/4/3", "E/2/2/4/4", "E/2/2/8/3", "E/2/4/2/3"), FOLLOWING),
    ("ns", "//*/namespace::*"): (drop_empty_ns, EMPTY_NS),
    ("ns", "//sub/namespace::*"): (drop_empty_ns, EMPTY_NS),
    ("ns", "//sub/item/namespace::*"): (drop_empty_ns, EMPTY_NS),
    ("lib", "string(100000000000)"): (':string "100000000000"', NUMFMT),
    ("lib", "string(0.000001)"): (':string "0.000001"', NUMFMT),
    ("lib", "string(1 div 3)"): (':string "0.3333333333333333"', NUMFMT),
    ("lib", "string(0.1 + 0.2)"): (':string "0.30000000000000004"', NUMFMT),
    ("lib", "position()"): (':number "1.0"', "XPath 1.0 1: the API's context position is 1"),
    ("lib", "last()"): (':number "1.0"', "XPath 1.0 1: the API's context size is 1"),
    ("lib", "12345678901234567890"):
        (':number "1.2345678901234567e+19"', "IEEE round-to-nearest; libxml2's literal parse is off by 1 ulp"),
}


def main():
    global DOC_ROOT
    here = os.path.dirname(os.path.abspath(__file__))
    out = [";;; Generated by tests/gen-xpath-parity.py (lxml %s, libxml2 %s). Do not edit."
           % (etree.__version__, ".".join(map(str, etree.LIBXML_VERSION))),
           "(:documents ("]
    for k, text in DOCS.items():
        out.append("  (%s %s)" % (lisp_str(k), lisp_str(text)))
    out.append(") :cases (")
    for doc, expr, context, variables in CASES:
        DOC_ROOT = etree.fromstring(DOCS[doc].encode())
        tree = DOC_ROOT.getroottree()
        ctx = tree.xpath(context or "/*", namespaces=NS)[0]
        kw = {}
        vtext = ""
        if variables:
            parts = []
            for name, (kind, val) in variables.items():
                if kind == "xpath":
                    kw[name] = tree.xpath(val)
                    parts.append("(%s :xpath %s)" % (lisp_str(name), lisp_str(val)))
                elif kind == "boolean":
                    kw[name] = val
                    parts.append("(%s :boolean %s)" % (lisp_str(name), "t" if val else "nil"))
                elif kind == "number":
                    kw[name] = val
                    parts.append("(%s :number %r)" % (lisp_str(name), val))
                else:
                    kw[name] = val
                    parts.append("(%s :string %s)" % (lisp_str(name), lisp_str(val)))
            vtext = " :variables (" + " ".join(parts) + ")"
        try:
            v = ctx.xpath(expr, namespaces=NS, **kw)
            res = encode(v, ctx, expr, kw)
        except etree.XPathError as e:
            res = ":error " + lisp_str(str(e))
        spec = SPEC.get((doc, expr))
        if spec and callable(spec[0]):
            spec = (spec[0](res), spec[1])
        out.append(" (:doc %s :expr %s%s%s :lxml (%s)%s)"
                   % (lisp_str(doc), lisp_str(expr),
                      " :context " + lisp_str(context) if context else "",
                      vtext, res, " :spec (%s)" % spec[0] + " :why " + lisp_str(spec[1]) if spec else ""))
    out.append("))")
    with open(os.path.join(here, "xpath-parity.sexp"), "w", encoding="utf-8") as f:
        f.write("\n".join(out) + "\n")
    print("%d cases" % len(CASES), file=sys.stderr)


if __name__ == "__main__":
    main()
