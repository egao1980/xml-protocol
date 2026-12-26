# xml-protocol

CLOS **XML Infoset** + pull events + streaming writer for [cl-stack](https://github.com/egao1980/cl-stack). Hard-implements [`serdes-protocol`](https://github.com/egao1980/serdes-protocol) `:xml`.

| System | Role | OCI |
|--------|------|-----|
| `xml-protocol` (`stack-xml`) | Nodes, events, `encode` / `decode`, writer GFs, `xml-escape`, XPath 1.0 | **0.9.0** |
| `xml-backend-native` | Default — well-formed XML 1.0 + Namespaces | **0.9.0** |

Tested on SBCL, CCL, ECL and ABCL (CI legs). On ABCL (`char-code-limit` #x10000) a character reference past #xFFFF decodes to its UTF-16 surrogate pair.

XSD lives in [`schema-protocol-xsd`](https://github.com/egao1980/schema-protocol-xsd). This package is well-formed syntax only.

```lisp
(asdf:load-system "xml-backend-native")

(let ((doc (stack-xml:decode "<root xmlns='urn:x'><n a='1'>hi</n></root>")))
  (stack-xml:xml-element-text (stack-xml:xml-child (stack-xml:document-root-element doc) "n")))

(stack-serdes:encode doc :format :xml)
(stack-serdes:make-event-parser "<a/>" :format :xml)
(stack-xml:xml-escape "a & \"b\"" :attr t)   ; => "a &amp; &quot;b&quot;" (prompt tags, writers)
```

## Limits (untrusted input)

- `decode` takes `:max-depth` and `:max-string-length`; so does `serdes:make-event-parser`. Past either: `xml-limit-error`.
- Depth defaults to `*default-max-depth*` (512). Deep nesting is an `xml-limit-error`, never control-stack exhaustion. Bind it to `nil` to lift the limit. (0.5.0)
- Strings read in linear time: a 1 MB text node or attribute value parses in milliseconds. (backend 0.1.4)
- Namespace declarations cost linear time: 64000 `xmlns:p` on one element parse in about 0.1 s. (backend 0.5.0)

## Well-formedness (backend 0.5.0)

- One root element; a DOCTYPE only before it, at most once; no root (empty or blank input) is an error.
- Every character read must be an XML 1.0 `Char`; `<` in an attribute value and a comment ending in `-` signal.
- CR LF and a lone CR become LF (XML 1.0 §2.11). `&#xD;` stays CR.
- The internal DTD subset is read construct by construct: comments, PIs and quoted literals as units.
- The XML declaration's `version` (`1.` digits), `encoding` (EncName) and `standalone` (`yes` / `no`) are checked.
- All of these signal `xml-well-formed-error`.

## External DTD subsets (0.8.0)

The native parser never fetches an external DTD subset. A `SYSTEM` or
`PUBLIC` doctype signals `xml-protocol:xml-external-dtd-refused`, a subclass
of `xml-entity-error`. Invoke `continue` to keep the doctype and its
identifiers and resume parsing.

```lisp
(asdf:load-system "xml-backend-native")
(xml-backend-native:use-native-backend)

(handler-bind ((xml-protocol:xml-external-dtd-refused #'continue))
  (xml-protocol:decode "<!DOCTYPE r PUBLIC 'pub' 'r.dtd'><r/>"))
```

Unknown entity references and external entity declarations still signal
`xml-entity-error` and bypass this handler.

## Input encoding

- Octets and pathnames pick their encoding from the byte order mark or the XML declaration (XML 1.0 §4.3.3, Appendix F): UTF-8 (default), UTF-16 / UTF-32 (LE or BE, BOM or `<?` pattern), or any ASCII-compatible charset `encoding-protocol` knows (`ISO-8859-1`, `windows-1252`, `Shift_JIS` …). (backend 0.4.0)
- An unknown declared encoding, or one that contradicts the BOM (UTF-8 BOM with `encoding="ISO-8859-1"`, UTF-16 BOM with `encoding="UTF-8"`), signals `xml-encoding-error`. Restarts: `use-value` (an encoding name to decode with); for a contradiction also `continue` (trust the BOM). Reference: `tests/encoding-parity.sexp` from expat, libxml2 and the JDK parser (`tests/gen-encoding-parity.py`); where they disagree the test follows the spec. (backend 0.4.0)
- UTF-8 is strict (through `encoding-protocol`). Bad UTF-8 signals `xml-encoding-error` (< `xml-parse-error`): `xml-encoding-error-offset` is the first bad octet, line / column count the text before it. (0.6.0)
- One leading byte-order mark (`EF BB BF`, or `U+FEFF` in a string or stream) is skipped. (0.6.0)

## Attributes and escaping

- `xml-attr el name` is exact and case-sensitive. `"id"` matches only an unprefixed `id` (not `ID`, not `xml:id`); `"xml:id"` matches by qname as written. (0.4.0; before, it ignored case and matched any prefix.)
- `xml-attr-ns el uri local` matches `{uri}local` whatever the prefix; `uri` nil = no namespace. The `xml` prefix is always bound.
- `xml-escape` writes CR as `&#xD;`, and with `:attr t` TAB / LF as `&#x9;` / `&#xA;`, so they survive a reparse.
- A character outside XML 1.0 `Char` (C0 controls, `U+FFFE`, `U+FFFF`) signals `xml-illegal-character-error` (< `xml-encode-error`). Restarts: `continue` drops it, `use-value` writes a replacement. The native writer goes through `xml-escape`.

## Writing (0.7.0, backend 0.5.0)

- `encode`, `encode-to-octets` and the serdes `:xml` backend write compact output by default (`:pretty nil`). `:pretty t` indents only elements that hold only elements: text is never changed, and round trips are stable.
- Nothing is written that could break out of its construct. Element / attribute names, PI targets and the DOCTYPE name must be XML names (`xml-name-p`); `make-xml-element` checks too. A comment with `--` or a trailing `-`, PI data with `?>`, a public id outside PubidChar, a system id with both quotes, a bad version or encoding name: all `xml-encode-error`. `]]>` in CDATA is split over two sections.
- `make-xml-doctype name &key public-id system-id` makes the DOCTYPE node of a document and checks its parts the same way; a public id needs a system id, as XML 1.0 asks. (0.9.0)

  ```lisp
  (xml-protocol:make-xml-document
   :children (list (xml-protocol:make-xml-doctype
                    "score-partwise"
                    :public-id "-//Recordare//DTD MusicXML 4.0 Partwise//EN"
                    :system-id "http://www.musicxml.org/dtds/partwise.dtd")
                   (xml-protocol:make-xml-element "score-partwise")))
  ```
- `encode-to-octets` writes UTF-8 and says so in the declaration, whatever encoding a decoded document was read from.

## XPath 1.0

Full XPath 1.0 over the node classes: all 13 axes, the 27 core functions, namespaces, variables. No XSLT.

```lisp
(let ((doc (stack-xml:decode "<r xmlns:p='urn:p'><p:a n='1'>x</p:a><p:a n='2'>y</p:a></r>"))
      (ns '(("p" . "urn:p"))))
  (stack-xml:xpath-select "//p:a[@n > $min]" doc :namespaces ns :variables '(("min" . 1)))
  ;; => (#<xml-element a>)
  (stack-xml:xpath-value "count(//p:a)" doc :namespaces ns)   ; => 2.0d0, :number
  (stack-xml:xpath-value "//p:a" doc :namespaces ns :as :string) ; => "x", :string
  (stack-xml:xpath-compile "//p:a[last()]" :namespaces ns))     ; reusable
```

- `xpath-value` → `(values value type)`: node list (document order), string, double-float, or `t` / `nil`; type `:node-set` / `:string` / `:number` / `:boolean`. `:as` converts.
- `xpath-select` → node list; `xpath-type-error` otherwise.
- Nodes have no parent links: pass `:root doc` when the context node sits inside a tree (needed for `..`, `/`, `ancestor::`, …). Default root = the context node.
- Adjacent text + CDATA form one text node; the result is the first piece.
- Variables: string, real, `t` / `nil`, a node or a node list.
- Errors (`xpath-error` < `xml-error`): `xpath-syntax-error` (position), `xpath-type-error`, `xpath-unknown-function`, `xpath-unbound-prefix` and `xpath-unbound-variable`.
- Unbound names signal once per name: prefixes at compile, variables before evaluation starts (`xpath-expression-variables` lists them). Restarts: `use-value` binds the value for that whole compile / evaluation; `store-value` also writes it into the caller's `:namespaces` / `:variables` table (offered when that is an `equal` / `equalp` hash table).
- Parity: `tests/xpath-parity.sexp`, 451 cases recorded from lxml (`tests/gen-xpath-parity.py`). 438 agree; 13 follow the XPath 1.0 text where libxml2 departs (number formatting, attribute `following::`, `xmlns=""`, top-level `position()`).

XXE-safe: no external subset / general entities (predefined + numeric refs only). A numeric reference must name an XML 1.0 `Char` (not `&#0;`, a surrogate, `&#xFFFE;` or past `#x10FFFF`), as lxml requires; any other, or a bad digit, signals `xml-well-formed-error`. Damaged input signals an `xml-error` subclass, never another condition.

## License

MIT — see [LICENSE](LICENSE).
