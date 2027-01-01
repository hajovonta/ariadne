# SPARQL String Parser

Execute standard SPARQL query strings directly.

[← Back to API Reference](../api-reference.md)

---

## sparql

```lisp
(sparql g query-string) → results
```

Parse a SPARQL query string, translate it to the internal DSL, and execute it. Supports SELECT, ASK, PREFIX, FILTER, DISTINCT, LIMIT, ORDER BY. Returns the same result types as `query`.

```lisp
;; Basic SELECT
(sparql g "SELECT ?name WHERE { ?person <http://xmlns.com/foaf/0.1/name> ?name }")
;; => (("Alice") ("Bob"))

;; With PREFIX declarations
(sparql g "PREFIX foaf: <http://xmlns.com/foaf/0.1/>
           SELECT ?name ?age WHERE {
             ?person foaf:name ?name .
             ?person foaf:age ?age
           }")

;; ASK query
(sparql g "ASK { <http://example.org/alice> <http://example.org/knows> <http://example.org/bob> }")
;; => T

;; FILTER, DISTINCT, LIMIT, ORDER BY
(sparql g "PREFIX foaf: <http://xmlns.com/foaf/0.1/>
           SELECT DISTINCT ?name WHERE {
             ?person foaf:name ?name .
             ?person foaf:age ?age .
             FILTER(?age > 30)
           } ORDER BY ?name LIMIT 10")
```

### Variables

A variable `?name` or `$name` (the same variable) is bound to the symbol `?NAME`, upcased and interned in the `ariadne` package, as in earlier versions: a result binding of `?x` is found under the symbol the Lisp reader makes of `'?x` in that package. SPARQL variable names are case-sensitive, so when one query (subqueries and the operations of an Update request included) spells a name in two ways that differ only in case, they are two variables: the spelling in upper case, if the query has it, keeps the upcased symbol, and every other spelling gets a symbol written as in the query. In `SELECT ?x ?X WHERE { <s> <p> ?x . <s> <q> ?X }` the keys are `?X` for `?X` and `|?x|` for `?x`. In `SELECT ?ab ?Ab ...` they are `|?ab|` and `|?Ab|`. A query that spells every name in one way only binds exactly the keys it did before.

### Syntax errors

`sparql`, `parse-sparql-update` and `sparql-update` signal an error for a query with a syntax error. This includes a `(`, `[` or `{` that is not closed (`ASK { FILTER (`, `SELECT ?x WHERE {`), a query that ends inside a pattern or an expression, a token after the end of the query (a second `}`), `GROUP BY`, `ORDER BY` or `HAVING` without a condition, a `LIMIT` or `OFFSET` without an integer, solution modifiers out of order or repeated, a missing `AS` or variable in `BIND`, and function arguments without commas. Earlier versions accepted such queries and ran what they had parsed. `GROUP BY`, `HAVING`, `ORDER BY`, `LIMIT`, `OFFSET` and `VALUES` after the WHERE clause of `ASK` and `CONSTRUCT` are evaluated. `DESCRIBE` parses its WHERE clause and solution modifiers but describes only its first resource, as before.

### String literals

All four SPARQL quoting forms are supported: `"..."`, `'...'`, `"""..."""` and `'''...'''`. The long forms can contain newlines and quotes. Escapes are decoded as the SPARQL grammar defines them (ECHAR and UCHAR): `\t \n \r \b \f \" \' \\` and `\uXXXX` / `\UXXXXXXXX`. Any other backslash escape is a syntax error. To pass a regex class such as `\s` to `REGEX`, double the backslash in the SPARQL text, `"^\\s*"`. In a Lisp string that is `"\"^\\\\s*\""`.

### Numbers

Expressions compute with the value a numeric literal's lexical form writes, not with the Lisp number `rdf-literal-value` returns. The importers store `xsd:decimal` and `xsd:double` values as single floats, which keep about seven significant digits, so this matters for longer numbers: a decimal is computed with as the exact rational (`0.1234567891` is 1234567891/10000000000, and `0.1234567891 = 0.1234567890` is false although both are the same single float), a double as the double float nearest to its lexical form, an `xsd:float` as a single float. This holds for `=`, `!=`, `<`, `>`, `<=`, `>=`, `+`, `-`, `*`, `/`, ORDER BY, SUM, AVG, MIN, MAX, ABS, ROUND, CEIL, FLOOR and the XSD casts. Before numbers of two types are compared they are promoted to the common type (integer, decimal, float, double), so `0.1 = "0.1"^^xsd:double` is true. An integer or decimal beyond the float range that is promoted to `xsd:float` or `xsd:double` becomes an infinity of its sign, as XPath type promotion gives: `1000000000000000000000000000000000000000000 > "1"^^xsd:float` is true, the same integer equals `"INF"^^xsd:float`, and times `"1"^^xsd:float` it is `INF`. Each literal's lexical form is read once and the value kept in the literal, so a sort or an aggregate doesn't parse it again for every comparison. Filter expressions of the s-expression query DSL (`query`) compute with `rdf-literal-value` instead, for the reason given in [the DSL's FILTER section](../query-language.md#filter).

A computed decimal keeps the Lisp type it had before (a single float, a double float when it is too large for a single float, or an integer when the value is an integer) and carries its exact lexical form: `STR(0.1234567891 + 1)` is `"1.1234567891"`, the exporters write those digits, and a later operation uses the exact value. `0.1 + 0.2` is the same RDF term as `0.3` in data. A quotient with no finite decimal expansion is rounded half up to 20 significant digits (`1 / 3` is `0.33333333333333333333`), and later operations use that rounded value. XSD leaves the precision of decimal division to the implementation. A non-integer decimal beyond the double range (about 1.8e308) is held as its lexical form, a string, which is how the importers store such a decimal in data; expressions compute with its exact value, and `isNumeric` is true for it.

ABS, ROUND, CEIL and FLOOR keep the datatype of their argument (a type derived from `xsd:integer`, such as `xsd:short`, gives `xsd:integer`, as in XPath) and the Lisp type of its `rdf-literal-value`. When that float doesn't hold the result exactly, the result carries its exact lexical form: `STR(FLOOR(123456789.5))` is `"123456789"` (the single float would be 123456792), `FLOOR(123456789.5) = 123456789` is true, and `ROUND("123456789.4"^^xsd:double)` is `1.23456789e8`. A result the float holds and writes without an exponent keeps the float's form, so `STR(ROUND(2.5))` is `"3.0"`. An `xsd:float` result is the single float, as XSD defines `xsd:float`.

`INF`, `+INF`, `-INF` and `NaN` are in the lexical space of `xsd:double` and `xsd:float` (XSD 1.1), and a number beyond the float range, such as `"1e400"^^xsd:double` (also `1e400` written in a query), rounds to `INF`. Their `rdf-literal-value` is still the string they were written with (`"INF"`, `"1e400"`), and expressions compute with them as the float infinities and NaN (IEEE 754): `INF` is greater than every finite number and equal to `+INF` and `1e400`, `INF + 1` is `INF`, `INF - INF` is `NaN`, `isNumeric` is true, and `ROUND`, `CEIL` and `FLOOR` return them unchanged. `NaN` equals nothing, itself included (`NaN = NaN` is false, `NaN != NaN` true), and every `<`, `>`, `<=`, `>=` with `NaN` is false. ORDER BY, MIN and MAX put `NaN` before every other number. Casting `INF` or `NaN` to `xsd:integer` or `xsd:decimal` is an error. Casting a number beyond the range of `xsd:float` or `xsd:double` to that type gives `INF` or `-INF`, as XPath casting rounds: `xsd:float("1e300"^^xsd:double)` is `INF`, and so is `xsd:double` of an integer with 401 digits. `SUBSTR` with an `INF`, `-INF` or `NaN` start or length follows `fn:substring`: it takes the characters at the positions p with round(start) <= p < round(start) + round(length), where every comparison with `NaN` is false and `-INF + INF` is `NaN`, so `SUBSTR("abc", 1, "INF"^^xsd:double)` is `"abc"` and a `NaN` start gives `""`. A computed infinity or NaN (`1.0e0 / 0`) is written `INF`, `-INF` or `NaN` by `STR` and the exporters; its value is the float, so it is not `sameTerm` with `"INF"^^xsd:double` from data.

```lisp
(sparql g "SELECT (STR(SUM(?v)) AS ?s) WHERE { VALUES ?v { 0.1234567891 0.1234567890 } }")
;; => ((#<rdf-literal "0.2469135781"^^http://www.w3.org/2001/XMLSchema#string>))
(sparql g "ASK { FILTER(0.1234567891 = 0.1234567890) }")
;; => NIL
(sparql g "ASK { FILTER(\"INF\"^^<http://www.w3.org/2001/XMLSchema#double> > 1.0e308) }")
;; => T
(sparql g "ASK { FILTER(\"NaN\"^^<http://www.w3.org/2001/XMLSchema#double> = \"NaN\"^^<http://www.w3.org/2001/XMLSchema#double>) }")
;; => NIL
```
