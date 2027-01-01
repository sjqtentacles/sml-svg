# sml-svg

[![CI](https://github.com/sjqtentacles/sml-svg/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-svg/actions/workflows/ci.yml)

A pure Standard ML **SVG document builder and pretty-printed serializer**.
Describe a drawing as a tree of `el` values (`Rect`, `Circle`, `Line`, `Path`,
`Group`, `Text`, or `Node` for any other element) and `Svg.toString` renders a
complete, indented `<svg>` document (one element per line, group children
indented two columns). Around that core sit typed helpers: the remaining
shapes and structural elements, text spans, paints and presentation
attributes, gradients, `SvgTransform` for the `transform` attribute and its
matrices, `SvgPath` for path data, and document options (units, `viewBox`,
precision, single-line or streamed output). No FFI, no external
dependencies, and **deterministic** — byte-identical under both
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

![sml-svg demo](example.svg)

*(the image above is [`example.svg`](example.svg), produced verbatim by
`make example`)*

![sml-svg typed helpers](example-features.svg)

*([`example-features.svg`](example-features.svg), from the same run: the
gradient, pie slices, stars and text lines come from the typed helpers)*

## Status

- 436 assertions, green on MLton and Poly/ML.
- Basis-library only; deterministic across compilers.
- Vendors `sml-pretty` (Layout B), so the repo builds standalone. `Svg` no
  longer calls it (the serializer writes its own indentation), but
  `src/svg.mlb` still loads it, so `structure Pretty` stays in scope for
  code that relied on that.

## Install

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```
smlpkg add github.com/sjqtentacles/sml-svg
smlpkg sync
```

Include the MLB from your own (it pulls in the vendored `sml-pretty`):

```
local
  $(SML_LIB)/basis/basis.mlb
  lib/github.com/sjqtentacles/sml-svg/src/svg.mlb
in
  ...
end
```

This brings `structure Svg`, `structure SvgTransform`, `structure SvgPath`
(and the vendored `Pretty`) into scope. The library itself is two files,
`src/svg.sig` and `src/svg.sml`.

Refer to the members as `Svg.fill`, `Svg.text` and so on, as the examples
here do. `open Svg` brings in many short names that are likely to shadow your
own: the values `id`, `class`, `text`, `path`, `use`, `style`, `title`,
`desc`, `fill`, `stroke`, `opacity`, `transform`, `output`, `check`, `group`,
`link`, `image`, `mask`, `pattern`, `marker`, and the constructors `In`, `Pt`,
`Px`, `Em`, `Ex`, `User`, `Pad`, `Repeat`, `Plain`, `Raw`, `Node`.

## Quick start

```sml
val doc =
  { width = 200, height = 100
  , els =
      [ Svg.Rect { x = 10.0, y = 20.0, width = 50.0, height = 30.0
                 , attrs = [("fill", "red")] }
      , Svg.Group
          [ Svg.Circle { cx = 120.0, cy = 50.0, r = 25.0
                       , attrs = [("fill", "blue")] }
          , Svg.Text { x = 60.0, y = 90.0, text = "a < b & c"
                     , attrs = [("font-size", "12")] } ] ] }

val () = print (Svg.toString doc)
```

renders (note the XML-escaped text and the indented group):

```svg
<svg xmlns="http://www.w3.org/2000/svg" width="200" height="100" viewBox="0 0 200 100">
  <rect x="10.0" y="20.0" width="50.0" height="30.0" fill="red"/>
  <g>
    <circle cx="120.0" cy="50.0" r="25.0" fill="blue"/>
    <text x="60.0" y="90.0" font-size="12">a &lt; b &amp; c</text>
  </g>
</svg>
```

### Typed helpers

The same tree can be built from typed values instead of strings. Every helper
returns an ordinary `el` or `attr`, so they mix freely with the constructors
and with free-form `(name, value)` pairs:

```sml
structure T = SvgTransform
structure P = SvgPath

val els =
  [ Svg.defs
      [ Svg.linearGradient
          { id = "sky", x1 = 0.0, y1 = 0.0, x2 = 0.0, y2 = 1.0
          , stops = [ { offset = 0.0, color = Svg.Rgb (224, 242, 254), opacity = 1.0 }
                    , { offset = 1.0, color = Svg.Named "white", opacity = 1.0 } ]
          , attrs = [] } ]
  , Svg.group [Svg.transform [T.Translate (50.0, 50.0), T.Rotate 45.0]]
      [ Svg.path { d = P.toString (P.polygon [(0.0, ~20.0), (20.0, 20.0), (~20.0, 20.0)])
                 , attrs = [Svg.fill (Svg.Url "sky"), Svg.stroke Svg.CurrentColor
                           , Svg.strokeWidth 1.5] } ]
  , Svg.textLines { x = 4.0, y = 90.0, lineHeight = 12.0, attrs = [Svg.fontSize 10.0] }
      ["first line", "second line"] ]

val () = print (Svg.toString { width = 100, height = 120, els = els })
```

```svg
<svg xmlns="http://www.w3.org/2000/svg" width="100" height="120" viewBox="0 0 100 120">
  <defs>
    <linearGradient id="sky" x1="0.0" y1="0.0" x2="0.0" y2="1.0">
      <stop offset="0.0" stop-color="#e0f2fe" stop-opacity="1.0"/>
      <stop offset="1.0" stop-color="white" stop-opacity="1.0"/>
    </linearGradient>
  </defs>
  <g transform="translate(50.0,50.0) rotate(45.0)">
    <path d="M0.0 -20.0 L20.0 20.0 L-20.0 20.0 Z" fill="url(#sky)" stroke="currentColor" stroke-width="1.5"/>
  </g>
  <text x="4.0" y="90.0" font-size="10.0"><tspan x="4.0" dy="0.0">first line</tspan><tspan x="4.0" dy="12.0">second line</tspan></text>
</svg>
```

`Svg.check els` returns `[]` here; it would report `unresolved reference: #sky`
if the gradient were missing. `Svg.checkStrings els` returns `[]` too: every string is
valid UTF-8. `Svg.checkStrings [Svg.title "\255"]` gives
`["character data: invalid UTF-8 at byte 0"]`.

Document options replace the fixed pixel header:

```sml
val a4 : Svg.options =
  { width = Svg.Mm 210.0, height = Svg.Mm 297.0
  , viewBox = SOME (0.0, 0.0, 210.0, 297.0), preserveAspectRatio = NONE
  , xmlDecl = true, indent = NONE, precision = 2, rootAttrs = [] }

val () = Svg.output print a4 [Svg.Circle { cx = 105.0, cy = 148.5, r = 100.0 / 3.0, attrs = [] }]
(* <?xml version="1.0" encoding="UTF-8"?><svg xmlns="http://www.w3.org/2000/svg"
   width="210mm" height="297mm" viewBox="0 0 210 297"><circle cx="105.0"
   cy="148.5" r="33.33"/></svg>      -- all on one line *)
```

## API (`signature SVG`)

```sml
type attr = string * string

datatype el =
    Rect   of { x:real, y:real, width:real, height:real, attrs:attr list }
  | Circle of { cx:real, cy:real, r:real, attrs:attr list }
  | Line   of { x1:real, y1:real, x2:real, y2:real, attrs:attr list }
  | Path   of string
  | Group  of el list
  | Text   of { x:real, y:real, text:string, attrs:attr list }
  | Node   of { tag:string, attrs:attr list, children:el list }
  | Chars  of string     (* escaped character data *)
  | CData  of string     (* a CDATA section; "]]>" inside is split *)
  | Comment of string
  | Raw    of string     (* written as given, unchecked *)

val toString : { width:int, height:int, els:el list } -> string
val fmtReal  : real -> string
val fmtRealPrec : int -> real -> string      (* fractional digits, 0 to 20 *)
val escapeText : string -> string
val escapeAttr : string -> string

exception Invalid of string

(* document options *)
datatype length = User of real | Px of real | Pt of real | Pc of real | Mm of real
                | Cm of real | In of real | Em of real | Ex of real | Percent of real
val lengthToString : length -> string
type options =
  { width:length, height:length, viewBox:(real * real * real * real) option
  , preserveAspectRatio:string option, xmlDecl:bool, indent:int option
  , precision:int, rootAttrs:attr list }
val defaults     : int * int -> options
val toStringWith : options -> el list -> string
val output       : (string -> unit) -> options -> el list -> unit

(* elements built on Node *)
val realAttr : string * real -> attr
val path     : { d:string, attrs:attr list } -> el
val group    : attr list -> el list -> el
val ellipse  : { cx:real, cy:real, rx:real, ry:real, attrs:attr list } -> el
val polyline : { points:(real * real) list, attrs:attr list } -> el
val polygon  : { points:(real * real) list, attrs:attr list } -> el
val image    : { x:real, y:real, width:real, height:real, href:string, attrs:attr list } -> el
val use      : { href:string, x:real, y:real, attrs:attr list } -> el
val link     : { href:string, attrs:attr list } -> el list -> el
val defs     : el list -> el
val symbol, clipPath, mask, marker, pattern : attr list -> el list -> el
val title, desc, style : string -> el

(* text *)
datatype span = Plain of string
              | Span of { attrs:attr list, dx:real option, dy:real option, spans:span list }
              | TextPath of { href:string, attrs:attr list, spans:span list }
val text      : { x:real, y:real, attrs:attr list } -> span list -> el
val textLines : { x:real, y:real, lineHeight:real, attrs:attr list } -> string list -> el
val textPath  : { href:string, attrs:attr list } -> span list -> span

(* presentation attributes *)
datatype paint = NoPaint | CurrentColor | Rgb of int * int * int | Named of string | Url of string
val paintToString : paint -> string
val fill, stroke : paint -> attr
val strokeWidth, opacity, fillOpacity, strokeOpacity, fontSize : real -> attr
datatype linecap  = ButtCap | RoundCap | SquareCap
datatype linejoin = MiterJoin | RoundJoin | BevelJoin
datatype fillRule = NonZero | EvenOdd
datatype anchor   = AnchorStart | AnchorMiddle | AnchorEnd
val strokeLinecap   : linecap -> attr
val strokeLinejoin  : linejoin -> attr
val fillRule        : fillRule -> attr
val textAnchor      : anchor -> attr
val strokeDasharray : real list -> attr
val fontFamily, id, class : string -> attr
val transform : Transform.t list -> attr

(* gradients *)
type stop = { offset:real, color:paint, opacity:real }
val linearGradient : { id:string, x1:real, y1:real, x2:real, y2:real
                     , stops:stop list, attrs:attr list } -> el
val radialGradient : { id:string, cx:real, cy:real, r:real
                     , stops:stop list, attrs:attr list } -> el
datatype units  = UserSpaceOnUse | ObjectBoundingBox
datatype spread = Pad | Reflect | Repeat
val gradientUnits : units -> attr
val spreadMethod  : spread -> attr

(* duplicate ids and unresolved url(#id) / href="#id" references *)
val check : el list -> string list

(* strings that are not valid UTF-8, or hold U+FFFE / U+FFFF *)
val validString  : string -> bool
val checkStrings : el list -> string list

structure Transform : SVG_TRANSFORM     (* also available as SvgTransform *)
structure PathData  : SVG_PATH          (* also available as SvgPath *)
```

(`val a, b : t` above is shorthand for several values of one type.)

```sml
(* signature SVG_TRANSFORM -- structure SvgTransform *)
type matrix = real * real * real * real * real * real   (* a b c d e f *)
datatype t = Translate of real * real | Scale of real * real | Rotate of real
           | RotateAbout of real * real * real            (* angle, cx, cy *)
           | SkewX of real | SkewY of real | Matrix of matrix
val toString    : t list -> string       (* "translate(1.0,2.0) rotate(45.0)" *)
val identity    : matrix
val toMatrix    : t list -> matrix       (* last item acts on the point first;
                                            Svg.Invalid for a skew by 90, 270, ... *)
val compose     : matrix * matrix -> matrix
val invert      : matrix -> matrix option
val applyMatrix : matrix -> real * real -> real * real
val apply       : t list -> real * real -> real * real

(* signature SVG_PATH -- structure SvgPath *)
type pt = real * real
datatype cmd = MoveTo of pt | LineTo of pt | HLineTo of real | VLineTo of real
             | CubicTo of pt * pt * pt | SmoothCubicTo of pt * pt
             | QuadTo of pt * pt | SmoothQuadTo of pt
             | ArcTo of { rx:real, ry:real, rotation:real, largeArc:bool, sweep:bool, to:pt }
             | Close
type seg = { rel:bool, cmd:cmd }
val abs, rel     : cmd -> seg
val toString     : seg list -> string    (* "M0.0 0.0 l10.0 5.0 Z"; Svg.Invalid unless
                                            the list is empty or starts with MoveTo *)
val toStringPrec : int -> seg list -> string
val rect         : { x:real, y:real, width:real, height:real } -> seg list
val roundedRect  : { x:real, y:real, width:real, height:real, rx:real, ry:real } -> seg list
val circle       : { cx:real, cy:real, r:real } -> seg list
val ellipse      : { cx:real, cy:real, rx:real, ry:real } -> seg list
val polyline, polygon : pt list -> seg list
val arc : { cx:real, cy:real, r:real, startDeg:real, endDeg:real } -> seg list
```

- **Coordinates are `real`** and are rendered by `fmtReal`. Shapes
  (`Rect`/`Circle`/`Line`/`Text`) carry a free-form `attrs` list of
  `(name, value)` pairs emitted (escaped) after the geometry, so styling such
  as `("fill", "red")`, `("stroke", "#0f172a")`, or `("rx", "12")` needs no
  dedicated constructor.
- **`Path`** is raw path data (`d`); **`Group`** wraps a `<g>`. Neither takes
  attributes; `path { d, attrs }` and `group attrs children` do.
- **`Node`** writes any element. Children go one per line, except under
  `text`, `tspan` and `textPath`, and under any node with a `Chars` or `CData`
  child: those are written on one line with nothing inserted, because white
  space is significant there.
- `toString` produces a full document with `xmlns`, `width`, `height`, and a
  matching `viewBox`, and has **no trailing newline**. `toStringWith` takes
  the header from `options`; `toString { width = w, height = h, els }` equals
  `toStringWith (defaults (w, h)) els` for sizes up to 2^53
  (9007199254740992). Beyond that, where `int` is wide enough to hold such a
  size (Poly/ML), `defaults` rounds it to the nearest `real` while `toString`
  still writes every digit.
- **Strings must be valid UTF-8** and must not contain U+FFFE or U+FFFF. That
  is a precondition of `toString`, `toStringWith` and `output`, not something
  they check: the bytes of text, path data, attribute values, comments, CDATA
  and `Raw` are written as given, and a document made from other bytes is not
  well-formed XML. When strings come from outside, test first:
  `Svg.checkStrings els` lists the offending strings (`[]` when all are
  fine), and `Svg.validString s` tests one string, such as a root attribute.
- `options.precision` governs the numbers the serializer formats (the header
  and the geometry of `Rect`/`Circle`/`Line`/`Text`). The helper functions
  return finished attribute strings, so they format with `fmtReal` (six
  digits) when called, and raise `Invalid` then for an infinity or NaN.
  Rounding is to the nearest value, ties to even, in the header too: at
  precision 0 a width of `Px 0.4` is written `0px`.
- `textLines` starts line i at `y + i * lineHeight`. An empty string is a
  blank line: it writes no `<tspan>` (an empty one would move nothing), and
  the next line with text gets the `dy` for both.
- `use`, `image`, `link` and `textPath` write the plain `href` of SVG 2. For
  an SVG 1.1-only reader, use `Node` with `xlink:href` and declare
  `("xmlns:xlink", "http://www.w3.org/1999/xlink")` in `rootAttrs`.
- `SvgTransform` angles are degrees; rotations by a multiple of 90 are exact.
  A skew by an odd multiple of 90 degrees has no matrix (its tangent is
  undefined): `toMatrix` and `apply` raise `Svg.Invalid` for it, while
  `toString` writes it as given. `invert` gives `NONE` when the determinant
  computes to zero or is not finite, which includes matrices with entries so
  small that it underflows.
- `SvgPath.arc` measures angles from the positive x axis towards positive y
  (clockwise on screen). Up to three quarters of a turn is one arc command; a
  longer arc is written as two halves, because a single arc that nearly closes
  would end on the digits it started from and viewers draw nothing for that.
- `SvgPath.toString` and `toStringPrec` write only what the SVG path grammar
  accepts: they raise `Svg.Invalid` for a non-empty list that does not start
  with `MoveTo`, and for an `ArcTo` with a negative radius. `SvgPath.arc`
  raises it for a negative `r`. (`Path` and `path` still take any string.)

### Deterministic numbers (`fmtReal`)

Cross-compiler reproducibility hinges on real formatting. `fmtReal` uses a
fixed precision (so no scientific notation, no `GEN`-format differences between
compilers), trims trailing zeros but always keeps a decimal point, and uses a
leading `-` rather than SML's `~`. Six fractional digits are kept, so a
magnitude below 0.0000005 prints as `0.0`; large values are written out in full
(`1E20` is `100000000000000000000.0`). `fmtRealPrec n` keeps `n` digits instead:

```sml
Svg.fmtReal 10.0   = "10.0"
Svg.fmtReal 3.14   = "3.14"
Svg.fmtReal ~2.5   = "-2.5"
Svg.fmtReal 0.0    = "0.0"
Svg.fmtReal 1.125  = "1.125"
Svg.fmtRealPrec 2 3.14159 = "3.14"
Svg.fmtRealPrec 0 2.7     = "3.0"
```

### Escaping

Attribute values escape `& < > "`; text content escapes `& < >`. So
`Text { text = "a < b & c", ... }` becomes `a &lt; b &amp; c` and an attribute
value `a"&<>b` becomes `a&quot;&amp;&lt;&gt;b`. A carriage return, and in
attribute values a tab or newline too, is written as a character reference
(`&#13;`, `&#9;`, `&#10;`), because XML readers would otherwise change it.
A `CData` section is closed around a carriage return for the same reason. The
one place with no such protection is a `Comment`, which has no escape syntax:
a carriage return there is written as it is, and a reader returns a line feed.

### Invalid input

`toString` raises `Invalid` rather than write a file that XML or SVG readers
reject: a repeated attribute name on one element (geometry included), an
attribute name outside ASCII `[A-Za-z_:][A-Za-z0-9_:.-]*`, a control character
other than tab, newline and carriage return, an infinity or NaN, or a negative
document size. `fmtReal` raises it for an infinity or NaN too. The newer parts
follow the same rule: a bad tag name on a `Node`, a `Comment` containing `--`
or ending in `-`, a negative length, view-box size or indent, an indent above
1024, a precision outside 0 to 20, an `Rgb` part outside 0 to 255, an opacity or gradient offset
outside 0 to 1, a negative stroke width, dash or font size, path segments
that do not start with `MoveTo`, a negative arc radius, and the matrix of a
skew by an odd multiple of 90 degrees. `Raw` is the one thing never checked,
and no string is checked for being UTF-8 (see `checkStrings` above). `output` may already have written the pieces before
an offending element when it raises.

## Build & test

```
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make verify-identical   # both compilers' test output, byte-compared
make example     # build + run examples/demo.sml (writes example.svg and
                 # example-features.svg)
make example-poly
make clean
```

Both compilers run the same strict-TDD suite (`test/test.sml`), which checks
SVG output **byte-for-byte** against golden documents (exact serialization is
the contract here). `test/features.sml` covers the newer API the same way.
Highlights:

- **Numeric formatting:** `fmtReal` over whole/fractional/negative/zero values,
  rounding at the sixth digit, and magnitudes up to `1E20`.
- **Shapes:** `rect`/`circle`/`line`/`text` with and without `attrs`, `path`
  as raw data and with attributes, and a golden for every helper.
- **Transforms and paths:** every transform item and every path command in
  absolute and relative form; a matrix composed with its inverse is the
  identity within `1E-9`; a rotation by 90 degrees maps (1,0) to (0,1) exactly.
- **Well-formedness property:** 400 element trees from a fixed-seed generator,
  with text and attribute values drawn from every byte the escapers accept,
  are run through a small XML scanner in the test file (balanced tags, unique
  attribute names, valid references, no forbidden bytes); line counts and
  indentation are checked against the tree.
- **Escaping:** XML-escaped text content and attribute values.
- **Review regressions:** blank lines in `textLines`, arcs of almost a full
  turn, rejected path data, the UTF-8 checks against a table of valid and
  invalid sequences, `check` on 100,000 ids against a processor-time bound and
  against a list-scanning reference, and body numbers above six digits.
- **Layout:** one element per line; nested `Group`s indent two columns each;
  empty documents and empty groups stay tidy (no trailing whitespace).

### Poly/ML note

CI builds Poly/ML 5.9.1 from source rather than using the Ubuntu package
(Poly/ML 5.7.1), whose X86 code generator crashes (`asGenReg raised while
compiling`) on heavy real-arithmetic code. See `.github/workflows/ci.yml`.

## License

MIT — see [LICENSE](LICENSE).
