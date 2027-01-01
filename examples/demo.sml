(* demo.sml

   A tour of the `Svg` builder: compose a small landscape "card" out of every
   element kind -- a background `Rect`, a sun `Circle`, a mountain `Path`, a
   horizon `Line`, a `Group` of accent dots, and `Text` labels -- then render
   it with `Svg.toString` and write it to `example.svg`. The output is
   deterministic and byte-identical under MLton and Poly/ML. Build and run with
   `make example`. *)

structure S = Svg

fun line s = print (s ^ "\n")

(* A palette for the accent dots. *)
val palette = ["#38bdf8", "#34d399", "#fbbf24", "#f472b6", "#a78bfa"]

(* Five accent dots in a row near the bottom-left, one per palette color. *)
val dots =
  let
    val n = length palette
    val idx = List.tabulate (n, fn i => i)
  in
    ListPair.map
      (fn (i, color) =>
         S.Circle { cx = 30.0 + real i * 22.0, cy = 214.0, r = 6.0
                  , attrs = [("fill", color)] })
      (idx, palette)
  end

(* The drawing: ordered back-to-front. *)
val scene =
  { width = 360, height = 240
  , els =
      [ (* card background + rounded border *)
        S.Rect { x = 0.0, y = 0.0, width = 360.0, height = 240.0
               , attrs = [("fill", "#f8fafc")] }
      , S.Rect { x = 8.0, y = 8.0, width = 344.0, height = 224.0
               , attrs = [ ("fill", "none"), ("stroke", "#cbd5e1")
                         , ("stroke-width", "2"), ("rx", "12") ] }
      , (* sun behind the mountains *)
        S.Circle { cx = 272.0, cy = 92.0, r = 30.0
                 , attrs = [("fill", "#fbbf24")] }
      , (* mountain silhouette: a raw Path, default (dark) fill *)
        S.Path "M 20 184 L 80 96 L 130 150 L 190 70 L 246 150 L 300 110 L 340 184 Z"
      , (* horizon line *)
        S.Line { x1 = 20.0, y1 = 184.0, x2 = 340.0, y2 = 184.0
               , attrs = [("stroke", "#0f172a"), ("stroke-width", "2")] }
      , (* accent dots, grouped *)
        S.Group dots
      , (* labels *)
        S.Text { x = 24.0, y = 40.0, text = "sml-svg"
               , attrs = [ ("fill", "#0f172a"), ("font-size", "24")
                         , ("font-family", "monospace"), ("font-weight", "bold") ] }
      , S.Text { x = 24.0, y = 58.0
               , text = "pure Standard ML <svg> builder & pretty-printer"
               , attrs = [ ("fill", "#475569"), ("font-size", "11")
                         , ("font-family", "monospace") ] } ] }

val svg = S.toString scene

(* Write the asset (committed; embedded in the README). *)
val () =
  let
    val out = TextIO.openOut "example.svg"
  in
    TextIO.output (out, svg ^ "\n");
    TextIO.closeOut out
  end

val () = line "Wrote example.svg:"
val () = line ""
val () = line svg

(* ---- second scene: the typed API ----

   The same kind of card built from the helpers that arrived later: document
   options (millimetre size, its own viewBox, an XML declaration), a gradient
   referenced by `Url`, typed presentation attributes, `SvgPath` for a pie
   chart and a rounded frame, `SvgTransform` for placing repeated symbols, and
   multi-line text. `Svg.check` confirms every `url(#...)` and `href` resolves.
   Written to `example-features.svg`. *)

structure T = SvgTransform
structure P = SvgPath

val slate = S.Rgb (15, 23, 42)

val sky =
  S.linearGradient
    { id = "sky", x1 = 0.0, y1 = 0.0, x2 = 0.0, y2 = 1.0
    , stops = [ { offset = 0.0, color = S.Rgb (224, 242, 254), opacity = 1.0 }
              , { offset = 1.0, color = S.Rgb (248, 250, 252), opacity = 1.0 } ]
    , attrs = [S.gradientUnits S.ObjectBoundingBox] }

(* A four-point star, defined once and placed with <use>. *)
val star =
  S.symbol [S.id "star", ("viewBox", "-5 -5 10 10")]
    [ S.polygon
        { points = [ (0.0, ~5.0), (1.5, ~1.5), (5.0, 0.0), (1.5, 1.5)
                   , (0.0, 5.0), (~1.5, 1.5), (~5.0, 0.0), (~1.5, ~1.5) ]
        , attrs = [] } ]

(* One pie slice: centre, out to the rim, along the arc, and back. *)
fun slice (startDeg, endDeg, color) =
  let
    val rim = P.arc { cx = 0.0, cy = 0.0, r = 40.0
                    , startDeg = startDeg, endDeg = endDeg }
    val d = case rim of
                { cmd = P.MoveTo p, ... } :: rest =>
                  P.abs (P.MoveTo (0.0, 0.0)) :: P.abs (P.LineTo p) :: rest @ [P.abs P.Close]
              | _ => rim
  in
    S.path { d = P.toString d
           , attrs = [S.fill color, S.stroke (S.Named "white"), S.strokeWidth 1.5] }
  end

val pie =
  S.group [S.transform [T.Translate (270.0, 120.0), T.Rotate ~90.0]]
    [ S.title "Share of shapes"
    , slice (0.0, 180.0, S.Rgb (56, 189, 248))
    , slice (180.0, 270.0, S.Rgb (52, 211, 153))
    , slice (270.0, 360.0, S.Rgb (251, 191, 36)) ]

val stars =
  List.tabulate (4, fn i =>
    S.use { href = "#star", x = 0.0, y = 0.0
          , attrs = [ ("width", "14"), ("height", "14")
                    , S.transform [T.Translate (24.0 + real i * 20.0, 196.0)]
                    , S.fill (S.Rgb (251, 191, 36))
                    , S.opacity (1.0 - real i * 0.25) ] })

val features =
  [ S.Comment " generated by examples/demo.sml "
  , S.title "sml-svg feature tour"
  , S.style ".label { font-family: monospace; fill: #475569 }"
  , S.defs [sky, star]
  , S.path { d = P.toString (P.roundedRect { x = 4.0, y = 4.0, width = 352.0
                                           , height = 232.0, rx = 14.0, ry = 14.0 })
           , attrs = [ S.fill (S.Url "sky"), S.stroke (S.Rgb (203, 213, 225))
                     , S.strokeWidth 2.0, S.strokeLinejoin S.RoundJoin ] }
  , S.text { x = 24.0, y = 44.0
           , attrs = [ S.fill slate, S.fontSize 22.0, S.fontFamily "monospace" ] }
      [ S.Plain "typed "
      , S.Span { attrs = [("font-weight", "bold")], dx = NONE, dy = NONE
               , spans = [S.Plain "<svg>"] }
      , S.Plain " helpers" ]
  , S.textLines { x = 24.0, y = 76.0, lineHeight = 16.0
                , attrs = [S.class "label", S.fontSize 11.0] }
      [ "paths from SvgPath.arc", "transforms from SvgTransform"
      , "paints, gradients & <use>" ]
  , S.polyline { points = [(24.0, 160.0), (60.0, 140.0), (96.0, 152.0), (150.0, 128.0)]
               , attrs = [ S.fill S.NoPaint, S.stroke slate, S.strokeWidth 2.0
                         , S.strokeLinecap S.RoundCap, S.strokeDasharray [6.0, 4.0] ] }
  , pie ] @ stars

val featureOpts : S.options =
  { width = S.Mm 90.0, height = S.Mm 60.0
  , viewBox = SOME (0.0, 0.0, 360.0, 240.0)
  , preserveAspectRatio = SOME "xMidYMid meet"
  , xmlDecl = true, indent = SOME 2, precision = 6, rootAttrs = [] }

val () = line ""
val () = line ("Reference problems: "
               ^ (case S.check features of
                      [] => "none"
                    | ps => String.concatWith "; " ps))

(* `toString` and `output` write strings as given, so strings from outside
   are worth testing for valid UTF-8 first. *)
val () = line ("String problems: "
               ^ (case S.checkStrings features of
                      [] => "none"
                    | ps => String.concatWith "; " ps))

(* Stream the document to the file piece by piece instead of building it. *)
val () =
  let
    val out = TextIO.openOut "example-features.svg"
  in
    S.output (fn s => TextIO.output (out, s)) featureOpts features;
    TextIO.output (out, "\n");
    TextIO.closeOut out
  end

val () = line "Wrote example-features.svg:"
val () = line ""
val () = line (S.toStringWith featureOpts features)
val () = line ""
val () = line "On one line, at one fractional digit:"
val () = line (S.toStringWith
                 { width = S.User 40.0, height = S.User 20.0, viewBox = NONE
                 , preserveAspectRatio = NONE, xmlDecl = false, indent = NONE
                 , precision = 1, rootAttrs = [] }
                 [ S.Circle { cx = 10.04, cy = 9.96, r = 20.0 / 3.0
                            , attrs = [S.fill S.CurrentColor] } ])
