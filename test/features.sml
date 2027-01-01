(* features.sml

   Tests for everything `Svg` gained after the original six constructors:
   generic nodes, document options, the shape/text/gradient helpers, typed
   presentation attributes, `SvgTransform`, `SvgPath`, `check`, and a
   generated well-formedness property. As in test.sml, serialization is
   checked byte for byte; only matrix arithmetic is compared with a
   tolerance. *)

structure FeatureTests =
struct

  structure S = Svg
  structure T = SvgTransform
  structure P = SvgPath

  fun lines xs = String.concatWith "\n" xs

  val header10 =
    "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10\" height=\"10\" viewBox=\"0 0 10 10\">"

  fun doc els = S.toString { width = 10, height = 10, els = els }

  (* the expected document for body lines given at depth 1 *)
  fun body ls = lines ([header10] @ List.map (fn l => "  " ^ l) ls @ ["</svg>"])

  fun golden name (expected, els) = Harness.checkString name (body expected, doc els)

  fun invalid name thunk =
    Harness.check name
      ((ignore (thunk ()); false) handle S.Invalid _ => true | _ => false)

  val rect1 = S.Rect { x = 0.0, y = 0.0, width = 1.0, height = 1.0, attrs = [] }
  val rect1s = "<rect x=\"0.0\" y=\"0.0\" width=\"1.0\" height=\"1.0\"/>"

  (* ---- a well-formedness scanner for the property tests ----

     Checks what `toString` promises: tags balance, names are ASCII XML
     names, attribute names are unique within a tag, every `&` starts one of
     the five predefined entities or a decimal character reference, there is
     no raw `<` or `>` in character data, no raw tab, LF or CR in an attribute
     value, no raw CR and no forbidden control byte anywhere, and exactly one
     root element. Returns NONE when the document passes. *)
  exception Bad of string

  fun wellFormed (s : string) : string option =
    let
      val n = size s
      fun at i = String.sub (s, i)
      fun startsAt (i, p) =
        i + size p <= n andalso String.substring (s, i, size p) = p
      fun find (i, p) =
        if i + size p > n then raise Bad ("no " ^ p)
        else if startsAt (i, p) then i
        else find (i + 1, p)
      fun isStart c = Char.isAlpha c orelse c = #"_" orelse c = #":"
      fun isRest c =
        isStart c orelse Char.isDigit c orelse c = #"-" orelse c = #"."
      fun name i =
        if i < n andalso isStart (at i) then
          let fun go j = if j < n andalso isRest (at j) then go (j + 1) else j
              val j = go (i + 1)
          in (String.substring (s, i, j - i), j) end
        else raise Bad ("name expected at " ^ Int.toString i)
      fun reference i =
        let
          val j = find (i, ";")
          val r = String.substring (s, i + 1, j - i - 1)
          val numeric =
            size r >= 2 andalso String.sub (r, 0) = #"#"
            andalso CharVector.all Char.isDigit (String.extract (r, 1, NONE))
        in
          if numeric orelse List.exists (fn e => e = r) ["amp", "lt", "gt", "quot", "apos"]
          then j + 1
          else raise Bad ("bad reference at " ^ Int.toString i)
        end
      fun value i =
        if i >= n then raise Bad "unterminated attribute value"
        else
          case at i of
              #"\"" => i + 1
            | #"<" => raise Bad "< in attribute value"
            | #"&" => value (reference i)
            | #"\t" => raise Bad "raw tab in attribute value"
            | #"\n" => raise Bad "raw newline in attribute value"
            | _ => value (i + 1)
      fun attrs (i, seen) =
        if startsAt (i, "/>") then (i + 2, true)
        else if startsAt (i, ">") then (i + 1, false)
        else if i < n andalso at i = #" " then
          let
            val (a, j) = name (i + 1)
            val () =
              if List.exists (fn x => x = a) seen
              then raise Bad ("repeated attribute " ^ a) else ()
            val () = if startsAt (j, "=\"") then () else raise Bad "= expected"
          in
            attrs (value (j + 2), a :: seen)
          end
        else raise Bad ("bad tag at " ^ Int.toString i)
      fun content (i, stack, roots) =
        if i >= n then
          (if null stack then roots else raise Bad "unclosed element")
        else if startsAt (i, "<!--") then
          let
            val j = find (i + 4, "-->")
            val c = String.substring (s, i + 4, j - i - 4)
          in
            if String.isSubstring "--" c orelse String.isSuffix "-" c
            then raise Bad "bad comment"
            else content (j + 3, stack, roots)
          end
        else if startsAt (i, "<![CDATA[") then
          if null stack then raise Bad "CDATA outside the root"
          else content (find (i + 9, "]]>") + 3, stack, roots)
        else if startsAt (i, "</") then
          let val (t, j) = name (i + 2)
          in
            case stack of
                top :: rest =>
                  if top = t andalso startsAt (j, ">")
                  then content (j + 1, rest, roots)
                  else raise Bad ("mismatched </" ^ t ^ ">")
              | [] => raise Bad "closing tag without an element"
          end
        else if at i = #"<" then
          let
            val (t, j) = name (i + 1)
            val (k, closed) = attrs (j, [])
            val roots = if null stack then roots + 1 else roots
          in
            content (k, if closed then stack else t :: stack, roots)
          end
        else if at i = #"&" then
          if null stack then raise Bad "reference outside the root"
          else content (reference i, stack, roots)
        else if at i = #">" then raise Bad "raw > in character data"
        else if null stack andalso not (Char.isSpace (at i)) then
          raise Bad "character data outside the root"
        else content (i + 1, stack, roots)
      fun forbidden c =
        c = #"\r" orelse (c < #" " andalso c <> #"\t" andalso c <> #"\n")
      val start = if startsAt (0, "<?xml ") then find (0, "?>") + 2 else 0
    in
      if CharVector.exists forbidden s then SOME "forbidden byte"
      else if content (start, [], 0) = 1 then NONE
      else SOME "not exactly one root element"
    end
    handle Bad reason => SOME reason

  (* ---- a fixed-seed generator of element trees ----

     The linear congruential generator of the C standard's example `rand`
     (ISO C, 7.20.2.1), on 32-bit words so both compilers wrap alike. *)
  val seed = ref (0w1 : Word32.word)
  fun next n =
    ( seed := !seed * 0w1103515245 + 0w12345
    ; Word32.toInt (Word32.andb (Word32.>> (!seed, 0w16), 0wx7FFF)) mod n )

  fun genString (len, char) =
    let fun go (0, acc) = String.implode (List.rev acc)
          | go (k, acc) = let val c = char () in go (k - 1, c :: acc) end
    in go (next len, []) end

  (* every byte `escapeText` and `escapeAttr` accept *)
  fun anyChar () =
    let val c = next 256
    in if c >= 32 then Char.chr c else List.nth ([#"\t", #"\n", #"\r"], c mod 3) end
  (* printable ASCII, the markup characters included *)
  fun plainChar () = Char.chr (32 + next 95)

  fun genReal () = real (next 2001 - 1000) / 8.0

  fun genAttrs char =
    List.mapPartial
      (fn name =>
         if next 4 = 0 then
           let val v = genString (8, char) in SOME (name, v) end
         else NONE)
      ["fill", "stroke", "id", "class", "data-x", "rx", "xlink:href", "opacity"]

  fun genList (n, f) =
    let fun go (0, acc) = List.rev acc
          | go (k, acc) = let val x = f () in go (k - 1, x :: acc) end
    in go (n, []) end

  (* the original six constructors *)
  fun genOld char depth =
    let
      val kind = next (if depth >= 3 then 5 else 7)
      val a = genReal () val b = genReal () val c = genReal () val d = genReal ()
      val attrs = genAttrs char
    in
      case kind of
          0 => S.Rect { x = a, y = b, width = c, height = d, attrs = attrs }
        | 1 => S.Circle { cx = a, cy = b, r = c, attrs = attrs }
        | 2 => S.Line { x1 = a, y1 = b, x2 = c, y2 = d, attrs = attrs }
        | 3 => S.Path (genString (12, char))
        | 4 => let val t = genString (12, char)
               in S.Text { x = a, y = b, text = t, attrs = attrs } end
        | _ => S.Group (genList (next 4, fn () => genOld char (depth + 1)))
    end

  (* all eleven constructors except Raw, which is unchecked by design *)
  fun genAny depth =
    let val kind = next (if depth >= 3 then 4 else 8)
    in
      case kind of
          0 => S.Chars (genString (10, anyChar))
        | 1 => S.CData (genString (10, fn () => List.nth ([#"]", #"]", #">", #"a", #"\r", #"&", #"<"], next 7)))
        | 2 => S.Comment (genString (10, fn () => List.nth ([#"a", #" ", #"<", #"&", #">", #"\n"], next 6)))
        | 3 => genOld anyChar depth
        | 4 => genOld anyChar depth
        | _ =>
            let
              val tag = List.nth (["g", "defs", "a", "text", "tspan", "title", "my-el", "x:y"], next 8)
              val attrs = genAttrs anyChar
            in
              S.Node { tag = tag, attrs = attrs
                     , children = genList (next 4, fn () => genAny (depth + 1)) }
            end
    end

  (* elements, and groups that have children, in a tree of the old six *)
  fun count els =
    List.foldl
      (fn (S.Group [], (e, g)) => (e + 1, g)
        | (S.Group cs, (e, g)) =>
            let val (e', g') = count cs in (e + 1 + e', g + 1 + g') end
        | (_, (e, g)) => (e + 1, g))
      (0, 0) els

  fun leadingSpaces l =
    let fun go i = if i < size l andalso String.sub (l, i) = #" " then go (i + 1) else i
    in go 0 end

  (* every line is indented [step] columns per level of open <g> or <svg> *)
  fun indentsOk step s =
    let
      fun go ([], depth) = depth = 0
        | go (l :: ls, depth) =
            let
              val k = leadingSpaces l
              val rest = String.extract (l, k, NONE)
              val closing = String.isPrefix "</" rest
              val depth = if closing then depth - 1 else depth
              val opening = rest = "<g>" orelse String.isPrefix "<svg " rest
            in
              k = step * depth andalso go (ls, if opening then depth + 1 else depth)
            end
    in
      go (String.fields (fn c => c = #"\n") s, 0)
    end

  fun unindent s =
    String.concat
      (List.map (fn l => String.extract (l, leadingSpaces l, NONE))
         (String.fields (fn c => c = #"\n") s))

  (* ---- tolerant comparison for matrices and points ---- *)

  fun near (a : real, b : real) = Real.abs (a - b) <= 1E~9
  fun nearPt ((x1, y1), (x2, y2)) = near (x1, x2) andalso near (y1, y2)
  fun nearM ((a1, b1, c1, d1, e1, f1) : T.matrix, (a2, b2, c2, d2, e2, f2) : T.matrix) =
    near (a1, a2) andalso near (b1, b2) andalso near (c1, c2)
    andalso near (d1, d2) andalso near (e1, e2) andalso near (f1, f2)

  (* reals are not an equality type; these compare exactly *)
  fun samePt ((x1, y1) : real * real, (x2, y2) : real * real) =
    Real.== (x1, x2) andalso Real.== (y1, y2)
  fun sameM ((a1, b1, c1, d1, e1, f1) : T.matrix, (a2, b2, c2, d2, e2, f2) : T.matrix) =
    Real.== (a1, a2) andalso Real.== (b1, b2) andalso Real.== (c1, c2)
    andalso Real.== (d1, d2) andalso Real.== (e1, e2) andalso Real.== (f1, f2)

  (* ================================================================== *)

  fun numbers () =
    let
      val () = Harness.section "fmtReal edge cases"
      (* negative values that round to zero must not print "-0.0" *)
      val () = Harness.checkString "tiny negative" ("0.0", S.fmtReal ~0.0000004)
      val () = Harness.checkString "tiny positive" ("0.0", S.fmtReal 0.0000004)
      val () = Harness.checkString "rounds up at the sixth digit"
        ("0.000003", S.fmtReal 0.0000025)
      val () = Harness.checkString "rounds a long fraction"
        ("123456.789012", S.fmtReal 123456.7890125)
      (* 0.0078125 = 2^-7 is an exact tie: both compilers round half to even *)
      val () = Harness.checkString "exact binary tie" ("0.007812", S.fmtReal 0.0078125)
      val () = Harness.checkString "negative tie" ("-0.007812", S.fmtReal ~0.0078125)
      val () = Harness.checkString "2^31" ("2147483648.0", S.fmtReal 2147483648.0)
      val () = Harness.checkString "2^53"
        ("9007199254740992.0", S.fmtReal 9007199254740992.0)
      val () = Harness.checkString "1E20 has no exponent"
        ("100000000000000000000.0", S.fmtReal 1E20)
      val () = Harness.checkString "-1E20" ("-100000000000000000000.0", S.fmtReal ~1E20)

      val () = Harness.section "fmtRealPrec"
      val () = Harness.checkString "prec 2" ("3.14", S.fmtRealPrec 2 3.14159)
      val () = Harness.checkString "prec 0 keeps a point" ("3.0", S.fmtRealPrec 0 2.7)
      val () = Harness.checkString "prec 0 zero" ("0.0", S.fmtRealPrec 0 ~0.2)
      val () = Harness.checkString "prec 1 trims" ("10.0", S.fmtRealPrec 1 10.04)
      val () = Harness.checkString "prec 3" ("-0.125", S.fmtRealPrec 3 ~0.125)
      val () = Harness.checkString "prec 10" ("0.0000001", S.fmtRealPrec 10 1E~7)
      val () = Harness.checkString "prec 20 of a dyadic" ("0.5", S.fmtRealPrec 20 0.5)
      val () = Harness.check "prec 6 is fmtReal"
        (List.all (fn r => S.fmtRealPrec 6 r = S.fmtReal r)
           [0.0, 1.0, ~2.5, 3.14159265358979, 1E~7, 123456.7890125, 1E20])
      val () = invalid "prec -1" (fn () => S.fmtRealPrec ~1 1.0)
      val () = invalid "prec 21" (fn () => S.fmtRealPrec 21 1.0)
      val () = invalid "prec 2 of inf" (fn () => S.fmtRealPrec 2 Real.posInf)

      val () = Harness.section "escapeText and escapeAttr"
      val () = Harness.checkString "text" ("a &lt; b &amp; c &gt; \"d\" 'e'\t\n&#13;",
                                           S.escapeText "a < b & c > \"d\" 'e'\t\n\r")
      val () = Harness.checkString "attr" ("a&lt;&amp;&gt;&quot;'&#9;&#10;&#13;",
                                           S.escapeAttr "a<&>\"'\t\n\r")
      val () = Harness.checkString "empty" ("", S.escapeText "" ^ S.escapeAttr "")
      val () = Harness.checkString "bytes above 127 pass through"
        ("\195\169\255", S.escapeText "\195\169\255")
      val () = invalid "text control" (fn () => S.escapeText "a\000b")
      val () = invalid "attr control" (fn () => S.escapeAttr "\031")
    in
      ()
    end

  fun oldConstructors () =
    let
      val () = Harness.section "Original constructors, more cases"
      val () = golden "path data with markup characters"
        (["<path d=\"a&amp;b&lt;c&quot;d&gt;\"/>"], [S.Path "a&b<c\"d>"])
      val () = golden "quotes in text are left alone"
        (["<text x=\"0.0\" y=\"0.0\">say \"hi\" &amp; 'bye'</text>"],
         [S.Text { x = 0.0, y = 0.0, text = "say \"hi\" & 'bye'", attrs = [] }])
      val () = golden "text and path inside a group"
        ([ "<g>"
         , "  <text x=\"1.0\" y=\"2.0\">t</text>"
         , "  <path d=\"M0 0\"/>"
         , "</g>" ],
         [S.Group [ S.Text { x = 1.0, y = 2.0, text = "t", attrs = [] }
                  , S.Path "M0 0" ]])
      val () = golden "two sibling groups"
        (["<g>", "  " ^ rect1s, "</g>", "<g></g>", "<g>", "  <g></g>", "</g>"],
         [S.Group [rect1], S.Group [], S.Group [S.Group []]])
      val () = golden "empty text" (["<text x=\"0.0\" y=\"0.0\"></text>"],
         [S.Text { x = 0.0, y = 0.0, text = "", attrs = [] }])
    in
      ()
    end

  fun nodes () =
    let
      val () = Harness.section "Node, Chars, CData, Comment, Raw"
      fun node (tag, attrs, children) =
        S.Node { tag = tag, attrs = attrs, children = children }
      val () = golden "node without children is self-closing"
        (["<ellipse cx=\"1\" rx=\"a&amp;b\"/>"],
         [node ("ellipse", [("cx", "1"), ("rx", "a&b")], [])])
      val () = golden "node without attributes" (["<defs/>"], [node ("defs", [], [])])
      val () = golden "node with element children is indented"
        (["<defs>", "  " ^ rect1s, "  <use href=\"#a\"/>", "</defs>"],
         [node ("defs", [], [rect1, node ("use", [("href", "#a")], [])])])
      val () = golden "nodes nest with groups"
        ([ "<g id=\"a\">", "  <g>", "    <a href=\"x\">", "      " ^ rect1s
         , "    </a>", "  </g>", "</g>" ],
         [node ("g", [("id", "a")], [S.Group [node ("a", [("href", "x")], [rect1])]])])
      val () = golden "character data puts the node on one line"
        (["<title>a &lt; b</title>"], [node ("title", [], [S.Chars "a < b"])])
      val () = golden "mixed content has nothing inserted"
        (["<p>a<b>c</b>" ^ rect1s ^ "d<g>" ^ rect1s ^ "</g></p>"],
         [node ("p", [], [ S.Chars "a", node ("b", [], [S.Chars "c"]), rect1
                         , S.Chars "d", S.Group [rect1] ])])
      val () = golden "text, tspan and textPath are always on one line"
        ([ "<text><tspan>" ^ rect1s ^ "</tspan></text>"
         , "<tspan>" ^ rect1s ^ "</tspan>"
         , "<textPath><g>" ^ rect1s ^ "</g></textPath>" ],
         [ node ("text", [], [node ("tspan", [], [rect1])])
         , node ("tspan", [], [rect1])
         , node ("textPath", [], [S.Group [rect1]]) ])
      val () = golden "empty character data still closes the tag"
        (["<title></title>"], [node ("title", [], [S.Chars ""])])
      val () = golden "top-level character data"
        (["a &amp; b", "<!-- note -->", "<![CDATA[x < y]]>"],
         [S.Chars "a & b", S.Comment " note ", S.CData "x < y"])
      val () = golden "comment with markup characters is not escaped"
        (["<!--<a> & - b-->"], [S.Comment "<a> & - b"])
      val () = golden "empty comment" (["<!---->"], [S.Comment ""])
      val () = golden "a CDATA end marker is split"
        (["<s><![CDATA[a]]]]><![CDATA[>b]]></s>"], [node ("s", [], [S.CData "a]]>b"])])
      val () = golden "CDATA end markers back to back"
        (["<![CDATA[]]]]><![CDATA[>]]]]><![CDATA[>]]>"], [S.CData "]]>]]>"])
      val () = golden "brackets that are not an end marker"
        (["<![CDATA[]] > ]>]]>"], [S.CData "]] > ]>"])
      val () = golden "a CR leaves the CDATA section"
        (["<![CDATA[a]]>&#13;<![CDATA[b]]>"], [S.CData "a\rb"])
      val () = golden "empty CDATA" (["<![CDATA[]]>"], [S.CData ""])
      val () = golden "raw is written as given"
        (["<x a='1'>&nbsp;</x>", "<g>", "  <y/>", "</g>"],
         [S.Raw "<x a='1'>&nbsp;</x>", S.Group [S.Raw "<y/>"]])
      val () = golden "raw does not make a node inline"
        (["<defs>", "  <y/>", "</defs>"], [node ("defs", [], [S.Raw "<y/>"])])
      val () = golden "comment inside a group"
        (["<g>", "  <!--c-->", "  " ^ rect1s, "</g>"], [S.Group [S.Comment "c", rect1]])

      val () = invalid "node repeats an attribute"
        (fn () => doc [node ("a", [("x", "1"), ("x", "2")], [])])
      val () = List.app
        (fn t => invalid ("tag \"" ^ String.toString t ^ "\"")
                   (fn () => doc [node (t, [], [])]))
        ["", "a b", "a>", "1a", "-a", "a/", "\195\169", "a\n"]
      val () = invalid "bad attribute name on a node"
        (fn () => doc [node ("a", [("b c", "1")], [])])
      val () = invalid "bad tag deep in a tree"
        (fn () => doc [S.Group [node ("a", [], [node ("<", [], [])])]])
      val () = invalid "comment with --" (fn () => doc [S.Comment "a--b"])
      val () = invalid "comment ending in -" (fn () => doc [S.Comment "a-"])
      val () = invalid "comment that is -" (fn () => doc [S.Comment "-"])
      val () = invalid "comment with a control character"
        (fn () => doc [S.Comment "a\001"])
      val () = invalid "chars with a control character" (fn () => doc [S.Chars "\002"])
      val () = invalid "CDATA with a control character" (fn () => doc [S.CData "\003"])
      val () = Harness.check "raw is not checked"
        (doc [S.Raw "\001"] = body ["\001"])
    in
      ()
    end

  fun options () =
    let
      val () = Harness.section "Lengths"
      val () = Harness.checkStringList "every unit"
        ( ["12", "12px", "12pt", "12pc", "210mm", "29.7cm", "8.5in", "2em", "1.5ex", "12.5%"]
        , List.map S.lengthToString
            [ S.User 12.0, S.Px 12.0, S.Pt 12.0, S.Pc 12.0, S.Mm 210.0, S.Cm 29.7
            , S.In 8.5, S.Em 2.0, S.Ex 1.5, S.Percent 12.5 ] )
      val () = Harness.checkString "zero and negative"
        ("0 -3.25mm", S.lengthToString (S.User 0.0) ^ " " ^ S.lengthToString (S.Mm ~3.25))
      val () = invalid "non-finite length" (fn () => S.lengthToString (S.Px Real.posInf))

      val () = Harness.section "Document options"
      val d = S.defaults (10, 10)
      val els = [rect1, S.Group [rect1, S.Text { x = 0.0, y = 0.0, text = "a b", attrs = [] }]]
      val () = Harness.checkString "defaults reproduce toString"
        (doc els, S.toStringWith d els)
      val () = Harness.check "defaults reproduce toString for other sizes"
        (List.all
           (fn (w, h) => S.toString { width = w, height = h, els = els }
                         = S.toStringWith (S.defaults (w, h)) els)
           [(0, 0), (1, 2), (360, 240), (1920, 1080), (1000000, 3)])
      val () = Harness.checkString "defaults with no elements"
        (doc [], S.toStringWith d [])

      fun with' { width, height, viewBox, preserveAspectRatio, xmlDecl, indent
                , precision, rootAttrs } : S.options =
        { width = width, height = height, viewBox = viewBox
        , preserveAspectRatio = preserveAspectRatio, xmlDecl = xmlDecl
        , indent = indent, precision = precision, rootAttrs = rootAttrs }
      val base =
        { width = S.Mm 210.0, height = S.Mm 297.0, viewBox = NONE
        , preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2
        , precision = 6, rootAttrs = [] }
      val ns = "<svg xmlns=\"http://www.w3.org/2000/svg\""
      val () = Harness.checkString "units and no viewBox"
        (lines [ns ^ " width=\"210mm\" height=\"297mm\">", "</svg>"],
         S.toStringWith base [])
      val () = Harness.checkString "viewBox with an origin and fractions"
        (lines [ns ^ " width=\"100%\" height=\"50%\" viewBox=\"-10 -5.5 20 11\">", "</svg>"],
         S.toStringWith
           { width = S.Percent 100.0, height = S.Percent 50.0
           , viewBox = SOME (~10.0, ~5.5, 20.0, 11.0), preserveAspectRatio = NONE
           , xmlDecl = false, indent = SOME 2, precision = 6, rootAttrs = [] } [])
      val () = Harness.checkString "preserveAspectRatio and root attributes"
        (lines [ ns ^ " width=\"1\" height=\"2\" viewBox=\"0 0 1 2\""
                 ^ " preserveAspectRatio=\"xMidYMid meet\""
                 ^ " xmlns:xlink=\"http://www.w3.org/1999/xlink\" class=\"a&amp;b\">"
               , "</svg>" ],
         S.toStringWith
           { width = S.User 1.0, height = S.User 2.0
           , viewBox = SOME (0.0, 0.0, 1.0, 2.0)
           , preserveAspectRatio = SOME "xMidYMid meet", xmlDecl = false
           , indent = SOME 2, precision = 6
           , rootAttrs = [ ("xmlns:xlink", "http://www.w3.org/1999/xlink")
                         , ("class", "a&b") ] } [])
      val () = Harness.checkString "XML declaration"
        (lines [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>", header10
               , "  " ^ rect1s, "</svg>" ],
         S.toStringWith
           { width = #width d, height = #height d, viewBox = #viewBox d
           , preserveAspectRatio = NONE, xmlDecl = true, indent = SOME 2
           , precision = 6, rootAttrs = [] } [rect1])
      fun indented (i, decl) =
        S.toStringWith
          { width = #width d, height = #height d, viewBox = #viewBox d
          , preserveAspectRatio = NONE, xmlDecl = decl, indent = i
          , precision = 6, rootAttrs = [] }
      val () = Harness.checkString "indent 4"
        (lines [ header10, "    <g>", "        " ^ rect1s, "    </g>", "</svg>" ],
         indented (SOME 4, false) [S.Group [rect1]])
      val () = Harness.checkString "indent 0"
        (lines [ header10, "<g>", rect1s, "</g>", "</svg>" ],
         indented (SOME 0, false) [S.Group [rect1]])
      val () = Harness.checkString "single line"
        (header10 ^ "<g>" ^ rect1s ^ "</g><g></g></svg>",
         indented (NONE, false) [S.Group [rect1], S.Group []])
      val () = Harness.checkString "single line with a declaration and no elements"
        ("<?xml version=\"1.0\" encoding=\"UTF-8\"?>" ^ header10 ^ "</svg>",
         indented (NONE, true) [])
      val shapes =
        [ S.Rect { x = 1.23456, y = 2.0, width = 0.005, height = 10.0, attrs = [] }
        , S.Circle { cx = 1.0 / 3.0, cy = ~0.04, r = 2.55, attrs = [] }
        , S.Line { x1 = 0.125, y1 = 0.375, x2 = 99.99, y2 = 0.0, attrs = [] }
        , S.Text { x = 0.26, y = 0.24, text = "t", attrs = [("dx", "0.123456")] } ]
      val () = Harness.checkString "precision 1 for geometry and the header"
        (lines [ ns ^ " width=\"10.3px\" height=\"3\" viewBox=\"0.1 0 10.3 3\">"
               , "  <rect x=\"1.2\" y=\"2.0\" width=\"0.0\" height=\"10.0\"/>"
               , "  <circle cx=\"0.3\" cy=\"0.0\" r=\"2.5\"/>"
               , "  <line x1=\"0.1\" y1=\"0.4\" x2=\"100.0\" y2=\"0.0\"/>"
               , "  <text x=\"0.3\" y=\"0.2\" dx=\"0.123456\">t</text>"
               , "</svg>" ],
         S.toStringWith
           { width = S.Px 10.26, height = S.User 3.04
           , viewBox = SOME (0.06, 0.0, 10.26, 3.04), preserveAspectRatio = NONE
           , xmlDecl = false, indent = SOME 2, precision = 1, rootAttrs = [] }
           shapes)
      val () = Harness.checkString "precision 0"
        (lines [ ns ^ " width=\"10\" height=\"3\">"
               , "  <circle cx=\"0.0\" cy=\"0.0\" r=\"3.0\"/>"
               , "</svg>" ],
         S.toStringWith
           { width = S.User 10.26, height = S.User 3.04, viewBox = NONE
           , preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2
           , precision = 0, rootAttrs = [] }
           [S.Circle { cx = 1.0 / 3.0, cy = ~0.04, r = 2.55, attrs = [] }])

      fun bad name (f : S.options) = invalid name (fn () => S.toStringWith f [])
      val () = bad "negative width" (with' { width = S.Mm ~1.0, height = S.Mm 297.0, viewBox = NONE, preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2, precision = 6, rootAttrs = [] })
      val () = bad "negative height" (with' { width = S.Mm 1.0, height = S.Percent ~0.5, viewBox = NONE, preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2, precision = 6, rootAttrs = [] })
      val () = bad "non-finite width" (with' { width = S.User Real.posInf, height = S.Mm 1.0, viewBox = NONE, preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2, precision = 6, rootAttrs = [] })
      val () = bad "negative viewBox width" (with' { width = S.Mm 1.0, height = S.Mm 1.0, viewBox = SOME (0.0, 0.0, ~1.0, 1.0), preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2, precision = 6, rootAttrs = [] })
      val () = bad "negative viewBox height" (with' { width = S.Mm 1.0, height = S.Mm 1.0, viewBox = SOME (0.0, 0.0, 1.0, ~1.0), preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2, precision = 6, rootAttrs = [] })
      val () = bad "negative indent" (with' { width = S.Mm 1.0, height = S.Mm 1.0, viewBox = NONE, preserveAspectRatio = NONE, xmlDecl = false, indent = SOME ~1, precision = 6, rootAttrs = [] })
      val () = bad "precision 21" (with' { width = S.Mm 1.0, height = S.Mm 1.0, viewBox = NONE, preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2, precision = 21, rootAttrs = [] })
      val () = bad "precision -1" (with' { width = S.Mm 1.0, height = S.Mm 1.0, viewBox = NONE, preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2, precision = ~1, rootAttrs = [] })
      val () = List.app
        (fn n => bad ("root attribute repeats " ^ n)
           (with' { width = S.Mm 1.0, height = S.Mm 1.0, viewBox = SOME (0.0, 0.0, 1.0, 1.0), preserveAspectRatio = SOME "none", xmlDecl = false, indent = SOME 2, precision = 6, rootAttrs = [(n, "1")] }))
        ["xmlns", "width", "height", "viewBox", "preserveAspectRatio"]
      val () = Harness.check "viewBox is free as a root attribute when the option is NONE"
        (S.toStringWith (with' { width = S.User 1.0, height = S.User 1.0, viewBox = NONE, preserveAspectRatio = NONE, xmlDecl = false, indent = NONE, precision = 6, rootAttrs = [("viewBox", "0 0 1 1")] }) []
         = ns ^ " width=\"1\" height=\"1\" viewBox=\"0 0 1 1\"></svg>")
      val () = bad "bad root attribute name" (with' { width = S.Mm 1.0, height = S.Mm 1.0, viewBox = NONE, preserveAspectRatio = NONE, xmlDecl = false, indent = SOME 2, precision = 6, rootAttrs = [("a b", "1")] })
      val () = invalid "negative size through defaults"
        (fn () => S.toStringWith (S.defaults (~1, 5)) [])

      val () = Harness.section "output"
      fun pieces opts els =
        let val acc = ref [] in S.output (fn s => acc := s :: !acc) opts els; List.rev (!acc) end
      val () = Harness.checkString "pieces concatenate to toStringWith"
        (S.toStringWith d els, String.concat (pieces d els))
      val () = Harness.check "written in more than one piece" (length (pieces d els) > 3)
      val () = Harness.checkStringList "nothing is written for bad options"
        ([], let val acc = ref []
             in (S.output (fn s => acc := s :: !acc) (S.defaults (~1, 1)) els)
                  handle S.Invalid _ => ();
                !acc
             end)
      val () = Harness.checkString "pieces before a bad element are written"
        (header10 ^ "\n  " ^ rect1s,
         let val acc = ref []
         in (S.output (fn s => acc := s :: !acc) d [rect1, S.Comment "--"])
              handle S.Invalid _ => ();
            String.concat (List.rev (!acc))
         end)
    in
      ()
    end

  fun helpers () =
    let
      val () = Harness.section "Elements built on Node"
      val f = [("fill", "red")]
      val () = Harness.check "realAttr" (S.realAttr ("x", ~1.5) = ("x", "-1.5"))
      val () = golden "path with attributes"
        (["<path d=\"M0 0 L1 1\" fill=\"none\" stroke=\"black\"/>"],
         [S.path { d = "M0 0 L1 1", attrs = [("fill", "none"), ("stroke", "black")] }])
      val () = Harness.checkString "path without attributes is Path"
        (doc [S.Path "M0 0\nL1 1 <"], doc [S.path { d = "M0 0\nL1 1 <", attrs = [] }])
      val () = golden "group with attributes"
        (["<g transform=\"translate(1.0,2.0)\" fill=\"red\">", "  " ^ rect1s, "</g>"],
         [S.group [S.transform [T.Translate (1.0, 2.0)], S.fill (S.Named "red")] [rect1]])
      val () = golden "group without children" (["<g id=\"a\"/>"], [S.group [S.id "a"] []])
      val () = golden "ellipse"
        (["<ellipse cx=\"1.0\" cy=\"2.0\" rx=\"3.0\" ry=\"4.5\" fill=\"red\"/>"],
         [S.ellipse { cx = 1.0, cy = 2.0, rx = 3.0, ry = 4.5, attrs = f }])
      val pts = [(0.0, 0.0), (10.0, 2.5), (~1.0, 3.0)]
      val () = golden "polyline"
        (["<polyline points=\"0.0,0.0 10.0,2.5 -1.0,3.0\" fill=\"red\"/>"],
         [S.polyline { points = pts, attrs = f }])
      val () = golden "polygon"
        (["<polygon points=\"0.0,0.0 10.0,2.5 -1.0,3.0\"/>"],
         [S.polygon { points = pts, attrs = [] }])
      val () = golden "polygon without points" (["<polygon points=\"\"/>"],
         [S.polygon { points = [], attrs = [] }])
      val () = golden "image"
        (["<image x=\"1.0\" y=\"2.0\" width=\"3.0\" height=\"4.0\" href=\"a.png?x=1&amp;y=2\" opacity=\"0.5\"/>"],
         [S.image { x = 1.0, y = 2.0, width = 3.0, height = 4.0, href = "a.png?x=1&y=2"
                  , attrs = [S.opacity 0.5] }])
      val () = golden "use"
        (["<use href=\"#dot\" x=\"5.0\" y=\"6.0\" fill=\"red\"/>"],
         [S.use { href = "#dot", x = 5.0, y = 6.0, attrs = f }])
      val () = golden "link"
        (["<a href=\"https://example.org/\" target=\"_blank\">", "  " ^ rect1s, "</a>"],
         [S.link { href = "https://example.org/", attrs = [("target", "_blank")] } [rect1]])
      val () = golden "defs" (["<defs>", "  " ^ rect1s, "</defs>"], [S.defs [rect1]])
      val () = golden "empty defs" (["<defs/>"], [S.defs []])
      val () = List.app
        (fn (tag, mk) =>
           golden tag (["<" ^ tag ^ " id=\"a\">", "  " ^ rect1s, "</" ^ tag ^ ">"],
                       [mk [S.id "a"] [rect1]]))
        [ ("symbol", S.symbol), ("clipPath", S.clipPath), ("mask", S.mask)
        , ("marker", S.marker), ("pattern", S.pattern) ]
      val () = golden "title and desc"
        (["<title>A &amp; B</title>", "<desc>x &lt; y</desc>"],
         [S.title "A & B", S.desc "x < y"])
      val () = golden "style"
        (["<style><![CDATA[a > b { fill: red }\n.c::before { content: \"]]]]><![CDATA[>\" }]]></style>"],
         [S.style "a > b { fill: red }\n.c::before { content: \"]]>\" }"])
      val () = invalid "repeated geometry on a helper"
        (fn () => doc [S.ellipse { cx = 1.0, cy = 1.0, rx = 1.0, ry = 1.0, attrs = [("rx", "2")] }])
      val () = invalid "non-finite coordinate in a helper"
        (fn () => S.ellipse { cx = Real.posInf, cy = 1.0, rx = 1.0, ry = 1.0, attrs = [] })
      val () = invalid "non-finite point"
        (fn () => S.polygon { points = [(0.0, Real.negInf)], attrs = [] })
      val () = invalid "control character in a style sheet"
        (fn () => doc [S.style "a\000"])

      val () = Harness.section "Text"
      val () = golden "plain spans"
        (["<text x=\"1.0\" y=\"2.0\" font-size=\"12.0\">a &lt; b</text>"],
         [S.text { x = 1.0, y = 2.0, attrs = [S.fontSize 12.0] } [S.Plain "a <", S.Plain " b"]])
      val () = Harness.checkString "one plain span is Text"
        (doc [S.Text { x = 1.0, y = 2.0, text = "a\tb", attrs = f }],
         doc [S.text { x = 1.0, y = 2.0, attrs = f } [S.Plain "a\tb"]])
      val () = golden "nested spans keep their white space"
        (["<text x=\"0.0\" y=\"0.0\">a <tspan dx=\"1.0\" dy=\"-2.0\" fill=\"red\">b <tspan>c</tspan></tspan> d</text>"],
         [S.text { x = 0.0, y = 0.0, attrs = [] }
            [ S.Plain "a "
            , S.Span { attrs = f, dx = SOME 1.0, dy = SOME ~2.0
                     , spans = [ S.Plain "b "
                               , S.Span { attrs = [], dx = NONE, dy = NONE
                                        , spans = [S.Plain "c"] } ] }
            , S.Plain " d" ]])
      val () = golden "no spans" (["<text x=\"0.0\" y=\"0.0\"/>"],
         [S.text { x = 0.0, y = 0.0, attrs = [] } []])
      val () = golden "a span without content" (["<text x=\"0.0\" y=\"0.0\"><tspan dy=\"1.0\"/></text>"],
         [S.text { x = 0.0, y = 0.0, attrs = [] }
            [S.Span { attrs = [], dx = NONE, dy = SOME 1.0, spans = [] }]])
      val () = golden "text lines"
        (["<text x=\"5.0\" y=\"10.0\" fill=\"red\"><tspan x=\"5.0\" dy=\"0.0\">one</tspan><tspan x=\"5.0\" dy=\"14.5\">two &amp; a half</tspan></text>"],
         [S.textLines { x = 5.0, y = 10.0, lineHeight = 14.5, attrs = f }
            ["one", "two & a half", ""]])
      val () = golden "no text lines" (["<text x=\"5.0\" y=\"10.0\"/>"],
         [S.textLines { x = 5.0, y = 10.0, lineHeight = 14.5, attrs = [] } []])
      val () = golden "text on a path"
        (["<text x=\"0.0\" y=\"0.0\"><textPath href=\"#curve\" startOffset=\"50%\">along <tspan>it</tspan></textPath></text>"],
         [S.text { x = 0.0, y = 0.0, attrs = [] }
            [S.textPath { href = "#curve", attrs = [("startOffset", "50%")] }
               [S.Plain "along ", S.Span { attrs = [], dx = NONE, dy = NONE, spans = [S.Plain "it"] }]]])
      val () = Harness.checkString "text inside a group is indented as one line"
        (body ["<g>", "  <text x=\"0.0\" y=\"0.0\"><tspan>a</tspan></text>", "</g>"],
         doc [S.Group [S.text { x = 0.0, y = 0.0, attrs = [] }
                         [S.Span { attrs = [], dx = NONE, dy = NONE, spans = [S.Plain "a"] }]]])
      val () = invalid "text repeats x"
        (fn () => doc [S.text { x = 0.0, y = 0.0, attrs = [("x", "1")] } []])
      val () = invalid "span repeats dx"
        (fn () => doc [S.text { x = 0.0, y = 0.0, attrs = [] }
                         [S.Span { attrs = [("dx", "1")], dx = SOME 1.0, dy = NONE, spans = [] }]])
      val () = invalid "control character in a span"
        (fn () => doc [S.text { x = 0.0, y = 0.0, attrs = [] } [S.Plain "\007"]])
    in
      ()
    end

  fun transforms () =
    let
      val () = Harness.section "SvgTransform.toString"
      val () = Harness.checkString "every item"
        ("translate(10.0,-20.5) scale(2.0,0.5) rotate(45.0) rotate(90.0,10.0,20.0) skewX(30.0) skewY(-15.0) matrix(1.0,0.0,0.0,1.0,5.0,6.0)",
         T.toString [ T.Translate (10.0, ~20.5), T.Scale (2.0, 0.5), T.Rotate 45.0
                    , T.RotateAbout (90.0, 10.0, 20.0), T.SkewX 30.0, T.SkewY ~15.0
                    , T.Matrix (1.0, 0.0, 0.0, 1.0, 5.0, 6.0) ])
      val () = Harness.checkString "empty" ("", T.toString [])
      val () = invalid "non-finite" (fn () => T.toString [T.Rotate Real.posInf])
      val () = Harness.check "the attribute"
        (S.transform [T.Scale (2.0, 2.0)] = ("transform", "scale(2.0,2.0)"))
      val () = Harness.check "structure aliases"
        (Svg.Transform.toString [Svg.Transform.Rotate 1.0] = T.toString [T.Rotate 1.0])

      val () = Harness.section "SvgTransform matrices"
      val () = Harness.check "identity" (sameM (T.toMatrix [], T.identity))
      val () = Harness.check "translate" (sameM (T.toMatrix [T.Translate (3.0, 4.0)], (1.0, 0.0, 0.0, 1.0, 3.0, 4.0)))
      val () = Harness.check "scale" (sameM (T.toMatrix [T.Scale (3.0, 4.0)], (3.0, 0.0, 0.0, 4.0, 0.0, 0.0)))
      (* quarter turns are exact, so these compare with = *)
      val () = Harness.check "rotate 90 exactly" (sameM (T.toMatrix [T.Rotate 90.0], (0.0, 1.0, ~1.0, 0.0, 0.0, 0.0)))
      val () = Harness.check "rotate 90 maps (1,0) to (0,1)" (samePt (T.apply [T.Rotate 90.0] (1.0, 0.0), (0.0, 1.0)))
      val () = Harness.check "rotate 180" (samePt (T.apply [T.Rotate 180.0] (1.0, 2.0), (~1.0, ~2.0)))
      val () = Harness.check "rotate -90 and 270 agree"
        (sameM (T.toMatrix [T.Rotate ~90.0], T.toMatrix [T.Rotate 270.0])
         andalso samePt (T.apply [T.Rotate 270.0] (1.0, 0.0), (0.0, ~1.0)))
      val () = Harness.check "rotate 360 and 720 are the identity"
        (sameM (T.toMatrix [T.Rotate 360.0], T.identity)
         andalso sameM (T.toMatrix [T.Rotate ~720.0], T.identity))
      val r2 = Math.sqrt 2.0 / 2.0
      val () = Harness.check "rotate 45" (nearM (T.toMatrix [T.Rotate 45.0], (r2, r2, ~r2, r2, 0.0, 0.0)))
      val () = Harness.check "rotate 30 maps (2,0) to (sqrt 3, 1)"
        (nearPt (T.apply [T.Rotate 30.0] (2.0, 0.0), (Math.sqrt 3.0, 1.0)))
      val () = Harness.check "rotate about a point leaves it fixed"
        (nearPt (T.apply [T.RotateAbout (37.0, 5.0, ~3.0)] (5.0, ~3.0), (5.0, ~3.0)))
      val () = Harness.check "rotate about is translate, rotate, translate back"
        (nearM (T.toMatrix [T.RotateAbout (37.0, 5.0, ~3.0)],
                T.toMatrix [T.Translate (5.0, ~3.0), T.Rotate 37.0, T.Translate (~5.0, 3.0)]))
      val () = Harness.check "rotate 90 about (1,1) maps (2,1) to (1,2)"
        (samePt (T.apply [T.RotateAbout (90.0, 1.0, 1.0)] (2.0, 1.0), (1.0, 2.0)))
      val () = Harness.check "skewX 45 maps (0,1) to (1,1)"
        (nearPt (T.apply [T.SkewX 45.0] (0.0, 1.0), (1.0, 1.0)))
      val () = Harness.check "skewY 45 maps (1,0) to (1,1)"
        (nearPt (T.apply [T.SkewY 45.0] (1.0, 0.0), (1.0, 1.0)))
      val () = Harness.check "matrix passes through"
        (sameM (T.toMatrix [T.Matrix (1.0, 2.0, 3.0, 4.0, 5.0, 6.0)], (1.0, 2.0, 3.0, 4.0, 5.0, 6.0)))
      val () = Harness.check "applyMatrix"
        (samePt (T.applyMatrix (1.0, 2.0, 3.0, 4.0, 5.0, 6.0) (10.0, 100.0), (315.0, 426.0)))
      (* the rightmost item acts first: scale, then translate *)
      val () = Harness.check "the list applies right to left"
        (samePt (T.apply [T.Translate (10.0, 0.0), T.Scale (2.0, 2.0)] (1.0, 1.0), (12.0, 2.0))
         andalso samePt (T.apply [T.Scale (2.0, 2.0), T.Translate (10.0, 0.0)] (1.0, 1.0), (22.0, 2.0)))
      val ts = [T.Translate (3.0, ~4.0), T.Rotate 33.0, T.SkewX 12.0]
      val us = [T.Scale (2.0, ~0.5), T.RotateAbout (71.0, 1.0, 2.0), T.SkewY ~8.0]
      val () = Harness.check "compose matches concatenation"
        (nearM (T.toMatrix (ts @ us), T.compose (T.toMatrix ts, T.toMatrix us)))
      val () = Harness.check "compose with the identity"
        (sameM (T.compose (T.identity, T.toMatrix ts), T.toMatrix ts)
         andalso sameM (T.compose (T.toMatrix ts, T.identity), T.toMatrix ts))
      val () = List.app
        (fn (name, list) =>
           let val m = T.toMatrix list
           in
             case T.invert m of
                 NONE => Harness.check name false
               | SOME inv =>
                   Harness.check name
                     (nearM (T.compose (m, inv), T.identity)
                      andalso nearM (T.compose (inv, m), T.identity)
                      andalso nearPt (T.applyMatrix inv (T.applyMatrix m (7.0, ~9.0)), (7.0, ~9.0)))
           end)
        [ ("inverse of a mixed list", ts @ us), ("inverse of a translation", [T.Translate (3.0, 4.0)])
        , ("inverse of a rotation", [T.Rotate 123.0]), ("inverse of a skew", [T.SkewX 60.0, T.SkewY 10.0])
        , ("inverse of a matrix", [T.Matrix (1.0, 2.0, 3.0, 4.0, 5.0, 6.0)]) ]
      val () = Harness.check "inverse of a translation is exact"
        (case T.invert (T.toMatrix [T.Translate (3.0, 4.0)]) of
             SOME m => sameM (m, (1.0, 0.0, 0.0, 1.0, ~3.0, ~4.0))
           | NONE => false)
      val () = Harness.check "no inverse when the determinant is zero"
        (not (isSome (T.invert (T.toMatrix [T.Scale (0.0, 1.0)])))
         andalso not (isSome (T.invert (1.0, 2.0, 2.0, 4.0, 0.0, 0.0))))
      val () = Harness.check "no inverse for a non-finite matrix"
        (not (isSome (T.invert (Real.posInf, 0.0, 0.0, 1.0, 0.0, 0.0))))
    in
      ()
    end

  fun presentation () =
    let
      val () = Harness.section "Paint"
      val () = Harness.checkStringList "paintToString"
        ( ["none", "currentColor", "#000000", "#ff8000", "#0a0b0c", "rebeccapurple", "url(#grad)"]
        , List.map S.paintToString
            [ S.NoPaint, S.CurrentColor, S.Rgb (0, 0, 0), S.Rgb (255, 128, 0)
            , S.Rgb (10, 11, 12), S.Named "rebeccapurple", S.Url "grad" ] )
      val () = List.app
        (fn (n, c) => invalid ("rgb " ^ n) (fn () => S.paintToString (S.Rgb c)))
        [("-1", (~1, 0, 0)), ("256", (0, 256, 0)), ("1000", (0, 0, 1000))]
      val () = Harness.check "fill and stroke"
        (S.fill (S.Rgb (1, 2, 3)) = ("fill", "#010203") andalso S.stroke S.NoPaint = ("stroke", "none"))

      val () = Harness.section "Presentation attributes"
      fun pair name (expected, actual : S.attr) =
        Harness.checkString name (expected, #1 actual ^ "=" ^ #2 actual)
      val () = pair "strokeWidth" ("stroke-width=2.5", S.strokeWidth 2.5)
      val () = pair "strokeWidth 0" ("stroke-width=0.0", S.strokeWidth 0.0)
      val () = pair "opacity" ("opacity=0.5", S.opacity 0.5)
      val () = pair "fillOpacity" ("fill-opacity=0.0", S.fillOpacity 0.0)
      val () = pair "strokeOpacity" ("stroke-opacity=1.0", S.strokeOpacity 1.0)
      val () = pair "butt" ("stroke-linecap=butt", S.strokeLinecap S.ButtCap)
      val () = pair "round cap" ("stroke-linecap=round", S.strokeLinecap S.RoundCap)
      val () = pair "square" ("stroke-linecap=square", S.strokeLinecap S.SquareCap)
      val () = pair "miter" ("stroke-linejoin=miter", S.strokeLinejoin S.MiterJoin)
      val () = pair "round join" ("stroke-linejoin=round", S.strokeLinejoin S.RoundJoin)
      val () = pair "bevel" ("stroke-linejoin=bevel", S.strokeLinejoin S.BevelJoin)
      val () = pair "nonzero" ("fill-rule=nonzero", S.fillRule S.NonZero)
      val () = pair "evenodd" ("fill-rule=evenodd", S.fillRule S.EvenOdd)
      val () = pair "anchor start" ("text-anchor=start", S.textAnchor S.AnchorStart)
      val () = pair "anchor middle" ("text-anchor=middle", S.textAnchor S.AnchorMiddle)
      val () = pair "anchor end" ("text-anchor=end", S.textAnchor S.AnchorEnd)
      val () = pair "dashes" ("stroke-dasharray=4.0,1.5,0.0", S.strokeDasharray [4.0, 1.5, 0.0])
      val () = pair "no dashes" ("stroke-dasharray=none", S.strokeDasharray [])
      val () = pair "fontSize" ("font-size=12.5", S.fontSize 12.5)
      val () = pair "fontFamily" ("font-family=Fira Code, monospace", S.fontFamily "Fira Code, monospace")
      val () = pair "id" ("id=a", S.id "a")
      val () = pair "class" ("class=a b", S.class "a b")
      val () = pair "gradientUnits user" ("gradientUnits=userSpaceOnUse", S.gradientUnits S.UserSpaceOnUse)
      val () = pair "gradientUnits box" ("gradientUnits=objectBoundingBox", S.gradientUnits S.ObjectBoundingBox)
      val () = pair "spread pad" ("spreadMethod=pad", S.spreadMethod S.Pad)
      val () = pair "spread reflect" ("spreadMethod=reflect", S.spreadMethod S.Reflect)
      val () = pair "spread repeat" ("spreadMethod=repeat", S.spreadMethod S.Repeat)
      val nan = Real.posInf - Real.posInf
      val () = List.app (fn (n, f) => invalid n f)
        [ ("negative stroke width", fn () => S.strokeWidth ~0.5)
        , ("NaN stroke width", fn () => S.strokeWidth nan)
        , ("infinite stroke width", fn () => S.strokeWidth Real.posInf)
        , ("opacity above 1", fn () => S.opacity 1.01)
        , ("opacity below 0", fn () => S.opacity ~0.01)
        , ("NaN opacity", fn () => S.opacity nan)
        , ("fill opacity above 1", fn () => S.fillOpacity 2.0)
        , ("stroke opacity below 0", fn () => S.strokeOpacity ~1.0)
        , ("negative dash", fn () => S.strokeDasharray [1.0, ~1.0])
        , ("negative font size", fn () => S.fontSize ~1.0) ]
      val () = golden "typed and free-form attributes mix"
        (["<circle cx=\"5.0\" cy=\"5.0\" r=\"4.0\" fill=\"#ff0000\" stroke=\"currentColor\" stroke-width=\"1.5\" data-k=\"v\" opacity=\"0.25\"/>"],
         [S.Circle { cx = 5.0, cy = 5.0, r = 4.0
                   , attrs = [ S.fill (S.Rgb (255, 0, 0)), S.stroke S.CurrentColor
                             , S.strokeWidth 1.5, ("data-k", "v"), S.opacity 0.25 ] }])
      val () = invalid "a typed attribute given twice"
        (fn () => doc [S.Circle { cx = 5.0, cy = 5.0, r = 4.0
                                , attrs = [S.fill S.NoPaint, S.fill S.CurrentColor] }])
    in
      ()
    end

  fun paths () =
    let
      val () = Harness.section "SvgPath.toString"
      val arc = P.ArcTo { rx = 5.0, ry = 2.5, rotation = 30.0, largeArc = true
                        , sweep = false, to = (10.0, ~10.0) }
      val cmds =
        [ P.MoveTo (1.0, 2.0), P.LineTo (3.0, ~4.0), P.HLineTo 5.5, P.VLineTo ~6.0
        , P.CubicTo ((1.0, 2.0), (3.0, 4.0), (5.0, 6.0))
        , P.SmoothCubicTo ((7.0, 8.0), (9.0, 10.0))
        , P.QuadTo ((1.5, 2.5), (3.5, 4.5)), P.SmoothQuadTo (0.0, 0.25), arc, P.Close ]
      val absolute =
        [ "M1.0 2.0", "L3.0 -4.0", "H5.5", "V-6.0", "C1.0 2.0 3.0 4.0 5.0 6.0"
        , "S7.0 8.0 9.0 10.0", "Q1.5 2.5 3.5 4.5", "T0.0 0.25"
        , "A5.0 2.5 30.0 1 0 10.0 -10.0", "Z" ]
      val relative =
        [ "m1.0 2.0", "l3.0 -4.0", "h5.5", "v-6.0", "c1.0 2.0 3.0 4.0 5.0 6.0"
        , "s7.0 8.0 9.0 10.0", "q1.5 2.5 3.5 4.5", "t0.0 0.25"
        , "a5.0 2.5 30.0 1 0 10.0 -10.0", "z" ]
      (* path data has to start with a moveto, so each command follows one *)
      val origin = P.abs (P.MoveTo (0.0, 0.0))
      fun after s = "M0.0 0.0 " ^ s
      val () = Harness.checkStringList "each absolute command"
        (List.map after absolute, List.map (fn c => P.toString [origin, P.abs c]) cmds)
      val () = Harness.checkStringList "each relative command"
        (List.map after relative, List.map (fn c => P.toString [origin, P.rel c]) cmds)
      val () = Harness.checkString "a whole path"
        (String.concatWith " " absolute, P.toString (List.map P.abs cmds))
      val () = Harness.checkString "mixed absolute and relative"
        ("M0.0 0.0 l1.0 1.0 H5.0 z",
         P.toString [ P.abs (P.MoveTo (0.0, 0.0)), P.rel (P.LineTo (1.0, 1.0))
                    , { rel = false, cmd = P.HLineTo 5.0 }, { rel = true, cmd = P.Close } ])
      val () = Harness.checkString "arc flags"
        ("M0.0 0.0 A1.0 1.0 0.0 0 1 2.0 0.0",
         P.toString [origin, P.abs (P.ArcTo { rx = 1.0, ry = 1.0, rotation = 0.0, largeArc = false
                                    , sweep = true, to = (2.0, 0.0) })])
      val () = Harness.checkString "empty" ("", P.toString [])
      val () = Harness.checkString "precision"
        ("M0.33 0.67 L1.0 2.0",
         P.toStringPrec 2 [P.abs (P.MoveTo (1.0 / 3.0, 2.0 / 3.0)), P.abs (P.LineTo (1.0, 1.999))])
      val () = Harness.check "toString is precision 6"
        (P.toString (List.map P.rel cmds) = P.toStringPrec 6 (List.map P.rel cmds))
      val () = invalid "non-finite coordinate"
        (fn () => P.toString [origin, P.abs (P.LineTo (0.0, Real.posInf))])
      val () = invalid "bad precision" (fn () => P.toStringPrec 99 [origin, P.abs P.Close])
      val () = Harness.check "structure alias"
        (Svg.PathData.toString [Svg.PathData.abs (Svg.PathData.MoveTo (1.0, 2.0)), Svg.PathData.abs Svg.PathData.Close]
         = "M1.0 2.0 Z")

      val () = Harness.section "SvgPath shapes"
      val () = Harness.checkString "rect"
        ("M1.0 2.0 H11.0 V7.0 H1.0 Z", P.toString (P.rect { x = 1.0, y = 2.0, width = 10.0, height = 5.0 }))
      val () = Harness.checkString "rounded rect"
        ("M3.0 2.0 H9.0 A2.0 1.0 0.0 0 1 11.0 3.0 V6.0 A2.0 1.0 0.0 0 1 9.0 7.0 H3.0 A2.0 1.0 0.0 0 1 1.0 6.0 V3.0 A2.0 1.0 0.0 0 1 3.0 2.0 Z",
         P.toString (P.roundedRect { x = 1.0, y = 2.0, width = 10.0, height = 5.0, rx = 2.0, ry = 1.0 }))
      val () = Harness.checkString "rounded rect clamps its radii"
        (P.toString (P.roundedRect { x = 0.0, y = 0.0, width = 10.0, height = 4.0, rx = 5.0, ry = 2.0 }),
         P.toString (P.roundedRect { x = 0.0, y = 0.0, width = 10.0, height = 4.0, rx = 50.0, ry = 20.0 }))
      val () = Harness.check "rounded rect with a zero radius is rect"
        (P.toString (P.roundedRect { x = 1.0, y = 2.0, width = 10.0, height = 5.0, rx = 0.0, ry = 3.0 })
         = "M1.0 2.0 H11.0 V7.0 H1.0 Z"
         andalso P.toString (P.roundedRect { x = 1.0, y = 2.0, width = 10.0, height = 5.0, rx = 3.0, ry = ~1.0 })
                 = "M1.0 2.0 H11.0 V7.0 H1.0 Z")
      val () = Harness.checkString "circle"
        ("M15.0 20.0 A5.0 5.0 0.0 1 1 5.0 20.0 A5.0 5.0 0.0 1 1 15.0 20.0 Z",
         P.toString (P.circle { cx = 10.0, cy = 20.0, r = 5.0 }))
      val () = Harness.checkString "ellipse"
        ("M13.0 0.0 A3.0 1.5 0.0 1 1 7.0 0.0 A3.0 1.5 0.0 1 1 13.0 0.0 Z",
         P.toString (P.ellipse { cx = 10.0, cy = 0.0, rx = 3.0, ry = 1.5 }))
      val pts = [(0.0, 0.0), (4.0, 0.0), (2.0, 3.0)]
      val () = Harness.checkString "polyline" ("M0.0 0.0 L4.0 0.0 L2.0 3.0", P.toString (P.polyline pts))
      val () = Harness.checkString "polygon" ("M0.0 0.0 L4.0 0.0 L2.0 3.0 Z", P.toString (P.polygon pts))
      val () = Harness.checkString "one point" ("M1.0 1.0|M1.0 1.0 Z",
         P.toString (P.polyline [(1.0, 1.0)]) ^ "|" ^ P.toString (P.polygon [(1.0, 1.0)]))
      val () = Harness.check "no points" (null (P.polyline []) andalso null (P.polygon []))

      val () = Harness.section "SvgPath.arc"
      fun arcs (s, e) = P.toString (P.arc { cx = 10.0, cy = 10.0, r = 5.0, startDeg = s, endDeg = e })
      val () = Harness.checkString "quarter turn"
        ("M15.0 10.0 A5.0 5.0 0.0 0 1 10.0 15.0", arcs (0.0, 90.0))
      val () = Harness.checkString "quarter turn backwards"
        ("M15.0 10.0 A5.0 5.0 0.0 0 0 10.0 5.0", arcs (0.0, ~90.0))
      val () = Harness.checkString "half turn" ("M15.0 10.0 A5.0 5.0 0.0 0 1 5.0 10.0", arcs (0.0, 180.0))
      val () = Harness.checkString "three quarters is a large arc"
        ("M10.0 15.0 A5.0 5.0 0.0 1 1 15.0 10.0", arcs (90.0, 360.0))
      val () = Harness.checkString "large arc backwards"
        ("M15.0 10.0 A5.0 5.0 0.0 1 0 10.0 15.0", arcs (0.0, ~270.0))
      val () = Harness.checkString "60 degrees"
        ("M15.0 10.0 A5.0 5.0 0.0 0 1 12.5 14.330127", arcs (0.0, 60.0))
      val () = Harness.checkString "whole circle is two arcs"
        ("M15.0 10.0 A5.0 5.0 0.0 0 1 5.0 10.0 A5.0 5.0 0.0 0 1 15.0 10.0", arcs (0.0, 360.0))
      val () = Harness.checkString "more than a whole circle, backwards"
        ("M10.0 15.0 A5.0 5.0 0.0 0 0 10.0 5.0 A5.0 5.0 0.0 0 0 10.0 15.0", arcs (90.0, ~400.0))
      val () = Harness.checkString "equal angles" ("M10.0 5.0", arcs (270.0, 270.0))
      val () = golden "a path element from segments"
        (["<path d=\"M0.0 0.0 L4.0 0.0 L2.0 3.0 Z\" fill=\"none\"/>"],
         [S.path { d = P.toString (P.polygon pts), attrs = [S.fill S.NoPaint] }])
    in
      ()
    end

  fun gradients () =
    let
      val () = Harness.section "Gradients"
      val stops =
        [ { offset = 0.0, color = S.Rgb (255, 0, 0), opacity = 1.0 }
        , { offset = 0.5, color = S.Named "gold", opacity = 0.25 }
        , { offset = 1.0, color = S.CurrentColor, opacity = 0.0 } ]
      val stopLines =
        [ "  <stop offset=\"0.0\" stop-color=\"#ff0000\" stop-opacity=\"1.0\"/>"
        , "  <stop offset=\"0.5\" stop-color=\"gold\" stop-opacity=\"0.25\"/>"
        , "  <stop offset=\"1.0\" stop-color=\"currentColor\" stop-opacity=\"0.0\"/>" ]
      val () = golden "linear gradient"
        (["<linearGradient id=\"sky\" x1=\"0.0\" y1=\"0.0\" x2=\"0.0\" y2=\"1.0\" gradientUnits=\"objectBoundingBox\" spreadMethod=\"reflect\">"]
         @ stopLines @ ["</linearGradient>"],
         [S.linearGradient { id = "sky", x1 = 0.0, y1 = 0.0, x2 = 0.0, y2 = 1.0, stops = stops
                           , attrs = [S.gradientUnits S.ObjectBoundingBox, S.spreadMethod S.Reflect] }])
      val () = golden "radial gradient"
        (["<radialGradient id=\"sun\" cx=\"0.5\" cy=\"0.5\" r=\"0.75\">"] @ stopLines @ ["</radialGradient>"],
         [S.radialGradient { id = "sun", cx = 0.5, cy = 0.5, r = 0.75, stops = stops, attrs = [] }])
      val () = golden "gradient without stops"
        (["<radialGradient id=\"e\" cx=\"0.0\" cy=\"0.0\" r=\"1.0\"/>"],
         [S.radialGradient { id = "e", cx = 0.0, cy = 0.0, r = 1.0, stops = [], attrs = [] }])
      fun lin stop = fn () =>
        S.linearGradient { id = "a", x1 = 0.0, y1 = 0.0, x2 = 1.0, y2 = 0.0, stops = [stop], attrs = [] }
      val () = invalid "stop offset above 1" (lin { offset = 1.5, color = S.NoPaint, opacity = 1.0 })
      val () = invalid "stop offset below 0" (lin { offset = ~0.5, color = S.NoPaint, opacity = 1.0 })
      val () = invalid "stop opacity above 1" (lin { offset = 0.5, color = S.NoPaint, opacity = 1.5 })
      val () = invalid "stop colour out of range" (lin { offset = 0.5, color = S.Rgb (0, 0, 300), opacity = 1.0 })
      val () = invalid "gradient repeats its id"
        (fn () => doc [S.linearGradient { id = "a", x1 = 0.0, y1 = 0.0, x2 = 1.0, y2 = 0.0
                                        , stops = [], attrs = [S.id "b"] }])

      val () = Harness.section "check"
      val grad = S.linearGradient { id = "g", x1 = 0.0, y1 = 0.0, x2 = 1.0, y2 = 0.0, stops = stops, attrs = [] }
      fun circ attrs = S.Circle { cx = 0.0, cy = 0.0, r = 1.0, attrs = attrs }
      val () = Harness.checkStringList "a clean drawing"
        ([], S.check [ S.defs [grad, S.symbol [S.id "dot"] [circ []]]
                     , circ [S.fill (S.Url "g"), S.id "c"]
                     , S.use { href = "#dot", x = 0.0, y = 0.0, attrs = [] }
                     , S.link { href = "https://example.org/#frag", attrs = [] } [] ])
      val () = Harness.checkStringList "nothing to check" ([], S.check [])
      val () = Harness.checkStringList "duplicate ids, each reported once"
        ( ["duplicate id: a", "duplicate id: b"]
        , S.check [ circ [S.id "a"], S.Group [circ [S.id "a"], circ [S.id "b"]]
                  , S.group [S.id "a"] [circ [S.id "b"], circ [S.id "c"]] ] )
      val () = Harness.checkStringList "unresolved references in document order"
        ( [ "unresolved reference: #nope", "unresolved reference: #gone"
          , "unresolved reference: #clip", "unresolved reference: #m" ]
        , S.check [ circ [S.fill (S.Url "nope")]
                  , S.use { href = "#gone", x = 0.0, y = 0.0, attrs = [] }
                  , S.Rect { x = 0.0, y = 0.0, width = 1.0, height = 1.0
                           , attrs = [("clip-path", "url(#clip)"), S.stroke (S.Url "nope")] }
                  , S.Node { tag = "use", attrs = [("xlink:href", "#m")], children = [] } ] )
      val () = Harness.checkStringList "references inside longer values"
        ( ["unresolved reference: #a", "unresolved reference: #b", "unresolved reference: #c"]
        , S.check [ circ [("style", "fill: url(#a); stroke: url('#b'); mask: url(\"#c\")")]
                  , circ [("filter", "url(other.svg#x)"), ("data-x", "url(")] ] )
      val () = Harness.checkStringList "an id later in the document resolves an earlier reference"
        ([], S.check [circ [S.fill (S.Url "late")], S.defs [S.pattern [S.id "late"] []]])
      val () = Harness.checkStringList "duplicates are listed before references"
        ( ["duplicate id: a", "unresolved reference: #z"]
        , S.check [circ [S.stroke (S.Url "z"), S.id "a"], S.Text { x = 0.0, y = 0.0, text = "", attrs = [S.id "a"] }] )
      val () = Harness.checkStringList "ids are found on every typed constructor"
        ([], S.check [ S.Rect { x = 0.0, y = 0.0, width = 1.0, height = 1.0, attrs = [S.id "r"] }
                     , S.Line { x1 = 0.0, y1 = 0.0, x2 = 1.0, y2 = 1.0, attrs = [S.id "l"] }
                     , S.Text { x = 0.0, y = 0.0, text = "", attrs = [S.id "t"] }
                     , circ [("a", "url(#r) url(#l) url(#t)")] ])
      val () = Harness.checkStringList "raw content is not looked at"
        (["unresolved reference: #raw"], S.check [S.Raw "<g id=\"raw\"/>", circ [S.fill (S.Url "raw")]])
    in
      ()
    end

  fun properties () =
    let
      val () = Harness.section "The scanner itself"
      fun ok name s = Harness.check name (not (isSome (wellFormed s)))
      fun bad name s = Harness.check name (isSome (wellFormed s))
      val () = ok "a small document" "<a x=\"1\" y=\"&lt;&#10;\">t &amp; u<b/><!-- c --><![CDATA[<>&]]></a>"
      val () = ok "a declaration" "<?xml version=\"1.0\"?>\n<a/>"
      val () = bad "mismatched tags" "<a><b></a></b>"
      val () = bad "unclosed" "<a><b></b>"
      val () = bad "two roots" "<a/><b/>"
      val () = bad "no root" "  "
      val () = bad "repeated attribute" "<a x=\"1\" x=\"2\"/>"
      val () = bad "unknown entity" "<a>&nbsp;</a>"
      val () = bad "bare ampersand" "<a>b & c</a>"
      val () = bad "raw < in a value" "<a x=\"<\"/>"
      val () = bad "raw newline in a value" "<a x=\"\n\"/>"
      val () = bad "control byte" "<a>\001</a>"
      val () = bad "raw CR" "<a>\r</a>"
      val () = bad "bad name" "<1a/>"
      val () = bad "comment with --" "<a><!-- a -- b --></a>"
      val () = bad "text outside the root" "<a/>b"

      val () = Harness.section "Generated trees"
      val () = seed := 0w20240607
      val oldTrees =
        genList (200, fn () => genList (next 5, fn () => genOld plainChar 0))
      val rendered = List.map (fn els => (els, doc els)) oldTrees
      val () = Harness.checkInt "200 trees of the original constructors are well formed"
        (200, length (List.filter (fn (_, s) => not (isSome (wellFormed s))) rendered))
      val () = Harness.check "line count is 2 + elements + non-empty groups"
        (List.all
           (fn (els, s) =>
              let val (e, g) = count els
              in length (String.fields (fn c => c = #"\n") s) = 2 + e + g end)
           rendered)
      val () = Harness.check "every line is indented twice its depth"
        (List.all (fn (_, s) => indentsOk 2 s) rendered)
      val d = S.defaults (10, 10)
      fun withIndent i : S.options =
        { width = #width d, height = #height d, viewBox = #viewBox d
        , preserveAspectRatio = NONE, xmlDecl = false, indent = i
        , precision = 6, rootAttrs = [] }
      val () = Harness.check "indent 3 indents three columns per level"
        (List.all (fn els => indentsOk 3 (S.toStringWith (withIndent (SOME 3)) els)) oldTrees)
      val () = Harness.check "single-line output is the indented output without its line breaks"
        (List.all (fn (els, s) => S.toStringWith (withIndent NONE) els = unindent s) rendered)
      val () = Harness.check "the generator reaches nested groups"
        (List.exists (fn (els, _) => #2 (count els) >= 3) rendered)

      val () = seed := 0w8675309
      val anyTrees = genList (200, fn () => genList (next 5, fn () => genAny 0))
      fun failures render =
        List.mapPartial (fn els => wellFormed (render els)) anyTrees
      val () = Harness.checkStringList "200 trees of every constructor are well formed"
        ([], failures doc)
      val () = Harness.checkStringList "and on a single line"
        ([], failures (S.toStringWith (withIndent NONE)))
      val () = Harness.checkStringList "and with a declaration"
        ([], failures (S.toStringWith
                         { width = S.Mm 10.0, height = S.Percent 50.0, viewBox = NONE
                         , preserveAspectRatio = SOME "none", xmlDecl = true
                         , indent = SOME 1, precision = 2, rootAttrs = [("class", "a<b")] }))
      val () = Harness.check "streamed pieces equal the string"
        (List.all
           (fn els =>
              let val acc = ref []
              in S.output (fn s => acc := s :: !acc) d els;
                 String.concat (List.rev (!acc)) = S.toStringWith d els
              end)
           anyTrees)
      val () = Harness.check "check accepts every generated tree without raising"
        (List.all (fn els => (ignore (S.check els); true)) anyTrees)
    in
      ()
    end

  (* ---- regression tests for the review of this feature round ---- *)

  (* `check` as first written, with list scans: the reference the sorted
     version must agree with, in content and in order. *)
  fun slowCheck els =
    let
      fun member (x : string) xs = List.exists (fn y => y = x) xs
      fun attrsOf el =
        case el of
            S.Rect { attrs, ... } => attrs
          | S.Circle { attrs, ... } => attrs
          | S.Line { attrs, ... } => attrs
          | S.Text { attrs, ... } => attrs
          | S.Node { attrs, ... } => attrs
          | _ => []
      fun childrenOf (S.Group els) = els
        | childrenOf (S.Node { children, ... }) = children
        | childrenOf _ = []
      fun walk (el, acc) = List.foldl walk (List.revAppend (attrsOf el, acc)) (childrenOf el)
      val attrs = List.rev (List.foldl walk [] els)
      val ids = List.mapPartial (fn (n, v) => if n = "id" then SOME v else NONE) attrs
      fun dups ([], _, out) = List.rev out
        | dups (i :: rest, seen, out) =
            if member i seen andalso not (member i out) then dups (rest, seen, i :: out)
            else dups (rest, i :: seen, out)
      (* only the two reference forms the generator below writes *)
      fun refsOf (n, v) =
        if n = "href" andalso String.isPrefix "#" v then [String.extract (v, 1, NONE)]
        else if String.isPrefix "url(#" v then [String.substring (v, 5, size v - 6)]
        else []
      fun missing ([], out) = List.rev out
        | missing (r :: rest, out) =
            if member r ids orelse member r out then missing (rest, out)
            else missing (rest, r :: out)
    in
      List.map (fn i => "duplicate id: " ^ i) (dups (ids, [], []))
      @ List.map (fn r => "unresolved reference: #" ^ r)
          (missing (List.concat (List.map refsOf attrs), []))
    end

  (* a tree whose ids and references are drawn from a pool of [pool] names *)
  fun genRefs pool depth =
    let
      fun name () = "n" ^ Int.toString (next pool)
      val attrs =
        (if next 2 = 0 then [("id", name ())] else [])
        @ (if next 3 = 0 then [("fill", "url(#" ^ name () ^ ")")] else [])
        @ (if next 3 = 0 then [("href", "#" ^ name ())] else [])
    in
      if depth < 3 andalso next 3 = 0 then
        S.Node { tag = "g", attrs = attrs
               , children = genList (next 4, fn () => genRefs pool (depth + 1)) }
      else if next 5 = 0 then S.Group (genList (next 3, fn () => genRefs pool (depth + 1)))
      else S.Circle { cx = 0.0, cy = 0.0, r = 1.0, attrs = attrs }
    end

  fun review () =
    let
      fun opts (indent, precision) : S.options =
        { width = S.User 10.0, height = S.User 10.0, viewBox = SOME (0.0, 0.0, 10.0, 10.0)
        , preserveAspectRatio = NONE, xmlDecl = false, indent = indent
        , precision = precision, rootAttrs = [] }

      (* S1 *)
      val () = Harness.section "Review S1: blank lines in textLines"
      fun tl ls = S.textLines { x = 5.0, y = 10.0, lineHeight = 20.0, attrs = [] } ls
      fun t s = "<text x=\"5.0\" y=\"10.0\">" ^ s ^ "</text>"
      fun sp (dy, s) = "<tspan x=\"5.0\" dy=\"" ^ dy ^ "\">" ^ s ^ "</tspan>"
      val () = golden "a blank line moves the next line down twice"
        ([t (sp ("0.0", "a") ^ sp ("40.0", "b"))], [tl ["a", "", "b"]])
      val () = golden "two blank lines"
        ([t (sp ("0.0", "a") ^ sp ("60.0", "b") ^ sp ("20.0", "c"))], [tl ["a", "", "", "b", "c"]])
      val () = golden "a blank first line"
        ([t (sp ("20.0", "a") ^ sp ("20.0", "b"))], [tl ["", "a", "b"]])
      val () = golden "blank lines at the end write nothing"
        ([t (sp ("0.0", "a"))], [tl ["a", "", ""]])
      val () = golden "only blank lines" (["<text x=\"5.0\" y=\"10.0\"/>"], [tl ["", ""]])
      val () = golden "a line of spaces is text"
        ([t (sp ("0.0", "a") ^ sp ("20.0", " ") ^ sp ("20.0", "b"))], [tl ["a", " ", "b"]])
      val () = golden "a fractional line height is multiplied"
        (["<text x=\"0.0\" y=\"0.0\"><tspan x=\"0.0\" dy=\"0.0\">a</tspan><tspan x=\"0.0\" dy=\"43.5\">b</tspan></text>"],
         [S.textLines { x = 0.0, y = 0.0, lineHeight = 14.5, attrs = [] } ["a", "", "", "b"]])
      val () = Harness.check "no tspan is ever empty"
        (not (String.isSubstring "></tspan>" (doc [tl ["", "a", "", "", "b", ""]])))

      (* S2 *)
      val () = Harness.section "Review S2: arcs of almost a full turn"
      fun arcOf (r, s, e) = P.arc { cx = 0.0, cy = 0.0, r = r, startDeg = s, endDeg = e }
      val () = Harness.checkString "one ulp short of a full turn backwards"
        ("M-9.999254 -0.12217 A10.0 10.0 0.0 0 0 9.999254 0.12217 A10.0 10.0 0.0 0 0 -9.999254 -0.12217",
         P.toString (arcOf (10.0, ~179.3, ~179.3 - 360.0)))
      val () = Harness.check "that difference really is below 360"
        (Real.abs ((~179.3 - 360.0) - ~179.3) < 360.0)
      val () = Harness.checkString "359.9999999 degrees"
        ("M10.0 0.0 A10.0 10.0 0.0 0 1 -10.0 0.0 A10.0 10.0 0.0 0 1 10.0 0.0",
         P.toString (arcOf (10.0, 0.0, 359.9999999)))
      val () = Harness.checkString "300 degrees is two arcs of 150"
        ("M10.0 0.0 A10.0 10.0 0.0 0 1 -8.660254 5.0 A10.0 10.0 0.0 0 1 5.0 -8.660254",
         P.toString (arcOf (10.0, 0.0, 300.0)))
      val () = Harness.checkString "300 degrees backwards"
        ("M10.0 0.0 A10.0 10.0 0.0 0 0 -8.660254 -5.0 A10.0 10.0 0.0 0 0 5.0 8.660254",
         P.toString (arcOf (10.0, 0.0, ~300.0)))
      val () = Harness.checkInt "270 degrees is still one arc" (2, length (arcOf (10.0, 0.0, 270.0)))
      val () = Harness.checkInt "just over 270 is two" (3, length (arcOf (10.0, 0.0, 270.5)))
      (* no ArcTo may end on the digits of the point before it *)
      fun draws prec segs =
        let
          val num = S.fmtRealPrec prec
          fun show (x, y) = num x ^ " " ^ num y
          fun go (_, []) = true
            | go (_, { cmd = P.MoveTo p, ... } :: rest) = go (show p, rest)
            | go (at, { cmd = P.ArcTo { to, ... }, ... } :: rest) =
                show to <> at andalso go (show to, rest)
            | go (at, _ :: rest) = go (at, rest)
        in
          go ("", segs : P.seg list)
        end
      val deltas =
        [ 1.0, 90.0, 179.0, 180.0, 181.0, 269.0, 270.0, 271.0, 300.0, 350.0, 359.0
        , 359.9, 359.999, 359.99999, 359.9999999, 359.999999999, 359.99999999999994
        , 360.0, 360.00000000000006, 361.0, 720.0, 1000.0 ]
      val starts = [0.0, 0.1, 33.3, 90.0, 123.456, ~179.3, 270.0, 359.9, 1234.5]
      fun allDraw prec =
        List.all
          (fn s =>
             List.all
               (fn d => draws prec (arcOf (10.0, s, s + d)) andalso draws prec (arcOf (10.0, s, s - d)))
               deltas)
          starts
      val () = Harness.check "every arc draws at six digits" (allDraw 6)
      val () = Harness.check "every arc draws at two digits" (allDraw 2)
      val () = Harness.check "every arc draws at twelve digits" (allDraw 12)
      (* every ArcTo written spans at most half a turn unless it says largeArc,
         and the pieces of a split arc meet the circle *)
      fun onCircle segs =
        List.all
          (fn { cmd = P.MoveTo (x, y), ... } => near (x * x + y * y, 100.0)
            | { cmd = P.ArcTo { to = (x, y), rx, ry, ... }, ... } =>
                near (x * x + y * y, 100.0) andalso near (rx, 10.0) andalso near (ry, 10.0)
            | _ => false)
          (segs : P.seg list)
      val () = Harness.check "all points lie on the circle"
        (List.all (fn s => List.all (fn d => onCircle (arcOf (10.0, s, s + d))) deltas) starts)
      val () = Harness.check "the half-way point of a whole circle is the antipode, at any angle"
        (case P.arc { cx = 3.0, cy = 4.0, r = 10.0, startDeg = 1E15, endDeg = 1E15 + 720.0 } of
             [ { cmd = P.MoveTo (x0, y0), ... }, { cmd = P.ArcTo { to = (x1, y1), ... }, ... }
             , { cmd = P.ArcTo { to = (x2, y2), ... }, ... } ] =>
               near (x0 + x1, 6.0) andalso near (y0 + y1, 8.0)
               andalso near (x2, x0) andalso near (y2, y0)
           | _ => false)

      (* S3 *)
      val () = Harness.section "Review S3: path data the grammar rejects"
      fun arcTo (rx, ry) =
        P.ArcTo { rx = rx, ry = ry, rotation = 0.0, largeArc = false, sweep = true, to = (1.0, 1.0) }
      val m0 = P.abs (P.MoveTo (0.0, 0.0))
      val () = invalid "negative rx" (fn () => P.toString [m0, P.abs (arcTo (~1.0, 2.0))])
      val () = invalid "negative ry" (fn () => P.toString [m0, P.rel (arcTo (1.0, ~2.0))])
      val () = invalid "a tiny negative radius" (fn () => P.toString [m0, P.abs (arcTo (~1E~9, 2.0))])
      val () = invalid "negative radius at another precision"
        (fn () => P.toStringPrec 2 [m0, P.abs (arcTo (~1.0, 2.0))])
      val () = Harness.checkString "zero radii are allowed"
        ("M0.0 0.0 A0.0 0.0 0.0 0 1 1.0 1.0", P.toString [m0, P.abs (arcTo (0.0, 0.0))])
      val () = invalid "arc with a negative radius"
        (fn () => P.arc { cx = 0.0, cy = 0.0, r = ~10.0, startDeg = 0.0, endDeg = 90.0 })
      val () = invalid "circle with a negative radius"
        (fn () => P.toString (P.circle { cx = 0.0, cy = 0.0, r = ~1.0 }))
      val () = invalid "ellipse with a negative radius"
        (fn () => P.toString (P.ellipse { cx = 0.0, cy = 0.0, rx = 1.0, ry = ~1.0 }))
      val () = invalid "starts with LineTo" (fn () => P.toString [P.abs (P.LineTo (1.0, 2.0)), m0])
      val () = invalid "starts with Close" (fn () => P.toString [P.abs P.Close])
      val () = invalid "starts with ArcTo" (fn () => P.toString [P.abs (arcTo (1.0, 1.0))])
      val () = invalid "starts with a relative LineTo" (fn () => P.toStringPrec 3 [P.rel (P.LineTo (1.0, 2.0))])
      val () = Harness.checkString "a relative MoveTo may start"
        ("m1.0 2.0 l3.0 4.0", P.toString [P.rel (P.MoveTo (1.0, 2.0)), P.rel (P.LineTo (3.0, 4.0))])
      val () = Harness.checkString "a command may follow Close"
        ("M0.0 0.0 Z L1.0 1.0", P.toString [m0, P.abs P.Close, P.abs (P.LineTo (1.0, 1.0))])
      val () = Harness.checkString "the empty list is still empty" ("", P.toStringPrec 3 [])

      (* S4 *)
      val () = Harness.section "Review S4: strings that are not UTF-8"
      val valid =
        [ "", "plain", "\t\n\r", "\194\128", "\223\191", "\224\160\128", "\225\128\128"
        , "\236\191\191", "\237\159\191", "\238\128\128", "\239\191\189", "\239\187\191"
        , "\240\144\128\128", "\243\191\191\191", "\244\143\191\191", "\226\130\172 \240\159\152\128"
        , "\239\191\188", "\239\183\144", "\127", "\194\133" ]
      val invalidStrings =
        [ "\255", "\254", "\128", "\191", "a\128", "\192\128", "\193\191", "\194", "\194A"
        , "\194\192", "\224\128\128", "\224\159\191", "\226\130", "\226\130A", "\226A\172"
        , "\237\160\128", "\237\191\191", "\239\191\190", "\239\191\191"
        , "\240\128\128\128", "\240\143\191\191", "\240\144\128", "\244\144\128\128"
        , "\245\128\128\128", "\248\136\128\128\128", "ok\226\130\172\255" ]
      val () = Harness.checkInt "valid strings"
        (length valid, length (List.filter S.validString valid))
      val () = Harness.checkInt "invalid strings"
        (0, length (List.filter S.validString invalidStrings))
      val () = Harness.check "every single byte above 127 is invalid alone"
        (List.all (fn c => not (S.validString (String.str (Char.chr c))))
           (List.tabulate (128, fn i => i + 128)))
      val () = Harness.check "every ASCII byte is valid"
        (List.all (fn c => S.validString (String.str (Char.chr c))) (List.tabulate (128, fn i => i)))
      val () = Harness.checkStringList "checkStrings names each place, in document order"
        ( [ "attribute fill of rect: invalid UTF-8 at byte 0"
          , "attribute a of circle: invalid UTF-8 at byte 1"
          , "attribute b of line: U+FFFE at byte 2"
          , "path data: invalid UTF-8 at byte 3"
          , "attribute c of text: U+FFFF at byte 0"
          , "text: invalid UTF-8 at byte 0"
          , "attribute d of my-el: invalid UTF-8 at byte 0"
          , "character data: invalid UTF-8 at byte 2"
          , "CDATA section: invalid UTF-8 at byte 0"
          , "comment: invalid UTF-8 at byte 0"
          , "raw content: invalid UTF-8 at byte 5" ]
        , S.checkStrings
            [ S.Rect { x = 0.0, y = 0.0, width = 1.0, height = 1.0
                     , attrs = [("fill", "\255"), ("stroke", "\226\130\172")] }
            , S.Group
                [ S.Circle { cx = 0.0, cy = 0.0, r = 1.0, attrs = [("a", "x\192\128")] }
                , S.Line { x1 = 0.0, y1 = 0.0, x2 = 1.0, y2 = 1.0, attrs = [("b", "ab\239\191\190")] } ]
            , S.Path "M0 \237\160\128"
            , S.Text { x = 0.0, y = 0.0, text = "\226\130", attrs = [("c", "\239\191\191")] }
            , S.Node { tag = "my-el", attrs = [("d", "\128")]
                     , children = [S.Chars "ok\254", S.CData "\193\191", S.Comment "\245"] }
            , S.Raw "<a/>\n\255" ] )
      val () = Harness.checkStringList "one line per string, for its first bad byte"
        (["text: invalid UTF-8 at byte 1"],
         S.checkStrings [S.Text { x = 0.0, y = 0.0, text = "a\255\255\239\191\190", attrs = [] }])
      val () = Harness.checkStringList "a clean tree" ([],
         S.checkStrings [ S.title "caf\195\169 \226\130\172 \240\159\152\128"
                        , S.Text { x = 0.0, y = 0.0, text = "\239\187\191", attrs = [("a", "\194\133")] }
                        , S.Path "M0 0", S.Group [], S.Comment "c", S.Raw "" ])
      val () = Harness.checkStringList "nothing to check" ([], S.checkStrings [])
      val () = Harness.checkStringList "helpers are checked through Node"
        ( ["character data: invalid UTF-8 at byte 0", "attribute href of use: invalid UTF-8 at byte 1"]
        , S.checkStrings [S.title "\255", S.use { href = "#\255", x = 0.0, y = 0.0, attrs = [] }] )
      val () = golden "toString still writes such bytes as given"
        (["<text x=\"0.0\" y=\"0.0\" a=\"\255\">\192\128\239\191\190</text>", "<path d=\"\237\160\128\"/>"],
         [ S.Text { x = 0.0, y = 0.0, text = "\192\128\239\191\190", attrs = [("a", "\255")] }
         , S.Path "\237\160\128" ])
      val () = Harness.checkString "and so do the escaping functions"
        ("\255&amp;|\255&quot;", S.escapeText "\255&" ^ "|" ^ S.escapeAttr "\255\"")
      val () = seed := 0w424242
      val asciiTrees = genList (100, fn () => genList (next 5, fn () => genOld plainChar 0))
      val () = Harness.check "generated ASCII trees have no bad strings"
        (List.all (fn els => null (S.checkStrings els)) asciiTrees)
      val byteTrees = genList (100, fn () => genList (1 + next 5, fn () => genAny 0))
      (* the generator's strings are random bytes: a tree is clean exactly
         when its rendering is valid as a whole (the markup is ASCII) *)
      val () = Harness.check "checkStrings is empty exactly when the document is valid UTF-8"
        (List.all (fn els => null (S.checkStrings els) = S.validString (doc els)) byteTrees)
      val () = Harness.check "and both cases occur"
        (List.exists (fn els => null (S.checkStrings els)) byteTrees
         andalso List.exists (fn els => not (null (S.checkStrings els))) byteTrees)

      (* S5 *)
      val () = Harness.section "Review S5: check on large documents"
      val () = seed := 0w5150
      val refTrees =
        genList (300, fn () => let val pool = 1 + next 12 in genList (next 8, fn () => genRefs pool 0) end)
      val () = Harness.check "the sorted check agrees with the list-scanning one on 300 trees"
        (List.all (fn els => S.check els = slowCheck els) refTrees)
      val () = Harness.check "those trees have duplicates and unresolved references"
        (List.exists (fn els => List.exists (String.isPrefix "dup") (S.check els)) refTrees
         andalso List.exists (fn els => List.exists (String.isPrefix "unres") (S.check els)) refTrees)
      val () = Harness.checkStringList "order is by second use and by first reference"
        ( [ "duplicate id: b", "duplicate id: a", "unresolved reference: #z", "unresolved reference: #y" ]
        , S.check (List.map (fn a => S.Circle { cx = 0.0, cy = 0.0, r = 1.0, attrs = [a] })
                     [ ("id", "a"), ("id", "b"), ("href", "#z"), ("id", "b"), ("href", "#y")
                     , ("id", "a"), ("href", "#z"), ("id", "b"), ("href", "#a") ]) )
      val n = 100000
      fun big i =
        S.Rect { x = 0.0, y = 0.0, width = 1.0, height = 1.0
               , attrs = [ ("id", "r" ^ Int.toString (if i = n - 1 then 7 else i))
                         , ("href", "#u" ^ Int.toString i)
                         , ("fill", "url(#r" ^ Int.toString (n - 2 - (i mod (n - 1))) ^ ")") ] }
      val bigDoc = List.tabulate (n, big)
      val timer = Timer.startCPUTimer ()
      val problems = S.check bigDoc
      val { usr, sys } = Timer.checkCPUTimer timer
      val () = Harness.checkInt "100,000 ids and 100,000 dangling references: problems found"
        (n + 1, length problems)
      val () = Harness.checkStringList "the first and the last of them"
        ( ["duplicate id: r7", "unresolved reference: #u0", "unresolved reference: #u" ^ Int.toString (n - 1)]
        , [hd problems, List.nth (problems, 1), List.last problems] )
      (* Measured at about 0.2 s; the list-scanning version needed minutes.
         The bound is loose because test machines are shared. *)
      val () = Harness.check "in well under 20 seconds of processor time"
        (Time.< (Time.+ (usr, sys), Time.fromSeconds 20))
      val deep =
        let fun nest (0, el) = el
              | nest (k, el) = nest (k - 1, S.Node { tag = "g", attrs = [("id", "d")], children = [el] })
        in nest (20000, S.Group []) end
      val () = Harness.checkStringList "20,000 nested elements with one id"
        (["duplicate id: d"], S.check [deep])

      (* notes *)
      val () = Harness.section "Review notes"
      val () = golden "a carriage return in a comment is written as it is"
        (["<!--a\rb\r\nc-->"], [S.Comment "a\rb\r\nc"])
      val () = Harness.checkString "a carriage return elsewhere is a reference or leaves the section"
        ("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10\" height=\"10\" viewBox=\"0 0 10 10\">"
         ^ "<a b=\"&#13;\">&#13;<![CDATA[]]>&#13;<![CDATA[]]></a></svg>",
         S.toStringWith (opts (NONE, 6))
           [S.Node { tag = "a", attrs = [("b", "\r")], children = [S.Chars "\r", S.CData "\r"] }])

      val huge = ref (case Int.maxInt of SOME m => m | NONE => 1073741823)
      val () = invalid "an indent of Int.maxInt" (fn () => S.toStringWith (opts (SOME (!huge), 6)) [])
      val () = invalid "an indent of Int.maxInt with elements"
        (fn () => S.toStringWith (opts (SOME (!huge), 6)) [S.Group [S.Group [rect1]]])
      val () = invalid "an indent of 1025" (fn () => S.toStringWith (opts (SOME 1025, 6)) [rect1])
      val () = Harness.check "nothing is written for a bad indent"
        (let val wrote = ref false
         in (S.output (fn _ => wrote := true) (opts (SOME (!huge), 6)) [rect1]; false)
            handle S.Invalid _ => not (!wrote)
         end)
      val () = Harness.checkInt "an indent of 1024 is the widest"
        (1024, leadingSpaces (List.nth (String.fields (fn c => c = #"\n")
                                          (S.toStringWith (opts (SOME 1024, 6)) [rect1]), 1)))

      val () = invalid "toMatrix of skewX 90" (fn () => T.toMatrix [T.SkewX 90.0])
      val () = invalid "toMatrix of skewY 270" (fn () => T.toMatrix [T.SkewY 270.0])
      val () = invalid "toMatrix of skewX -90" (fn () => T.toMatrix [T.Translate (1.0, 1.0), T.SkewX ~90.0])
      val () = invalid "toMatrix of skewY 450" (fn () => T.toMatrix [T.SkewY 450.0])
      val () = invalid "apply of skewX 90" (fn () => T.apply [T.SkewX 90.0] (1.0, 1.0))
      val () = Harness.checkString "toString still writes skewX 90"
        ("skewX(90.0) skewY(270.0)", T.toString [T.SkewX 90.0, T.SkewY 270.0])
      val () = Harness.check "skews by 0, 180 and 360 are the identity"
        (List.all (fn a => sameM (T.toMatrix [T.SkewX a, T.SkewY a], T.identity)) [0.0, 180.0, 360.0, ~180.0])
      val () = Harness.check "a skew next to 90 has a finite matrix"
        (let val (a, b, c, d, e, f) = T.toMatrix [T.SkewX 89.999]
         in List.all Real.isFinite [a, b, c, d, e, f] andalso c > 57000.0 end)
      val () = Harness.check "no inverse when the determinant underflows or overflows"
        (not (isSome (T.invert (1E~200, 0.0, 0.0, 1E~200, 0.0, 0.0)))
         andalso not (isSome (T.invert (1E200, 0.0, 0.0, 1E200, 0.0, 0.0))))

      val third = 1.0 / 3.0
      val shapes =
        [ S.Rect { x = third, y = 2.0 * third, width = 0.123456789012, height = 1.0, attrs = [] }
        , S.Circle { cx = third, cy = ~third, r = 0.0000001, attrs = [] }
        , S.Line { x1 = third, y1 = 0.5, x2 = 1234.000000001, y2 = 2.0, attrs = [] }
        , S.Text { x = third, y = 0.1234567891, text = "t", attrs = [] } ]
      val () = Harness.checkString "body numbers at precision 9"
        (lines [ header10
               , "  <rect x=\"0.333333333\" y=\"0.666666667\" width=\"0.123456789\" height=\"1.0\"/>"
               , "  <circle cx=\"0.333333333\" cy=\"-0.333333333\" r=\"0.0000001\"/>"
               , "  <line x1=\"0.333333333\" y1=\"0.5\" x2=\"1234.000000001\" y2=\"2.0\"/>"
               , "  <text x=\"0.333333333\" y=\"0.123456789\">t</text>"
               , "</svg>" ],
         S.toStringWith (opts (SOME 2, 9)) shapes)
      val () = Harness.checkString "body numbers at precision 12"
        (lines [ header10
               , "  <rect x=\"0.333333333333\" y=\"0.666666666667\" width=\"0.123456789012\" height=\"1.0\"/>"
               , "  <circle cx=\"0.333333333333\" cy=\"-0.333333333333\" r=\"0.0000001\"/>"
               , "  <line x1=\"0.333333333333\" y1=\"0.5\" x2=\"1234.000000001\" y2=\"2.0\"/>"
               , "  <text x=\"0.333333333333\" y=\"0.1234567891\">t</text>"
               , "</svg>" ],
         S.toStringWith (opts (SOME 2, 12)) shapes)
      val () = Harness.checkString "and the same shapes at the default 6"
        (lines [ header10
               , "  <rect x=\"0.333333\" y=\"0.666667\" width=\"0.123457\" height=\"1.0\"/>"
               , "  <circle cx=\"0.333333\" cy=\"-0.333333\" r=\"0.0\"/>"
               , "  <line x1=\"0.333333\" y1=\"0.5\" x2=\"1234.0\" y2=\"2.0\"/>"
               , "  <text x=\"0.333333\" y=\"0.123457\">t</text>"
               , "</svg>" ],
         S.toStringWith (opts (SOME 2, 6)) shapes)
      val () = Harness.checkString "header numbers at precision 0 round half to even"
        ("<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"0px\" height=\"2\" viewBox=\"0 2 2 4\"></svg>",
         S.toStringWith
           { width = S.Px 0.4, height = S.User 2.5, viewBox = SOME (0.5, 1.5, 2.5, 3.5)
           , preserveAspectRatio = NONE, xmlDecl = false, indent = NONE, precision = 0
           , rootAttrs = [] } [])
    in
      ()
    end

  fun runAll () =
    ( numbers (); oldConstructors (); nodes (); options (); helpers ()
    ; transforms (); presentation (); paths (); gradients (); properties ()
    ; review () )
end
