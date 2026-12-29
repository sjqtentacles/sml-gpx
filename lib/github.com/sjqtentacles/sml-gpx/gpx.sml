structure Gpx :> GPX =
struct
  type wpt = { lat : real, lon : real, name : string option }
  type doc = { wpts : wpt list }
  type pt = { lat : real, lon : real, ele : real option, time : string option }
  type seg = { points : pt list }
  type track = { name : string option, segments : seg list }
  type bbox = { minLat : real, minLon : real, maxLat : real, maxLon : real }

  exception Malformed of string

  val q = Char.chr 34

  (* Real.toString's shortest-round-trip algorithm is not specified precisely
     enough to guarantee identical output across implementations (e.g. MLton
     prints 45.0 as "45", Poly/ML prints it as "45.0"). Serialized output uses
     a fixed 6 decimal places instead (~11cm of GPS precision), which is both
     deterministic across compilers. The minus sign is '-', not SML's '~', and
     a value that rounds to zero has none. *)
  fun fmtReal (x : real) : string =
    let val s = Real.fmt (StringCvt.FIX (SOME 6)) (Real.abs x)
    in if x < 0.0 andalso s <> "0.000000" then "-" ^ s else s end

  (* --- XML escaping --- *)
  fun xmlEscape s =
    let
      fun esc c =
        case c of
            #"&" => "&amp;"
          | #"<" => "&lt;"
          | #">" => "&gt;"
          | #"\"" => "&quot;"
          | #"'" => "&apos;"
          | _ => String.str c
    in String.concat (List.map esc (String.explode s)) end

  (* --- waypoint reader ---
     Scans the text for <wpt> start tags, wherever they are and however their
     attributes are laid out; comments and CDATA sections are skipped. Not a
     general XML parser. *)

  datatype found = Found of wpt | Bad of string

  fun isAt (s, i) p = Substring.isPrefix p (Substring.extract (s, i, NONE))

  (* index of the first p at or after i, or the size of s *)
  fun find (s, i) p =
    let val (before', _) = Substring.position p (Substring.extract (s, i, NONE))
    in i + Substring.size before' end

  (* index just after the first p at or after i, or the size of s *)
  fun past (s, i) p = Int.min (String.size s, find (s, i) p + String.size p)

  fun skipSpace (s, i) =
    if i < String.size s andalso Char.isSpace (String.sub (s, i))
    then skipSpace (s, i + 1) else i

  (* index just after the run of name characters at i *)
  fun nameEnd (s, i) =
    if i < String.size s
       andalso not (Char.isSpace (String.sub (s, i)))
       andalso not (Char.contains "=<>/\"'" (String.sub (s, i)))
    then nameEnd (s, i + 1) else i

  (* is there a start tag of this name at i? *)
  fun tagAt (s, i) name =
    let val j = i + 1 + String.size name
    in isAt (s, i) ("<" ^ name) andalso j < String.size s
       andalso (case String.sub (s, j) of
                    #">" => true | #"/" => true | c => Char.isSpace c)
    end

  (* The attributes from i up to the tag's closing '>'. `next` is the index
     after the tag, or where reading stopped if the tag is not well formed. *)
  fun readAttrs (s, i) =
    let
      val n = String.size s
      fun valueEnd (j, quote) =
        if j >= n then NONE
        else if String.sub (s, j) = quote then SOME j
        else if String.sub (s, j) = #"<" then NONE   (* not legal in a value *)
        else valueEnd (j + 1, quote)
      fun go (i0, acc) =
        let
          val i = skipSpace (s, i0)
          fun stop (ok, empty, next) =
            {attrs = List.rev acc, ok = ok, empty = empty, next = next}
        in
          if i >= n then stop (false, false, n)
          else if String.sub (s, i) = #">" then stop (true, false, i + 1)
          else if isAt (s, i) "/>" then stop (true, true, i + 2)
          else
            let
              val e = nameEnd (s, i)
              val eq = skipSpace (s, e)
              val v = if eq < n then skipSpace (s, eq + 1) else n
            in
              if e = i orelse v >= n orelse String.sub (s, eq) <> #"="
                 orelse not (Char.contains "\"'" (String.sub (s, v)))
              then stop (false, false, i)
              else
                case valueEnd (v + 1, String.sub (s, v)) of
                    NONE => stop (false, false, i)
                  | SOME j =>
                      go (j + 1, (String.substring (s, i, e - i),
                                  String.substring (s, v + 1, j - v - 1)) :: acc)
            end
        end
    in go (i, []) end

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  (* The whole of str as sign, digits, point, digits and an optional exponent.
     GPX itself (xsd:decimal) has no exponent, but some writers print small
     values as "1.0E-5". '~' is also taken as a minus sign, because serialize
     used to write it. An exponent of more than 4 digits is refused: compilers
     disagree on what Real.fromString does with it. *)
  fun decimal str =
    let
      val t = Substring.dropl Char.isSpace
                (Substring.dropr Char.isSpace (Substring.full str))
      val (neg, body) =
        case Substring.getc t of
            SOME (#"-", r) => (true, r)
          | SOME (#"~", r) => (true, r)
          | SOME (#"+", r) => (false, r)
          | _ => (false, t)
      val (whole, rest) = Substring.splitl Char.isDigit body
      val (frac, rest') =
        case Substring.getc rest of
            SOME (#".", r) => Substring.splitl Char.isDigit r
          | _ => (Substring.full "", rest)
      fun digits (sign, ds) =
        if Substring.isEmpty ds orelse Substring.size ds > 4
           orelse not (Substring.isEmpty (Substring.dropl Char.isDigit ds))
        then NONE else SOME ("E" ^ sign ^ Substring.string ds)
      fun exponent r =
        case Substring.getc r of
            SOME (#"-", ds) => digits ("~", ds)
          | SOME (#"+", ds) => digits ("", ds)
          | _ => digits ("", r)
      val exp = case Substring.getc rest' of
                    NONE => SOME ""
                  | SOME (#"e", r) => exponent r
                  | SOME (#"E", r) => exponent r
                  | _ => NONE
      fun orZero "" = "0"
        | orZero ds = ds
    in
      case (Substring.string whole, Substring.string frac, exp) of
          (_, _, NONE) => NONE
        | ("", "", _) => NONE
        | (w, f, SOME e) =>
            (case realFromString (orZero w ^ "." ^ orZero f ^ e) of
                 SOME x => if Real.isFinite x then SOME (if neg then ~x else x)
                           else NONE
               | NONE => NONE)
            handle Overflow => NONE
    end

  fun utf8 n =
    let
      fun chr i = String.str (Char.chr i)
      fun tail i = chr (128 + i mod 64)
    in
      if n < 128 then chr n
      else if n < 2048 then chr (192 + n div 64) ^ tail n
      else if n < 65536 then
        chr (224 + n div 4096) ^ tail (n div 64) ^ tail n
      else
        chr (240 + n div 262144) ^ tail (n div 4096) ^ tail (n div 64) ^ tail n
    end

  (* the inverse of xmlEscape, plus character references; a reference it does
     not know is left as it is *)
  fun xmlUnescape s =
    let
      fun number (radix, ds) =
        let
          fun digit c =
            if Char.isDigit c then SOME (Char.ord c - 48)
            else if radix = 16 andalso Char.isHexDigit c
            then SOME (Char.ord (Char.toLower c) - 87) else NONE
          (* 0 and the surrogates are not characters *)
          fun go ([], n) = if n = 0 orelse (n >= 55296 andalso n < 57344)
                           then NONE else SOME (utf8 n)
            | go (c :: cs, n) =
                case digit c of
                    NONE => NONE
                  | SOME d => let val m = n * radix + d
                              in if m > 1114111 then NONE else go (cs, m) end
        in go (String.explode ds, 0) end
      fun entity "amp" = SOME "&"
        | entity "lt" = SOME "<"
        | entity "gt" = SOME ">"
        | entity "quot" = SOME "\""
        | entity "apos" = SOME "'"
        | entity e =
            if String.isPrefix "#x" e then number (16, String.extract (e, 2, NONE))
            else if String.isPrefix "#" e then number (10, String.extract (e, 1, NONE))
            else NONE
      (* each piece after the first followed an '&' *)
      fun piece p =
        let
          val (e, rest) = Substring.splitl (fn c => c <> #";") (Substring.full p)
        in
          if Substring.isEmpty rest then "&" ^ p
          else case entity (Substring.string e) of
                   SOME t => t ^ Substring.string (Substring.triml 1 rest)
                 | NONE => "&" ^ p
        end
    in
      case String.fields (fn c => c = #"&") s of
          [] => ""
        | first :: pieces => String.concat (first :: List.map piece pieces)
    end

  (* the text of the <name> child in a <wpt> body that starts at i *)
  fun readName (s, i) =
    let
      val n = String.size s
      fun text (i, acc) =
        let
          val j = find (s, i) "<"
          val acc' = xmlUnescape (String.substring (s, i, j - i)) :: acc
        in
          if j >= n then NONE
          else if isAt (s, j) "<![CDATA[" then
            let val stop = find (s, j + 9) "]]>"
            in text (past (s, j + 9) "]]>",
                     String.substring (s, j + 9, stop - j - 9) :: acc') end
          else if isAt (s, j) "<!--" then text (past (s, j + 4) "-->", acc')
          else SOME (String.concat (List.rev acc'))
        end
      (* depth counts the open elements, so that only a direct child is read *)
      fun go (i, depth) =
        let val j = find (s, i) "<"
        in
          if j >= n orelse tagAt (s, j) "wpt" then NONE
          else if isAt (s, j) "<!--" then go (past (s, j + 4) "-->", depth)
          else if isAt (s, j) "<![CDATA[" then go (past (s, j + 9) "]]>", depth)
          else if isAt (s, j) "</" then
            if depth = 0 then NONE else go (past (s, j) ">", depth - 1)
          else
            let val {ok, empty, next, ...} = readAttrs (s, nameEnd (s, j + 1))
            in
              if not ok then NONE
              else if depth = 0 andalso tagAt (s, j) "name" then
                if empty then SOME "" else text (next, [])
              else go (next, if empty then depth else depth + 1)
            end
        end
    in go (i, 0) end

  fun readWpt (s, i) =
    let
      val {attrs, ok, empty, next} = readAttrs (s, i + 4)
      fun value key = Option.map #2 (List.find (fn (k, _) => k = key) attrs)
      fun number key = Option.mapPartial decimal (value key)
      fun bad key =
        case value key of
            NONE => Bad ("wpt without " ^ key)
          | SOME v => Bad ("wpt with " ^ key ^ "=\"" ^ v ^ "\"")
      val w =
        if not ok then Bad "wpt start tag is not well formed"
        else
          case (number "lat", number "lon") of
              (SOME lat, SOME lon) =>
                Found { lat = lat, lon = lon,
                        name = if empty then NONE else readName (s, next) }
            | (NONE, _) => bad "lat"
            | (_, NONE) => bad "lon"
    in (w, next) end

  fun scan s =
    let
      fun go (i, acc) =
        let val j = find (s, i) "<"
        in
          if j >= String.size s then List.rev acc
          else if isAt (s, j) "<!--" then go (past (s, j + 4) "-->", acc)
          else if isAt (s, j) "<![CDATA[" then go (past (s, j + 9) "]]>", acc)
          else if tagAt (s, j) "wpt" then
            let val (w, next) = readWpt (s, j) in go (next, w :: acc) end
          else go (j + 1, acc)
        end
    in go (0, []) end

  fun parse s =
    { wpts = List.mapPartial (fn Found w => SOME w | Bad _ => NONE) (scan s) }
  fun parseStrict s =
    { wpts = List.map (fn Found w => w | Bad m => raise Malformed m) (scan s) }

  fun wptLine ({lat, lon, name} : wpt) =
    "<wpt lat=" ^ String.str q ^ fmtReal lat ^ String.str q
    ^ " lon=" ^ String.str q ^ fmtReal lon ^ String.str q ^ ">"
    ^ (case name of NONE => "" | SOME nm => "<name>" ^ xmlEscape nm ^ "</name>")
    ^ "</wpt>"
  fun serialize (d as {wpts}) = String.concatWith "\n" (List.map wptLine wpts)
  val earthR = 6371.0
  fun haversineRaw (lat1,lon1,lat2,lon2) =
    let val dLat = (lat2 - lat1) * Math.pi / 180.0
        val dLon = (lon2 - lon1) * Math.pi / 180.0
        val rlat1 = lat1 * Math.pi / 180.0
        val rlat2 = lat2 * Math.pi / 180.0
        val h = Math.sin (dLat/2.0) * Math.sin (dLat/2.0)
              + (Math.cos rlat1) * (Math.cos rlat2) * Math.sin (dLon/2.0) * Math.sin (dLon/2.0)
        (* rounding can take h just above 1 for antipodal points *)
        val h' = if h > 1.0 then 1.0 else if h < 0.0 then 0.0 else h
    in 2.0 * earthR * Math.atan2 (Math.sqrt h', Math.sqrt (1.0-h')) end
  fun haversineKm (a : wpt, b : wpt) =
    haversineRaw (#lat a, #lon a, #lat b, #lon b)

  (* --- track metrics --- *)
  fun allPoints ({segments, ...} : track) =
    List.concat (List.map #points segments)

  (* pairwise fold over a list, applying f to each adjacent pair *)
  fun foldPairs f init [] = init
    | foldPairs f init [_] = init
    | foldPairs f init (a :: (rest as b :: _)) =
        foldPairs f (f (a, b, init)) rest

  fun trackLengthKm (t : track) =
    let
      fun segLen ({points} : seg) =
        foldPairs (fn (a : pt, b : pt, acc) =>
                     acc + haversineRaw (#lat a, #lon a, #lat b, #lon b))
                  0.0 points
    in List.foldl (fn (s, acc) => acc + segLen s) 0.0 (#segments t) end

  fun bbox (t : track) =
    case allPoints t of
        [] => NONE
      | (p0 :: rest) =>
          let
            val init = { minLat = #lat p0, minLon = #lon p0
                       , maxLat = #lat p0, maxLon = #lon p0 }
            fun upd ({minLat,minLon,maxLat,maxLon}, p : pt) =
              { minLat = Real.min (minLat, #lat p)
              , minLon = Real.min (minLon, #lon p)
              , maxLat = Real.max (maxLat, #lat p)
              , maxLon = Real.max (maxLon, #lon p) }
          in SOME (List.foldl (fn (p, acc) => upd (acc, p)) init rest) end

  fun totalAscent (t : track) =
    let
      fun segAscent ({points} : seg) =
        foldPairs (fn (a : pt, b : pt, acc) =>
                     case (#ele a, #ele b) of
                         (SOME ea, SOME eb) =>
                           if eb > ea then acc + (eb - ea) else acc
                       | _ => acc)
                  0.0 points
    in List.foldl (fn (s, acc) => acc + segAscent s) 0.0 (#segments t) end

  fun serializeTrack (t : track) =
    let
      fun attr (k, v) = " " ^ k ^ "=" ^ String.str q ^ v ^ String.str q
      fun optEl (tag, NONE) = ""
        | optEl (tag, SOME v) = "<" ^ tag ^ ">" ^ xmlEscape v ^ "</" ^ tag ^ ">"
      fun optReal (tag, NONE) = ""
        | optReal (tag, SOME (v : real)) = "<" ^ tag ^ ">" ^ fmtReal v ^ "</" ^ tag ^ ">"
      fun ptEl (p : pt) =
        "<trkpt" ^ attr ("lat", fmtReal (#lat p))
        ^ attr ("lon", fmtReal (#lon p)) ^ ">"
        ^ optReal ("ele", #ele p) ^ optEl ("time", #time p)
        ^ "</trkpt>"
      fun segEl ({points} : seg) =
        "<trkseg>" ^ String.concat (List.map ptEl points) ^ "</trkseg>"
      val nameEl = case #name t of NONE => ""
                   | SOME nm => "<name>" ^ xmlEscape nm ^ "</name>"
    in
      "<trk>" ^ nameEl ^ String.concat (List.map segEl (#segments t)) ^ "</trk>"
    end
end

