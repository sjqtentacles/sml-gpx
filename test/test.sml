structure Tests = struct open Harness structure G = Gpx
fun run () = let
  val s = "<wpt lat=\"0\" lon=\"0\"></wpt>\n<wpt lat=\"0\" lon=\"1\"></wpt>"
  val d = G.parse s
  val () = section "GPX round-trip"
  val () = checkInt "2 wpts" (2, List.length (#wpts d))
  val s2 = G.serialize d
  val d2 = G.parse s2
  val () = checkInt "round-trip count" (2, List.length (#wpts d2))
  val dist = G.haversineKm ({lat=0.0,lon=0.0,name=NONE}, {lat=0.0,lon=1.0,name=NONE})
  val () = checkRealTol 10.0 "haversine ~111km" (111.0, dist)

  val () = section "xmlEscape"
  val () = checkString "escapes all five" ("&amp;&lt;&gt;&quot;&apos;", G.xmlEscape "&<>\"'")
  val () = checkString "passes plain text" ("hello world", G.xmlEscape "hello world")

  (* a track: one segment along the equator 0->1->2 degrees longitude, with
     elevations 10 -> 30 -> 20 (ascent of +20 then descent of -10) *)
  val () = section "track metrics"
  val trk : G.track =
    { name = SOME "Trail & <Test>"
    , segments =
        [ { points =
              [ {lat=0.0, lon=0.0, ele=SOME 10.0, time=SOME "2020-01-01T00:00:00Z"}
              , {lat=0.0, lon=1.0, ele=SOME 30.0, time=NONE}
              , {lat=0.0, lon=2.0, ele=SOME 20.0, time=NONE} ] } ] }
  (* length ~= 2 * 111 km *)
  val () = checkRealTol 5.0 "trackLengthKm ~222" (222.0, G.trackLengthKm trk)
  val () = checkRealTol 1E~9 "totalAscent = 20" (20.0, G.totalAscent trk)

  val () = section "bbox"
  val () = (case G.bbox {name=NONE, segments=[]} of
                NONE => checkBool "empty track -> NONE bbox" (true, true)
              | SOME _ => checkBool "empty track -> NONE bbox" (true, false))
  val () = (case G.bbox trk of
                NONE => checkBool "bbox present" (true, false)
              | SOME bb =>
                  let in
                    checkRealTol 1E~9 "minLat" (0.0, #minLat bb);
                    checkRealTol 1E~9 "minLon" (0.0, #minLon bb);
                    checkRealTol 1E~9 "maxLon" (2.0, #maxLon bb)
                  end)

  val () = section "serializeTrack escapes + emits ele/time"
  val xml = G.serializeTrack trk
  val () = checkBool "has <trk>" (true, String.isSubstring "<trk>" xml)
  val () = checkBool "name escaped" (true, String.isSubstring "Trail &amp; &lt;Test&gt;" xml)
  val () = checkBool "has trkpt" (true, String.isSubstring "<trkpt" xml)
  val () = checkBool "has ele" (true, String.isSubstring "<ele>" xml)
  val () = checkBool "has time" (true, String.isSubstring "<time>2020-01-01T00:00:00Z</time>" xml)

  fun fix x = Real.fmt (StringCvt.FIX (SOME 4)) x
  fun showW ({lat, lon, name} : G.wpt) =
    fix lat ^ "," ^ fix lon ^ (case name of NONE => "" | SOME n => "," ^ n)
  fun showD (d : G.doc) = String.concatWith ";" (List.map showW (#wpts d))
  fun reads name (want, src) = checkString name (want, showD (G.parse src))
  fun one (lat, lon, name) = G.serialize {wpts=[{lat=lat,lon=lon,name=name}]}

  val () = section "serialize: signs and names"
  val () = checkString "negative latitude"
             ("<wpt lat=\"-33.860000\" lon=\"151.200000\"></wpt>", one (~33.86, 151.2, NONE))
  val () = checkString "negative longitude"
             ("<wpt lat=\"1.500000\" lon=\"-0.000001\"></wpt>", one (1.5, ~0.000001, NONE))
  val () = checkString "no sign on a value that rounds to zero"
             ("<wpt lat=\"0.000000\" lon=\"0.000000\"></wpt>", one (~0.0000001, ~0.0, NONE))
  val () = checkString "name is written"
             ("<wpt lat=\"1.000000\" lon=\"2.000000\"><name>Camp</name></wpt>",
              one (1.0, 2.0, SOME "Camp"))
  val () = checkString "serializeTrack signs"
             ("<trk><trkseg><trkpt lat=\"-1.000000\" lon=\"-2.000000\"><ele>-3.500000</ele></trkpt></trkseg></trk>",
              G.serializeTrack {name=NONE, segments=[{points=
                [{lat= ~1.0, lon= ~2.0, ele=SOME ~3.5, time=NONE}]}]})

  val () = section "parse: layout"
  val () = reads "indented" ("45.0000,7.0000", "  <wpt lat=\"45.0\" lon=\"7.0\"></wpt>")
  val () = reads "two on a line"
             ("1.0000,2.0000;3.0000,4.0000", "<wpt lat=\"1\" lon=\"2\"/><wpt lat=\"3\" lon=\"4\"/>")
  val () = reads "attributes on several lines"
             ("1.0000,2.0000", "<wpt\n  lat=\"1\"\r\n\tlon=\"2\"\n>\n</wpt>")
  val () = reads "inside a document"
             ("1.0000,2.0000", "<?xml version=\"1.0\"?><gpx version=\"1.1\"><wpt lon=\"2\" lat=\"1\"></wpt></gpx>")
  val () = reads "start tags without end tags" ("0.0000,0.0000;0.0000,1.0000",
             "<wpt lat=\"0\" lon=\"0\">\n<wpt lat=\"0\" lon=\"1\">")
  val () = reads "other tags are not waypoints" ("", "<wpts lat=\"1\" lon=\"2\"/><wpt")
  val () = reads "comments and CDATA are skipped" ("3.0000,4.0000",
             "<!-- <wpt lat=\"1\" lon=\"2\"/> --><![CDATA[<wpt lat=\"1\" lon=\"2\"/>]]><wpt lat=\"3\" lon=\"4\"/>")
  val () = reads "empty text" ("", "")

  val () = section "parse: attributes"
  val () = reads "single quotes" ("45.5000,7.5000", "<wpt lat='45.5' lon='7.5'></wpt>")
  val () = reads "spaces round =" ("1.0000,2.0000", "<wpt lat = \"1\" lon= \"2\"/>")
  val () = reads "only whole attribute names count"
             ("1.0000,2.0000", "<wpt xlat=\"9\" note=\"lat='8' > \" lat=\"1\" lon=\"2\"/>")
  val () = reads "decimal forms" ("~1.5000,0.5000;5.0000,1.0000",
             "<wpt lat=\"-1.5\" lon=\".5\"/><wpt lat=\"5.\" lon=\" +1.0 \"/>")
  val () = reads "exponents" ("10.0000,0.0200;~0.0030,120.0000",
             "<wpt lat=\"1e1\" lon=\"2.0E-2\"/><wpt lat=\"-3E-3\" lon=\"1.2e+02\"/>")
  val () = reads "~ from older output is a minus sign"
             ("~33.8600,151.2000", "<wpt lat=\"~33.860000\" lon=\"151.200000\"></wpt>")

  val good = "<wpt lat=\"1\" lon=\"2\"/>"
  fun malformed (name, w) =
    ( reads (name ^ ": skipped") ("1.0000,2.0000;1.0000,2.0000", good ^ w ^ good)
    ; checkBool (name ^ ": parseStrict raises Malformed")
        (true, (ignore (G.parseStrict (good ^ w ^ good)); false)
               handle G.Malformed _ => true | _ => false) )
  val () = section "parse: malformed waypoints"
  val () = List.app malformed
    [ ("lat missing", "<wpt lon=\"7\"/>")
    , ("lon missing", "<wpt lat=\"7\"></wpt>")
    , ("decimal comma", "<wpt lat=\"45,5\" lon=\"7\"/>")
    , ("nan", "<wpt lat=\"nan\" lon=\"7\"/>")
    , ("inf", "<wpt lat=\"1\" lon=\"inf\"/>")
    , ("exponent without digits", "<wpt lat=\"1e\" lon=\"7\"/>")
    , ("text after the exponent", "<wpt lat=\"1e1x\" lon=\"7\"/>")
    , ("exponent alone", "<wpt lat=\"e1\" lon=\"7\"/>")
    , ("infinite value", "<wpt lat=\"1e999\" lon=\"7\"/>")
    , ("huge exponent", "<wpt lat=\"1e99999999999\" lon=\"7\"/>")
    , ("text after the number", "<wpt lat=\"45N\" lon=\"7\"/>")
    , ("empty", "<wpt lat=\"\" lon=\"7\"/>")
    , ("lone point", "<wpt lat=\".\" lon=\"7\"/>")
    , ("two signs", "<wpt lat=\"--1\" lon=\"7\"/>")
    , ("unquoted", "<wpt lat=1 lon=2/>")
    , ("unclosed quote", "<wpt lat=\"1 lon=\"2\"/>") ]
  val () = checkString "parseStrict reads what parse reads"
             ("1.0000,2.0000", showD (G.parseStrict good))

  (* Poly/ML 5.9.2 reads these decimals as half their value. *)
  val () = check "coordinate that is a power of two"
             (case G.parse "<wpt lat=\"2.220446049250313E-16\" lon=\"-2.220446049250313E-16\"/>" of
                  {wpts=[{lat, lon, ...}]} =>
                    Real.== (lat, Math.pow (2.0, ~52.0)) andalso Real.== (lon, ~ (Math.pow (2.0, ~52.0)))
                | _ => false)

  val () = section "parse: names"
  fun named body = "<wpt lat=\"1\" lon=\"2\">" ^ body ^ "</wpt>"
  val () = reads "name" ("1.0000,2.0000,Camp", named "<ele>5</ele><name>Camp</name>")
  val () = reads "CDATA name" ("1.0000,2.0000,A & B", named "<name><![CDATA[A & B]]></name>")
  val () = reads "character references"
             ("1.0000,2.0000,\195\169A\226\130\172&nope;", named "<name>&#233;&#x41;&#x20AC;&nope;</name>")
  val () = reads "only a direct child" ("1.0000,2.0000",
             named "<extensions><x a=\"1\"/><name>no</name></extensions>")
  val () = reads "not the next waypoint's name" ("1.0000,2.0000;3.0000,4.0000,B",
             good ^ "<wpt lat=\"3\" lon=\"4\"><name>B</name></wpt>")
  val trip = {wpts=[ {lat= ~33.86, lon= ~151.2, name=SOME "<A> & \"B\"'s &amp;"}
                   , {lat=1.0, lon=2.0, name=NONE}, {lat=3.0, lon=4.0, name=SOME ""} ]}
  val () = checkString "serialize then parse keeps everything"
             (showD trip, showD (G.parse (G.serialize trip)))

  val () = section "haversine: antipodal points"
  val () = List.app
    (fn (lat, lon) =>
       checkRealTol 0.01 ("half the circumference from " ^ fix lat ^ "," ^ fix lon)
         (20015.0868, G.haversineKm ({lat= ~lat,lon=lon-180.0,name=NONE}, {lat=lat,lon=lon,name=NONE})))
    [(12.0,125.25), (0.0,180.0), (90.0,0.0), (33.3,77.7), (45.0,45.0), (71.25,10.5)]
in Harness.run () end end
