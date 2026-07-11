(* demo.sml - GPX waypoint parsing/serializing and great-circle track metrics.
   Deterministic: all data is literal, and reals are formatted to a fixed
   number of decimal digits (Real.fmt) with negative zero normalized, so
   output matches across compilers. *)

structure G = Gpx

fun r2 x = Real.fmt (StringCvt.FIX (SOME 2)) (if Real.== (x, 0.0) then 0.0 else x)
fun r4 x = Real.fmt (StringCvt.FIX (SOME 4)) (if Real.== (x, 0.0) then 0.0 else x)

val () = print "Parsing waypoints:\n"
val gpxText =
  "<wpt lat=\"45.0\" lon=\"7.0\"></wpt>\n<wpt lat=\"45.5\" lon=\"7.5\"></wpt>\n"
val doc = G.parse gpxText
val () = print ("  parsed " ^ Int.toString (List.length (#wpts doc)) ^ " waypoints\n")
val () = print ("  serialize round-trip:\n" ^ G.serialize doc ^ "\n")

val a = { lat = 45.0, lon = 7.0, name = NONE }
val b = { lat = 46.0, lon = 8.0, name = NONE }
val () = print ("  haversineKm(a,b) = " ^ r2 (G.haversineKm (a, b)) ^ " km\n")

val () = print "\nXML escaping:\n"
val () = print ("  xmlEscape = " ^ G.xmlEscape "Tom & Jerry's <Hike> \"2024\"" ^ "\n")

val () = print "\nTrack metrics (a 3-point ridge hike):\n"
val trk =
  { name = SOME "Ridge Hike"
  , segments =
      [ { points =
            [ { lat = 45.00, lon = 7.00, ele = SOME 1200.0, time = NONE }
            , { lat = 45.05, lon = 7.05, ele = SOME 1450.0, time = NONE }
            , { lat = 45.10, lon = 7.02, ele = SOME 1300.0
              , time = SOME "2024-06-01T10:00:00Z" }
            ] } ] }
val () = print ("  trackLengthKm = " ^ r4 (G.trackLengthKm trk) ^ " km\n")
val () = print ("  totalAscent   = " ^ r2 (G.totalAscent trk) ^ " m\n")
val () =
  case G.bbox trk of
    NONE => print "  bbox = NONE\n"
  | SOME bb =>
      print ("  bbox = [" ^ r2 (#minLat bb) ^ ".." ^ r2 (#maxLat bb) ^ " lat, "
             ^ r2 (#minLon bb) ^ ".." ^ r2 (#maxLon bb) ^ " lon]\n")
val () = print ("  serializeTrack:\n" ^ G.serializeTrack trk ^ "\n")
