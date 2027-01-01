(* Entry point for the example program (MLton runs this at top level;
   polybuild exports `main`). *)

fun main () = (Demo.run (); Limits.run ())
