(* main.sml

   Top-level invocation for MLton, which runs top-level expressions as the
   program body. The Poly/ML build (tools/polybuild) intentionally skips this
   file and instead exports the `main` defined in entry.sml as the entry
   point, so the suite does not run (and exit) during compilation. *)

val () = main ()
