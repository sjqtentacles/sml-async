(* entry.sml

   Defines `main : unit -> unit`, the entry point used by both compilers.
   It runs every suite, prints the harness summary, and exits with a status
   code reflecting success.

   This definition lives apart from the top-level invocation (main.sml) so
   that Poly/ML can `use` this file (defining `main`) and then export `main`
   as the binary entry point, without the suite running -- and exiting --
   during compilation. *)

fun runAllSuites () =
  ( Harness.reset ()
  ; ResultAndSchedulerTests.run ()
  ; FutureTests.run ()
  ; AsyncTests.run ()
  ; ExtendedTests.run ()
  ; CancelFutureTests.run ()
  ; AsyncExtTests.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
