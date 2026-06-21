(* demo.sml

   A small, self-contained tour of sml-async: it simulates fetching several
   "resources" concurrently, where each fetch takes some logical time and one
   of them fails the first time and must be retried. Everything runs on the
   deterministic logical-clock scheduler, so the output is identical on every
   run and across compilers.

   Build & run:
     make example         (MLton)
     make example-poly    (Poly/ML)
*)

structure Demo =
struct
  structure A = Async
  infix >>= ;  val op>>= = A.>>=

  exception Flaky of string

  (* A fake network fetch: sleeps `latency` ticks, then yields a string. *)
  fun fetch (name, latency) =
    A.sleep latency >>= (fn () => A.return (name ^ "-data"))

  (* A fetch that fails the first time it is asked, then succeeds. We use a
     ref as a tiny stand-in for flaky external state. *)
  fun flakyFetch (name, latency) =
    let
      val tries = ref 0
    in
      fn () =>
        A.sleep latency >>= (fn () =>
          ( tries := !tries + 1
          ; if !tries = 1
            then A.fail (Flaky name)
            else A.return (name ^ "-data") ))
    end

  (* Retry an async-producing thunk up to `n` times. *)
  fun retry 0 mk = mk ()
    | retry n mk = A.recover (mk ()) (fn _ => retry (n - 1) mk)

  val program =
    let
      val flaky = flakyFetch ("beta", 2)
    in
      A.both ( fetch ("alpha", 3)
             , retry 2 flaky )
      >>= (fn (a, b) =>
        A.all [ A.return a, A.return b, fetch ("gamma", 1) ])
    end

  fun run () =
    case A.runToCompletion program of
        AsyncResult.Ok results =>
          ( print "fetched:\n"
          ; List.app (fn r => print ("  " ^ r ^ "\n")) results )
      | AsyncResult.Error e =>
          print ("failed: " ^ exnMessage e ^ "\n")
end
