(* limits.sml

   A second tour: time limits, cancellation, bounded concurrency, retry with
   back-off, and driving the clock from outside. As in demo.sml, everything
   runs on the logical clock, so the output is the same on every run and on
   both compilers.

   A computation that can be cancelled is written as a function of a
   Cancel.token; the `...C` operations pass the token on to the sleeps and
   callbacks underneath, which is how a lost race or a passed time limit
   actually stops the work instead of merely ignoring its result. *)

structure Limits =
struct
  structure A = Async
  structure S = Scheduler
  structure C = Cancel
  infix >>= ;  val op>>= = A.>>=

  exception Unavailable of string

  fun say s = print (s ^ "\n")
  fun clockOf s = Int.toString (S.timeToInt (S.now s))

  fun describe show (AsyncResult.Ok x) = show x
    | describe _ (AsyncResult.Error A.Timeout) = "timed out"
    | describe _ (AsyncResult.Error C.Cancelled) = "cancelled"
    | describe _ (AsyncResult.Error (Unavailable m)) = "unavailable: " ^ m
    | describe _ (AsyncResult.Error e) = "failed: " ^ exnName e

  (* Run a cancellable computation to idle and report result and final time. *)
  fun report label show (c : 'a A.cancellable) =
    let
      val s = S.new ()
      val f = A.startWith s (C.new ()) c
      val () = S.run s
      val r = case Future.peek f of
                  SOME r => describe show r
                | NONE => "never resolved"
    in
      say (label ^ ": " ^ r ^ " (clock stops at " ^ clockOf s ^ ")")
    end

  (* A cancellable fetch: if its token is cancelled, its timer goes too. *)
  fun fetch (name, latency) tok =
    A.sleepC latency tok >>= (fn () => A.return (name ^ "-data"))

  fun id (x : string) = x

  (* 1. A time limit that stops the work. *)
  fun timeLimits () =
    ( say "time limits:"
    ; report "  fast fetch, limit 10" id (A.timeoutC 10 (fetch ("fast", 4)))
    ; report "  slow fetch, limit 10" id (A.timeoutC 10 (fetch ("slow", 500))) )

  (* 2. Two mirrors: take the first answer and stop the other request. *)
  fun mirrors () =
    let
      val s = S.new ()
      val plain = A.start s (A.race [ A.sleep 7 >>= (fn () => A.return "near-data")
                                    , A.sleep 300 >>= (fn () => A.return "far-data") ])
      val () = S.run s
    in
      say "mirrors:";
      say ("  race:  " ^ (case Future.peek plain of
                              SOME r => describe id r | NONE => "never resolved")
           ^ " (clock stops at " ^ clockOf s ^ ")");
      report "  raceC" id (A.raceC [ fetch ("near", 7), fetch ("far", 300) ])
    end

  (* 3. Ten downloads, at most three at a time. *)
  fun bounded () =
    let
      val sizes = [5, 3, 8, 2, 7, 4, 6, 1, 9, 2]
      fun download n = A.sleep n >>= (fn () => A.return n)
      fun total xs = Int.toString (List.foldl (op +) 0 xs)
      fun timed label a =
        let val s = S.new ()
            val f = A.start s a
            val () = S.run s
        in say ("  " ^ label ^ ": "
                ^ (case Future.peek f of SOME r => describe total r | NONE => "never resolved")
                ^ " units by t=" ^ clockOf s) end
    in
      say "bounded concurrency:";
      timed "one at a time  " (A.traverse download sizes);
      timed "three at a time" (A.parTraverse 3 download sizes);
      timed "all at once    " (A.all (List.map download sizes))
    end

  (* 4. Retry with exponential back-off, and a resource released on the way
        out whatever happens. *)
  fun retrying () =
    let
      val calls = ref 0
      fun flaky () =
        ( calls := !calls + 1
        ; A.sleep 1 >>= (fn () =>
            if !calls < 4 then A.fail (Unavailable ("attempt " ^ Int.toString (!calls)))
            else A.return ("ok after " ^ Int.toString (!calls) ^ " attempts")) )
      val policy = { attempts = 5, delay = A.exponential { base = 2, factor = 2, max = 30 } }
      val withConnection =
        A.bracket (A.delay (fn () => say "  open connection"))
                  (fn () => A.delay (fn () => say "  close connection"))
                  (fn () => A.retry policy flaky)
      val s = S.new ()
      val () = say "retry with back-off:"
      val f = A.start s withConnection
      val () = S.run s
    in
      say ("  " ^ (case Future.peek f of SOME r => describe id r | NONE => "never resolved")
           ^ " at t=" ^ clockOf s)
    end

  (* 5. An outer loop that owns the clock: a heartbeat every 10 ticks while a
        job runs, with the driver advancing time in steps of 25. *)
  fun driven () =
    let
      val s = S.new ()
      val () = say "driving the clock:"
      val beat = S.every s 10 (fn () => say ("  heartbeat at t=" ^ clockOf s))
      val job = A.start s (A.sleep 42 >>= (fn () => A.return "job done"))
      fun pump () =
        case Future.peek job of
            SOME r => say ("  " ^ describe id r ^ ", seen at t=" ^ clockOf s)
          | NONE => ( S.advanceBy s 25
                    ; say ("  driver at t=" ^ clockOf s ^ ", "
                           ^ Int.toString (S.pendingTimers s) ^ " timers pending")
                    ; pump () )
    in
      pump ();
      S.cancel beat;
      say ("  idle after cancelling the heartbeat: " ^ Bool.toString (S.isIdle s))
    end

  fun run () =
    ( timeLimits ()
    ; mirrors ()
    ; bounded ()
    ; retrying ()
    ; driven () )
end
