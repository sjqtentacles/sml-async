(* test_extended.sml

   Tests for the scheduler controls (runUntil, advanceBy, every, the
   exception handler, the timer heap), the AsyncResult additions, Cancel
   tokens and the newer Future combinators. Test data is generated here from
   a fixed-seed linear congruential generator, so every run is identical. *)

structure Ext =
struct
  structure R = AsyncResult
  structure S = Scheduler
  structure F = Future
  structure A = Async
  open Support

  (* Numerical Recipes LCG constants (Press et al., 2nd ed., section 7.1). *)
  fun newRng (seed : word) =
    let
      val st = ref (Word32.fromLarge (Word.toLarge seed))
    in
      fn n =>
        ( st := !st * 0w1664525 + 0w1013904223
        ; Word32.toInt (Word32.mod (Word32.>> (!st, 0w8), Word32.fromInt n)) )
    end

  fun exnToS (Boom m) = "Boom:" ^ m
    | exnToS Other = "Other"
    | exnToS (Fail m) = "Fail:" ^ m
    | exnToS Empty = "Empty"
    | exnToS Overflow = "Overflow"
    | exnToS Cancel.Cancelled = "Cancelled"
    | exnToS A.Timeout = "Timeout"
    | exnToS e = exnName e

  fun resToS show (R.Ok x) = "Ok " ^ show x
    | resToS _ (R.Error e) = "Error " ^ exnToS e

  fun optToS _ NONE = "pending"
    | optToS show (SOME r) = resToS show r

  val intS = Int.toString
  fun unitS () = "()"
  fun listS show xs = "[" ^ String.concatWith "," (List.map show xs) ^ "]"
  fun optS _ NONE = "NONE" | optS show (SOME x) = "SOME " ^ show x

  fun clock s = IntInf.toString (S.timeToLarge (S.now s))

  (* What the thunk raised, or "no exception". *)
  fun raised thunk = (ignore (thunk ()); "no exception") handle e => exnToS e

  (* Start on a fresh scheduler, run to idle, show result and final clock. *)
  fun runShow show prog =
    let
      val s = S.new ()
      val f = A.start s prog
    in
      S.run s;
      optToS show (F.peek f) ^ " @" ^ clock s
    end

  (* Read through a ref so no compiler folds the bound into the call site. *)
  val maxIntRef = ref (valOf Int.maxInt)
end

structure ExtendedTests :>
sig
  val run : unit -> unit
end =
struct
  open Ext

  (* ---- AsyncResult additions ---- *)

  fun testResult () =
    ( Harness.section "AsyncResult (additions)"
    ; Harness.checkString "toOption on Ok" ("SOME 4", optS intS (R.toOption (R.Ok 4)))
    ; Harness.checkString "toOption on Error"
        ("NONE", optS intS (R.toOption (R.Error Other : int R.result)))
    ; Harness.checkString "fromOption SOME"
        ("Ok 9", resToS intS (R.fromOption Other (SOME 9)))
    ; Harness.checkString "fromOption NONE carries the given exception"
        ("Error Boom:none", resToS intS (R.fromOption (Boom "none") NONE))
    ; Harness.checkInt "getOr on Ok" (3, R.getOr 0 (R.Ok 3))
    ; Harness.checkInt "getOr on Error" (~1, R.getOr ~1 (R.Error Other))
    ; Harness.checkString "get re-raises the carried exception itself"
        ("Boom:carried", raised (fn () => R.get (R.Error (Boom "carried") : int R.result)))
    )

  (* ---- time arithmetic ---- *)

  fun testTime () =
    let
      val t5 = S.timeFromInt 5
      val t9 = S.timeAdd (t5, 4)
      val big = S.timeFromLarge (IntInf.pow (2, 80))
    in
      Harness.section "Scheduler time";
      Harness.checkBool "zeroTime is time 0" (true, S.zeroTime = S.timeFromInt 0);
      Harness.checkInt "timeAdd" (9, S.timeToInt t9);
      Harness.checkInt "timeAdd with a negative step" (2, S.timeToInt (S.timeAdd (t5, ~3)));
      Harness.checkBool "timeLess smaller" (true, S.timeLess (t5, t9));
      Harness.checkBool "timeLess equal" (false, S.timeLess (t5, t5));
      Harness.checkBool "timeLess larger" (false, S.timeLess (t9, t5));
      Harness.checkBool "timeCompare LESS" (true, S.timeCompare (t5, t9) = LESS);
      Harness.checkBool "timeCompare EQUAL" (true, S.timeCompare (t9, t9) = EQUAL);
      Harness.checkBool "timeCompare GREATER" (true, S.timeCompare (big, t9) = GREATER);
      Harness.checkInt "timeDiff" (4, S.timeDiff (t9, t5));
      Harness.checkInt "timeDiff negative" (~4, S.timeDiff (t5, t9));
      Harness.checkString "timeDiff too wide raises Overflow"
        ("Overflow", raised (fn () => S.timeDiff (big, t5)));
      Harness.checkString "timeToInt too wide raises Overflow"
        ("Overflow", raised (fn () => S.timeToInt big));
      Harness.checkString "a time beyond 2^80 keeps its value"
        ("1208925819614629174706180",
         IntInf.toString (S.timeToLarge (S.timeAdd (big, 4))))
    end

  (* ---- inspection ---- *)

  fun testInspect () =
    let
      val s = S.new ()
      val () = Harness.section "Scheduler inspection"
      val () = Harness.checkString "no timers: nextTimerTime"
                 ("NONE", optS (intS o S.timeToInt) (S.nextTimerTime s))
      val () = Harness.checkInt "no timers: pendingTimers" (0, S.pendingTimers s)
      val () = Harness.checkInt "empty ready queue" (0, S.readyCount s)
      val a = S.after s 7 (fn () => ())
      val b = S.after s 3 (fn () => ())
      val c = S.after s 5 (fn () => ())
      val () = S.soon s (fn () => ())
      val () = S.soon s (fn () => ())
      val () = Harness.checkInt "pendingTimers counts set timers" (3, S.pendingTimers s)
      val () = Harness.checkInt "readyCount counts queued thunks" (2, S.readyCount s)
      val () = Harness.checkString "nextTimerTime is the earliest"
                 ("SOME 3", optS (intS o S.timeToInt) (S.nextTimerTime s))
      val () = S.cancel b
      val () = Harness.checkInt "cancel lowers pendingTimers" (2, S.pendingTimers s)
      val () = S.cancel b
      val () = Harness.checkInt "a second cancel is not counted again" (2, S.pendingTimers s)
      val () = Harness.checkString "nextTimerTime skips a cancelled timer"
                 ("SOME 5", optS (intS o S.timeToInt) (S.nextTimerTime s))
      val () = S.run s
      val () = S.cancel a
      val () = S.cancel c
    in
      Harness.checkInt "cancel after firing does not disturb the count" (0, S.pendingTimers s);
      Harness.checkInt "ready queue drained" (0, S.readyCount s);
      Harness.checkBool "idle after run" (true, S.isIdle s)
    end

  (* ---- runUntil / advanceBy ---- *)

  fun testRunUntil () =
    let
      val s = S.new ()
      val log = newSLog ()
      fun note tag () = noteStr log (tag ^ "@" ^ clock s)
      val () = Harness.section "Scheduler.runUntil / advanceBy"
      val _ = S.after s 2 (note "a")
      val _ = S.after s 5 (fn () => (note "b" (); ignore (S.after s 1 (note "b1"))
                                    ; ignore (S.after s 10 (note "b2"))))
      val _ = S.after s 9 (note "c")
      val () = S.soon s (note "r")
      val () = S.runUntil s (S.timeFromInt 6)
      val () = Harness.checkStringList "runUntil fires what is due, in order"
                 (["r@0", "a@2", "b@5", "b1@6"], readSLog log)
      val () = Harness.checkString "runUntil leaves the clock at the limit" ("6", clock s)
      val () = Harness.checkInt "later timers stay pending" (2, S.pendingTimers s)
      val () = S.runUntil s (S.timeFromInt 3)
      val () = Harness.checkString "a limit in the past leaves the clock alone" ("6", clock s)
      val () = S.runUntil s (S.timeFromInt 8)
      val () = Harness.checkString "a limit with nothing due still moves the clock" ("8", clock s)
      val () = Harness.checkInt "and fires nothing" (4, List.length (readSLog log))
      val () = S.advanceBy s 1
      val () = Harness.checkStringList "advanceBy fires a timer due exactly at the limit"
                 (["r@0", "a@2", "b@5", "b1@6", "c@9"], readSLog log)
      val () = S.advanceBy s 0
      val () = Harness.checkString "advanceBy 0 keeps the clock" ("9", clock s)
      val () = Harness.checkString "advanceBy with a negative count raises"
                 ("Fail:Scheduler.advanceBy: negative delay", raised (fn () => S.advanceBy s ~1))
      val _ = S.after s 0 (note "now")
      val () = S.runUntil s (S.timeFromInt 8)
      val () = Harness.checkInt "a limit before now fires nothing, not even what is due now"
                 (5, List.length (readSLog log))
      val () = S.runUntil s (S.now s)
      val () = Harness.checkBool "a timer due now fires under runUntil now"
                 (true, List.last (readSLog log) = "now@9")
      val () = S.run s
    in
      Harness.checkStringList "run finishes the rest"
        (["r@0", "a@2", "b@5", "b1@6", "c@9", "now@9", "b2@15"], readSLog log);
      Harness.checkString "a timer set after runUntil is relative to the new clock"
        ("20", (ignore (S.after s 5 (fn () => ())); S.run s; clock s))
    end

  (* ---- every ---- *)

  fun testEvery () =
    let
      val s = S.new ()
      val log = newSLog ()
      val () = Harness.section "Scheduler.every"
      val t = S.every s 3 (fn () => noteStr log (clock s))
      val () = Harness.checkInt "a periodic timer counts as one" (1, S.pendingTimers s)
      val () = S.runUntil s (S.timeFromInt 10)
      val () = Harness.checkStringList "ticks at each multiple of the period"
                 (["3", "6", "9"], readSLog log)
      val () = Harness.checkBool "never idle while it is set" (false, S.isIdle s)
      val () = Harness.checkInt "still one pending" (1, S.pendingTimers s)
      val () = S.cancel t
      val () = Harness.checkInt "cancel removes it" (0, S.pendingTimers s)
      val () = S.run s
      val () = Harness.checkStringList "no tick after cancel" (["3", "6", "9"], readSLog log)
      val () = Harness.checkString "cancel lets run return without moving the clock" ("10", clock s)
      val () = S.cancel t
      val () = Harness.checkInt "cancelling twice is harmless" (0, S.pendingTimers s)

      (* cancelled from inside its own action *)
      val s2 = S.new ()
      val count = ref 0
      val self : S.timer option ref = ref NONE
      val () = self := SOME (S.every s2 2 (fn () =>
                 ( count := !count + 1
                 ; if !count = 4 then S.cancel (valOf (!self)) else () )))
      val () = S.run s2
      val () = Harness.checkInt "a timer can cancel itself from its action" (4, !count)
      val () = Harness.checkString "and stops at that tick" ("8", clock s2)

      (* cancelled by ready work before its first tick *)
      val s3 = S.new ()
      val hits = ref 0
      val p = S.every s3 1 (fn () => hits := !hits + 1)
      val _ = S.at s3 (S.timeFromInt 0) (fn () => ())
      val () = ignore (S.runSteps s3 1)
      val () = S.soon s3 (fn () => S.cancel p)
      val () = S.run s3
      val () = Harness.checkInt "cancelled before its first tick: never called" (0, !hits)

      (* two periodic timers: at a shared instant the tick that was armed
         first goes first (b armed its tick for 6 at time 3, a at time 4) *)
      val s4 = S.new ()
      val log4 = newSLog ()
      val pa = S.every s4 2 (fn () => noteStr log4 ("a" ^ clock s4))
      val pb = S.every s4 3 (fn () => noteStr log4 ("b" ^ clock s4))
      val () = S.runUntil s4 (S.timeFromInt 6)
      val () = (S.cancel pa; S.cancel pb)

      (* a raising action does not stop the period *)
      val s5 = S.new ()
      val seen = ref 0
      val caught = ref 0
      val () = S.setExnHandler s5 (fn _ => caught := !caught + 1)
      val p5 = S.every s5 1 (fn () => (seen := !seen + 1; raise Other))
      val () = S.runUntil s5 (S.timeFromInt 5)
      val () = S.cancel p5
    in
      Harness.checkStringList "two periodic timers interleave deterministically"
        (["a2", "b3", "a4", "b6", "a6"], readSLog log4);
      Harness.checkInt "a raising action keeps ticking" (5, !seen);
      Harness.checkInt "and each raise reaches the handler" (5, !caught);
      Harness.checkString "period 0 is refused"
        ("Fail:Scheduler.every: period must be positive",
         raised (fn () => S.every s 0 (fn () => ())));
      Harness.checkString "a negative period is refused"
        ("Fail:Scheduler.every: period must be positive",
         raised (fn () => S.every s ~4 (fn () => ())))
    end

  (* ---- exception handler ---- *)

  fun testExnHandler () =
    let
      val () = Harness.section "Scheduler.setExnHandler"
      val s = S.new ()
      val log = newSLog ()
      val () = S.soon s (fn () => noteStr log "one")
      val () = S.soon s (fn () => raise Boom "ready")
      val () = S.soon s (fn () => noteStr log "two")
      val _ = S.after s 4 (fn () => raise Boom "timer")
      val _ = S.after s 6 (fn () => noteStr log "three")
      val first = raised (fn () => S.run s)
      val () = Harness.checkString "default: the exception leaves run" ("Boom:ready", first)
      val () = Harness.checkStringList "work before the raise ran" (["one"], readSLog log)
      val () = S.setExnHandler s (fn e => noteStr log ("caught " ^ exnToS e))
      val () = S.run s
      val () = Harness.checkStringList "with a handler the run goes on"
                 (["one", "two", "caught Boom:timer", "three"], readSLog log)
      val () = Harness.checkString "and reaches the last timer" ("6", clock s)
      val () = S.soon s (fn () => raise Boom "again")
      val () = Harness.checkInt "runSteps counts a handled raise as a step" (1, S.runSteps s 5)
      val () = S.soon s (fn () => raise Boom "until")
      val () = S.runUntil s (S.timeFromInt 7)
      val () = Harness.checkBool "runUntil uses the handler too"
                 (true, List.last (readSLog log) = "caught Boom:until")
      val () = S.setExnHandler s (fn _ => raise Other)
      val () = S.soon s (fn () => raise Boom "x")
      val () = Harness.checkString "an exception raised by the handler is not caught"
                 ("Other", raised (fn () => S.run s))
      val () = S.clearExnHandler s
      val () = S.soon s (fn () => raise Boom "cleared")
    in
      Harness.checkString "a handler set by a thunk does not apply to the run in progress"
        ("Boom:y", raised (fn () =>
           let val s2 = S.new ()
           in S.soon s2 (fn () => S.setExnHandler s2 (fn _ => ()));
              S.soon s2 (fn () => raise Boom "y");
              S.run s2 end));
      Harness.checkString "a handler cleared by a thunk no longer applies"
        ("Boom:z", raised (fn () =>
           let val s2 = S.new ()
           in S.setExnHandler s2 (fn _ => ());
              S.soon s2 (fn () => raise Boom "handled");
              S.soon s2 (fn () => S.clearExnHandler s2);
              S.soon s2 (fn () => raise Boom "z");
              S.runUntil s2 (S.timeFromInt 1) end));
      Harness.checkString "clearExnHandler restores the default"
        ("Boom:cleared", raised (fn () => S.run s));
      Harness.checkBool "the scheduler is usable after an escaped exception"
        (true, (S.soon s (fn () => noteStr log "after"); S.run s;
                List.last (readSLog log) = "after"))
    end

  (* ---- timer order against a sorting oracle ---- *)

  (* Insertion sort on (time, seq) pairs: the specification of firing order. *)
  fun sortPairs xs =
    let
      fun earlier ((t1, q1), (t2, q2)) = t1 < t2 orelse (t1 = t2 andalso q1 < q2)
      fun ins (x, []) = [x]
        | ins (x, y :: ys) = if earlier (x, y) then x :: y :: ys else y :: ins (x, ys)
    in
      List.foldl ins [] xs
    end

  fun oracleCase rng =
    let
      val s = S.new ()
      val n = 1 + rng 60
      val fired : (int * int) list ref = ref []
      val timers =
        List.tabulate (n, fn i =>
          let val t = rng 25
          in (t, i, S.at s (S.timeFromInt t) (fn () =>
                      fired := (S.timeToInt (S.now s), i) :: !fired)) end)
      val cancelled = List.map (fn _ => rng 3 = 0) timers
      val () = ListPair.app (fn ((_, _, tm), c) => if c then S.cancel tm else ())
                            (timers, cancelled)
      val expected =
        sortPairs (List.mapPartial (fn x => x)
          (ListPair.map (fn ((t, i, _), c) => if c then NONE else SOME (t, i))
                        (timers, cancelled)))
      val () = S.run s
    in
      List.rev (!fired) = expected
      andalso S.pendingTimers s = 0
    end

  fun testOracle () =
    let
      val rng = newRng 0w2024
      fun loop (0, bad) = bad
        | loop (n, bad) = loop (n - 1, if oracleCase rng then bad else bad + 1)
    in
      Harness.section "Scheduler timer order";
      Harness.checkInt "500 random timer sets fire in (time, creation) order" (0, loop (500, 0))
    end

  (* Timers set and cancelled while the scheduler runs, against a model that
     keeps the pending set as a plain list. *)
  fun interleavedCase rng =
    let
      val s = S.new ()
      val model : (int * int * S.timer) list ref = ref []
      val fired : (int * int) list ref = ref []
      val expect : (int * int) list ref = ref []
      val seq = ref 0
      fun add () =
        let
          val i = !seq
          val t = S.timeToInt (S.now s) + rng 20
          val tm = S.at s (S.timeFromInt t) (fn () => fired := (t, i) :: !fired)
        in
          seq := i + 1;
          model := (t, i, tm) :: !model
        end
      fun cancelOne () =
        case !model of
            [] => ()
          | m =>
              let val (_, i, tm) = List.nth (m, rng (List.length m))
              in S.cancel tm; model := List.filter (fn (_, j, _) => j <> i) m end
      (* fire the model's earliest and the scheduler's next; they must agree *)
      fun fireOne () =
        case sortPairs (List.map (fn (t, i, _) => (t, i)) (!model)) of
            [] => ()
          | (t, i) :: _ =>
              ( expect := (t, i) :: !expect
              ; model := List.filter (fn (_, j, _) => j <> i) (!model)
              ; ignore (S.runSteps s 1) )
      fun ops 0 = ()
        | ops k =
            ( (case rng 6 of
                   0 => cancelOne ()
                 | 1 => fireOne ()
                 | 2 => fireOne ()
                 | _ => add ())
            ; ops (k - 1) )
      val () = ops (20 + rng 200)
      val okCount = S.pendingTimers s = List.length (!model)
      val rest = sortPairs (List.map (fn (t, i, _) => (t, i)) (!model))
      val () = S.run s
    in
      okCount andalso List.rev (!fired) = List.rev (!expect) @ rest
    end

  fun testInterleaved () =
    let
      val rng = newRng 0w77
      fun loop (0, bad) = bad
        | loop (n, bad) = loop (n - 1, if interleavedCase rng then bad else bad + 1)
    in
      Harness.checkInt "300 runs of interleaved set/cancel/fire match a list model"
        (0, loop (300, 0))
    end

  (* Many timers, most of them cancelled, set in phases with firing between
     them. That is what fills the heap of far timers with cancelled ones and
     makes it rebuild itself, at sizes and shapes that differ from run to run.
     Every phase is checked against a sorted list of the live timers. *)
  fun cancelHeavyCase rng =
    let
      val s = S.new ()
      val span = case rng 3 of 0 => 7 | 1 => 300 | _ => 100000
      val cancelIn10 = 4 + rng 6
      val live : (int * int * S.timer) list ref = ref []
      val fired : (int * int) list ref = ref []
      val seq = ref 0
      fun add () =
        let
          val i = !seq
          val t = S.timeToInt (S.now s) + rng span
          val tm = S.at s (S.timeFromInt t) (fn () => fired := (t, i) :: !fired)
        in
          seq := i + 1;
          live := (t, i, tm) :: !live
        end
      fun adds 0 = () | adds k = (add (); adds (k - 1))
      fun cancelSome () =
        live := List.filter (fn (_, _, tm) =>
                  if rng 10 < cancelIn10 then (S.cancel tm; false) else true) (!live)
      fun split (0, xs, acc) = (List.rev acc, xs)
        | split (_, [], acc) = (List.rev acc, [])
        | split (k, x :: xs, acc) = split (k - 1, xs, x :: acc)
      (* fire k timers, or all if k is negative; compare with the model *)
      fun fire k =
        let
          val sorted = sortPairs (List.map (fn (t, i, _) => (t, i)) (!live))
          val (due, _) = split (if k < 0 then List.length sorted else k, sorted, [])
          val () = fired := []
          val () = if k < 0 then S.run s else ignore (S.runSteps s k)
          val dueIds = List.map #2 due
        in
          live := List.filter (fn (_, i, _) => not (List.exists (fn j => i = j) dueIds)) (!live);
          List.rev (!fired) = due
          andalso S.pendingTimers s = List.length (!live)
        end
      fun phases 0 = true
        | phases n =
            ( adds (30 + rng 150)
            ; cancelSome ()
            ; adds (rng 60)
            ; S.pendingTimers s = List.length (!live)
              andalso fire (rng 40) andalso phases (n - 1) )
    in
      phases 6 andalso fire ~1 andalso S.isIdle s
    end

  fun testCancelHeavy () =
    let
      val rng = newRng 0w4099
      fun loop (0, bad) = bad
        | loop (n, bad) = loop (n - 1, if cancelHeavyCase rng then bad else bad + 1)
    in
      Harness.checkInt "150 cancel-heavy runs match a list model" (0, loop (150, 0))
    end

  (* A scheduler that has held many timers, drained, and is used again. *)
  fun testReuse () =
    let
      val s = S.new ()
      val log = newLog ()
      fun burst (base, n) =
        let fun go i = if i >= n then () else
              (ignore (S.after s (i * 37 mod 101) (fn () => noteTo log (base + i))); go (i + 1))
        in go 0 end
      fun expected (base, n) =
        List.map (fn (_, i) => base + i)
                 (sortPairs (List.tabulate (n, fn i => (i * 37 mod 101, i))))
      val () = burst (0, 400)
      val () = Harness.checkString "earliest of 400" ("SOME 0", optS (intS o S.timeToInt) (S.nextTimerTime s))
      val _ = S.runSteps s 399
      val () = Harness.checkString "the last of 400 is still announced"
                 ("SOME 100", optS (intS o S.timeToInt) (S.nextTimerTime s))
      val () = Harness.checkBool "and keeps the scheduler from being idle" (false, S.isIdle s)
      val () = S.run s
      val () = Harness.checkInt "nothing left" (0, S.pendingTimers s)
      val () = Harness.checkString "no next timer" ("NONE", optS (intS o S.timeToInt) (S.nextTimerTime s))
      val () = burst (1000, 5)
      val () = S.run s
      val () = burst (2000, 300)
      val () = S.run s
    in
      Harness.checkBool "400, then 5, then 300 timers on one scheduler fire in order"
        (true, readLog log = expected (0, 400) @ expected (1000, 5) @ expected (2000, 300))
    end

  (* All far timers cancelled: the scheduler is idle and the clock stays. *)
  fun testAllCancelled () =
    let
      val s = S.new ()
      val timers = List.tabulate (500, fn i => S.after s (10 + i) (fn () => ()))
      val () = List.app S.cancel timers
      val idle = S.isIdle s
      val () = S.run s
      val stays = clock s
      val p = S.every s 4 (fn () => ())
      val many = List.tabulate (500, fn i => S.after s (10 + i) (fn () => ()))
      val counted = S.pendingTimers s
      val () = (S.cancel p; List.app S.cancel many)
    in
      Harness.checkBool "500 cancelled timers leave the scheduler idle" (true, idle);
      Harness.checkString "and do not move the clock" ("0", stays);
      Harness.checkInt "a periodic timer among 500 others counts as one" (501, counted);
      Harness.checkBool "idle again once all are cancelled" (true, S.isIdle s)
    end

  (* ---- the heap at size ---- *)

  fun testLarge () =
    let
      val n = 100000
      val () = Harness.section "Scheduler at 100,000 timers"

      (* ascending fire times *)
      val s = S.new ()
      val count = ref 0
      val inOrder = ref true
      val last = ref ~1
      fun hit i () = (if i > !last then () else inOrder := false; last := i; count := !count + 1)
      fun setAsc i = if i >= n then () else (ignore (S.after s i (hit i)); setAsc (i + 1))
      val () = setAsc 0
      val () = Harness.checkInt "ascending: all pending" (n, S.pendingTimers s)
      val () = S.run s
      val () = Harness.checkInt "ascending: all fire" (n, !count)
      val () = Harness.checkBool "ascending: in order" (true, !inOrder)

      (* descending fire times *)
      val s2 = S.new ()
      val count2 = ref 0
      val sorted2 = ref true
      val last2 = ref ~1
      fun hit2 t () = (if t >= !last2 then () else sorted2 := false; last2 := t; count2 := !count2 + 1)
      fun setDesc i = if i < 0 then () else (ignore (S.after s2 i (hit2 i)); setDesc (i - 1))
      val () = setDesc (n - 1)
      val () = S.run s2
      val () = Harness.checkInt "descending: all fire" (n, !count2)
      val () = Harness.checkBool "descending: by time" (true, !sorted2)

      (* random times, nine in ten cancelled: only the rest fire, in order *)
      val s3 = S.new ()
      val rng = newRng 0w5
      val count3 = ref 0
      val sorted3 = ref true
      val last3 = ref (~1, ~1)
      fun hit3 (t, i) () =
        ( if t > #1 (!last3) orelse (t = #1 (!last3) andalso i > #2 (!last3))
          then () else sorted3 := false
        ; last3 := (t, i); count3 := !count3 + 1 )
      val timers = List.tabulate (n, fn i =>
                     let val t = rng 5000 in S.after s3 t (hit3 (t, i)) end)
      fun cancelMost (_, []) = ()
        | cancelMost (i, tm :: rest) =
            ((if i mod 10 = 0 then () else S.cancel tm); cancelMost (i + 1, rest))
      val () = cancelMost (0, timers)
      val () = Harness.checkInt "cancelled timers leave the pending count" (n div 10, S.pendingTimers s3)
      (* setting one more timer lets the heap drop its tombstones *)
      val _ = S.after s3 6000 (fn () => ())
      val () = Harness.checkInt "the count is the same after the heap rebuild" (n div 10 + 1, S.pendingTimers s3)
      val () = S.run s3
      val () = Harness.checkInt "only the live timers fire" (n div 10, !count3)
      val () = Harness.checkBool "in (time, creation) order" (true, !sorted3)

      (* same instant: creation order *)
      val s4 = S.new ()
      val next = ref 0
      val fifo = ref true
      fun hit4 i () = (if i = !next then () else fifo := false; next := i + 1)
      fun setSame i = if i >= n then () else (ignore (S.after s4 1 (hit4 i)); setSame (i + 1))
      val () = setSame 0
      val () = S.run s4
    in
      Harness.checkBool "100,000 timers at one instant fire in creation order"
        (true, !fifo andalso !next = n)
    end

  fun testCancelSameInstant () =
    let
      val s = S.new ()
      val ran = ref false
      val victim : S.timer option ref = ref NONE
      val _ = S.at s (S.timeFromInt 1) (fn () => S.cancel (valOf (!victim)))
      val () = victim := SOME (S.at s (S.timeFromInt 1) (fn () => ran := true))
      val () = S.run s
    in
      Harness.checkBool "a timer can cancel a later timer due at the same instant"
        (false, !ran)
    end

  fun run () =
    ( testResult ()
    ; testTime ()
    ; testInspect ()
    ; testRunUntil ()
    ; testEvery ()
    ; testExnHandler ()
    ; testOracle ()
    ; testInterleaved ()
    ; testCancelHeavy ()
    ; testReuse ()
    ; testAllCancelled ()
    ; testCancelSameInstant ()
    ; testLarge () )
end
