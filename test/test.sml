(* test.sml

   AsyncResult + Scheduler tests. Future and Async tests live in
   test_future.sml and test_async.sml; entry.sml orchestrates all three.

   Everything is deterministic, so assertions check exact ordering and
   values, including edge cases: cancellation, clock advancement, runSteps,
   negative/past time guards, and idle detection. *)

structure ResultAndSchedulerTests :>
sig
  val run : unit -> unit
end =
struct
  structure R = AsyncResult
  structure S = Scheduler
  open Support

  (* ---- AsyncResult ---- *)

  fun testResult () =
    ( Harness.section "AsyncResult"
    ; Harness.checkBool "isOk on Ok" (true, R.isOk (R.ok 1))
    ; Harness.checkBool "isOk on Error" (false, R.isOk (R.error Other))
    ; Harness.checkBool "isError on Error" (true, R.isError (R.error Other))
    ; Harness.checkInt "get on Ok" (5, R.get (R.ok 5))
    ; Harness.checkRaises "get on Error raises" (fn () => R.get (R.error Other))
    ; Harness.checkInt "map over Ok" (6, R.get (R.map (fn x => x + 1) (R.ok 5)))
    ; Harness.checkBool "map over Error stays Error"
        (true, R.isError (R.map (fn x => x + 1) (R.error Other)))
    ; Harness.checkInt "bind over Ok"
        (50, R.get (R.bind (R.ok 5) (fn x => R.ok (x * 10))))
    ; Harness.checkBool "bind over Error short-circuits"
        (true, R.isError (R.bind (R.error Other) (fn x => R.ok (x * 10))))
    ; Harness.checkBool "mapError rewrites Error"
        (true, case R.mapError (fn _ => Boom "x") (R.error Other) of
                   R.Error (Boom _) => true | _ => false)
    ; Harness.checkInt "mapError leaves Ok untouched"
        (7, R.get (R.mapError (fn _ => Boom "x") (R.ok 7)))
    ; Harness.checkInt "capture returns Ok for normal thunk"
        (3, R.get (R.capture (fn () => 1 + 2)))
    ; Harness.checkBool "capture turns raise into Error"
        (true, R.isError (R.capture (fn () => raise Other)))
    )

  (* ---- Scheduler ---- *)

  fun testFifo () =
    let val s = S.new () val log = newLog ()
    in
      S.soon s (fn () => noteTo log 1);
      S.soon s (fn () => noteTo log 2);
      S.soon s (fn () => noteTo log 3);
      S.run s;
      Harness.checkIntList "soon-thunks run FIFO" ([1,2,3], readLog log)
    end

  fun testNestedSoon () =
    let val s = S.new () val log = newLog ()
    in
      S.soon s (fn () =>
        ( noteTo log 1
        ; S.soon s (fn () => noteTo log 3)
        ; S.soon s (fn () => noteTo log 4) ));
      S.soon s (fn () => noteTo log 2);
      S.run s;
      Harness.checkIntList "nested soon preserves FIFO across batches"
        ([1,2,3,4], readLog log)
    end

  fun testTimerOrder () =
    let val s = S.new () val log = newLog ()
    in
      ignore (S.after s 30 (fn () => noteTo log 30));
      ignore (S.after s 10 (fn () => noteTo log 10));
      ignore (S.after s 10 (fn () => noteTo log 11));
      ignore (S.after s 20 (fn () => noteTo log 20));
      S.run s;
      Harness.checkIntList "timers fire by (time, insertion order)"
        ([10,11,20,30], readLog log)
    end

  fun testClockAdvances () =
    let val s = S.new () val seen = ref ~1
    in
      ignore (S.after s 42 (fn () => seen := S.timeToInt (S.now s)));
      S.run s;
      Harness.checkInt "clock advances to timer time" (42, !seen)
    end

  fun testStartTime () =
    let val s = S.new ()
    in Harness.checkInt "clock starts at zero" (0, S.timeToInt (S.now s)) end

  fun testClockMonotonic () =
    let val s = S.new () val times = newLog ()
    in
      ignore (S.after s 5  (fn () => noteTo times (S.timeToInt (S.now s))));
      ignore (S.after s 5  (fn () => noteTo times (S.timeToInt (S.now s))));
      ignore (S.after s 15 (fn () => noteTo times (S.timeToInt (S.now s))));
      S.run s;
      Harness.checkIntList "now reflects each timer's fire time"
        ([5,5,15], readLog times)
    end

  fun testTimerChainsTimer () =
    let val s = S.new () val log = newLog ()
    in
      ignore (S.after s 10 (fn () =>
        ( noteTo log (S.timeToInt (S.now s))
        ; ignore (S.after s 5 (fn () => noteTo log (S.timeToInt (S.now s)))) )));
      S.run s;
      Harness.checkIntList "timer scheduled from timer uses advanced clock"
        ([10,15], readLog log)
    end

  fun testCancelBeforeFire () =
    let val s = S.new () val log = newLog ()
        val t = S.after s 10 (fn () => noteTo log 10)
    in
      ignore (S.after s 20 (fn () => noteTo log 20));
      S.cancel t;
      S.run s;
      Harness.checkIntList "cancelled timer does not fire" ([20], readLog log)
    end

  fun testCancelIdempotent () =
    let val s = S.new () val log = newLog ()
        val t = S.after s 10 (fn () => noteTo log 10)
    in
      S.cancel t; S.cancel t; S.cancel t;
      ignore (S.after s 20 (fn () => noteTo log 20));
      S.run s;
      Harness.checkIntList "double cancel is harmless" ([20], readLog log)
    end

  fun testCancelFromCallback () =
    let val s = S.new () val log = newLog ()
        val later = ref NONE
    in
      ignore (S.after s 5 (fn () =>
        ( noteTo log 5
        ; case !later of SOME t => S.cancel t | NONE => () )));
      later := SOME (S.after s 10 (fn () => noteTo log 10));
      S.run s;
      Harness.checkIntList "a callback can cancel a pending timer"
        ([5], readLog log)
    end

  fun testRunStepsPartial () =
    let val s = S.new () val log = newLog ()
    in
      S.soon s (fn () => noteTo log 1);
      S.soon s (fn () => noteTo log 2);
      S.soon s (fn () => noteTo log 3);
      let val ran = S.runSteps s 2
      in
        Harness.checkInt "runSteps runs requested count" (2, ran);
        Harness.checkIntList "runSteps ran only first two" ([1,2], readLog log);
        ignore (S.runSteps s 10);
        Harness.checkIntList "remaining step runs afterwards"
          ([1,2,3], readLog log)
      end
    end

  fun testRunStepsAdvancesClock () =
    let val s = S.new () val log = newLog ()
    in
      ignore (S.after s 7 (fn () => noteTo log 7));
      let val ran = S.runSteps s 5
      in
        Harness.checkInt "runSteps fires a timer as one step" (1, ran);
        Harness.checkIntList "timer fired via runSteps" ([7], readLog log)
      end
    end

  fun testIsIdle () =
    let val s = S.new ()
    in
      Harness.checkBool "fresh scheduler is idle" (true, S.isIdle s);
      S.soon s (fn () => ());
      Harness.checkBool "scheduler with ready work is not idle"
        (false, S.isIdle s);
      S.run s;
      Harness.checkBool "scheduler idle again after run" (true, S.isIdle s)
    end

  fun testIsIdleCancelledTimer () =
    let val s = S.new ()
        val t = S.after s 10 (fn () => ())
    in
      Harness.checkBool "pending timer means not idle" (false, S.isIdle s);
      S.cancel t;
      Harness.checkBool "only-cancelled timers counts as idle"
        (true, S.isIdle s)
    end

  fun testAfterNegativeRaises () =
    let val s = S.new ()
    in
      Harness.checkRaises "after with negative delay raises"
        (fn () => S.after s ~1 (fn () => ()))
    end

  fun testAtPastRaises () =
    let val s = S.new ()
    in
      ignore (S.after s 10 (fn () => ()));
      S.run s;
      Harness.checkRaises "at in the past raises"
        (fn () => S.at s (S.timeFromInt 5) (fn () => ()))
    end

  fun testAfterZeroFiresAtNow () =
    let val s = S.new () val log = newLog ()
    in
      S.soon s (fn () => noteTo log 1);
      ignore (S.after s 0 (fn () => noteTo log 2));
      S.run s;
      Harness.checkIntList "after 0 runs after current ready work"
        ([1,2], readLog log);
      Harness.checkInt "clock stays at 0 for after-0 timer"
        (0, S.timeToInt (S.now s))
    end

  (* the clock must not depend on the width of the compiler's int *)
  fun testClockPastInt32 () =
    let
      val s = S.new ()
      val seen = ref (S.timeFromInt 0)
      val max32 = 2147483647
      val () = ignore (S.after s 1 (fn () =>
        ignore (S.after s max32 (fn () => seen := S.now s))))
      val () = S.run s handle Overflow => ()
      val expected = IntInf.fromInt max32 + 1
    in
      Harness.checkString "clock passes 2^31 - 1"
        (IntInf.toString expected, IntInf.toString (S.timeToLarge (!seen)));
      Harness.checkBool "timeFromLarge inverts timeToLarge"
        (true, S.timeFromLarge expected = !seen);
      Harness.checkBool "timeLess past 2^31 - 1"
        (true, S.timeLess (S.timeFromInt max32, !seen));
      Harness.checkInt "timeToInt at 2^31 - 1"
        (max32, S.timeToInt (S.timeAdd (S.timeFromInt 0, max32)))
    end

  fun run () =
    ( testResult ()
    ; Harness.section "Scheduler"
    ; testFifo ()
    ; testNestedSoon ()
    ; testTimerOrder ()
    ; testClockAdvances ()
    ; testStartTime ()
    ; testClockMonotonic ()
    ; testClockPastInt32 ()
    ; testTimerChainsTimer ()
    ; testCancelBeforeFire ()
    ; testCancelIdempotent ()
    ; testCancelFromCallback ()
    ; testRunStepsPartial ()
    ; testRunStepsAdvancesClock ()
    ; testIsIdle ()
    ; testIsIdleCancelledTimer ()
    ; testAfterNegativeRaises ()
    ; testAtPastRaises ()
    ; testAfterZeroFiresAtNow ()
    )
end
