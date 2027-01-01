(* test_async_ext.sml

   Tests for the Async additions: scheduler access (now, yield, sleepUntil,
   fromCallback, attempt), the extra combinators, time limits and retry,
   cancellable operations, and law checks over generated programs. *)

(* `open Async` and `open Future` are the documented way to get at the
   operators, so they must not hide a Basis name that they used to leave alone.
   This fails to compile if they hide `ignore`. *)
structure OpenCheck =
struct
  local
    open Async
    infix >>=
  in
    fun viaAsync () =
      ( ignore (runToCompletion (sleep 1 >>= (fn () => return 1)))
      ; "ok" )
  end
  local
    open Future
  in
    fun viaFuture () = (ignore (resolved (Scheduler.new ()) 1); "ok")
  end
end

structure AsyncExtTests :>
sig
  val run : unit -> unit
end =
struct
  open Ext
  structure C = Cancel
  infix >>=
  val op >>= = A.>>=

  val timeS = intS o S.timeToInt

  (* Start on s, drive only until the result is known, show it and the clock. *)
  fun untilResolved show s prog =
    let val f = A.start s prog
    in optS (resToS show) (A.runUntilResolved s f) ^ " @" ^ clock s end

  (* ---- scheduler access ---- *)

  fun testAccess () =
    let
      val () = Harness.section "Async: now / yield / sleepUntil / suspend"
      val s = S.new ()
      val log = newSLog ()
      fun worker name =
        A.delay (fn () => noteStr log (name ^ "1")) >>= (fn () =>
        A.yield >>= (fn () =>
        A.delay (fn () => noteStr log (name ^ "2"))))
      val _ = A.start s (worker "a")
      val _ = A.start s (worker "b")
      val () = S.run s

      val log2 = newSLog ()
      fun plain name =
        A.delay (fn () => noteStr log2 (name ^ "1")) >>= (fn () =>
        A.delay (fn () => noteStr log2 (name ^ "2")))
      val s2 = S.new ()
      val _ = A.start s2 (plain "a")
      val _ = A.start s2 (plain "b")
      val () = S.run s2

      val built = ref 0
      val lazy = A.suspend (fn () => (built := !built + 1; A.return (!built)))
      val builtBefore = !built
    in
      Harness.checkString "now reads the clock where it runs"
        ("Ok 5 @5", runShow timeS (A.sleep 5 >>= (fn () => A.now)));
      Harness.checkString "now at the start is zero" ("Ok 0 @0", runShow timeS A.now);
      Harness.checkStringList "yield lets the other computation in"
        (["a1", "b1", "a2", "b2"], readSLog log);
      Harness.checkStringList "without yield each runs straight through"
        (["a1", "a2", "b1", "b2"], readSLog log2);
      Harness.checkString "yield does not move the clock" ("Ok () @0", runShow unitS A.yield);
      Harness.checkString "sleepUntil waits for the given time"
        ("Ok 7 @7", runShow timeS (A.sleepUntil (S.timeFromInt 7) >>= (fn () => A.now)));
      Harness.checkString "sleepUntil a past time continues at the current time"
        ("Ok 5 @5", runShow timeS
           (A.sleep 5 >>= (fn () => A.sleepUntil (S.timeFromInt 3)) >>= (fn () => A.now)));
      Harness.checkInt "suspend builds nothing until run" (0, builtBefore);
      Harness.checkString "suspend builds when run" ("Ok 1 @0", runShow intS lazy);
      Harness.checkString "and again on each run" ("Ok 2 @0", runShow intS lazy);
      Harness.checkString "suspend captures a raise"
        ("Error Boom:s @0", runShow intS (A.suspend (fn () => raise Boom "s")));
      Harness.checkString "fromResult Ok" ("Ok 3 @0", runShow intS (A.fromResult (R.Ok 3)));
      Harness.checkString "fromResult Error"
        ("Error Other @0", runShow intS (A.fromResult (R.Error Other)));
      Harness.checkString "attempt turns success into a value"
        ("Ok Ok 4 @0", runShow (resToS intS) (A.attempt (A.return 4)));
      Harness.checkString "attempt turns failure into a value"
        ("Ok Error Boom:a @2", runShow (resToS intS)
           (A.attempt (A.sleep 2 >>= (fn () => A.fail (Boom "a")))));
      Harness.checkString "prefix bind sequences like >>="
        ("Ok 9 @1", runShow intS (A.bind (A.sleep 1) (fn () => A.bind (A.return 4) (fn x => A.return (x + 5)))))
    end

  fun testFromCallback () =
    let
      val () = Harness.section "Async.fromCallback"
      val calls = ref 0
      val later =
        A.fromCallback (fn s => fn cb =>
          ignore (S.after s 4 (fn () => (calls := !calls + 1; cb (R.Ok 40)))))
      val twice =
        A.fromCallback (fn s => fn cb =>
          ( ignore (S.after s 2 (fn () => cb (R.Ok 1)))
          ; ignore (S.after s 3 (fn () => cb (R.Ok 2)))
          ; ignore (S.after s 5 (fn () => cb (R.Error Other))) ))
      val log = newLog ()
      val counted = A.tap (noteTo log) twice
      val r1 = runShow intS counted
    in
      Harness.checkString "a callback called during registration"
        ("Ok 1 @0", runShow intS (A.fromCallback (fn _ => fn cb => cb (R.Ok 1))));
      Harness.checkString "a callback called later" ("Ok 40 @4", runShow intS later);
      Harness.checkInt "the registration ran once" (1, !calls);
      Harness.checkString "an error passed to the callback"
        ("Error Boom:cb @0", runShow intS (A.fromCallback (fn _ => fn cb => cb (R.Error (Boom "cb")))));
      Harness.checkString "only the first call counts" ("Ok 1 @5", r1);
      Harness.checkIntList "the continuation ran once" ([1], readLog log);
      Harness.checkString "a raise before any call becomes the failure"
        ("Error Boom:reg @0", runShow intS (A.fromCallback (fn _ => fn _ => raise Boom "reg")));
      Harness.checkString "a raise after a call keeps the call's outcome"
        ("Ok 8 @0", runShow intS (A.fromCallback (fn _ => fn cb => (cb (R.Ok 8); raise Boom "after"))));
      Harness.checkString "two calls during registration: the first counts"
        ("Ok 1 @0", runShow intS (A.fromCallback (fn _ => fn cb => (cb (R.Ok 1); cb (R.Ok 2)))));
      Harness.checkString "a callback never called leaves the result pending"
        ("pending @0", runShow intS (A.fromCallback (fn _ => fn _ => ())))
    end

  fun testRunning () =
    let
      val () = Harness.section "Async.runUntilResolved / runToCompletion"
      val s = S.new ()
      val _ = S.after s 10 (fn () => ())
      val shown = untilResolved intS s (A.sleep 3 >>= (fn () => A.return 1))
      val left = S.pendingTimers s
      val s2 = S.new ()
      val (_, never) = F.promise s2 : int F.promise * int F.future
      val _ = S.after s2 6 (fn () => ())
    in
      Harness.checkString "runUntilResolved stops when the future resolves" ("SOME Ok 1 @3", shown);
      Harness.checkInt "and leaves later work queued" (1, left);
      Harness.checkString "runUntilResolved gives NONE when the scheduler goes idle first"
        ("NONE @6", untilResolved intS s2 (A.fromFuture never));
      Harness.checkString "runUntilResolved on a resolved future does not step"
        ("SOME Ok 2 @0", let val s3 = S.new () val _ = S.after s3 9 (fn () => ())
                         in untilResolved intS s3 (A.return 2) end);
      Harness.checkString "runToCompletion of a computation that never resolves raises Fail"
        ("Fail:Async.runToCompletion: computation never resolved",
         raised (fn () => A.runToCompletion (A.fromFuture never)));
      Harness.checkString "race [] fails with Empty"
        ("Error Empty @0", runShow intS (A.race []))
    end

  (* ---- combinators ---- *)

  fun testCombinators () =
    let
      val () = Harness.section "Async: map2 / tap / void / finally / bracket / forever"
      val log = newSLog ()
      fun note s = A.delay (fn () => noteStr log s)
      fun after n x = A.sleep n >>= (fn () => A.return x)
      val r1 = runShow intS (A.finally (after 2 5) (note "cleanup-ok"))
      val r2 = runShow intS (A.finally (A.sleep 1 >>= (fn () => A.fail (Boom "body"))) (note "cleanup-err"))
      val r3 = runShow intS (A.finally (after 1 5) (A.sleep 2 >>= (fn () => A.fail (Boom "cleanup"))))
      val r4 = runShow intS (A.finally (A.fail (Boom "body")) (A.fail (Boom "cleanup")))
      val l1 = readSLog log

      val log2 = newSLog ()
      fun n2 s = noteStr log2 s
      fun resource name = A.delay (fn () => (n2 ("open " ^ name); name))
      fun close name = A.delay (fn () => n2 ("close " ^ name))
      val b1 = runShow intS (A.bracket (resource "r1") close
                 (fn name => (n2 ("use " ^ name); after 3 (String.size name))))
      val b2 = runShow intS (A.bracket (resource "r2") close (fn _ => A.fail (Boom "use")))
      val b3 = runShow intS (A.bracket (resource "r3") close (fn _ => raise Boom "use-raise"))
      val b4 = runShow intS (A.bracket (A.fail (Boom "acquire")) close (fn _ => A.return 0))
      val b5 = runShow intS (A.bracket (resource "r5") (fn _ => A.fail (Boom "release")) (fn _ => A.return 0))
      val b6 = runShow intS (A.bracket (resource "r6") (fn _ => raise Boom "release-raise") (fn _ => A.return 0))

      val count = ref 0
      val ticking =
        A.forever (A.sleep 1 >>= (fn () =>
          ( count := !count + 1
          ; if !count = 5 then A.fail (Boom "stop") else A.return () )))
      val spin = ref 0
      val spinning =
        A.forever (A.delay (fn () =>
          (spin := !spin + 1; if !spin = 1000000 then raise Other else ())))
      val seen = newLog ()
    in
      Harness.checkString "map2 runs both sides concurrently"
        ("Ok 8 @5", runShow intS (A.map2 (op +) (after 3 3, after 5 5)));
      Harness.checkString "map2 captures a raise from the function"
        ("Error Boom:f @1", runShow intS (A.map2 (fn (_ : int, _ : int) => raise Boom "f") (after 1 1, after 1 1)));
      Harness.checkString "tap passes the value through" ("Ok 6 @2", runShow intS (A.tap (noteTo seen) (after 2 6)));
      Harness.checkIntList "tap ran its effect" ([6], readLog seen);
      Harness.checkString "a raising tap fails"
        ("Error Boom:t @0", runShow intS (A.tap (fn _ => raise Boom "t") (A.return 1)));
      Harness.checkString "void drops the value" ("Ok () @2", runShow unitS (A.void (after 2 6)));
      Harness.checkString "void keeps a failure"
        ("Error Other @0", runShow unitS (A.void (A.fail Other : int A.async)));
      Harness.checkString "finally keeps a success" ("Ok 5 @2", r1);
      Harness.checkString "finally keeps a failure" ("Error Boom:body @1", r2);
      Harness.checkStringList "cleanup ran in both cases" (["cleanup-ok", "cleanup-err"], l1);
      Harness.checkString "a failing cleanup replaces a success" ("Error Boom:cleanup @3", r3);
      Harness.checkString "a failing cleanup replaces a failure" ("Error Boom:cleanup @0", r4);
      Harness.checkString "bracket returns what use returns" ("Ok 2 @3", b1);
      Harness.checkString "bracket with a failing use" ("Error Boom:use @0", b2);
      Harness.checkString "bracket with a raising use" ("Error Boom:use-raise @0", b3);
      Harness.checkString "bracket with a failing acquire" ("Error Boom:acquire @0", b4);
      Harness.checkString "bracket with a failing release" ("Error Boom:release @0", b5);
      Harness.checkString "bracket with a raising release" ("Error Boom:release-raise @0", b6);
      Harness.checkStringList "release runs after use, whatever use did, and not without acquire"
        (["open r1", "use r1", "close r1", "open r2", "close r2", "open r3", "close r3", "open r5", "open r6"],
         readSLog log2);
      Harness.checkString "forever repeats until a failure" ("Error Boom:stop @5", runShow unitS ticking);
      Harness.checkInt "with one body run per round" (5, !count);
      Harness.checkString "a million rounds that never suspend do not grow the stack"
        ("Error Other @0", runShow unitS spinning)
    end

  fun testTraverse () =
    let
      val () = Harness.section "Async: sequence / traverse / parTraverse / any / allSettled"
      val log = newSLog ()
      fun job x = A.sleep x >>= (fn () => (noteStr log (intS x); A.return (x * 10)))
      val t1 = runShow (listS intS) (A.traverse job [3, 1, 2])
      val l1 = readSLog log
      val log2 = newSLog ()
      fun job2 x = if x = 2 then A.fail (Boom "two")
                   else A.delay (fn () => (noteStr log2 (intS x); x))
      val t2 = runShow (listS intS) (A.traverse job2 [1, 2, 3])

      (* parTraverse: track how many run at once *)
      fun tracked () =
        let
          val running = ref 0
          val peak = ref 0
          val started = ref 0
          fun job x =
            A.delay (fn () =>
              ( running := !running + 1
              ; started := !started + 1
              ; if !running > !peak then peak := !running else () ))
            >>= (fn () => A.sleep 10)
            >>= (fn () => (running := !running - 1;
                           if x < 0 then A.fail (Boom "neg") else A.return (x * 2)))
        in
          (job, peak, started)
        end
      fun par limit xs =
        let val (job, peak, started) = tracked ()
            val r = runShow (listS intS) (A.parTraverse limit job xs)
        in r ^ " peak " ^ intS (!peak) ^ " started " ^ intS (!started) end
    in
      Harness.checkString "traverse runs one at a time, so the times add up" ("Ok [30,10,20] @6", t1);
      Harness.checkStringList "in list order" (["3", "1", "2"], l1);
      Harness.checkString "traverse stops at the first failure" ("Error Boom:two @0", t2);
      Harness.checkStringList "and starts nothing after it" (["1"], readSLog log2);
      Harness.checkString "traverse captures a raise from the function"
        ("Error Boom:g @0", runShow (listS intS) (A.traverse (fn _ => raise Boom "g") [1]));
      Harness.checkString "traverse of [] is []"
        ("Ok [] @0", runShow (listS intS) (A.traverse job []));
      Harness.checkString "sequence keeps order and adds the times"
        ("Ok [1,2,3] @6", runShow (listS intS)
           (A.sequence [A.sleep 3 >>= (fn () => A.return 1), A.sleep 2 >>= (fn () => A.return 2),
                        A.sleep 1 >>= (fn () => A.return 3)]));
      Harness.checkString "parTraverse 2 over five jobs of 10 ticks"
        ("Ok [2,4,6,8,10] @30 peak 2 started 5", par 2 [1, 2, 3, 4, 5]);
      Harness.checkString "parTraverse 1 is sequential"
        ("Ok [2,4,6] @30 peak 1 started 3", par 1 [1, 2, 3]);
      Harness.checkString "a limit above the length runs everything at once"
        ("Ok [2,4,6] @10 peak 3 started 3", par 8 [1, 2, 3]);
      Harness.checkString "parTraverse starts nothing new after a failure"
        ("Error Boom:neg @10 peak 2 started 2", par 2 [~1, 2, 3, 4, 5]);
      Harness.checkString "parTraverse of [] is []" ("Ok [] @0 peak 0 started 0", par 3 []);
      Harness.checkString "parTraverse with limit 0 fails"
        ("Error Fail:Async.parTraverse: limit must be positive @0 peak 0 started 0", par 0 [1]);
      Harness.checkString "parTraverse with a negative limit fails"
        ("Error Fail:Async.parTraverse: limit must be positive @0 peak 0 started 0", par ~3 [1]);
      Harness.checkString "parTraverse captures a raise from the function"
        ("Error Boom:g @0", runShow (listS intS) (A.parTraverse 2 (fn _ => raise Boom "g") [1, 2, 3]));
      Harness.checkString "parTraverse keeps input order when later items finish first"
        ("Ok [5,1,3] @5", runShow (listS intS)
           (A.parTraverse 3 (fn x => A.sleep x >>= (fn () => A.return x)) [5, 1, 3]));
      Harness.checkString "any takes the first success"
        ("Ok 2 @9", runShow intS
           (A.any [A.sleep 1 >>= (fn () => A.fail (Boom "a")), A.sleep 2 >>= (fn () => A.return 2),
                   A.sleep 9 >>= (fn () => A.return 9)]));
      Harness.checkString "any fails with the last error"
        ("Error Boom:slow @4", runShow intS
           (A.any [A.sleep 4 >>= (fn () => A.fail (Boom "slow")), A.fail (Boom "fast")]));
      Harness.checkString "any [] fails with Empty" ("Error Empty @0", runShow intS (A.any []));
      Harness.checkString "allSettled collects every outcome"
        ("Ok [Ok 1,Error Boom:x,Ok 3] @2", runShow (listS (resToS intS))
           (A.allSettled [A.return 1, A.sleep 2 >>= (fn () => A.fail (Boom "x")), A.return 3]));
      Harness.checkString "allSettled [] is []"
        ("Ok [] @0", runShow (listS (resToS intS)) (A.allSettled ([] : int A.async list)))
    end

  (* ---- time limits and retry ---- *)

  fun testTimeout () =
    let
      val () = Harness.section "Async: timeout / deadline"
      fun after n x = A.sleep n >>= (fn () => A.return x)
      val started = ref false
      val neg = runShow intS (A.timeout ~1 (A.delay (fn () => (started := true; 1))))
      val s = S.new ()
      val slow = untilResolved intS s (A.timeout 5 (after 9 1))
      val () = S.run s
      val afterRun = clock s
      val s2 = S.new ()
      val _ = A.start s2 (A.sleep 4)
      val () = S.run s2
      val late = untilResolved intS s2 (A.deadline (S.timeFromInt 2) (after 1 1))
      val lateSync = untilResolved intS s2 (A.deadline (S.timeFromInt 2) (A.return 1))
    in
      Harness.checkString "a computation inside its limit; the timer does not hold the clock"
        ("Ok 1 @3", runShow intS (A.timeout 5 (after 3 1)));
      Harness.checkString "a computation past its limit fails with Timeout at the limit"
        ("SOME Error Timeout @5", slow);
      Harness.checkString "the plain computation is not stopped: it runs on" ("9", afterRun);
      Harness.checkString "a failure inside the limit is passed on"
        ("Error Boom:in @2", runShow intS (A.timeout 5 (A.sleep 2 >>= (fn () => A.fail (Boom "in")))));
      Harness.checkString "a negative limit fails as sleep does"
        ("Error Fail:Scheduler.after: negative delay @0", neg);
      Harness.checkBool "and starts nothing" (false, !started);
      Harness.checkString "limit 0: a computation that does not suspend makes it"
        ("Ok 1 @0", runShow intS (A.timeout 0 (A.return 1)));
      Harness.checkString "limit 0: one that suspends does not"
        ("Error Timeout @0", runShow intS (A.timeout 0 (after 0 1)));
      Harness.checkString "reaching the limit exactly is too late"
        ("Error Timeout @5", runShow intS (A.timeout 5 (after 5 1)));
      Harness.checkString "timeoutOpt gives SOME inside the limit"
        ("Ok SOME 1 @3", runShow (optS intS) (A.timeoutOpt 5 (after 3 1)));
      Harness.checkString "timeoutOpt gives NONE past it"
        ("Ok NONE @9", runShow (optS intS) (A.timeoutOpt 5 (after 9 1)));
      Harness.checkString "timeoutOpt passes other failures on"
        ("Error Boom:o @1", runShow (optS intS) (A.timeoutOpt 5 (A.sleep 1 >>= (fn () => A.fail (Boom "o")))));
      Harness.checkString "deadline inside"
        ("Ok 1 @3", runShow intS (A.deadline (S.timeFromInt 4) (after 3 1)));
      Harness.checkString "deadline passed"
        ("Error Timeout @6", runShow intS (A.deadline (S.timeFromInt 4) (after 6 1)));
      Harness.checkString "a deadline already behind the clock times out at the current time"
        ("SOME Error Timeout @4", late);
      Harness.checkString "unless the computation does not suspend" ("SOME Ok 1 @4", lateSync);
      Harness.checkString "nested limits: the inner, shorter one fires"
        ("Error Timeout @2", runShow intS (A.timeout 7 (A.timeoutC 2 (A.sleepC 50 o (fn t => t)) (C.new ())
                                                       >>= (fn () => A.return 1))))
    end

  fun testRetry () =
    let
      val () = Harness.section "Async: retry / fixed / exponential"
      (* fails `bad` times, then succeeds with the attempt number *)
      fun flaky bad =
        let val n = ref 0
        in (n, fn () => ( n := !n + 1
                        ; if !n <= bad then A.fail (Boom ("try" ^ intS (!n))) else A.return (!n) )) end
      fun go policy bad =
        let val (n, mk) = flaky bad
            val r = runShow intS (A.retry policy mk)
        in r ^ " tries " ^ intS (!n) end
      val expo = A.exponential { base = 1, factor = 2, max = 8 }
      val big = !maxIntRef
      val raising = ref 0
    in
      Harness.checkString "success on the third attempt, two waits of 10"
        ("Ok 3 @20 tries 3", go { attempts = 5, delay = A.fixed 10 } 2);
      Harness.checkString "first-time success waits for nothing"
        ("Ok 1 @0 tries 1", go { attempts = 5, delay = A.fixed 10 } 0);
      Harness.checkString "attempts exhausted: the last failure, and no wait after it"
        ("Error Boom:try3 @20 tries 3", go { attempts = 3, delay = A.fixed 10 } 9);
      Harness.checkString "one attempt means no retry"
        ("Error Boom:try1 @0 tries 1", go { attempts = 1, delay = A.fixed 10 } 9);
      Harness.checkString "zero attempts is refused and nothing runs"
        ("Error Fail:Async.retry: attempts must be positive @0 tries 0", go { attempts = 0, delay = A.fixed 1 } 0);
      Harness.checkString "exponential waits 1+2+4+8+8"
        ("Error Boom:try6 @23 tries 6", go { attempts = 6, delay = expo } 9);
      Harness.checkString "the delay function sees the attempt number"
        ("Ok 4 @60 tries 4", go { attempts = 9, delay = fn i => i * 10 } 3);
      Harness.checkString "a raising delay function ends the retry with its error"
        ("Error Boom:delay @0 tries 1", go { attempts = 3, delay = fn _ => raise Boom "delay" } 9);
      Harness.checkString "a negative delay ends the retry as sleep would"
        ("Error Fail:Scheduler.after: negative delay @0 tries 1", go { attempts = 3, delay = A.fixed ~1 } 9);
      Harness.checkString "a raise from the function counts as a failed attempt"
        ("Ok 7 @2", runShow intS
           (A.retry { attempts = 3, delay = A.fixed 1 }
              (fn () => (raising := !raising + 1;
                         if !raising < 3 then raise Boom "mk" else A.return 7))));
      Harness.checkIntList "fixed ignores the attempt number"
        ([4, 4, 4], List.map (A.fixed 4) [1, 2, 99]);
      Harness.checkIntList "exponential doubles up to the cap"
        ([1, 2, 4, 8, 8, 8], List.map expo [1, 2, 3, 4, 5, 6]);
      Harness.checkIntList "exponential with factor 3 and an uneven cap"
        ([5, 15, 45, 100], List.map (A.exponential { base = 5, factor = 3, max = 100 }) [1, 2, 3, 4]);
      Harness.checkIntList "attempt numbers below 1 count as the first"
        ([5, 5], List.map (A.exponential { base = 5, factor = 3, max = 100 }) [0, ~7]);
      Harness.checkInt "a base above the cap is capped"
        (10, A.exponential { base = 50, factor = 2, max = 10 } 1);
      Harness.checkInt "factor 1 stays at the base" (3, A.exponential { base = 3, factor = 1, max = 10 } big);
      Harness.checkInt "base 0 stays at 0" (0, A.exponential { base = 0, factor = 9, max = 10 } big);
      Harness.checkInt "the largest attempt number gives the cap, without overflow"
        (1000, A.exponential { base = 1, factor = 2, max = 1000 } big);
      Harness.checkBool "the largest factor and cap do not overflow"
        (true, A.exponential { base = big, factor = big, max = big } 3 = big);
      Harness.checkBool "the largest cap is reached exactly"
        (true, A.exponential { base = 1, factor = 2, max = big } 200 = big);
      Harness.checkString "a negative base is refused"
        ("Fail:Async.exponential: need base >= 0, factor >= 1, max >= 0",
         raised (fn () => A.exponential { base = ~1, factor = 2, max = 10 } 1));
      Harness.checkString "a factor below 1 is refused"
        ("Fail:Async.exponential: need base >= 0, factor >= 1, max >= 0",
         raised (fn () => A.exponential { base = 1, factor = 0, max = 10 } 1));
      Harness.checkString "a negative cap is refused"
        ("Fail:Async.exponential: need base >= 0, factor >= 1, max >= 0",
         raised (fn () => A.exponential { base = 1, factor = 2, max = ~1 } 1))
    end

  (* ---- cancellation ---- *)

  (* Start c on a fresh scheduler with a fresh token, cancel the token at the
     given time (if any), run to idle; show result, final clock and how many
     callbacks the token still holds. *)
  fun runC show cancelAt (c : 'a A.cancellable) =
    let
      val s = S.new ()
      val tok = C.new ()
      val () = case cancelAt of
                   SOME t => ignore (S.at s (S.timeFromInt t) (fn () => C.cancel tok))
                 | NONE => ()
      val f = A.startWith s tok c
    in
      S.run s;
      optToS show (F.peek f) ^ " @" ^ clock s ^ " subs " ^ intS (C.subscribers tok)
    end

  fun testSleepC () =
    let
      val () = Harness.section "Async: cancellable sleeps and adapters"
      val dead = C.new ()
      val () = C.cancel dead
      val s = S.new ()
      val pre = A.startWith s dead (A.sleepC 5)
      val preNow = optToS unitS (F.peek pre)
      val preTimers = S.pendingTimers s

      (* the order of a cancel and a wake-up at the same instant *)
      val s2 = S.new ()
      val tok2 = C.new ()
      val f2 = A.startWith s2 tok2 (A.sleepC 5)
      val _ = S.at s2 (S.timeFromInt 5) (fn () => C.cancel tok2)
      val () = S.run s2

      (* fromCallbackC: the abort action *)
      val aborts = ref 0
      val saved : (int R.result -> unit) option ref = ref NONE
      val op1 = A.fromCallbackC (fn _ => fn cb => (saved := SOME cb; fn () => aborts := !aborts + 1))
      val s3 = S.new ()
      val tok3 = C.new ()
      val f3 = A.startWith s3 tok3 op1
      val () = S.run s3
      val whileWaiting = optToS intS (F.peek f3)
      val () = C.cancel tok3
      val () = C.cancel tok3
      val () = S.run s3
      val afterCancel = optToS intS (F.peek f3)
      val () = valOf (!saved) (R.Ok 99)
      val () = S.run s3

      val aborts2 = ref 0
      val op2 = A.fromCallbackC (fn s => fn cb =>
                  ( ignore (S.after s 2 (fn () => cb (R.Ok 2)))
                  ; fn () => aborts2 := !aborts2 + 1 ))
      val r2 = runC intS (SOME 9) op2
    in
      Harness.checkString "sleepC without a cancel is a sleep" ("Ok () @5 subs 0", runC unitS NONE (A.sleepC 5));
      Harness.checkString "a cancelled sleepC resolves at the cancel and frees the clock"
        ("Error Cancelled @5 subs 0", runC unitS (SOME 5) (A.sleepC 100));
      Harness.checkString "a token cancelled beforehand fails at once" ("Error Cancelled", preNow);
      Harness.checkInt "and sets no timer" (0, preTimers);
      Harness.checkString "a wake-up due at the instant of a later-set cancel wins"
        ("Ok ()", optToS unitS (F.peek f2));
      Harness.checkString "a cancel set before the sleep wins at the same instant"
        ("Error Cancelled @5 subs 0", runC unitS (SOME 5) (A.sleepC 5));
      Harness.checkString "a negative sleepC fails as sleep does"
        ("Error Fail:Scheduler.after: negative delay @0 subs 0", runC unitS NONE (A.sleepC ~2));
      Harness.checkString "sleepUntilC waits for the time"
        ("Ok () @8 subs 0", runC unitS NONE (A.sleepUntilC (S.timeFromInt 8)));
      Harness.checkString "sleepUntilC is cancelled like sleepC"
        ("Error Cancelled @3 subs 0", runC unitS (SOME 3) (A.sleepUntilC (S.timeFromInt 8)));
      Harness.checkString "checkCancel on a live token"
        ("Ok () @0 subs 0", runC unitS NONE A.checkCancel);
      Harness.checkString "checkCancel after the token was cancelled"
        ("Error Cancelled @4 subs 0",
         runC unitS (SOME 2) (fn t => A.sleep 4 >>= (fn () => A.checkCancel t)));
      Harness.checkString "fromCallbackC waits like fromCallback" ("pending", whileWaiting);
      Harness.checkString "cancel resolves it with Cancelled" ("Error Cancelled", afterCancel);
      Harness.checkInt "the abort action ran exactly once" (1, !aborts);
      Harness.checkString "a callback arriving after the cancel is ignored"
        ("Error Cancelled", optToS intS (F.peek f3));
      Harness.checkString "an operation that completes is not aborted by a later cancel"
        ("Ok 2 @9 subs 0", r2);
      Harness.checkInt "its abort action never ran" (0, !aborts2);
      Harness.checkString "fromCallbackC captures a raising registration"
        ("Error Boom:reg @0 subs 0", runC intS NONE (A.fromCallbackC (fn _ => fn _ => raise Boom "reg")));
      Harness.checkString "a raising abort action does not disturb the cancel"
        ("Error Cancelled @1 subs 0",
         runC intS (SOME 1) (A.fromCallbackC (fn _ => fn _ => fn () => raise Boom "abort")));
      Harness.checkString "cancellable abandons a plain async; the async itself runs on"
        ("Error Cancelled @50 subs 0", runC unitS (SOME 5) (A.cancellable (A.sleep 50)));
      Harness.checkString "cancellable passes a result through and unsubscribes"
        ("Ok () @9 subs 0", runC unitS (SOME 9) (A.cancellable (A.sleep 5)));
      Harness.checkString "cancellable leaves nothing on the token when the async finishes"
        ("Ok () @5 subs 0", runC unitS NONE (A.cancellable (A.sleep 5)));
      Harness.checkString "uncancellable shields from the outer token"
        ("Ok () @50 subs 0", runC unitS (SOME 5) (A.uncancellable (A.sleepC 50)));
      Harness.checkString "a cancellable that raises when given its token fails"
        ("Error Boom:c @0 subs 0", runC unitS NONE (fn _ => raise Boom "c"))
    end

  fun testGroupsC () =
    let
      val () = Harness.section "Async: raceC / anyC / bothC / allC"
      fun afterC n x t = A.sleepC n t >>= (fn () => A.return x)
      fun failC n m t = A.sleepC n t >>= (fn () => A.fail (Boom m))
      val log = newSLog ()
      fun guarded name n t =
        A.finally (afterC n 0 t)
          (A.now >>= (fn now => A.delay (fn () => noteStr log (name ^ " cleanup@" ^ timeS now))))
      val r1 = runC intS NONE (A.raceC [afterC 1 1, guarded "loser" 50])
      val l1 = readSLog log
      val plain = runShow unitS (A.race [A.sleep 1, A.sleep 1000000])
      val log2 = newSLog ()
      val shielded =
        A.uncancellable (fn t => A.sleepC 10 t >>= (fn () => (noteStr log2 "shielded ran"; A.return 2)))
      val r2 = runC intS NONE (A.raceC [afterC 1 1, shielded])
      val pairS = fn (a, b) => intS a ^ "," ^ intS b
    in
      Harness.checkString "plain race leaves the loser's timer to run out"
        ("Ok () @1000000", plain);
      Harness.checkString "raceC cancels the loser, so the clock stops at the winner"
        ("Ok () @1 subs 0", runC unitS NONE (A.raceC [A.sleepC 1, A.sleepC 1000000]));
      Harness.checkString "raceC result" ("Ok 1 @1 subs 0", r1);
      Harness.checkStringList "the loser's finally ran at the time of the win" (["loser cleanup@1"], l1);
      Harness.checkString "a failure can win raceC"
        ("Error Boom:f @2 subs 0", runC intS NONE (A.raceC [failC 2 "f", afterC 9 9]));
      Harness.checkString "raceC [] fails with Empty" ("Error Empty @0 subs 0", runC intS NONE (A.raceC []));
      Harness.checkString "cancelling the outer token cancels every branch"
        ("Error Cancelled @3 subs 0", runC intS (SOME 3) (A.raceC [afterC 50 1, afterC 60 2]));
      Harness.checkString "a shielded loser is not stopped" ("Ok 1 @10 subs 0", r2);
      Harness.checkStringList "and finishes its work" (["shielded ran"], readSLog log2);
      Harness.checkString "anyC skips a failure and cancels the slow branch"
        ("Ok 3 @3 subs 0", runC intS NONE (A.anyC [failC 1 "a", afterC 3 3, afterC 100 100]));
      Harness.checkString "anyC fails with the last error when all fail"
        ("Error Boom:late @4 subs 0", runC intS NONE (A.anyC [failC 4 "late", failC 1 "early"]));
      Harness.checkString "anyC [] fails with Empty" ("Error Empty @0 subs 0", runC intS NONE (A.anyC []));
      Harness.checkString "bothC succeeds with both values"
        ("Ok 1,2 @5 subs 0", runC pairS NONE (A.bothC (afterC 5 1, afterC 3 2)));
      Harness.checkString "bothC: a failure on the left cancels the right"
        ("Error Boom:l @2 subs 0", runC pairS NONE (A.bothC (failC 2 "l", afterC 100 2)));
      Harness.checkString "bothC: a failure on the right cancels the left"
        ("Error Boom:r @2 subs 0", runC pairS NONE (A.bothC (afterC 100 1, failC 2 "r")));
      Harness.checkString "bothC under a cancelled outer token"
        ("Error Cancelled @1 subs 0", runC pairS (SOME 1) (A.bothC (afterC 100 1, afterC 100 2)));
      Harness.checkString "allC keeps input order"
        ("Ok [1,2,3] @5 subs 0", runC (listS intS) NONE (A.allC [afterC 5 1, afterC 1 2, afterC 3 3]));
      Harness.checkString "allC: the first failure cancels the rest"
        ("Error Boom:x @2 subs 0", runC (listS intS) NONE (A.allC [afterC 100 1, failC 2 "x", afterC 200 3]));
      Harness.checkString "allC [] is []" ("Ok [] @0 subs 0", runC (listS intS) NONE (A.allC []));
      Harness.checkString "allC under a cancelled outer token"
        ("Error Cancelled @7 subs 0", runC (listS intS) (SOME 7) (A.allC [afterC 100 1, afterC 200 2]));
      Harness.checkString "a branch that raises when given its token fails the group"
        ("Error Boom:b @0 subs 0", runC (listS intS) NONE (A.allC [afterC 100 1, fn _ => raise Boom "b"]));
      Harness.checkString "groups nest: an inner race is cancelled by an outer one"
        ("Ok 1 @2 subs 0",
         runC intS NONE (A.raceC [afterC 2 1, A.raceC [afterC 300 2, afterC 400 3]]))
    end

  fun testLimitsC () =
    let
      val () = Harness.section "Async: timeoutC / deadlineC / retryC"
      fun afterC n x t = A.sleepC n t >>= (fn () => A.return x)
      val tries = ref 0
      fun failing () t =
        (tries := !tries + 1; A.sleepC 1 t >>= (fn () => A.fail (Boom ("t" ^ intS (!tries)))))
      val r1 = runC intS (SOME 12) (A.retryC { attempts = 100, delay = A.fixed 5 } failing)
      val n1 = !tries
      val () = tries := 0
      val r2 = runC intS NONE (A.retryC { attempts = 3, delay = A.fixed 5 } failing)
      (* an attempt that ignores its token and fails after the cancel *)
      val deaf = ref 0
      val r3 = runC intS (SOME 1)
                 (A.retryC { attempts = 9, delay = A.fixed 5 }
                    (fn () => fn _ => (deaf := !deaf + 1; A.sleep 2 >>= (fn () => A.fail (Boom "deaf")))))
    in
      Harness.checkString "timeoutC stops the computation at the limit"
        ("Error Timeout @5 subs 0", runC intS NONE (A.timeoutC 5 (afterC 100 1)));
      Harness.checkString "timeoutC inside the limit leaves no timer behind"
        ("Ok 1 @3 subs 0", runC intS NONE (A.timeoutC 5 (afterC 3 1)));
      Harness.checkString "an outer cancel reaches through timeoutC"
        ("Error Cancelled @2 subs 0", runC intS (SOME 2) (A.timeoutC 5 (afterC 100 1)));
      Harness.checkString "a negative timeoutC fails as sleep does"
        ("Error Fail:Scheduler.after: negative delay @0 subs 0", runC intS NONE (A.timeoutC ~1 (afterC 1 1)));
      Harness.checkString "deadlineC stops the computation at the deadline"
        ("Error Timeout @6 subs 0", runC intS NONE (A.deadlineC (S.timeFromInt 6) (afterC 100 1)));
      Harness.checkString "deadlineC inside the deadline"
        ("Ok 1 @3 subs 0", runC intS NONE (A.deadlineC (S.timeFromInt 6) (afterC 3 1)));
      Harness.checkString "a timeout inside a race loses to a faster branch and is cleaned up"
        ("Ok 9 @1 subs 0", runC intS NONE (A.raceC [A.timeoutC 50 (afterC 100 1), afterC 1 9]));
      Harness.checkString "retryC is cancelled during a wait" ("Error Cancelled @12 subs 0", r1);
      Harness.checkInt "and starts no further attempt" (2, n1);
      Harness.checkString "retryC without a cancel behaves as retry" ("Error Boom:t3 @13 subs 0", r2);
      Harness.checkString "a cancel during an attempt that ignores it ends the retry with Cancelled"
        ("Error Cancelled @2 subs 0", r3);
      Harness.checkInt "after that one attempt" (1, !deaf)
    end

  (* When the operation answered (not when the scheduler ran dry), for an
     operation whose branches take no notice of their tokens. *)
  fun answered show cancelAt (c : 'a A.cancellable) =
    let
      val s = S.new ()
      val tok = C.new ()
      val _ = S.at s (S.timeFromInt cancelAt) (fn () => C.cancel tok)
      val count = ref 0
      val line = ref "pending"
      val () = F.onComplete (A.startWith s tok c) (fn r =>
                 ( count := !count + 1
                 ; line := resToS show r ^ " at " ^ clock s ))
      val () = S.run s
    in
      !line ^ ", " ^ intS (!count) ^ " time(s), idle at " ^ clock s
      ^ ", subs " ^ intS (C.subscribers tok)
    end

  fun testDeafBranches () =
    let
      val () = Harness.section "Async: a cancel answers even if the branches do not"
      fun deaf n x (_ : C.token) = A.sleep n >>= (fn () => A.return x)
      fun stubborn n x tok =
        A.recover (A.sleepC n tok >>= (fn () => A.return x)) (fn _ => A.return ~1)
      val pairS = fn (a, b) => intS a ^ "," ^ intS b
      val expect = "Error Cancelled at 3, 1 time(s), idle at 50, subs 0"
      val prompt = "Error Cancelled at 3, 1 time(s), idle at 3, subs 0"
      val tries = ref 0
      fun attempt result () (_ : C.token) =
        (tries := !tries + 1; A.sleep 50 >>= (fn () => result))
      val log = newSLog ()
      fun order name tok =
        A.recover (A.sleepC 50 tok)
          (fn e => A.delay (fn () => noteStr log (name ^ " " ^ exnToS e)))
      val s = S.new ()
      val tok = C.new ()
      val () = F.onComplete (A.startWith s tok (A.raceC [order "a", order "b"]))
                 (fn r => noteStr log ("race " ^ resToS unitS r))
      val () = C.cancel tok
      val inside = List.length (readSLog log)
      (* the result itself, looked at before the scheduler has run *)
      fun early show c =
        let val s = S.new () val tok = C.new () val f = A.startWith s tok c
        in C.cancel tok; optToS show (F.peek f) end
      val policy = { attempts = 2, delay = A.fixed 1 }
      val () = S.run s
    in
      Harness.checkString "raceC" (expect, answered intS 3 (A.raceC [deaf 50 1, deaf 40 2]));
      Harness.checkString "anyC" (expect, answered intS 3 (A.anyC [deaf 50 1, deaf 40 2]));
      Harness.checkString "allC" (expect, answered (listS intS) 3 (A.allC [deaf 50 1, deaf 40 2]));
      Harness.checkString "bothC" (expect, answered pairS 3 (A.bothC (deaf 50 1, deaf 40 2)));
      Harness.checkString "timeoutC: neither the result nor the limit answers later"
        (expect, answered intS 3 (A.timeoutC 20 (deaf 50 1)));
      Harness.checkString "deadlineC"
        (expect, answered intS 3 (A.deadlineC (S.timeFromInt 20) (deaf 50 1)));
      Harness.checkString "timeoutC takes its own timer off when cancelled"
        ("Error Cancelled at 3, 1 time(s), idle at 10, subs 0",
         answered intS 3 (A.timeoutC 20 (deaf 10 1)));
      Harness.checkString "retryC, attempt in progress succeeds later"
        (expect, answered intS 3 (A.retryC { attempts = 5, delay = A.fixed 1 } (attempt (A.return 1))));
      Harness.checkString "retryC, attempt in progress fails later"
        (expect, answered intS 3 (A.retryC { attempts = 5, delay = A.fixed 1 } (attempt (A.fail Other))));
      Harness.checkInt "and no attempt follows either" (2, !tries);
      Harness.checkString "a shielded branch does not hold the answer back"
        (expect, answered intS 3 (A.raceC [A.uncancellable (fn t => A.sleepC 50 t >>= (fn () => A.return 1))]));
      Harness.checkString "a branch that recovers from the cancel does not turn it into a success"
        (prompt, answered intS 3 (A.raceC [stubborn 50 1, stubborn 40 2]));
      Harness.checkString "nested groups"
        (expect, answered (listS intS) 3
                   (A.allC [A.raceC [deaf 50 1, deaf 45 2], A.timeoutC 30 (deaf 50 3)]));
      Harness.checkInt "nothing is answered inside the call of cancel" (0, inside);
      Harness.checkStringList "and no result is known yet when it returns"
        (["pending", "pending", "pending", "pending", "pending", "pending"],
         [ early intS (A.raceC [deaf 5 1]), early intS (A.anyC [deaf 5 1])
         , early (listS intS) (A.allC [deaf 5 1]), early pairS (A.bothC (deaf 5 1, deaf 5 2))
         , early intS (A.timeoutC 9 (deaf 5 1))
         , early intS (A.retryC policy (fn () => deaf 5 1)) ]);
      Harness.checkStringList "every branch is told, in order, and the group answers"
        (["a Cancelled", "b Cancelled", "race Error Cancelled"], readSLog log);
      Harness.checkString "a cancel after the group has answered changes nothing"
        ("Ok 2 at 40, 1 time(s), idle at 50, subs 0",
         answered intS 45 (A.raceC [deaf 50 1, deaf 40 2]))
    end

  fun testOpen () =
    ( Harness.section "open Async / open Future"
    ; Harness.checkString "the Basis ignore is visible under open Async" ("ok", OpenCheck.viaAsync ())
    ; Harness.checkString "the Basis ignore is visible under open Future" ("ok", OpenCheck.viaFuture ()) )

  fun testLargeAsync () =
    let
      val () = Harness.section "Async at 100,000 elements"
      val n = 100000
      val xs = List.tabulate (n, fn i => i)
      fun sumS ys = intS (List.foldl (op +) 0 (List.map (fn y => y mod 10) ys))
      val tok = C.new ()
      val s = S.new ()
      val f = A.start s (A.traverse (fn _ => A.sleepC 0 tok) xs)
      val () = S.run s
      val left = C.subscribers tok
      fun constC x (_ : C.token) = A.return x
    in
      Harness.checkString "traverse without suspending" ("Ok 450000 @0", runShow sumS (A.traverse A.return xs));
      Harness.checkString "traverse with a yield per element"
        ("Ok 450000 @0", runShow sumS (A.traverse (fn x => A.yield >>= (fn () => A.return x)) xs));
      Harness.checkString "sequence" ("Ok 450000 @0", runShow sumS (A.sequence (List.map A.return xs)));
      Harness.checkString "parTraverse 3 without suspending"
        ("Ok 450000 @0", runShow sumS (A.parTraverse 3 A.return xs));
      Harness.checkString "parTraverse 1000 with a one-tick sleep each: 100 rounds"
        ("Ok 450000 @100", runShow sumS (A.parTraverse 1000 (fn x => A.sleep 1 >>= (fn () => A.return x)) xs));
      Harness.checkString "allSettled"
        ("Ok 100000 @0", runShow (intS o List.length) (A.allSettled (List.map A.return xs)));
      Harness.checkString "any" ("Ok 0 @0", runShow intS (A.any (List.map A.return xs)));
      Harness.checkBool "100,000 cancellable sleeps in a row succeed"
        (true, case F.peek f of SOME (R.Ok us) => List.length us = n | _ => false);
      Harness.checkInt "and leave nothing registered on their token" (0, left);
      Harness.checkString "allC" ("Ok 450000 @0 subs 0", runC sumS NONE (A.allC (List.map constC xs)));
      Harness.checkString "raceC over 100,000 sleeps stops at the shortest"
        ("Ok () @1 subs 0", runC unitS NONE (A.raceC (List.map (fn i => A.sleepC (i + 1)) xs)));
      Harness.checkString "anyC" ("Ok 0 @0 subs 0", runC intS NONE (A.anyC (List.map constC xs)))
    end

  (* ---- laws over generated programs ---- *)

  (* A program from the generator: a mix of return, fail, sleep, delay and
     bind. Results and final clocks are compared as text. *)
  fun genProg rng depth : int A.async =
    let
      val n = rng 40
    in
      case (if depth = 0 then rng 5 else rng 8) of
          0 => A.return n
        | 1 => A.fail (Boom (intS n))
        | 2 => A.sleep (rng 6) >>= (fn () => A.return n)
        | 3 => A.delay (fn () => n * 2)
        | 4 => A.delay (fn () => raise Boom ("d" ^ intS n))
        | 5 => let val a = genProg rng (depth - 1) val b = genProg rng (depth - 1)
               in a >>= (fn x => A.map (fn y => x + y) b) end
        | 6 => let val a = genProg rng (depth - 1)
               in A.sleep (rng 4) >>= (fn () => a) end
        | _ => let val a = genProg rng (depth - 1)
               in A.recover a (fn _ => A.return n) end
    end

  fun genFun rng : int -> int A.async =
    case rng 6 of
        0 => (fn x => A.return (x + 1))
      | 1 => (fn x => A.sleep (x mod 4) >>= (fn () => A.return (x * 2)))
      | 2 => (fn x => A.fail (Boom ("f" ^ intS x)))
      | 3 => (fn x => if x mod 3 = 0 then raise Boom "raised" else A.return x)
      | 4 => (fn x => A.delay (fn () => x - 3))
      | _ => (fn x => A.sleep 2 >>= (fn () => A.delay (fn () => x div 2)))

  fun genPure rng : int -> int =
    case rng 4 of
        0 => (fn x => x + 7)
      | 1 => (fn x => x * 3)
      | 2 => (fn x => if x mod 5 = 0 then raise Boom "pure" else x - 1)
      | _ => (fn x => x)

  fun testLaws () =
    let
      val () = Harness.section "Async laws over generated programs"
      val rng = newRng 0w31337
      val show = runShow intS
      fun count (0, bad, _) = bad
        | count (n, bad, law) = count (n - 1, if law () then bad else bad + 1, law)
      fun leftIdentity () =
        let val x = rng 40 val f = genFun rng
        in show (A.return x >>= f) = show (A.suspend (fn () => f x)) end
      fun rightIdentity () =
        let val m = genProg rng 3
        in show (m >>= A.return) = show m end
      fun associativity () =
        let val m = genProg rng 3 val f = genFun rng val g = genFun rng
        in show ((m >>= f) >>= g) = show (m >>= (fn x => f x >>= g)) end
      fun functorIdentity () =
        let val m = genProg rng 3
        in show (A.map (fn x => x) m) = show m end
      fun functorComposition () =
        let val m = genProg rng 3 val f = genPure rng val g = genPure rng
        in show (A.map (g o f) m) = show (A.map g (A.map f m)) end
      (* the generator must produce a spread of outcomes, or the laws above
         would pass on trivial programs *)
      val kinds = List.tabulate (300, fn _ => String.substring (show (genProg rng 3), 0, 2))
      val oks = List.length (List.filter (fn k => k = "Ok") kinds)
      val slept = List.length (List.filter (fn r => not (String.isSuffix "@0" r))
                    (List.tabulate (300, fn _ => show (genProg rng 3))))
    in
      Harness.checkInt "left identity, 300 cases" (0, count (300, 0, leftIdentity));
      Harness.checkInt "right identity, 300 cases" (0, count (300, 0, rightIdentity));
      Harness.checkInt "associativity, 300 cases" (0, count (300, 0, associativity));
      Harness.checkInt "functor identity, 300 cases" (0, count (300, 0, functorIdentity));
      Harness.checkInt "functor composition, 300 cases" (0, count (300, 0, functorComposition));
      Harness.checkBool "the generator yields both successes and failures"
        (true, oks > 60 andalso oks < 240);
      Harness.checkBool "and programs that take time" (true, slept > 60)
    end

  fun testDeep () =
    let
      val () = Harness.section "Async: deep bind chains"
      val n = 1000000
      fun right i = if i = 0 then A.return 0 else A.return i >>= (fn _ => right (i - 1))
      fun left (i, m) = if i = 0 then m else left (i - 1, m >>= (fn x => A.return (x + 1)))
    in
      Harness.checkString "a million binds nested to the right" ("Ok 0 @0", runShow intS (right n));
      Harness.checkString "a million binds nested to the left" ("Ok 1000000 @0", runShow intS (left (n, A.return 0)))
    end

  fun run () =
    ( testAccess ()
    ; testFromCallback ()
    ; testRunning ()
    ; testCombinators ()
    ; testTraverse ()
    ; testTimeout ()
    ; testRetry ()
    ; testSleepC ()
    ; testGroupsC ()
    ; testLimitsC ()
    ; testDeafBranches ()
    ; testOpen ()
    ; testLargeAsync ()
    ; testLaws ()
    ; testDeep () )
end
