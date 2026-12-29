(* test_async.sml

   Tests for the Async monad: return/bind/map/andThen, sleep scheduling and
   ordering on the logical clock, error short-circuiting and recovery,
   synchronous-exception capture, the both/all/race combinators, future
   interop (start/toFuture/fromFuture), and end-to-end pipelines. *)

structure AsyncTests :>
sig
  val run : unit -> unit
end =
struct
  structure R = AsyncResult
  structure S = Scheduler
  structure F = Future
  structure A = Async
  open Support

  infix >>=
  val op >>= = A.>>=

  fun expectOkInt name (expected, prog) =
    case A.runToCompletion prog of
        R.Ok v => Harness.checkInt name (expected, v)
      | R.Error _ => Harness.check name false

  (* ---- basic monad ---- *)

  fun testReturnBind () =
    expectOkInt "return/bind"
      (3, A.return 1 >>= (fn a => A.return 2 >>= (fn b => A.return (a + b))))

  fun testMap () =
    expectOkInt "map" (36, A.map (fn x => x * x) (A.return 6))

  fun testAndThen () =
    let val log = newLog ()
        val prog = A.andThen
                     (A.delay (fn () => noteTo log 1))
                     (A.delay (fn () => noteTo log 2))
    in
      ignore (A.runToCompletion prog);
      Harness.checkIntList "andThen runs both in order, keeps second"
        ([1,2], readLog log)
    end

  fun testDelayValue () =
    expectOkInt "delay returns thunk value" (10, A.delay (fn () => 5 + 5))

  fun testLeftIdentity () =
    (* return a >>= f  ==  f a *)
    let val f = fn x => A.return (x * 3)
        val lhs = A.runToCompletion (A.return 4 >>= f)
        val rhs = A.runToCompletion (f 4)
    in
      Harness.check "monad left identity"
        (R.get lhs = R.get rhs)
    end

  fun testRightIdentity () =
    (* m >>= return  ==  m *)
    let val m = A.return 9
        val lhs = A.runToCompletion (m >>= A.return)
        val rhs = A.runToCompletion m
    in
      Harness.check "monad right identity" (R.get lhs = R.get rhs)
    end

  fun testAssociativity () =
    let val f = fn x => A.return (x + 1)
        val g = fn x => A.return (x * 2)
        val m = A.return 5
        val lhs = A.runToCompletion ((m >>= f) >>= g)
        val rhs = A.runToCompletion (m >>= (fn x => f x >>= g))
    in
      Harness.check "monad associativity" (R.get lhs = R.get rhs)
    end

  fun testDeepBindChain () =
    (* Build a long chain to exercise repeated binding. *)
    let
      fun chain 0 acc = A.return acc
        | chain n acc = A.return (acc + 1) >>= (fn x => chain (n - 1) x)
    in
      expectOkInt "deep bind chain (1000)" (1000, chain 1000 0)
    end

  (* ---- sleep / ordering ---- *)

  fun testSleepReturns () =
    expectOkInt "sleep then return"
      (5, A.sleep 10 >>= (fn () => A.return 5))

  fun testConcurrentSleepOrder () =
    let val s = S.new () val log = newLog ()
        val slow = A.sleep 50 >>= (fn () => A.delay (fn () => noteTo log 50))
        val fast = A.sleep 10 >>= (fn () => A.delay (fn () => noteTo log 10))
    in
      ignore (A.start s slow);
      ignore (A.start s fast);
      S.run s;
      Harness.checkIntList "shorter sleep continues first"
        ([10,50], readLog log)
    end

  fun testInterleavedSleeps () =
    let val s = S.new () val log = newLog ()
        fun task (a, b) =
          A.sleep a >>= (fn () =>
          A.delay (fn () => noteTo log a) >>= (fn () =>
          A.sleep b >>= (fn () =>
          A.delay (fn () => noteTo log (a + b)))))
    in
      ignore (A.start s (task (10, 30)));   (* notes 10 then 40 *)
      ignore (A.start s (task (20, 5)));    (* notes 20 then 25 *)
      S.run s;
      Harness.checkIntList "interleaved sleeps ordered by absolute time"
        ([10,20,25,40], readLog log)
    end

  (* ---- errors ---- *)

  fun testFailShortCircuits () =
    let val reached = ref false
        val prog = A.fail (Boom "x") >>= (fn () => (reached := true; A.return 1))
    in
      ignore (A.runToCompletion prog);
      Harness.checkBool "fail short-circuits the bind" (false, !reached)
    end

  fun testFailValue () =
    (case A.runToCompletion (A.fail (Boom "kaboom")) of
         R.Error (Boom m) => Harness.checkString "fail carries the exn" ("kaboom", m)
       | _ => Harness.check "fail carries the exn" false)

  fun testDelayCaptures () =
    (case A.runToCompletion (A.delay (fn () => raise Boom "thrown")) of
         R.Error (Boom _) => Harness.check "delay captures raised exn" true
       | _ => Harness.check "delay captures raised exn" false)

  fun testBindFnRaises () =
    (case A.runToCompletion (A.return 1 >>= (fn _ => raise Boom "in fn")) of
         R.Error (Boom _) => Harness.check "bind fn raising becomes Error" true
       | _ => Harness.check "bind fn raising becomes Error" false)

  fun testRecover () =
    expectOkInt "recover replaces failure"
      (7, A.recover (A.fail (Boom "x")) (fn _ => A.return 7))

  fun testRecoverPassesSuccess () =
    let val handlerRan = ref false
        val prog = A.recover (A.return 3)
                     (fn _ => (handlerRan := true; A.return 0))
    in
      expectOkInt "recover passes success through" (3, prog);
      Harness.checkBool "recover handler not called on success"
        (false, !handlerRan)
    end

  fun testRecoverHandlerRaises () =
    (case A.runToCompletion (A.recover (A.fail Other)
                              (fn _ => raise Boom "in handler")) of
         R.Error (Boom _) => Harness.check "recover handler raise -> Error" true
       | _ => Harness.check "recover handler raise -> Error" false)

  fun testMapError () =
    (case A.runToCompletion (A.mapError (fn _ => Boom "wrapped") (A.fail Other)) of
         R.Error (Boom _) => Harness.check "mapError rewrites failure" true
       | _ => Harness.check "mapError rewrites failure" false)

  fun testMapErrorOnSuccess () =
    expectOkInt "mapError leaves success alone"
      (4, A.mapError (fn _ => Boom "x") (A.return 4))

  (* ---- combinators ---- *)

  fun testBoth () =
    (case A.runToCompletion (A.both (A.return 1, A.return 2)) of
         R.Ok (a, b) => Harness.check "both" (a = 1 andalso b = 2)
       | _ => Harness.check "both" false)

  fun testBothFails () =
    (case A.runToCompletion (A.both (A.fail (Boom "x"), A.return 2)) of
         R.Error (Boom _) => Harness.check "both fails if a side fails" true
       | _ => Harness.check "both fails if a side fails" false)

  fun testAll () =
    (case A.runToCompletion (A.all [A.return 1, A.return 2, A.return 3]) of
         R.Ok xs => Harness.checkIntList "all" ([1,2,3], xs)
       | _ => Harness.check "all" false)

  fun testAllEmpty () =
    (case A.runToCompletion (A.all ([] : int A.async list)) of
         R.Ok xs => Harness.checkIntList "all [] succeeds with []" ([], xs)
       | _ => Harness.check "all [] succeeds with []" false)

  fun testAllOrderWithSleeps () =
    (* results stay in input order even though completion order differs *)
    (case A.runToCompletion (A.all
            [ A.sleep 30 >>= (fn () => A.return 1)
            , A.sleep 10 >>= (fn () => A.return 2)
            , A.sleep 20 >>= (fn () => A.return 3) ]) of
         R.Ok xs => Harness.checkIntList "all keeps input order with sleeps"
                      ([1,2,3], xs)
       | _ => Harness.check "all keeps input order with sleeps" false)

  fun testAllFails () =
    (case A.runToCompletion (A.all [A.return 1, A.fail (Boom "x"), A.return 3]) of
         R.Error (Boom _) => Harness.check "all fails if any fails" true
       | _ => Harness.check "all fails if any fails" false)

  fun testRace () =
    expectOkInt "race picks fastest"
      (2, A.race [ A.sleep 100 >>= (fn () => A.return 1)
                 , A.sleep 5   >>= (fn () => A.return 2) ])

  fun testRaceEmptyFails () =
    (case A.runToCompletion (A.race ([] : int A.async list)) of
         R.Error _ => Harness.check "race [] fails" true
       | _ => Harness.check "race [] fails" false)

  (* ---- future interop ---- *)

  fun testFromFuture () =
    let val s = S.new ()
        val (p, f) = F.promise s
        val fut = A.start s (A.fromFuture f >>= (fn x => A.return (x + 1)))
    in
      F.fulfil p 41;
      S.run s;
      Harness.checkInt "fromFuture threads value"
        (42, R.get (valOf (F.peek fut)))
    end

  fun testToFutureStart () =
    let val s = S.new ()
        val fut = A.toFuture s (A.return 5 >>= (fn x => A.return (x * 2)))
    in
      (* A pure async (no sleep / no pending await) resolves eagerly during
         start, since every continuation is invoked synchronously. *)
      Harness.checkBool "pure toFuture resolves eagerly"
        (true, F.isResolved fut);
      S.run s;
      Harness.checkInt "toFuture value" (10, R.get (valOf (F.peek fut)))
    end

  fun testToFutureSleepDefers () =
    let val s = S.new ()
        val fut = A.toFuture s (A.sleep 10 >>= (fn () => A.return 10))
    in
      (* With a sleep, completion must wait for the scheduler to advance. *)
      Harness.checkBool "async with sleep is pending before run"
        (false, F.isResolved fut);
      S.run s;
      Harness.checkInt "async with sleep resolves after run"
        (10, R.get (valOf (F.peek fut)))
    end

  fun testStartPureRunsEagerly () =
    let val s = S.new () val ran = ref false
    in
      (* delay's thunk runs synchronously inside start (pure, no yield). *)
      ignore (A.start s (A.delay (fn () => ran := true)));
      Harness.checkBool "pure start runs eagerly" (true, !ran)
    end

  fun testStartSleepDefers () =
    let val s = S.new () val ran = ref false
        val prog = A.sleep 1 >>= (fn () => A.delay (fn () => ran := true))
    in
      ignore (A.start s prog);
      Harness.checkBool "start with sleep defers work" (false, !ran);
      S.run s;
      Harness.checkBool "deferred work runs during run" (true, !ran)
    end

  fun testRoundTrip () =
    let val s = S.new ()
        val original = A.return 21 >>= (fn x => A.return (x * 2))
        val fut = A.toFuture s original
        val back = A.fromFuture fut
        val fut2 = A.start s back
    in
      S.run s;
      Harness.checkInt "async -> future -> async round trip"
        (42, R.get (valOf (F.peek fut2)))
    end

  (* ---- end to end ---- *)

  fun testPipeline () =
    let
      fun fetch (delay, value) = A.sleep delay >>= (fn () => A.return value)
      val prog =
        A.both (fetch (20, 100), fetch (10, 23)) >>= (fn (a, b) =>
        A.sleep 5 >>= (fn () =>
        A.return (a + b)))
    in
      expectOkInt "end-to-end async pipeline" (123, prog)
    end

  fun testPipelineWithRecover () =
    let
      val flaky = A.sleep 5 >>= (fn () => A.fail (Boom "transient"))
      val prog =
        A.recover flaky (fn _ => A.return 0) >>= (fn base =>
        A.all [A.return 1, A.return 2, A.return 3] >>= (fn xs =>
        A.return (base + List.foldl op+ 0 xs)))
    in
      expectOkInt "pipeline recovers then sums" (6, prog)
    end

  fun testMapErrorFnRaises () =
    Harness.check "mapError fn exception becomes Error"
      (isBoom (A.runToCompletion
                 (A.mapError (fn _ => raise Boom "x") (A.fail Other : int A.async)))
       handle Boom _ => false)

  fun testNegativeSleepFails () =
    let
      val s = S.new ()
      val fut = A.start s (A.sleep 1 >>= (fn () => A.sleep ~1))
      val () = S.run s handle Fail _ => ()
      fun failed r = case r of R.Error (Fail _) => true | _ => false
    in
      Harness.check "sleep ~1 fails"
        (failed (A.runToCompletion (A.sleep ~1)) handle Fail _ => false);
      Harness.check "sleep ~1 in a chain resolves the future"
        (case F.peek fut of SOME r => failed r | NONE => false);
      Harness.check "sleep ~1 can be recovered"
        (R.isOk (A.runToCompletion (A.recover (A.sleep ~1) (fn _ => A.return ())))
         handle Fail _ => false)
    end

  (* The loser reschedules itself; it stops at 1000 only so that a regression
     fails here instead of hanging. *)
  fun testRunStopsAtResult () =
    let
      val ticks = ref 0
      fun loop () =
        if !ticks >= 1000 then A.return 0
        else A.sleep 1 >>= (fn () => (ticks := !ticks + 1; loop ()))
      val r = A.runToCompletion (A.race [A.return 1, loop ()])
    in
      Harness.checkInt "race result with a looping loser" (1, R.get r);
      Harness.check "runToCompletion stops once resolved" (!ticks < 10)
    end

  fun testFromFutureOtherScheduler () =
    let
      val other = S.new ()
      fun await f = A.runToCompletion (A.fromFuture f)
    in
      Harness.checkBool "resolved future from another scheduler"
        (true, case await (F.resolved other 7) of R.Ok 7 => true | _ => false)
        handle Fail _ => Harness.check "resolved future from another scheduler" false;
      Harness.check "failed future from another scheduler"
        (isBoom (await (F.failed other (Boom "f") : int F.future))
         handle Fail _ => false)
    end

  fun run () =
    ( Harness.section "Async"
    ; testReturnBind ()
    ; testMap ()
    ; testAndThen ()
    ; testDelayValue ()
    ; testLeftIdentity ()
    ; testRightIdentity ()
    ; testAssociativity ()
    ; testDeepBindChain ()
    ; testSleepReturns ()
    ; testConcurrentSleepOrder ()
    ; testInterleavedSleeps ()
    ; testFailShortCircuits ()
    ; testFailValue ()
    ; testDelayCaptures ()
    ; testBindFnRaises ()
    ; testRecover ()
    ; testRecoverPassesSuccess ()
    ; testRecoverHandlerRaises ()
    ; testMapError ()
    ; testMapErrorOnSuccess ()
    ; testBoth ()
    ; testBothFails ()
    ; testAll ()
    ; testAllEmpty ()
    ; testAllOrderWithSleeps ()
    ; testAllFails ()
    ; testRace ()
    ; testRaceEmptyFails ()
    ; testFromFuture ()
    ; testToFutureStart ()
    ; testToFutureSleepDefers ()
    ; testStartPureRunsEagerly ()
    ; testStartSleepDefers ()
    ; testRoundTrip ()
    ; testPipeline ()
    ; testPipelineWithRecover ()
    ; testMapErrorFnRaises ()
    ; testNegativeSleepFails ()
    ; testRunStopsAtResult ()
    ; testFromFutureOtherScheduler ()
    )
end
