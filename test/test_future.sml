(* test_future.sml

   Tests for the Future / Promise layer: write-once semantics, asynchronous
   callback dispatch, registration ordering, map/bind/mapError/recover,
   error propagation and short-circuiting, and the both/all/race combinators
   under out-of-order completion. *)

structure FutureTests :>
sig
  val run : unit -> unit
end =
struct
  structure R = AsyncResult
  structure S = Scheduler
  structure F = Future
  open Support

  (* ---- creation / inspection ---- *)

  fun testResolvedPeek () =
    let val s = S.new ()
        val f = F.resolved s 7
    in
      (* resolved future is immediately Done *)
      Harness.checkBool "resolved is isResolved" (true, F.isResolved f);
      Harness.checkInt "peek resolved" (7, R.get (valOf (F.peek f)))
    end

  fun testFailedPeek () =
    let val s = S.new ()
        val f = F.failed s Other
    in
      Harness.checkBool "failed is isResolved" (true, F.isResolved f);
      Harness.checkBool "peek failed is Error"
        (true, R.isError (valOf (F.peek f)))
    end

  fun testFromResult () =
    let val s = S.new ()
        val f = F.fromResult s (R.ok 99)
    in Harness.checkInt "fromResult Ok" (99, R.get (valOf (F.peek f))) end

  fun testPendingPeek () =
    let val s = S.new ()
        val (_, f) = F.promise s
    in
      Harness.checkBool "pending not resolved" (false, F.isResolved f);
      Harness.checkBool "peek pending is NONE"
        (true, not (Option.isSome (F.peek f)))
    end

  fun testScheduler () =
    let val s = S.new ()
        val (p, f) = F.promise s
        val g = F.map (fn x => x + 1) f
        val out = ref ~1
    in
      (* derived future is driven by the same scheduler *)
      F.onComplete g (fn R.Ok v => out := v | _ => ());
      F.fulfil p 10;
      S.run s;
      Harness.checkInt "map runs on the same scheduler" (11, !out)
    end

  (* ---- asynchronous dispatch ---- *)

  fun testCallbackAsync () =
    let val s = S.new () val log = newLog ()
        val (p, f) = F.promise s
    in
      F.onComplete f (fn R.Ok v => noteTo log v | _ => noteTo log ~1);
      noteTo log 100;          (* registration must not fire callback *)
      F.fulfil p 200;
      noteTo log 300;          (* fulfil must not fire callback synchronously *)
      S.run s;
      Harness.checkIntList "callbacks fire asynchronously"
        ([100,300,200], readLog log)
    end

  fun testCallbackRegistrationOrder () =
    let val s = S.new () val log = newLog ()
        val (p, f) = F.promise s
    in
      F.onComplete f (fn _ => noteTo log 1);
      F.onComplete f (fn _ => noteTo log 2);
      F.onComplete f (fn _ => noteTo log 3);
      F.fulfil p ();
      S.run s;
      Harness.checkIntList "callbacks fire in registration order"
        ([1,2,3], readLog log)
    end

  fun testOnCompleteAfterResolved () =
    let val s = S.new () val log = newLog ()
        val f = F.resolved s 5
    in
      (* registering on an already-resolved future still defers via scheduler *)
      F.onComplete f (fn R.Ok v => noteTo log v | _ => ());
      noteTo log 1;
      S.run s;
      Harness.checkIntList "onComplete on resolved still deferred"
        ([1,5], readLog log)
    end

  fun testManyCallbacks () =
    let val s = S.new () val log = newLog ()
        val (p, f) = F.promise s
    in
      List.app (fn i => F.onComplete f (fn _ => noteTo log i))
               [1,2,3,4,5,6,7,8];
      F.fulfil p ();
      S.run s;
      Harness.checkIntList "many callbacks preserve order"
        ([1,2,3,4,5,6,7,8], readLog log)
    end

  (* ---- write-once ---- *)

  fun testWriteOnce () =
    let val s = S.new ()
        val (p, _) = F.promise s
    in
      F.fulfil p 1;
      Harness.checkRaises "second fulfil raises" (fn () => F.fulfil p 2)
    end

  fun testCompleteThenReject () =
    let val s = S.new ()
        val (p, _) = F.promise s
    in
      F.fulfil p 1;
      Harness.checkRaises "fulfil then reject raises"
        (fn () => F.reject p Other)
    end

  (* ---- transforms ---- *)

  fun testMapBind () =
    let val s = S.new ()
        val (p, f) = F.promise s
        val g = F.bind (F.map (fn x => x + 1) f) (fn y => F.resolved s (y * 10))
        val out = ref ~1
    in
      F.onComplete g (fn R.Ok v => out := v | _ => ());
      F.fulfil p 4;
      S.run s;
      Harness.checkInt "map then bind" (50, !out)
    end

  fun testErrorThroughMap () =
    let val s = S.new ()
        val (p, f) = F.promise s
        val g = F.map (fn x => x + 1) f
        val sawError = ref false
    in
      F.onComplete g (fn R.Error _ => sawError := true | _ => ());
      F.reject p (Boom "nope");
      S.run s;
      Harness.checkBool "error propagates through map" (true, !sawError)
    end

  fun testErrorThroughBind () =
    let val s = S.new ()
        val (p, f) = F.promise s
        val bindRan = ref false
        val g = F.bind f (fn x => (bindRan := true; F.resolved s x))
        val sawError = ref false
    in
      F.onComplete g (fn R.Error _ => sawError := true | _ => ());
      F.reject p (Boom "nope");
      S.run s;
      Harness.checkBool "error skips the bind function" (false, !bindRan);
      Harness.checkBool "error propagates through bind" (true, !sawError)
    end

  fun testBindFnRaises () =
    let val s = S.new ()
        val f = F.resolved s 1
        val g = F.bind f (fn _ => raise Boom "in bind")
        val res = ref (R.ok 0)
    in
      F.onComplete g (fn r => res := r);
      S.run s;
      Harness.check "bind fn raising becomes Error" (isBoom (!res))
    end

  fun testMapError () =
    let val s = S.new ()
        val (p, f) = F.promise s
        val g = F.mapError (fn _ => Boom "wrapped") f
        val res = ref (R.ok 0)
    in
      F.onComplete g (fn r => res := r);
      F.reject p Other;
      S.run s;
      Harness.check "mapError rewrites the error" (isBoom (!res))
    end

  fun testMapErrorOnOk () =
    let val s = S.new ()
        val f = F.resolved s 8
        val g = F.mapError (fn _ => Boom "x") f
        val out = ref ~1
    in
      F.onComplete g (fn R.Ok v => out := v | _ => ());
      S.run s;
      Harness.checkInt "mapError leaves success untouched" (8, !out)
    end

  fun testRecover () =
    let val s = S.new ()
        val (p, f) = F.promise s
        val g = F.recover f (fn _ => F.resolved s 999)
        val out = ref ~1
    in
      F.onComplete g (fn R.Ok v => out := v | _ => ());
      F.reject p (Boom "recover me");
      S.run s;
      Harness.checkInt "recover replaces failure" (999, !out)
    end

  fun testRecoverPassesSuccess () =
    let val s = S.new ()
        val f = F.resolved s 3
        val handlerRan = ref false
        val g = F.recover f (fn _ => (handlerRan := true; F.resolved s 0))
        val out = ref ~1
    in
      F.onComplete g (fn R.Ok v => out := v | _ => ());
      S.run s;
      Harness.checkBool "recover handler not called on success"
        (false, !handlerRan);
      Harness.checkInt "recover passes success through" (3, !out)
    end

  fun testRecoverHandlerRaises () =
    let val s = S.new ()
        val f = F.failed s Other
        val g = F.recover f (fn _ => raise Boom "in handler")
        val res = ref (R.ok 0)
    in
      F.onComplete g (fn r => res := r);
      S.run s;
      Harness.check "recover handler raising becomes Error" (isBoom (!res))
    end

  (* ---- both ---- *)

  fun testBoth () =
    let val s = S.new ()
        val (pa, fa) = F.promise s
        val (pb, fb) = F.promise s
        val out = ref (~1, ~1)
    in
      F.onComplete (F.both (fa, fb)) (fn R.Ok pair => out := pair | _ => ());
      F.fulfil pb 2;
      F.fulfil pa 1;
      S.run s;
      Harness.check "both collects both values" (!out = (1, 2))
    end

  fun testBothFirstFails () =
    let val s = S.new ()
        val (pa, fa) = F.promise s
        val (pb, fb) = F.promise s
        val res = ref (R.ok (0,0))
    in
      F.onComplete (F.both (fa, fb)) (fn r => res := r);
      F.reject pa (Boom "a");
      F.fulfil pb 2;
      S.run s;
      Harness.check "both fails if first side fails" (isBoom (!res))
    end

  fun testBothSecondFails () =
    let val s = S.new ()
        val (pa, fa) = F.promise s
        val (pb, fb) = F.promise s
        val res = ref (R.ok (0,0))
    in
      F.onComplete (F.both (fa, fb)) (fn r => res := r);
      F.fulfil pa 1;
      F.reject pb (Boom "b");
      S.run s;
      Harness.check "both fails if second side fails" (isBoom (!res))
    end

  fun testBothBothFailFirstWins () =
    let val s = S.new ()
        val (pa, fa) = F.promise s
        val (pb, fb) = F.promise s
        val count = ref 0
    in
      F.onComplete (F.both (fa, fb)) (fn _ => count := !count + 1);
      F.reject pa (Boom "a");
      F.reject pb Other;
      S.run s;
      Harness.checkInt "both settles exactly once when both fail" (1, !count)
    end

  (* ---- all ---- *)

  fun testAllOrder () =
    let val s = S.new ()
        val ps = List.tabulate (4, fn _ => F.promise s)
        val futs = List.map (fn (_, f) => f) ps
        val out = ref []
    in
      F.onComplete (F.all futs) (fn R.Ok xs => out := xs | _ => ());
      F.fulfil (#1 (List.nth (ps, 2))) 30;
      F.fulfil (#1 (List.nth (ps, 0))) 10;
      F.fulfil (#1 (List.nth (ps, 3))) 40;
      F.fulfil (#1 (List.nth (ps, 1))) 20;
      S.run s;
      Harness.checkIntList "all preserves input order vs completion order"
        ([10,20,30,40], !out)
    end

  fun testAllSingleton () =
    let val s = S.new ()
        val f = F.resolved s 42
        val out = ref []
    in
      F.onComplete (F.all [f]) (fn R.Ok xs => out := xs | _ => ());
      S.run s;
      Harness.checkIntList "all of one" ([42], !out)
    end

  fun testAllFailure () =
    let val s = S.new ()
        val (p0, f0) = F.promise s
        val (p1, f1) = F.promise s
        val (p2, f2) = F.promise s
        val res = ref (R.ok [])
    in
      F.onComplete (F.all [f0, f1, f2]) (fn r => res := r);
      F.fulfil p0 1;
      F.reject p1 (Boom "mid");
      F.fulfil p2 3;
      S.run s;
      Harness.check "all fails if any element fails" (isBoom (!res))
    end

  fun testAllEmptyRaises () =
    Harness.checkRaises "Future.all [] raises"
      (fn () => F.all ([] : int F.future list))

  (* ---- race ---- *)

  fun testRaceSuccess () =
    let val s = S.new ()
        val (pa, fa) = F.promise s
        val (pb, fb) = F.promise s
        val out = ref ~1
    in
      F.onComplete (F.race [fa, fb]) (fn R.Ok v => out := v | _ => ());
      F.fulfil pb 2;
      F.fulfil pa 1;
      S.run s;
      Harness.checkInt "race yields first to settle" (2, !out)
    end

  fun testRaceFailureWins () =
    let val s = S.new ()
        val (pa, fa) = F.promise s
        val (pb, fb) = F.promise s
        val res = ref (R.ok 0)
    in
      F.onComplete (F.race [fa, fb]) (fn r => res := r);
      F.reject pa (Boom "fast-fail");
      F.fulfil pb 2;
      S.run s;
      Harness.check "race can be won by a failure" (isBoom (!res))
    end

  fun testRaceSettlesOnce () =
    let val s = S.new ()
        val (pa, fa) = F.promise s
        val (pb, fb) = F.promise s
        val count = ref 0
    in
      F.onComplete (F.race [fa, fb]) (fn _ => count := !count + 1);
      F.fulfil pa 1;
      F.fulfil pb 2;
      S.run s;
      Harness.checkInt "race settles exactly once" (1, !count)
    end

  fun testRaceEmptyRaises () =
    Harness.checkRaises "Future.race [] raises"
      (fn () => F.race ([] : int F.future list))

  fun testRaceAlreadyResolved () =
    let val s = S.new ()
        val out = ref ~1
    in
      F.onComplete (F.race [F.resolved s 7, F.resolved s 9])
        (fn R.Ok v => out := v | _ => ());
      S.run s;
      (* both already resolved; first registered wins deterministically *)
      Harness.checkInt "race among resolved picks first registered" (7, !out)
    end

  (* A raising function fails the derived future instead of escaping run. *)
  fun testMapFnRaises () =
    let val s = S.new ()
        val m = F.map (fn _ => raise Boom "map") (F.resolved s 1)
        val e = F.mapError (fn _ => raise Boom "mapError")
                           (F.failed s Other : int F.future)
        val down = F.map (fn x => x + 1) m
        val returned = (S.run s; true) handle Boom _ => false
        fun boom f = case F.peek f of SOME r => isBoom r | NONE => false
    in
      Harness.check "run survives a raising map function" returned;
      Harness.check "map fn exception becomes Error" (boom m);
      Harness.check "mapError fn exception becomes Error" (boom e);
      Harness.check "map fn exception reaches downstream" (boom down)
    end

  fun run () =
    ( Harness.section "Future"
    ; testResolvedPeek ()
    ; testFailedPeek ()
    ; testFromResult ()
    ; testPendingPeek ()
    ; testScheduler ()
    ; testCallbackAsync ()
    ; testCallbackRegistrationOrder ()
    ; testOnCompleteAfterResolved ()
    ; testManyCallbacks ()
    ; testWriteOnce ()
    ; testCompleteThenReject ()
    ; testMapBind ()
    ; testErrorThroughMap ()
    ; testErrorThroughBind ()
    ; testBindFnRaises ()
    ; testMapError ()
    ; testMapErrorOnOk ()
    ; testRecover ()
    ; testRecoverPassesSuccess ()
    ; testRecoverHandlerRaises ()
    ; testBoth ()
    ; testBothFirstFails ()
    ; testBothSecondFails ()
    ; testBothBothFailFirstWins ()
    ; testAllOrder ()
    ; testAllSingleton ()
    ; testAllFailure ()
    ; testAllEmptyRaises ()
    ; testRaceSuccess ()
    ; testRaceFailureWins ()
    ; testRaceSettlesOnce ()
    ; testRaceEmptyRaises ()
    ; testRaceAlreadyResolved ()
    ; testMapFnRaises ()
    )
end
