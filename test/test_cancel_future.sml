(* test_cancel_future.sml

   Tests for Cancel tokens and for the Future combinators added after the
   first release (allOn, allSettled, any, map2, tap, void), plus the parts
   of Future the older suite never called. *)

structure CancelFutureTests :>
sig
  val run : unit -> unit
end =
struct
  open Ext
  structure C = Cancel

  (* ---- Cancel ---- *)

  fun testCancelBasics () =
    let
      val () = Harness.section "Cancel"
      val t = C.new ()
      val log = newSLog ()
      fun note s () = noteStr log s
      val () = Harness.checkBool "a new token is live" (false, C.isCancelled t)
      val () = C.onCancel t (note "a")
      val b = C.subscribe t (note "b")
      val () = C.onCancel t (note "c")
      val () = Harness.checkInt "three callbacks registered" (3, C.subscribers t)
      val () = C.unsubscribe b
      val () = Harness.checkInt "unsubscribe removes one" (2, C.subscribers t)
      val () = C.unsubscribe b
      val () = Harness.checkInt "unsubscribing twice removes only one" (2, C.subscribers t)
      val () = Harness.checkStringList "nothing runs before cancel" ([], readSLog log)
      val () = C.cancel t
      val () = Harness.checkBool "cancel flips the token" (true, C.isCancelled t)
      val () = Harness.checkStringList "callbacks run in registration order, unsubscribed one skipped"
                 (["a", "c"], readSLog log)
      val () = Harness.checkInt "no callbacks left" (0, C.subscribers t)
      val () = C.cancel t
      val () = Harness.checkStringList "a second cancel runs nothing" (["a", "c"], readSLog log)
      val () = C.onCancel t (note "late")
      val () = Harness.checkStringList "onCancel on a cancelled token runs at once"
                 (["a", "c", "late"], readSLog log)
      val late = C.subscribe t (note "late2")
      val () = C.unsubscribe late
    in
      Harness.checkStringList "subscribe on a cancelled token runs at once too"
        (["a", "c", "late", "late2"], readSLog log);
      Harness.checkInt "and leaves nothing registered" (0, C.subscribers t)
    end

  fun testCancelEdge () =
    let
      (* a raising callback does not stop the others or escape *)
      val t = C.new ()
      val log = newSLog ()
      fun note s () = noteStr log s
      val () = C.onCancel t (note "first")
      val () = C.onCancel t (fn () => raise Boom "callback")
      val () = C.onCancel t (note "third")
      val outcome = raised (fn () => C.cancel t)

      (* a callback that unsubscribes a later one *)
      val t2 = C.new ()
      val log2 = newSLog ()
      val later : C.subscription option ref = ref NONE
      val () = C.onCancel t2 (fn () => C.unsubscribe (valOf (!later)))
      val () = later := SOME (C.subscribe t2 (fn () => noteStr log2 "removed"))
      val () = C.onCancel t2 (fn () => noteStr log2 "kept")
      val () = C.cancel t2

      (* a callback that registers another during cancel *)
      val t3 = C.new ()
      val log3 = newSLog ()
      val () = C.onCancel t3 (fn () =>
                 ( noteStr log3 "outer"
                 ; C.onCancel t3 (fn () => noteStr log3 "inner") ))
      val () = C.onCancel t3 (fn () => noteStr log3 "next")
      val () = C.cancel t3

      (* a callback that cancels its own token again *)
      val t4 = C.new ()
      val n4 = ref 0
      val () = C.onCancel t4 (fn () => (n4 := !n4 + 1; C.cancel t4))
      val () = C.cancel t4
    in
      Harness.checkString "cancel does not raise when a callback does" ("no exception", outcome);
      Harness.checkStringList "callbacks around a raising one still run"
        (["first", "third"], readSLog log);
      Harness.checkStringList "a callback can unsubscribe a later one during cancel"
        (["kept"], readSLog log2);
      Harness.checkInt "the count ends at zero" (0, C.subscribers t2);
      Harness.checkStringList "a callback registered during cancel runs immediately"
        (["outer", "inner", "next"], readSLog log3);
      Harness.checkInt "re-entrant cancel runs a callback once" (1, !n4)
    end

  fun testCancelChild () =
    let
      val p = C.new ()
      val log = newSLog ()
      fun note s () = noteStr log s
      val () = C.onCancel p (note "p1")
      val c = C.child p
      val () = C.onCancel c (note "c1")
      val () = C.onCancel p (note "p2")
      val g = C.child c
      val () = C.onCancel g (note "g1")
      val () = C.onCancel c (note "c2")
      val () = C.cancel p

      val p2 = C.new ()
      val c2 = C.child p2
      val () = C.cancel c2

      val dead = C.new ()
      val () = C.cancel dead
      val orphan = C.child dead
    in
      Harness.checkStringList "children are cancelled in place, depth first"
        (["p1", "c1", "g1", "c2", "p2"], readSLog log);
      Harness.checkBool "child is cancelled with the parent" (true, C.isCancelled c);
      Harness.checkBool "grandchild too" (true, C.isCancelled g);
      Harness.checkBool "cancelling a child leaves the parent live" (false, C.isCancelled p2);
      Harness.checkBool "the child itself is cancelled" (true, C.isCancelled c2);
      Harness.checkBool "a child of a cancelled token starts cancelled" (true, C.isCancelled orphan)
    end

  fun testChildLink () =
    let
      val p = C.new ()
      val log = newSLog ()
      fun note s () = noteStr log s
      val a = C.child p
      val b = C.child p
      val c = C.child p
      val () = C.onCancel a (note "a")
      val () = C.onCancel b (note "b")
      val () = C.onCancel c (note "c")
      val three = C.subscribers p
      val () = C.cancel b
      val two = C.subscribers p
      val () = C.cancel b
      val still = C.subscribers p
      val () = C.cancel p

      (* one long-lived token, one child per request *)
      val server = C.new ()
      val live = C.child server
      fun requests 0 = ()
        | requests n = (C.cancel (C.child server); requests (n - 1))
      val () = requests 100000
      val left = C.subscribers server
      val () = C.cancel server
    in
      Harness.checkInt "a live child is registered on its parent" (3, three);
      Harness.checkInt "cancelling a child takes it off the parent" (2, two);
      Harness.checkInt "once" (2, still);
      Harness.checkStringList "the other children stay linked, in order" (["b", "a", "c"], readSLog log);
      Harness.checkInt "nothing is left on a cancelled parent" (0, C.subscribers p);
      Harness.checkInt "100,000 finished children leave only the live one" (1, left);
      Harness.checkBool "which is still cancelled with the parent" (true, C.isCancelled live)
    end

  fun testCancelLarge () =
    let
      val n = 100000
      (* subscribe then unsubscribe, n times, on one long-lived token *)
      val t = C.new ()
      val stray = ref 0
      fun churn i =
        if i >= n then ()
        else (C.unsubscribe (C.subscribe t (fn () => stray := !stray + 1)); churn (i + 1))
      val () = churn 0
      val () = Harness.checkInt "100,000 subscribe/unsubscribe pairs leave nothing" (0, C.subscribers t)

      (* keep every third of 100,000, then cancel *)
      val next = ref 0
      val ordered = ref true
      val subs = List.tabulate (n, fn i =>
                   (i, C.subscribe t (fn () =>
                         (if i >= !next then () else ordered := false; next := i + 1))))
      val () = List.app (fn (i, sub) => if i mod 3 = 0 then () else C.unsubscribe sub) subs
      val kept = (n + 2) div 3
      val () = Harness.checkInt "a third stay registered" (kept, C.subscribers t)
      val ran = ref 0
      val () = C.onCancel t (fn () => ran := !ran + 1)
      val () = C.cancel t

      (* a chain of 100,000 nested children *)
      fun chain (0, tok) = tok
        | chain (k, tok) = chain (k - 1, C.child tok)
      val root = C.new ()
      val leaf = chain (n, root)
      val leafBefore = C.isCancelled leaf
      val () = C.cancel root
    in
      Harness.checkBool "the end of a 100,000-deep chain of children is live before the cancel"
        (false, leafBefore);
      Harness.checkBool "and cancelled with the root" (true, C.isCancelled leaf);
      Harness.checkBool "the survivors run in registration order" (true, !ordered);
      Harness.checkInt "the last survivor ran" (n - (n - 1) mod 3, !next);
      Harness.checkInt "none of the unsubscribed callbacks ran" (0, !stray);
      Harness.checkInt "a callback added afterwards ran once" (1, !ran)
    end

  (* ---- Future: the parts the older suite never called ---- *)

  fun testFutureCore () =
    let
      val () = Harness.section "Future (core, previously untested)"
      val s = S.new ()
      val (p, f) = F.promise s
      val hit = ref false
      val () = S.soon (F.scheduler f) (fn () => hit := true)
      val () = S.run s
      val () = Harness.checkBool "Future.scheduler returns the owning scheduler" (true, !hit)
      val () = F.complete p (R.Ok 12)
      val () = Harness.checkString "complete with Ok" ("Ok 12", optToS intS (F.peek f))
      val () = Harness.checkString "a second write raises Fail with the documented text"
                 ("Fail:Future: promise already completed",
                  raised (fn () => F.complete p (R.Ok 13)))
      val () = Harness.checkString "fulfil after complete raises the same"
                 ("Fail:Future: promise already completed", raised (fn () => F.fulfil p 1))
      val () = Harness.checkString "the first value stays" ("Ok 12", optToS intS (F.peek f))
      val (p2, f2) = F.promise s
      val () = F.complete p2 (R.Error (Boom "c") : int R.result)
      val () = Harness.checkString "complete with Error" ("Error Boom:c", optToS intS (F.peek f2))

      (* both: the error that arrives first wins *)
      fun bothErr firstA =
        let
          val s = S.new ()
          val (pa, fa) = F.promise s
          val (pb, fb) = F.promise s
          val out = F.both (fa : int F.future, fb : int F.future)
        in
          if firstA then (F.reject pa (Boom "a"); F.reject pb (Boom "b"))
          else (F.reject pb (Boom "b"); F.reject pa (Boom "a"));
          S.run s;
          optToS (fn (x, y) => intS x ^ "," ^ intS y) (F.peek out)
        end
    in
      Harness.checkString "both: left error first" ("Error Boom:a", bothErr true);
      Harness.checkString "both: right error first" ("Error Boom:b", bothErr false);
      Harness.checkString "all [] raises Fail, as the signature now says"
        ("Fail:Future.all: empty list has no scheduler (use resolved s [])",
         raised (fn () => F.all ([] : int F.future list)));
      Harness.checkString "race [] raises Empty"
        ("Empty", raised (fn () => F.race ([] : int F.future list)))
    end

  (* ---- Future: new combinators ---- *)

  fun peekAfterRun show s f = (S.run s; optToS show (F.peek f))

  fun testAllOn () =
    let
      val () = Harness.section "Future.allOn / allSettled / any"
      val s = S.new ()
      val empty = F.allOn s ([] : int F.future list)
      val () = Harness.checkString "allOn [] is already resolved with []"
                 ("Ok []", optToS (listS intS) (F.peek empty))
      val hit = ref false
      val () = S.soon (F.scheduler empty) (fn () => hit := true)
      val () = S.run s
      val () = Harness.checkBool "allOn [] lives on the given scheduler" (true, !hit)

      val (p1, f1) = F.promise s
      val (p2, f2) = F.promise s
      val (p3, f3) = F.promise s
      val out = F.allOn s [f1, f2, f3]
      val () = (F.fulfil p3 30; F.fulfil p1 10)
      val () = S.run s
      val () = Harness.checkString "allOn waits for every input" ("pending", optToS (listS intS) (F.peek out))
      val () = F.fulfil p2 20
      val () = Harness.checkString "allOn keeps input order"
                 ("Ok [10,20,30]", peekAfterRun (listS intS) s out)

      val (q1, g1) = F.promise s
      val (q2, g2) = F.promise s
      val (q3, g3) = F.promise s
      val out2 = F.allOn s [g1, g2, g3]
      val () = (F.reject q2 (Boom "second"); F.reject q3 (Boom "third"))
      val () = Harness.checkString "allOn fails with the first error to arrive"
                 ("Error Boom:second", peekAfterRun (listS intS) s out2)
      val () = F.fulfil q1 1
      val () = Harness.checkString "and stays failed when the rest arrive"
                 ("Error Boom:second", peekAfterRun (listS intS) s out2)
    in
      ()
    end

  fun testAllSettled () =
    let
      val s = S.new ()
      val (p1, f1) = F.promise s
      val (p2, f2) = F.promise s
      val (p3, f3) = F.promise s
      val out = F.allSettled [f1, f2, f3]
      val () = (F.reject p2 (Boom "mid"); F.fulfil p3 3)
      val () = S.run s
      val () = Harness.checkString "allSettled waits through failures"
                 ("pending", optToS (listS (resToS intS)) (F.peek out))
      val () = F.fulfil p1 1
    in
      Harness.checkString "allSettled collects every outcome in input order"
        ("Ok [Ok 1,Error Boom:mid,Ok 3]", peekAfterRun (listS (resToS intS)) s out);
      Harness.checkString "allSettled [] raises Empty"
        ("Empty", raised (fn () => F.allSettled ([] : int F.future list)));
      Harness.checkString "allSettledOn [] resolves with []"
        ("Ok []", optToS (listS (resToS intS))
                    (F.peek (F.allSettledOn s ([] : int F.future list))));
      Harness.checkString "allSettledOn with all failures still succeeds"
        ("Ok [Error Other,Error Boom:z]",
         peekAfterRun (listS (resToS intS)) s
           (F.allSettledOn s [F.failed s Other, F.failed s (Boom "z")]))
    end

  fun testAny () =
    let
      val s = S.new ()
      val (p1, f1) = F.promise s
      val (p2, f2) = F.promise s
      val (p3, f3) = F.promise s
      val out = F.any [f1, f2, f3]
      val () = F.reject p1 (Boom "one")
      val () = S.run s
      val () = Harness.checkString "any ignores an early failure" ("pending", optToS intS (F.peek out))
      val () = (F.fulfil p3 33; F.fulfil p2 22)
      val () = Harness.checkString "any takes the first success to arrive"
                 ("Ok 33", peekAfterRun intS s out)

      val (q1, g1) = F.promise s
      val (q2, g2) = F.promise s
      val out2 = F.any [g1, g2] : int F.future
      val () = (F.reject q2 (Boom "early"); F.reject q1 (Boom "late"))
    in
      Harness.checkString "any fails with the last error when all fail"
        ("Error Boom:late", peekAfterRun intS s out2);
      Harness.checkString "any [] raises Empty"
        ("Empty", raised (fn () => F.any ([] : int F.future list)));
      Harness.checkString "any of one failure is that failure"
        ("Error Other", peekAfterRun intS s (F.any [F.failed s Other]))
    end

  fun testSmall () =
    let
      val () = Harness.section "Future.map2 / tap / void"
      val s = S.new ()
      val log = newLog ()
    in
      Harness.checkString "map2 combines two successes"
        ("Ok 7", peekAfterRun intS s (F.map2 (op +) (F.resolved s 3, F.resolved s 4)));
      Harness.checkString "map2 fails when a side fails"
        ("Error Other", peekAfterRun intS s (F.map2 (op +) (F.resolved s 3, F.failed s Other)));
      Harness.checkString "map2 captures a raise from the function"
        ("Error Boom:f", peekAfterRun intS s
           (F.map2 (fn (_ : int, _ : int) => raise Boom "f") (F.resolved s 3, F.resolved s 4)));
      Harness.checkString "tap passes the value through"
        ("Ok 5", peekAfterRun intS s (F.tap (noteTo log) (F.resolved s 5)));
      Harness.checkIntList "tap ran its effect once" ([5], readLog log);
      Harness.checkString "tap does not run on failure"
        ("Error Other", peekAfterRun intS s (F.tap (noteTo log) (F.failed s Other)));
      Harness.checkIntList "no extra effect" ([5], readLog log);
      Harness.checkString "a raising tap fails the result"
        ("Error Boom:t", peekAfterRun intS s (F.tap (fn _ => raise Boom "t") (F.resolved s 5)));
      Harness.checkString "void keeps success"
        ("Ok ()", peekAfterRun unitS s (F.void (F.resolved s 5)));
      Harness.checkString "void keeps failure"
        ("Error Other", peekAfterRun unitS s (F.void (F.failed s Other : int F.future)))
    end

  fun testFutureLarge () =
    let
      val () = Harness.section "Future combinators at 100,000 inputs"
      val n = 100000
      val s = S.new ()
      val pairs = List.tabulate (n, fn _ => F.promise s) : (int F.promise * int F.future) list
      val futs = List.map #2 pairs
      val all = F.allOn s futs
      val settled = F.allSettledOn s futs
      val any = F.any futs
      (* complete from the back, failing every odd index *)
      fun fill (_, []) = ()
        | fill (i, (p, _) :: rest) =
            ( if i mod 2 = 1 then F.reject p Other else F.fulfil p i
            ; fill (i - 1, rest) )
      val () = fill (n - 1, List.rev pairs)
      val () = S.run s
      val oks = case F.peek settled of
                    SOME (R.Ok rs) => List.length (List.filter R.isOk rs)
                  | _ => ~1
      val total = case F.peek settled of SOME (R.Ok rs) => List.length rs | _ => ~1

      val s2 = S.new ()
      (* the values 0..6 repeated: 14285 full rounds of 21, then 0+1+2+3+4 *)
      val sum = peekAfterRun (fn xs => intS (List.foldl (op +) 0 xs)) s2
                  (F.allOn s2 (List.tabulate (n, fn i => F.resolved s2 (i mod 7))))
    in
      Harness.checkString "allOn of 100,000 fails with the first rejection"
        ("Error Other", optToS (listS intS) (F.peek all));
      Harness.checkInt "allSettledOn returns 100,000 outcomes" (n, total);
      Harness.checkInt "half of them successes" (n div 2, oks);
      Harness.checkString "any takes the first fulfilled" ("Ok 99998", optToS intS (F.peek any));
      Harness.checkString "allOn of 100,000 successes keeps every value" ("Ok 299995", sum)
    end

  fun run () =
    ( testCancelBasics ()
    ; testCancelEdge ()
    ; testCancelChild ()
    ; testChildLink ()
    ; testCancelLarge ()
    ; testFutureCore ()
    ; testAllOn ()
    ; testAllSettled ()
    ; testAny ()
    ; testSmall ()
    ; testFutureLarge () )
end
