# sml-async

[![CI](https://github.com/sjqtentacles/sml-async/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-async/actions/workflows/ci.yml)

A small, portable asynchronous programming library for Standard ML.

`sml-async` gives you a deterministic, dependency-free way to write
concurrent, callback-driven code in SML. It is built in three layers that
fit together:

1. **Scheduler** -- the engine. A cooperative event loop with a FIFO
   ready-queue and a logical clock for timers. No threads, no OS I/O.
2. **Future** -- the value. A write-once placeholder (`'a future`) for a
   result that arrives later, with combinators like `map`, `bind`, `both`,
   `all`, and `race`.
3. **Async monad** -- the ergonomics. An `'a async` type with
   `return`/`bind` (`>>=`) for writing sequential-looking asynchronous code,
   plus `sleep`, error handling, and the same combinators.

On top of those sit time limits (`timeout`, `deadline`), `retry` with
back-off, bounded concurrency (`parTraverse`), resource safety (`finally`,
`bracket`) and explicit cancellation through `Cancel` tokens.

Because time is a *logical* quantity advanced by the scheduler (not the wall
clock) and there is no I/O, every program is **fully deterministic and
reproducible** -- the test suite asserts exact ordering, and the output is
byte-for-byte identical across compilers.

## Portability

Pure Standard ML using only the Basis library -- no `Thread`, no `callcc`,
no sockets. Verified on:

- **MLton** 20210117
- **Poly/ML** 5.9.1

The sources are shared via [ML Basis](http://mlton.org/MLBasis) (`.mlb`)
file lists. MLton consumes them natively; Poly/ML uses the small,
self-contained [`tools/polybuild`](tools/polybuild) wrapper.

## Building and testing

```sh
make test        # build + run the suite under MLton (default)
make test-poly   # build + run the suite under Poly/ML
make all-tests   # run under both
make example      # build + run the examples (MLton)
make example-poly # build + run the examples (Poly/ML)
make clean
```

Binaries are written to `bin/`.

## Installing with smlpkg

`sml-async` follows the conventions of the
[`smlpkg`](https://github.com/diku-dk/smlpkg) package manager. There is no
registry or account to sign up for -- packages are referenced directly by
their git URL. In your own project's directory:

```sh
smlpkg add github.com/sjqtentacles/sml-async
smlpkg sync
```

This downloads the library into
`lib/github.com/sjqtentacles/sml-async/`. Reference it from your own `.mlb`
with a relative path to `sml-async.mlb`, e.g.:

```
lib/github.com/sjqtentacles/sml-async/sml-async.mlb
```

For Poly/ML, feed `lib/github.com/sjqtentacles/sml-async/sources.mlb` to
[`tools/polybuild`](tools/polybuild) (or your own wrapper).

## Project layout

```
sml.pkg               smlpkg manifest (package name + requires)
lib/github.com/sjqtentacles/sml-async/
  sml-async.mlb       public library basis (Basis + sources)
  sources.mlb         ordered source list (the library)
  result.sml          'a result = Ok of 'a | Error of exn; cancellation tokens
  scheduler.sig/.sml  event loop: ready-queue + logical-clock timers
  future.sig/.sml     'a future / 'a promise and combinators
  async.sig/.sml      'a async CPS monad + future interop
examples/
  demo.sml            concurrent fetch + retry tour
  limits.sml          time limits, cancellation, bounded concurrency, back-off
  entry.sml/main.sml  example entry points
test/
  sources.mlb         test basis
  harness.sml         tiny assertion harness
  support.sml         shared test helpers + exceptions
  test.sml            AsyncResult + Scheduler tests
  test_future.sml     Future / Promise tests
  test_async.sml      Async monad tests
  test_extended.sml   scheduler controls, timer order, AsyncResult additions
  test_cancel_future.sml  Cancel tokens and the newer Future combinators
  test_async_ext.sml  Async additions: limits, retry, cancellation, laws
  entry.sml           defines `main` (runs all suites)
  main.sml            top-level `main ()` call (MLton only)
tools/polybuild       Poly/ML build wrapper for flat .mlb files
Makefile
```

## Using the library

When building from a checkout, add the public basis
`lib/github.com/sjqtentacles/sml-async/sml-async.mlb` to your own MLB
(MLton / MLKit), or feed the matching `sources.mlb` to `tools/polybuild`
(Poly/ML). The structures exposed are `Scheduler`, `Future`, `Async` and
`Cancel` (plus `AsyncResult` for the success/failure type).

### The async monad (recommended)

```sml
(* Bring the bind operator into scope. *)
infix >>=
val op >>= = Async.>>=

(* A computation that "fetches" two values concurrently (each after a
   logical delay), then combines them. *)
val program =
  Async.both
    ( Async.sleep 20 >>= (fn () => Async.return 100)
    , Async.sleep 10 >>= (fn () => Async.return 23) )
  >>= (fn (a, b) => Async.return (a + b))

(* Run it on a fresh scheduler, driving the clock to completion. *)
val result = Async.runToCompletion program
(* result = AsyncResult.Ok 123 *)
```

### Futures and promises directly

```sml
val s = Scheduler.new ()
val (p, f) = Future.promise s

(* Register a callback; it fires via the scheduler, never synchronously. *)
val () = Future.onComplete (Future.map (fn x => x + 1) f)
           (fn AsyncResult.Ok v => print (Int.toString v ^ "\n")
             | AsyncResult.Error _ => print "failed\n")

val () = Future.fulfil p 41   (* schedules the callback *)
val () = Scheduler.run s      (* prints 42 *)
```

### Errors as values

Failures are carried as `AsyncResult.Error of exn` rather than thrown across
callback boundaries, so they compose predictably:

```sml
exception NotFound

val safe =
  Async.recover
    (Async.fail NotFound)
    (fn _ => Async.return "default")

val AsyncResult.Ok s = Async.runToCompletion safe  (* "default" *)
```

`Async.delay` lifts an ordinary thunk and captures any exception it raises
into an `Error`, so synchronous failures join the same error channel.

### Time limits and retry

```sml
(* Fails with Async.Timeout if the fetch has not resolved after 10 ticks.
   When the fetch wins, the limit's timer is cancelled. *)
val limited = Async.timeout 10 fetch

(* Up to 5 attempts, waiting 2, 4, 8, 16 ticks between them. *)
val patient =
  Async.retry
    { attempts = 5
    , delay = Async.exponential { base = 2, factor = 2, max = 30 } }
    (fn () => fetch)

(* Ten downloads, at most three running at any time; results in input order. *)
val sizes = Async.parTraverse 3 download urls

(* `release` runs whether `use` succeeds, fails or is cancelled. *)
val safe = Async.bracket acquire release use
```

### Cancellation

Nothing is cancelled implicitly. A computation that can be cancelled is a
function of a `Cancel.token` (`'a Async.cancellable = Cancel.token -> 'a
Async.async`), and the operations whose names end in `C` hand the token down
to the sleeps and callbacks underneath:

```sml
fun fetch (name, latency) tok =
  Async.sleepC latency tok >>= (fn () => Async.return name)

(* The slower request is cancelled when the faster one answers, so its
   timer no longer holds the clock: the scheduler is idle at time 7. *)
val first = Async.raceC [ fetch ("near", 7), fetch ("far", 300) ]

(* Cancelled when the limit passes, not merely abandoned. *)
val bounded = Async.timeoutC 10 (fetch ("slow", 500))

val s = Scheduler.new ()
val tok = Cancel.new ()
val fut = Async.startWith s tok first
val () = Cancel.cancel tok     (* fut resolves with Error Cancel.Cancelled *)
val () = Scheduler.run s
```

A cancelled operation resolves with `Error Cancel.Cancelled` on a later
scheduler step, so `recover`, `finally` and `bracket` treat it like any other
failure. An operation that was given the token answers even if the work inside
it takes no notice: that work runs on and its outcome is dropped. What the abort
action of `Async.fromCallbackC` raises is discarded. The plain operations (`sleep`, `race`, `both`, `all`, ...) take no
token and behave exactly as before: a plain `race` still lets its losers run
to the end. `Async.cancellable` makes a plain async abandonable (its result
is dropped on cancellation, the work itself runs on); `Async.uncancellable`
shields a computation from the outer token.

### Driving the scheduler from outside

`Scheduler.run` goes on until nothing is left. An outer loop that owns the
clock (a server, a simulation, a test) can step instead:

```sml
val beat = Scheduler.every s 10 heartbeat   (* periodic; one cancel stops it *)
val () = Scheduler.runUntil s (Scheduler.timeFromInt 25)  (* fire what is due, clock := 25 *)
val next = Scheduler.nextTimerTime s        (* SOME 30: the next heartbeat *)
val () = Scheduler.advanceBy s 25           (* the same, relative: clock = 50 *)
val () = Scheduler.setExnHandler s report   (* from the next run on, a raising thunk does not stop it *)
val r = Async.runUntilResolved s fut        (* stop as soon as fut is known *)
```

See [`examples/limits.sml`](examples/limits.sml) for all of this in one
runnable program.

## API summary

### `Scheduler`

| Function | Description |
| --- | --- |
| `new : unit -> t` | Create an engine. |
| `now : t -> time` | Current logical time. |
| `zeroTime`, `timeToInt`, `timeFromInt`, `timeToLarge`, `timeFromLarge` | Convert a time. It is unbounded, so `timeToInt` can raise `Overflow`. |
| `timeLess`, `timeCompare`, `timeAdd`, `timeDiff` | Compare times, add ticks, subtract times (`timeDiff` can raise `Overflow`). |
| `soon : t -> (unit -> unit) -> unit` | Enqueue a thunk (FIFO). |
| `after : t -> int -> (unit -> unit) -> timer` | Run after N logical ticks. |
| `at : t -> time -> (unit -> unit) -> timer` | Run at an absolute time. |
| `every : t -> int -> (unit -> unit) -> timer` | Run every N ticks until cancelled. |
| `cancel : timer -> unit` | Cancel a pending timer. |
| `isIdle : t -> bool` | No ready thunks and no pending timers. |
| `run : t -> unit` | Run until idle. |
| `runSteps : t -> int -> int` | Run at most N steps. |
| `runUntil : t -> time -> unit` | Run everything due up to a time, then set the clock to it. |
| `advanceBy : t -> int -> unit` | `runUntil` relative to now. |
| `nextTimerTime : t -> time option` | Fire time of the earliest pending timer. |
| `pendingTimers`, `readyCount : t -> int` | Sizes of the timer set and the ready queue. |
| `setExnHandler : t -> (exn -> unit) -> unit`, `clearExnHandler` | Route exceptions raised by thunks to a handler instead of out of `run`. |

### `Future`

`promise`, `resolved`, `failed`, `fromResult`, `fulfil`, `reject`,
`complete`, `isResolved`, `peek`, `scheduler`, `onComplete`, `map`, `bind`,
`mapError`, `recover`, `both`, `all`, `race`, `allOn`, `allSettled`,
`allSettledOn`, `any`, `map2`, `tap`, `void`.

### `Async`

`return`, `fail`, `delay`, `sleep`, `bind`/`>>=`, `andThen`, `map`,
`mapError`, `recover`, `both`, `all`, `race`, `fromFuture`, `toFuture`,
`start`, `runToCompletion`, `runUntilResolved`.

Scheduler access: `now`, `yield`, `sleepUntil`, `suspend`, `fromResult`,
`attempt`, `fromCallback`.

Combinators: `map2`, `tap`, `void`, `finally`, `bracket`, `forever`,
`sequence`, `traverse`, `parTraverse`, `any`, `allSettled`.

Limits and retry: `exception Timeout`, `timeout`, `timeoutOpt`, `deadline`,
`retry`, `fixed`, `exponential`.

Cancellable (`type 'a cancellable = Cancel.token -> 'a async`): `startWith`,
`checkCancel`, `sleepC`, `sleepUntilC`, `fromCallbackC`, `cancellable`,
`uncancellable`, `raceC`, `anyC`, `bothC`, `allC`, `timeoutC`, `deadlineC`,
`retryC`.

### `Cancel`

| Function | Description |
| --- | --- |
| `new : unit -> token` | A fresh live token. |
| `child : token -> token` | A token cancelled when its parent is. The parent refers to it until either is cancelled, so cancel a child when its work is done. |
| `cancel : token -> unit` | Cancel; runs the callbacks once, in registration order. Idempotent. |
| `isCancelled : token -> bool` | Has it been cancelled? |
| `onCancel : token -> (unit -> unit) -> unit` | Run a callback on cancellation (at once if already cancelled). |
| `subscribe`, `unsubscribe` | `onCancel` with a handle that takes the callback off again. |
| `subscribers : token -> int` | Callbacks currently registered. |
| `exception Cancelled` | The error a cancelled operation resolves with. |

### `AsyncResult`

`datatype 'a result = Ok of 'a | Error of exn`, with `ok`, `error`, `isOk`,
`isError`, `get`, `map`, `mapError`, `bind`, `capture`, `toOption`,
`fromOption`, `getOr`. Its signature is named `ASYNC_RESULT`.

## Design notes

- **Determinism.** Callbacks are always scheduled, never invoked inline at
  resolution time. Timers fire in `(time, insertion-order)` order. The clock
  only advances when the ready-queue is empty, to the next timer's time.
- **Eager vs. deferred.** A *pure* async (built only from `return`, `map`,
  `bind`, `delay`, etc.) runs its continuations synchronously, so `start`
  may resolve its future immediately. An async only yields to the scheduler
  when it hits `sleep` or awaits a still-pending future. Either way, `run`
  drives any remaining work.
- **`all` ordering.** Results are returned in input order regardless of the
  order in which the futures resolve.
- **`race`/`both`/`all` short-circuiting.** `both`/`all` fail as soon as any
  input fails; `race` settles with the first input to finish (success *or*
  failure). Each settles its result exactly once.
- **Empty `Future.all`.** Raises, since there is no scheduler to attach to;
  `Future.allOn s []` takes the scheduler as an argument and succeeds with
  `[]`, as does `Async.all []`.
- **Where exceptions go.** A function handed to `map`, `bind`, `mapError`,
  `recover`, `tap`, `map2`, `delay`, `suspend`, `traverse`, `bracket`, `retry`
  or `fromCallback` may raise; the exception becomes the `Error` of the
  result. A thunk given directly to `Scheduler.soon`/`at`/`after`/`every`
  is not wrapped: what it raises leaves `run`, unless `setExnHandler` is set.
- **One scheduler per future graph.** `Future.both`/`all`/`race`/`any` put
  their result on the first input's scheduler, and a pending future is only
  completed by running its own scheduler. Keep the futures that are combined
  on one scheduler.
- **What `runToCompletion` runs.** It drives a fresh scheduler until the
  result is known and then stops; work still queued at that point (the
  losers of a `race`, say) is not run. `Async.runUntilResolved` does the same
  on a scheduler you own.
- **`yield`.** Because a sleep-free async runs straight through, a long loop
  of them never lets other ready computations in; `Async.yield` goes to the
  back of the ready queue. The clock only moves when nothing is ready, so a
  loop that must let timers fire has to `sleep`.
- **Timers.** A few pending timers are kept in a sorted list. When an
  insertion is found to walk far into it, the later timers move to a binary
  heap on `(time, insertion-order)`, which is used until it has drained; with
  many timers pending, setting one then costs O(log n). A cancelled timer is
  skipped when it comes up, and the heap drops its cancelled timers when it is
  about to grow.
- **Cancellation is explicit.** Only an operation that was given a token can
  be cancelled, and it answers with `Error Cancel.Cancelled` through the
  scheduler, never from inside the call of `Cancel.cancel`. The grouped
  operations (`raceC`, `anyC`, `bothC`, `allC`, `timeoutC`) give each branch
  its own token and do not wait for a cancelled branch to wind down, whether a
  sibling or the outer token stopped it.

## Tests

521 deterministic checks across `AsyncResult`, `Scheduler`, `Future`,
`Async`, and `Cancel`, covering write-once promises, asynchronous callback
dispatch and registration order, error propagation/short-circuiting,
synchronous-exception capture, cancellation, clock advancement, the monad
laws, and end-to-end pipelines. The newer suites add timer order against a
sorting oracle and a list model, the monad and functor laws over programs
generated from a fixed seed, time limits, retry, cancellation of every
grouped operation, and runs at 100,000 timers, futures and list elements.
The suite produces byte-for-byte identical output under MLton and Poly/ML;
run `make all-tests` to verify.

## License

MIT. See [LICENSE](LICENSE).
