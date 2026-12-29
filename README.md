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
make example      # build + run examples/demo (MLton)
make example-poly # build + run examples/demo (Poly/ML)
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
  result.sml          'a result = Ok of 'a | Error of exn
  scheduler.sig/.sml  event loop: ready-queue + logical-clock timers
  future.sig/.sml     'a future / 'a promise and combinators
  async.sig/.sml      'a async CPS monad + future interop
examples/
  demo.sml            concurrent fetch + retry tour
  entry.sml/main.sml  example entry points
test/
  sources.mlb         test basis
  harness.sml         tiny assertion harness
  support.sml         shared test helpers + exceptions
  test.sml            AsyncResult + Scheduler tests
  test_future.sml     Future / Promise tests
  test_async.sml      Async monad tests
  entry.sml           defines `main` (runs all suites)
  main.sml            top-level `main ()` call (MLton only)
tools/polybuild       Poly/ML build wrapper for flat .mlb files
Makefile
```

## Using the library

When building from a checkout, add the public basis
`lib/github.com/sjqtentacles/sml-async/sml-async.mlb` to your own MLB
(MLton / MLKit), or feed the matching `sources.mlb` to `tools/polybuild`
(Poly/ML). The three structures exposed are `Scheduler`, `Future`, and
`Async` (plus `AsyncResult` for the success/failure type).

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

## API summary

### `Scheduler`

| Function | Description |
| --- | --- |
| `new : unit -> t` | Create an engine. |
| `now : t -> time` | Current logical time. |
| `timeToInt`, `timeFromInt`, `timeToLarge`, `timeFromLarge` | Convert a time. It is unbounded, so `timeToInt` can raise `Overflow`. |
| `soon : t -> (unit -> unit) -> unit` | Enqueue a thunk (FIFO). |
| `after : t -> int -> (unit -> unit) -> timer` | Run after N logical ticks. |
| `at : t -> time -> (unit -> unit) -> timer` | Run at an absolute time. |
| `cancel : timer -> unit` | Cancel a pending timer. |
| `run : t -> unit` | Run until idle. |
| `runSteps : t -> int -> int` | Run at most N steps. |

### `Future`

`promise`, `resolved`, `failed`, `fromResult`, `fulfil`, `reject`,
`complete`, `isResolved`, `peek`, `onComplete`, `map`, `bind`, `mapError`,
`recover`, `both`, `all`, `race`.

### `Async`

`return`, `fail`, `delay`, `sleep`, `bind`/`>>=`, `andThen`, `map`,
`mapError`, `recover`, `both`, `all`, `race`, `fromFuture`, `toFuture`,
`start`, `runToCompletion`.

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
  from the `Async` layer, `Async.all []` succeeds with `[]`.

## Tests

131 deterministic checks across `AsyncResult`, `Scheduler`, `Future`, and
`Async`, covering write-once promises, asynchronous callback dispatch and
registration order, error propagation/short-circuiting, synchronous-exception
capture, cancellation, clock advancement, the monad laws, and end-to-end
pipelines. The suite produces byte-for-byte identical output under MLton and
Poly/ML; run `make all-tests` to verify.

## License

MIT. See [LICENSE](LICENSE).
