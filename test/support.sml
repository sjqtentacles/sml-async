(* support.sml

   Shared helpers and exceptions for the test files. Kept separate so the
   scheduler, future, and async suites can each live in their own file
   while sharing logging utilities and test exceptions. *)

structure Support =
struct
  structure R = AsyncResult

  exception Boom of string
  exception Other

  fun newLog () = ref ([] : int list)
  fun noteTo log n = log := n :: !log
  fun readLog log = List.rev (!log)

  fun newSLog () = ref ([] : string list)
  fun noteStr log s = log := s :: !log
  fun readSLog log = List.rev (!log)

  fun okOf (R.Ok x) = SOME x
    | okOf _ = NONE

  fun isBoom (R.Error (Boom _)) = true
    | isBoom _ = false
end
