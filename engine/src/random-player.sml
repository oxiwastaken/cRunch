(* Plays any legal move, each equally likely. *)
structure RandomPlayer :
sig
  (* NONE once the game is over. *)
  val choose : Board.position -> Board.move option
end =
struct
  (* xorshift: the state must never be zero, hence the orb. *)
  val state : Word64.word ref =
    ref (Word64.orb (Word64.fromLargeInt (Time.toMicroseconds (Time.now ())),
                     0w1))

  fun next () =
    let
      val x = !state
      val x = Word64.xorb (x, Word64.<< (x, 0w13))
      val x = Word64.xorb (x, Word64.>> (x, 0w7))
      val x = Word64.xorb (x, Word64.<< (x, 0w17))
    in
      state := x; x
    end

  fun below n = Word64.toInt (Word64.mod (next (), Word64.fromInt n))

  fun choose pos =
    case Board.moves pos of
      [] => NONE
    | moves => SOME (List.nth (moves, below (length moves)))
end
