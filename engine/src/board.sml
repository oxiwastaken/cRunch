(* The rules of Breakthrough.

   A square is a number: row * 8 + column, counted from zero, so a1 is 0, h1
   is 7 and h8 is 63. This holds on smaller boards too, where the unused
   columns and rows stay empty. White moves up the board, Black down. *)
signature BOARD =
sig
  datatype side = White | Black

  (* Bit n of white or black is set when that side has a pawn on square n. *)
  type position =
    { cols : int, rows : int
    , white : Word64.word, black : Word64.word
    , turn : side
    }

  type move = {from : int, to : int}

  (* The first position. Boards are at most 8x8. *)
  val start : {cols : int, rows : int} -> position

  (* Every legal move, in any order. Empty once the game is over. *)
  val moves : position -> move list

  (* The position after a legal move. *)
  val play : position * move -> position

  (* The side that has won, or NONE while the game is still going. *)
  val winner : position -> side option
end

structure Board :> BOARD =
struct
  datatype side = White | Black

  type position =
    { cols : int, rows : int
    , white : Word64.word, black : Word64.word
    , turn : side
    }

  type move = {from : int, to : int}

  fun start _ = raise Fail "Board.start is not written yet"
  fun moves _ = raise Fail "Board.moves is not written yet"
  fun play _ = raise Fail "Board.play is not written yet"
  fun winner _ = raise Fail "Board.winner is not written yet"
end
