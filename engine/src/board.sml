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

  (* start {cols, rows}
     REQUIRES: 1 <= cols <= 8 and 4 <= rows <= 8
     ENSURES: returns the opening position, where
       - cols and rows are the ones given
       - White has a pawn on every column of rows 0 and 1
       - Black has a pawn on every column of rows rows-2 and rows-1
       - turn is White *)
  fun start {cols : int, rows : int} : position = 
    let
      val fullRow : Word64.word = Word64.- (Word64.<< (0w1, (Word.fromInt cols)), 0w1)
      fun rowAt (r : int) = Word64.<< (fullRow, (Word.fromInt r) * 0w8)
    in
      {cols = cols, rows = rows, white = fullRow + (rowAt 1), black = (rowAt (rows - 1)) + (rowAt (rows - 2)), turn = White}
    end

  (* moves pos
     ENSURES: returns every legal move for the side whose turn it is, each
     once, in any order. Returns [] if the game is over.
     A pawn moves one row forward (White up, Black down):
       - straight, only if that square is empty
       - diagonally, if that square is empty or holds an enemy pawn
     It never leaves the board, including sideways past column 0 or
     cols-1. *)
  fun moves _ = raise Fail "Board.moves is not written yet"

  (* play (pos, {from, to})
     REQUIRES: the move is in moves pos
     ENSURES: returns pos with the mover's pawn taken off from and put on
     to, any enemy pawn on to removed, and the turn passed to the other
     side. cols and rows do not change. *)
  fun play ({cols, rows, white, black, turn} : position, {from, to} : move) = raise Fail "Board.play is not written yet"

  (* winner pos
     ENSURES: returns
       - SOME White if White has a pawn on row rows-1 or Black has no pawns
       - SOME Black if Black has a pawn on row 0 or White has no pawns
       - NONE otherwise *)
  fun winner ({cols, rows, white, black, turn} : position) : side option = 
    let
      val fullRow : Word64.word = Word64.- (Word64.<< (0w1, (Word.fromInt cols)), 0w1)
      fun rowAt (r : int) = Word64.<< (fullRow, (Word.fromInt r) * 0w8)

      val whiteGone = case Word64.compare (white, 0w0) of EQUAL => true | _ => false
      val blackGone = case Word64.compare (black, 0w0) of EQUAL => true | _ => false

      val whiteAtEnd = case Word64.compare (Word64.andb (white, rowAt (rows - 1)), 0w0) of EQUAL => false | _ => true
      val blackAtEnd = case Word64.compare (Word64.andb (black, rowAt 0), 0w0) of EQUAL => false | _ => true
    in
      if (blackGone orelse whiteAtEnd) then SOME White
      else if (whiteGone orelse blackAtEnd) then SOME Black
      else NONE
    end
end
