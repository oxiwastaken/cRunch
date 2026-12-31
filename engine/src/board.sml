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
      (* row 0 with a pawn on every column, 0wx7 for 3 columns *)
      val fullRow : Word64.word = Word64.- (Word64.<< (0w1, (Word.fromInt cols)), 0w1)
      (* fullRow moved up to row r, 8 bits per row *)
      fun rowAt (r : int) = Word64.<< (fullRow, (Word.fromInt r) * 0w8)
    in
      {cols = cols, rows = rows, white = fullRow + (rowAt 1), black = (rowAt (rows - 1)) + (rowAt (rows - 2)), turn = White}
    end

  (* winner pos
     ENSURES: returns
       - SOME White if White has a pawn on row rows-1 or Black has no pawns
       - SOME Black if Black has a pawn on row 0 or White has no pawns
       - NONE otherwise *)
  fun winner ({cols, rows, white, black, turn} : position) : side option = 
    let
      (* row 0 with a pawn on every column, 0wx7 for 3 columns *)
      val fullRow : Word64.word = Word64.- (Word64.<< (0w1, (Word.fromInt cols)), 0w1)
      (* fullRow moved up to row r, 8 bits per row *)
      fun rowAt (r : int) = Word64.<< (fullRow, (Word.fromInt r) * 0w8)

      (* true if that side has no pawns left *)
      val whiteGone = case Word64.compare (white, 0w0) of EQUAL => true | _ => false
      val blackGone = case Word64.compare (black, 0w0) of EQUAL => true | _ => false

      (* true if that side has a pawn on the row it is moving towards *)
      val whiteAtEnd = case Word64.compare (Word64.andb (white, rowAt (rows - 1)), 0w0) of EQUAL => false | _ => true
      val blackAtEnd = case Word64.compare (Word64.andb (black, rowAt 0), 0w0) of EQUAL => false | _ => true
    in
      if (blackGone orelse whiteAtEnd) then SOME White
      else if (whiteGone orelse blackAtEnd) then SOME Black
      else NONE
    end

  (* word with every square of column 0 set, one 01 for each row *)
  val firstCol : Word64.word = 0wx0101010101010101

  (* given a word with only the bit of square s set, returns a number from
     0 to 63 that no other square gets. The numbers are not in square order

     0wx03F79D71B4CB0A89 is a de Bruijn number: each run of 6 bits in it is
     different, so there is one run for each of the 64 squares
       - b is 2^s, so multiplying by b shifts the number left by s
       - shifting right by 58 keeps only the top 6 bits, the run at s
     s = 0, 1, 2, 3 have the runs 000000, 000001, 000011, 000111, which gives
     0, 1, 3, 7 *)
  fun bitIndex (b : Word64.word) : int = 
    Word64.toInt (Word64.>> (b * 0wx03F79D71B4CB0A89, 0w58))

  (* translates a bitIndex back to its square: entry 7 is 3, since square 3
     has bitIndex 7. Built once, when the program starts *)
  val squares : int vector = 
    let
      (* first square from s up whose bitIndex is i *)
      fun find (i, s) = if bitIndex (Word64.<< (0w1, Word.fromInt s)) = i then s else find (i, s + 1)
    in
      Vector.tabulate (64, fn i => find (i, 0))
    end

  (* addMoves (targets, step, found)
     REQUIRES: each bit of targets is a square that a pawn can move to, and
     step is how far its square number changes (White up, Black negative)
     ENSURES: returns found with one move added for each bit of targets,
     where
       - to is the square of that bit
       - from is to - step *)
  fun addMoves (targets : Word64.word, step : int, found : move list) : move list = 
    if targets = 0w0 then found
    else
      let
        (* square of the lowest bit in targets *)
        val to = Vector.sub (squares, bitIndex (Word64.andb (targets, Word64.~ targets)))
      in
        (* targets - 0w1 with andb clears that lowest bit *)
        addMoves (Word64.andb (targets, targets - 0w1), step, {from = to - step, to = to} :: found)
      end

  (* moves pos
     ENSURES: returns every legal move for the side whose turn it is, each
     once, in any order. Returns [] if the game is over.
     A pawn moves one row forward (White up, Black down):
       - straight, only if that square is empty
       - diagonally, if that square is empty or holds an enemy pawn
     It never leaves the board, including sideways past column 0 or
     cols-1. *)
  fun moves ({cols, rows, white, black, turn} : position) : move list = 
    case winner {cols = cols, rows = rows, white = white, black = black, turn = turn} of NONE => 
      let
        (* word with every square of column cols-1 set *)
        val lastCol = Word64.<< (firstCol, Word.fromInt (cols - 1))
        (* squares with no pawn of either side *)
        val empty = Word64.notb (Word64.orb (white, black))
      in
        case turn of White =>
          let
            (* squares without a white pawn *)
            val notOwn = Word64.notb white
            (* white pawns that can move left, and right, without leaving
               the board *)
            val notFirst = Word64.andb (white, Word64.notb firstCol)
            val notLast = Word64.andb (white, Word64.notb lastCol)

            (* squares White can move to. Up a row is +8, so left is +7 and
               right is +9 *)
            val straight = Word64.andb (Word64.<< (white, 0w8), empty)
            val left = Word64.andb (Word64.<< (notFirst, 0w7), notOwn)
            val right = Word64.andb (Word64.<< (notLast, 0w9), notOwn)
          in
            addMoves (straight, 8, addMoves (left, 7, addMoves (right, 9, [])))
          end
        | Black =>
          let
            (* squares without a black pawn *)
            val notOwn = Word64.notb black
            (* black pawns that can move left, and right, without leaving
               the board *)
            val notFirst = Word64.andb (black, Word64.notb firstCol)
            val notLast = Word64.andb (black, Word64.notb lastCol)

            (* squares Black can move to. Down a row is -8, so left is -9 and
               right is -7 *)
            val straight = Word64.andb (Word64.>> (black, 0w8), empty)
            val left = Word64.andb (Word64.>> (notFirst, 0w9), notOwn)
            val right = Word64.andb (Word64.>> (notLast, 0w7), notOwn)
          in
            addMoves (straight, ~8, addMoves (left, ~9, addMoves (right, ~7, [])))
          end
      end
    | _ => []

  (* play (pos, {from, to})
     REQUIRES: the move is in moves pos
     ENSURES: returns pos with the mover's pawn taken off from and put on
     to, any enemy pawn on to removed, and the turn passed to the other
     side. cols and rows do not change. *)
  fun play ({cols, rows, white, black, turn} : position, {from, to} : move) : position = 
    let
      (* word with only square n set *)
      fun bit n = Word64.<< (0w1, Word.fromInt n)

      (* board is the side that is moving *)
      val (board : Word64.word, otherBoard : Word64.word) = (case turn of White => (white, black) | Black => (black, white))

      (* adds the pawn on to, then removes it from from *)
      val newBoard = Word64.xorb (Word64.orb (board, bit to), bit from)
      (* removes the captured pawn, if there is one *)
      val newOtherBoard = if (Word64.andb (bit to, otherBoard)) <> 0w0 then Word64.xorb (otherBoard, bit to) else otherBoard
    in
      case turn of White =>
        {cols = cols, rows = rows, white = newBoard, black = newOtherBoard, turn = Black}
      | Black => {cols = cols, rows = rows, white = newOtherBoard, black = newBoard, turn = White}
    end
end
