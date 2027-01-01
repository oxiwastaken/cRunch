(* Breakthrough, as the search sees it. *)
structure Breakthrough :> GAME where type position = Board.position
                               where type move = Board.move =
struct
  type position = Board.position
  type move = Board.move

  val moves = Board.moves
  val play = Board.play

  (* Nobody can win on the other side's turn, so if there is a winner, it is
     the side that has just moved. *)
  fun finished pos = isSome (Board.winner pos)

  datatype kind = Win | Capture | Quiet

  (* kind (pos, {from, to})
     REQUIRES: the move is in moves pos
     ENSURES: returns
       - Win if the move reaches the row that the side to move is heading for,
         or captures the last enemy pawn
       - Capture if it captures any other pawn
       - Quiet otherwise *)
  fun kind ({cols, rows, white, black, turn} : position, {from, to} : move)
      : kind =
    let
      (* the other side's pawns *)
      val enemy : Word64.word =
        case turn of Board.White => black | Board.Black => white
      (* the row that the side to move is heading for, counted from 0 *)
      val goal : int =
        case turn of Board.White => rows - 1 | Board.Black => 0
      (* word with only square to set *)
      val toBit : Word64.word = Word64.<< (0w1, Word.fromInt to)
    in
      (* enemy is the same as toBit when its only pawn is on to *)
      if to div 8 = goal orelse enemy = toBit then Win
      else if Word64.andb (enemy, toBit) <> 0w0 then Capture
      else Quiet
    end

  (* moveNumber {from, to}
     ENSURES: returns a number, 0 or more, that no other move has *)
  fun moveNumber ({from, to} : move) : int =
    (* to is below 64, so it cannot run into the next value of from *)
    from * 64 + to

  (* evaluate pos
     REQUIRES: the game is not over
     ENSURES: returns the number of pawns of the side to move, minus the
     number of pawns of the other side *)
  fun evaluate ({white, black, turn, ...} : position) : int =
    let
      (* number of bits set in w, added to acc *)
      fun count (0w0 : Word64.word, acc : int) : int = acc
        | count (w : Word64.word, acc : int) : int =
            count (Word64.andb (w, w - 0w1), 1 + acc)
    in
      case turn of
        Board.Black => count (black, 0) - count (white, 0)
      | Board.White => count (white, 0) - count (black, 0)
    end

  (* spreads every bit of x over the whole word. Multiplying only carries
     changes up, so each xorb brings the high bits back down. The shifts all
     differ, since using the same one twice undoes part of the mixing *)
  fun mix (x : Word64.word) : Word64.word =
    let
      val x = Word64.xorb (x, Word64.>> (x, 0w30)) * 0wxBF58476D1CE4E5B9
      val x = Word64.xorb (x, Word64.>> (x, 0w27)) * 0wx94D049BB133111EB
    in
      Word64.xorb (x, Word64.>> (x, 0w31))
    end

  (* hash pos
     ENSURES: returns a number that depends on every field of pos: both sets
     of pawns, the turn and the board size. Changing any one of them, even by
     a single pawn, changes about half of the bits, the lowest ones included *)
  fun hash ({cols, rows, white, black, turn} : position) : Word64.word =
    let
      val turnNum = case turn of Board.White => 1 | Board.Black => 2
      (* different for every turn and board size *)
      val sizeAndTurn = Word64.fromInt (cols * 64 + rows * 4 + turnNum)
      (* mixing after each step keeps white and black from cancelling out *)
      val whiteMix = mix (white + 0wx9E3779B97F4A7C15)
      val bothMix = mix (whiteMix + black)
    in
      mix (bothMix + sizeAndTurn)
    end
end
