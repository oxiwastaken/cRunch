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

  (* evaluate pos
     REQUIRES: the game is not over
     ENSURES: returns the number of pawns of the side to move, minus the
     number of pawns of the other side *)
  fun evaluate (pos : position) : int =
    raise Fail "Breakthrough.evaluate is not written yet"
end
