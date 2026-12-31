(* Finds the same score as Search, but skips moves that cannot change it. *)
functor AlphaBeta (Game : GAME) :> SEARCH where type position = Game.position
                                          where type move = Game.move =
struct
  type position = Game.position
  type move = Game.move

  val win = 1000000

  (* search (pos, depth)
     REQUIRES: depth >= 0
     ENSURES: returns the same score as Search.search (pos, depth), and a move
     that gets it. If several moves get it, any of them will do.
     Moves are tried in the order that Game.moves gives them. Once a position
     is known to be no better for the side to move than something the other
     side can already get elsewhere, or only just as good, the rest of its
     moves are not looked at. *)
  fun search (pos : position, depth : int) : {score : int, move : move option} =
    raise Fail "AlphaBeta.search is not written yet"
end

structure BreakthroughAlphaBeta = AlphaBeta (Breakthrough)
