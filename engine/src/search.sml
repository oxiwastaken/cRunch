(* Finds the best move by looking ahead. *)
signature SEARCH =
sig
  type position
  type move

  (* The score of a side that has already won. No evaluation comes near it. *)
  val win : int

  (* The best move and its score, looking depth moves ahead. *)
  val search : position * int -> {score : int, move : move option}
end

functor Search (Game : GAME) :> SEARCH where type position = Game.position
                                       where type move = Game.move =
struct
  type position = Game.position
  type move = Game.move

  val win = 1000000

  (* search (pos, depth)
     REQUIRES: depth >= 0
     ENSURES: returns the best score that the side to move can force, and the
     move that gets it. Both sides play their best, and depth counts the moves
     of both. Scores are always for the side to move in pos:
       - if the game is over, the side to move has lost: ~win and NONE, at any
         depth
       - otherwise, if depth is 0: Game.evaluate pos and NONE
       - otherwise: the score of the best move, and SOME of that move
     A win in n moves scores win - n and a loss in n moves scores n - win, so
     faster wins and slower losses are better. If moves score the same, any of
     them will do. *)
  fun search (pos : position, depth : int) : {score : int, move : move option} =
    raise Fail "Search.search is not written yet"
end

structure BreakthroughSearch = Search (Breakthrough)
