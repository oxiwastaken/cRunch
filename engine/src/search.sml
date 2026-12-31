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
    let
      (* score of p for the side to move in p, looking d moves ahead. p is n
         moves after pos, which is what makes a faster win score higher *)
      fun score (p : position, d : int, n : int) : int =
        if Game.finished p then n - win
        else if d = 0 then Game.evaluate p
        else
          foldl (fn (m, best) =>
                  Int.max (best, ~(score (Game.play (p, m), d - 1, n + 1))))
            (~win - 1) (Game.moves p)
    in
      if Game.finished pos then {score = ~win, move = NONE}
      else if depth = 0 then {score = Game.evaluate pos, move = NONE}
      else
        let
          val (best : int, bestMove) =
            foldl (fn (m, (best, bestMove)) =>
                    let
                      val s = ~(score (Game.play (pos, m), depth - 1, 1))
                    in
                      if s > best then (s, SOME m) else (best, bestMove)
                    end)
              (~win - 1, NONE) (Game.moves pos)
        in
          {score = best, move = bestMove}
        end
    end
end

structure BreakthroughSearch = Search (Breakthrough)
