(* A search that can also be given a limited time. *)
signature TIMED_SEARCH =
sig
  include SEARCH

  (* The best move found before stop says true, and the depth it came from. *)
  val deepen : position * int * (unit -> bool)
               -> {score : int, move : move option, depth : int}

  (* Forgets every position seen in earlier searches. *)
  val clear : unit -> unit
end

(* Finds the same score as Search, but skips moves that cannot change it. *)
functor AlphaBeta (Game : GAME)
  :> TIMED_SEARCH where type position = Game.position
                  where type move = Game.move =
struct
  type position = Game.position
  type move = Game.move

  val win = 1000000

  (* seen positions, kept between searches, with room for about a million *)
  val table = Table.create 20

  (* clear ()
     ENSURES: the table of seen positions is empty *)
  fun clear () : unit = Table.clear table

  (* raised to leave a search whose time is up *)
  exception Stopped

  (* searchUntil (pos, depth, stop)
     REQUIRES: depth >= 0
     ENSURES: returns the same as search (pos, depth), but asks stop () at
     every position after pos, and raises Stopped as soon as it is true *)
  fun searchUntil (pos : position, depth : int, stop : unit -> bool)
      : {score : int, move : move option} =
    let
      (* score of p for the side to move in p, looking d moves ahead. p is n
         moves after pos, which is what makes a faster win score higher.
         alpha is the score the side to move can already get, here or earlier.
         beta is the score the other side can already hold it to by playing
         something else earlier. The result is exact between alpha and beta;
         outside them it only says which side of them the score is on *)
      fun score (p : position, d : int, n : int,
                 alpha : int, beta : int) : int =
        (* raise leaves every call of score at once, however deep it is *)
        if stop () then raise Stopped
        else if Game.finished p then n - win
        else if d = 0 then Game.evaluate p
        else
          let
            (* bestScore starts at alpha and goes up as better moves are found.
               Once it reaches beta the other side will not let the game get
               here, so the rest of the moves are skipped *)
            fun scoreHelper ([] : move list, bestScore : int) = bestScore
              | scoreHelper (m :: ms, bestScore : int) =
                  if bestScore >= beta then bestScore
                  else
                    (* the turn passes, so the two swap and change sign *)
                    scoreHelper (ms,
                      Int.max (bestScore,
                               ~(score (Game.play (p, m), d - 1, n + 1,
                                        ~beta, ~bestScore))))
            (* a win or loss counts its moves from pos, but the table needs them
               counted from p, since p can come up again in another search *)
            fun scoreToStore (score : int) : int =
              if score > (win div 2) then score + n
              else if score < ~(win div 2) then score - n
              else score
            fun storeToScore (score : int) : int =
              if score > (win div 2) then score - n
              else if score < ~(win div 2) then score + n
              else score
            (* the score of p if the table already has it, for this same depth.
               AtLeast and AtMost only help if they settle the score against
               alpha or beta *)
            val known : int option =
              case Table.find (table, Game.hash p) of
                NONE => NONE
              | SOME {depth, score, bound} =>
                  if depth <> d then NONE
                  else
                    let
                      val store = storeToScore score
                    in
                      case bound of
                        Table.Exact => SOME store
                      | Table.AtLeast =>
                          if store >= beta then SOME store else NONE
                      | Table.AtMost =>
                          if store <= alpha then SOME store else NONE
                    end
          in
            case known of
              SOME s => s
            | NONE =>
                let
                  val answer = scoreHelper (Game.moves p, alpha)
                in
                  Table.store (table, Game.hash p,
                    {depth = d, score = scoreToStore answer,
                     bound = if answer >= beta then Table.AtLeast
                             else if answer <= alpha then Table.AtMost
                             else Table.Exact});
                  answer
                end
          end
    in
      if Game.finished pos then {score = ~win, move = NONE}
      else if depth = 0 then {score = Game.evaluate pos, move = NONE}
      else
        let
          val (best : int, bestMove) =
            foldl (fn (m, (best, bestMove)) =>
                    let
                      (* best is alpha here, and beta is win + 1, which no
                         score reaches *)
                      val s = ~(score (Game.play (pos, m), depth - 1, 1,
                                       ~win - 1, ~best))
                    in
                      (* a skipped move can come back equal to best when it is
                         really worse, so only a higher score counts *)
                      if s > best then (s, SOME m) else (best, bestMove)
                    end)
              (~win - 1, NONE) (Game.moves pos)
        in
          {score = best, move = bestMove}
        end
    end

  (* search (pos, depth)
     REQUIRES: depth >= 0
     ENSURES: returns the same score as Search.search (pos, depth), and a move
     that gets it. If several moves get it, any of them will do.
     Moves are tried in the order that Game.moves gives them. Once a position
     is known to be no better for the side to move than something the other
     side can already get elsewhere, or only just as good, the rest of its
     moves are not looked at. *)
  fun search (pos : position, depth : int) : {score : int, move : move option} =
    searchUntil (pos, depth, fn () => false)

  (* deepen (pos, maxDepth, stop)
     REQUIRES: maxDepth >= 1, and once stop () is true it stays true
     ENSURES: searches pos at depth 1, then 2, then 3 and so on, and returns
     the result of the last depth that it finished, with that depth.
       - if the game is over: ~win, NONE and depth 0
       - depth 1 is always finished, even if stop () is true from the start,
         so there is always a move to play
       - it ends after maxDepth, or as soon as the score is a certain win or
         loss, because looking further cannot change that
       - otherwise it ends when stop () is true. It asks at every position
         from depth 2 on, and then gives up the depth it is in at once: that
         depth is unfinished, so nothing from it is used *)
  fun deepen (pos : position, maxDepth : int, stop : unit -> bool)
      : {score : int, move : move option, depth : int} =
    let
      (* s, m and d are the score, move and depth of the last finished search.
         Searches nextDepth and deeper until it is time to end *)
      fun recHelper (nextDepth : int, (s, m, d)) =
        if nextDepth > maxDepth orelse s < ~(win div 2) orelse s > win div 2
        then (s, m, d)
        else
          let
            val {score, move} = searchUntil (pos, nextDepth, stop)
          in
            recHelper (nextDepth + 1, (score, move, nextDepth))
          end
          (* nextDepth is unfinished, so keep the last finished result *)
          handle Stopped => (s, m, d)
    in
      if Game.finished pos then {score = ~win, move = NONE, depth = 0}
      else
        let
          (* depth 1 always finishes, so there is always a move to play *)
          val {score, move} = search (pos, 1)
          val (s, m, d) = recHelper (2, (score, move, 1))
        in
          {score = s, move = m, depth = d}
        end
    end
end

structure BreakthroughAlphaBeta = AlphaBeta (Breakthrough)
