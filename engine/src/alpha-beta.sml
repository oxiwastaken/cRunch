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

  structure Order = Ordering (Game)

  (* hintsFor pos
     ENSURES: returns [the number of the best move that the table has for pos],
     or [] if pos is not in the table. The depth of the entry does not matter:
     a move that was best at another depth is still a good guess *)
  fun hintsFor (pos : position) : int list =
    case Table.find (table, Game.hash pos) of
      NONE => []
    | SOME {best, ...} => [best]

  (* ordered pos
     ENSURES: returns the same moves as Game.moves pos, the most promising
     first *)
  fun ordered (pos : position) : move list =
    Order.order (pos, Game.moves pos, hintsFor pos)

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
               here, so the rest of the moves are skipped.
               bestNum is the number of the move that bestScore came from, or
               ~1 if no move has been better than alpha *)
            fun scoreHelper ([] : move list, bestScore : int, bestNum : int) =
                  (bestScore, bestNum)
              | scoreHelper (m :: ms, bestScore : int, bestNum : int) =
                  if bestScore >= beta then (bestScore, bestNum)
                  else
                    let
                      (* the turn passes, so the two swap and change sign *)
                      val s = ~(score (Game.play (p, m), d - 1, n + 1,
                                       ~beta, ~bestScore))
                    in
                      if s > bestScore then scoreHelper (ms, s, Game.moveNumber m)
                      else scoreHelper (ms, bestScore, bestNum)
                    end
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
              | SOME {depth, score, bound, ...} =>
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
                  val (answer, bestNum) = scoreHelper (ordered p, alpha, ~1)
                in
                  Table.store (table, Game.hash p,
                    {depth = d, score = scoreToStore answer,
                     bound = if answer >= beta then Table.AtLeast
                             else if answer <= alpha then Table.AtMost
                             else Table.Exact,
                     best = bestNum});
                  answer
                end
          end
    in
      if Game.finished pos then {score = ~win, move = NONE}
      else if depth = 0 then {score = Game.evaluate pos, move = NONE}
      else
        let
          (* how far down Game.moves a move is *)
          val numbers = map Game.moveNumber (Game.moves pos)
          fun place (m : move) : int =
            let
              fun count (n :: ns, i) =
                    if n = Game.moveNumber m then i else count (ns, i + 1)
                | count ([], i) = i
            in
              count (numbers, 0)
            end
          val (best : int, bestMove) =
            foldl (fn (m, (best, bestMove)) =>
                    let
                      (* when several moves get the best score, the first one
                         in Game.moves is played, whatever order they are tried
                         in. So a move from before bestMove only has to equal
                         best, and any other has to beat it *)
                      val toBeat =
                        case bestMove of
                          NONE => best
                        | SOME b => if place m < place b then best - 1 else best
                      (* toBeat is alpha here, and beta is win + 1, which no
                         score reaches *)
                      val s = ~(score (Game.play (pos, m), depth - 1, 1,
                                       ~win - 1, ~toBeat))
                    in
                      (* a skipped move can come back equal to toBeat when it is
                         really worse, so only a higher score counts *)
                      if s > toBeat then (s, SOME m) else (best, bestMove)
                    end)
              (~win - 1, NONE) (ordered pos)
        in
          (* so that the next depth starts with bestMove. No move was skipped
             here, so the score is exact. pos is 0 moves after itself, so a win
             or loss is already counted from it *)
          Table.store (table, Game.hash pos,
            {depth = depth, score = best, bound = Table.Exact,
             best = case bestMove of SOME m => Game.moveNumber m | NONE => ~1});
          {score = best, move = bestMove}
        end
    end

  (* search (pos, depth)
     REQUIRES: depth >= 0
     ENSURES: returns the same score as Search.search (pos, depth), and a move
     that gets it. If several moves get it, it is the first of them in
     Game.moves, so the order they are tried in changes only the time taken.
     Moves are tried in the order that ordered gives them. Once a position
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
