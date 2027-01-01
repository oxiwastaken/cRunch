(* Puts moves in the order that a search should try them. Alpha-beta skips more
   when a good move comes early. *)
functor Ordering (Game : GAME) :>
sig
  val order : Game.position * Game.move list * int list -> Game.move list
end =
struct
  (* order (pos, moves, hints)
     REQUIRES: moves are legal in pos, each there once. hints are numbers from
     Game.moveNumber, the most promising first. They may repeat, and may stand
     for no move in moves, as ~1 always does
     ENSURES: returns the same moves, each once, in this order:
       - moves that win at once
       - captures
       - quiet moves whose number is in hints, in the order of hints
       - the other quiet moves
     Moves that this does not separate stay in the order they had in moves *)
  fun order (pos : Game.position, moves : Game.move list, hints : int list)
      : Game.move list =
    let
      fun isKind (k : Game.kind) (m : Game.move) : bool = Game.kind (pos, m) = k

      (* partition keeps both halves in the order they had *)
      val (wins, others) = List.partition (isKind Game.Win) moves
      val (captures, quiet) = List.partition (isKind Game.Capture) others

      (* pickHints (hs, quiet)
         ENSURES: returns the moves of quiet, first those whose number is in
         hs, in the order of hs, and then the others, in the order they had.
         Taking a move out of quiet once it is picked means that a repeated
         hint finds nothing the second time *)
      fun pickHints ([] : int list, quiet : Game.move list) = quiet
        | pickHints (h :: hs, quiet) =
            let
              val (hinted, rest) =
                List.partition (fn m => Game.moveNumber m = h) quiet
            in
              hinted @ pickHints (hs, rest)
            end
    in
      wins @ captures @ pickHints (hints, quiet)
    end
end
