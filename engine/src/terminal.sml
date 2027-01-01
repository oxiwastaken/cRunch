(* A game against the engine, played by typing moves. *)
structure Terminal :
sig
  (* The side the person plays, and how many moves the engine looks ahead. *)
  val run : Board.side * int -> unit
end =
struct
  open Board

  fun say text =
    (TextIO.output (TextIO.stdOut, text); TextIO.flushOut TextIO.stdOut)

  fun listMoves pos =
    say (String.concatWith " " (map Notation.moveName (moves pos)) ^ "\n")

  (* The person's move, or NONE if they want to stop. *)
  fun ask pos =
    ( say (Notation.sideName (#turn pos) ^ " to move: ")
    ; case Option.map (String.tokens Char.isSpace)
             (TextIO.inputLine TextIO.stdIn) of
        NONE => (say "\n"; NONE)
      | SOME ["quit"] => NONE
      | SOME ["moves"] => (listMoves pos; ask pos)
      | SOME [text] =>
          (case Notation.parseMove text of
             NONE => (say "Type a move such as a2a3, moves or quit.\n"; ask pos)
           | SOME move =>
               if List.exists (fn legal => legal = move) (moves pos)
               then SOME move
               else (say "That move is not legal.\n"; ask pos))
      | SOME _ => (say "Type a move such as a2a3, moves or quit.\n"; ask pos)
    )

  fun loop (person, depth, pos) =
    case winner pos of
      SOME side => say (Notation.draw pos ^ Notation.sideName side ^ " wins.\n")
    | NONE =>
        if #turn pos = person then
          ( say (Notation.draw pos)
          ; case ask pos of
              SOME move => loop (person, depth, play (pos, move))
            | NONE => () )
        else
          case #move (BreakthroughAlphaBeta.search (pos, depth)) of
            SOME move =>
              ( say ("I play " ^ Notation.moveName move ^ ".\n")
              ; loop (person, depth, play (pos, move)) )
          | NONE => ()

  fun run (person, depth) =
    ( say ("You are " ^ Notation.sideName person
           ^ ". Type a move such as a2a3, moves to list them, or quit.\n")
    ; loop (person, depth, start {cols = 8, rows = 8}) )
end
