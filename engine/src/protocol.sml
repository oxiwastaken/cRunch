(* The text protocol that other programs use to drive the engine. Each line
   is one command:

     newgame                         back to the first position
     position start [moves a2a3 ...] set the position
     go depth 5                      replies "bestmove a2a3", the best move
                                     looking 5 moves ahead
     go movetime 100                 the same, looking as far ahead as it can
                                     in 100 milliseconds
     perft 4                         replies with the number of move sequences
     quit

   Anything else replies "error <reason>" and leaves the position alone.
   Blank lines are ignored. *)
signature PROTOCOL =
sig
  datatype result =
    Reply of Board.position * string option   (* the position from now on *)
  | Quit

  val newGame : Board.position
  val respond : Board.position * string -> result

  (* Answers commands from stdin until quit or the end of the input. *)
  val run : unit -> unit
end

structure Protocol :> PROTOCOL =
struct
  datatype result = Reply of Board.position * string option | Quit

  exception Bad of string

  val newGame = Board.start {cols = 8, rows = 8}

  (* Input quoted in an error must stay short and on one line. *)
  fun quote text =
    "'" ^ String.toString (if size text > 20
                           then String.substring (text, 0, 20) ^ "..."
                           else text) ^ "'"

  fun positive (what, text) =
    let
      val number =
        if CharVector.all Char.isDigit text
        then Int.fromString text handle Overflow => NONE
        else NONE
    in
      case number of
        SOME n => if n > 0 then n else raise Bad (what ^ " must be at least 1")
      | NONE => raise Bad (what ^ " is not a usable number: " ^ quote text)
    end

  fun playText (text, pos) =
    case Notation.parseMove text of
      NONE => raise Bad ("not a move: " ^ quote text)
    | SOME move =>
        if List.exists (fn legal => legal = move) (Board.moves pos)
        then Board.play (pos, move)
        else raise Bad ("illegal move: " ^ text)

  fun perft (pos, 1) = Int64.fromInt (length (Board.moves pos))
    | perft (pos, depth) =
        foldl (fn (move, sum) => sum + perft (Board.play (pos, move), depth - 1))
          0 (Board.moves pos)

  (* No game lasts longer than this many moves. *)
  val longestGame = 208

  fun bestMove found =
    case found of
      SOME move => "bestmove " ^ Notation.moveName move
    | NONE => raise Bad "the game is over"

  fun command (pos, words) =
    case words of
      [] => Reply (pos, NONE)
    | ["quit"] => Quit
    | ["newgame"] => (BreakthroughAlphaBeta.clear (); Reply (newGame, NONE))
    | ["position", "start"] => Reply (newGame, NONE)
    | "position" :: "start" :: "moves" :: moves =>
        Reply (foldl playText newGame moves, NONE)
    | ["go", "movetime", ms] =>
        let
          val stop = Clock.after (positive ("movetime", ms))
          val {move, ...} = BreakthroughAlphaBeta.deepen (pos, longestGame, stop)
        in
          Reply (pos, SOME (bestMove move))
        end
    | ["go", "depth", depth] =>
        let
          val depth = positive ("depth", depth)
          val {move, ...} = BreakthroughAlphaBeta.search (pos, depth)
        in
          Reply (pos, SOME (bestMove move))
        end
    | ["perft", depth] =>
        Reply (pos, SOME (Int64.toString (perft (pos, positive ("depth", depth)))))
    | first :: _ =>
        if List.exists (fn known => known = first)
             ["quit", "newgame", "position", "go", "perft"]
        then raise Bad ("wrong arguments for " ^ first)
        else raise Bad ("unknown command: " ^ quote first)

  fun respond (pos, line) =
    command (pos, String.tokens Char.isSpace line)
    handle Bad reason => Reply (pos, SOME ("error " ^ reason))
         | e => Reply (pos, SOME ("error internal: " ^ exnName e))

  fun run () =
    let
      fun loop pos =
        case TextIO.inputLine TextIO.stdIn of
          NONE => ()
        | SOME line =>
            (case respond (pos, line) of
               Quit => ()
             | Reply (pos, NONE) => loop pos
             | Reply (pos, SOME text) =>
                 ( TextIO.output (TextIO.stdOut, text ^ "\n")
                 ; TextIO.flushOut TextIO.stdOut
                 ; loop pos ))
    in
      loop newGame
    end
end
