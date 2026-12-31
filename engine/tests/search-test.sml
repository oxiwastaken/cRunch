(* A made-up game whose positions are written out as trees, so the right
   answer can be worked out by hand. A move is the number of a branch. *)
structure TreeGame =
struct
  datatype position =
    Over                          (* the side to move has lost *)
  | At of int * position list     (* evaluation, then what each move leads to *)
  type move = int

  fun moves Over = []
    | moves (At (_, [])) = raise Fail "looked further ahead than depth"
    | moves (At (_, next)) = List.tabulate (length next, fn i => i)

  fun play (At (_, next), i) = List.nth (next, i)
    | play (Over, _) = raise Fail "played on after the end"

  fun finished pos = case pos of Over => true | _ => false

  fun evaluate (At (value, _)) = value
    | evaluate Over = raise Fail "evaluated a finished game"
end

structure SearchTest =
struct
  open TreeGame
  structure Trees = Search (TreeGame)
  structure Real = BreakthroughSearch

  (* Scores near a win read as "win in 3" or "loss in 2". *)
  fun scoreName win score =
    if score > win div 2 then "win in " ^ Int.toString (win - score)
    else if score < ~win div 2 then "loss in " ^ Int.toString (score + win)
    else Int.toString score

  fun checkTree (name, pos, depth, expected) =
    Check.group name (fn () =>
      let val {score, move} = Trees.search (pos, depth)
      in
        Check.string (name, expected,
          scoreName Trees.win score ^ ", "
          ^ (case move of NONE => "no move"
                        | SOME i => "move " ^ Int.toString i))
      end)

  fun leaf value = At (value, [])

  (* Positions above the last level have misleading evaluations of 99. *)
  fun at next = At (99, next)

  fun runTrees () =
    ( checkTree ("depth 0 evaluates", At (7, [leaf 1]), 0, "7, no move")
    ; checkTree ("a finished game is lost", Over, 0, "loss in 0, no move")
    ; checkTree ("a finished game is lost at any depth", Over, 3,
                 "loss in 0, no move")
    ; checkTree ("one move ahead", at [leaf 5, leaf ~3, leaf 4], 1,
                 "3, move 1")
    ; checkTree ("all moves are bad", at [leaf 5, leaf 3, leaf 4], 1,
                 "~3, move 1")
    ; checkTree ("the opponent picks its best reply",
                 at [at [leaf 1, leaf 2], at [leaf ~4, leaf 6]], 2,
                 "1, move 0")
    ; checkTree ("three moves ahead",
                 at [ at [at [leaf ~8, leaf 2], at [leaf 1, leaf 0]]
                    , at [at [leaf ~5, leaf 3], at [leaf ~2, leaf ~6]] ], 3,
                 "5, move 1")
    ; checkTree ("depth stops the search",
                 at [At (2, [Over]), At (~1, [leaf 0])], 1, "1, move 1")
    ; checkTree ("a win on the last move counts", at [leaf ~50, Over], 1,
                 "win in 1, move 1")
    ; checkTree ("a faster win is better", at [at [at [Over]], Over], 3,
                 "win in 1, move 1")
    ; checkTree ("a win in three",
                 at [at [at [leaf ~50]], at [at [leaf 0, Over]]], 3,
                 "win in 3, move 1")
    ; checkTree ("a slower loss is better",
                 at [at [Over], at [at [at [Over]]], at [Over]], 4,
                 "loss in 4, move 1")
    ; checkTree ("a bad position beats a loss", at [at [Over], at [leaf ~70]],
                 2, "~70, move 1")
    )

  fun checkEvaluate (name, pos, expected) =
    Check.group name (fn () =>
      Check.equal Int.toString (name, expected, Breakthrough.evaluate pos))

  fun runEvaluate () =
    let
      val board = BoardTest.board
      open Board
    in
      ( checkEvaluate ("evaluate the start", start {cols = 8, rows = 8}, 0)
      ; checkEvaluate ("evaluate for White",
                       board ("a1 c3 h7", "b8", White), 2)
      ; checkEvaluate ("evaluate for Black",
                       board ("a1 c3 h7", "b8", Black), ~2)
      ; checkEvaluate ("evaluate Black ahead",
                       board ("d4", "a8 h8 e5 f2", Black), 3)
      ; checkEvaluate ("evaluate a full side",
                       board ("a1 b1 c1 d1 e1 f1 g1 h1 a2 b2 c2 d2 e2 f2 g2 h2",
                              "h8", White), 15)
      )
    end

  (* One line of positions.txt, which explains the format. *)
  fun checkLine line =
    let
      val fields = String.fields (fn c => c = #"|") line
      val trim = String.concatWith " " o BoardTest.words
      val (kind, n, size, side, white, black, best) =
        case map trim fields of
          [task, size, side, white, black, best] =>
            (case BoardTest.words task of
               [kind, n] =>
                 (kind, valOf (Int.fromString n), size, side, white, black, best)
             | _ => raise Fail ("bad line: " ^ line))
        | _ => raise Fail ("bad line: " ^ line)
      val (cols, rows) =
        case map Int.fromString (String.fields (fn c => c = #"x") size) of
          [SOME cols, SOME rows] => (cols, rows)
        | _ => raise Fail ("bad board size: " ^ line)
      val pos = BoardTest.boardOf (cols, rows)
        (white, black, if side = "White" then Board.White else Board.Black)

      fun name depth =
        String.concatWith " " [kind, Int.toString n, size, best, "at depth",
                               Int.toString depth]
      fun solve depth =
        let val {score, move} = Real.search (pos, depth)
        in
          (scoreName Real.win score,
           case move of NONE => "no move" | SOME m => Notation.moveName m)
        end

      fun checkBest (depth, result) =
        Check.group (name depth) (fn () =>
          let val (score, move) = solve depth
          in Check.string (name depth, result ^ ", " ^ best, score ^ ", " ^ move)
          end)

      (* The score is neither a win nor a loss. *)
      fun checkUndecided (depth, expected) =
        Check.group (name depth) (fn () =>
          let val (score, move) = solve depth
          in
            Check.string (name depth, "undecided" ^ expected move,
              (if String.isSubstring " in " score then score else "undecided")
              ^ expected best)
          end)
    in
      case kind of
        "win" =>
          ( checkUndecided (n - 1, fn _ => "")
          ; checkBest (n, "win in " ^ Int.toString n)
          ; checkBest (n + 1, "win in " ^ Int.toString n) )
      | "lose" =>
          ( checkUndecided (n - 1, fn _ => "")
          ; checkBest (n, "loss in " ^ Int.toString n)
          ; checkBest (n + 1, "loss in " ^ Int.toString n) )
      | "defend" => checkUndecided (n, fn move => ", " ^ move)
      | _ => raise Fail ("bad line: " ^ line)
    end

  fun runPositions () =
    let
      val file = TextIO.openIn "engine/tests/positions.txt"
      val lines = String.tokens (fn c => c = #"\n") (TextIO.inputAll file)
    in
      TextIO.closeIn file;
      app checkLine (List.filter (not o String.isPrefix "#") lines)
    end

  (* With perfect play the second player wins these boards, in exactly this
     many moves. *)
  fun checkSolved (cols, rows, n) =
    let
      val name = "winner of " ^ Int.toString cols ^ "x" ^ Int.toString rows
    in
      Check.group name (fn () =>
        let
          val pos = Board.start {cols = cols, rows = rows}
          val {score, ...} = Real.search (pos, n)
        in
          Check.string (name, "loss in " ^ Int.toString n,
                        scoreName Real.win score)
        end)
    end

  fun run () =
    ( runTrees ()
    ; runEvaluate ()
    ; Check.group "positions" runPositions
    ; app checkSolved [(2, 4, 8), (2, 5, 10), (3, 4, 12)]
    )
end
