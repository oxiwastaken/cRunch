(* A made-up game whose positions are written out as trees, so the right
   answer can be worked out by hand. A move is the number of a branch. *)
structure TreeGame =
struct
  datatype position =
    Over                          (* the side to move has lost *)
  | At of int * position list     (* evaluation, then what each move leads to *)
  | Skip                          (* fails the test if it is looked at *)
  type move = int

  fun skipped () = raise Fail "looked at a move that should be skipped"

  fun moves Over = []
    | moves Skip = skipped ()
    | moves (At (_, [])) = raise Fail "looked further ahead than depth"
    | moves (At (_, next)) = List.tabulate (length next, fn i => i)

  fun play (At (_, next), i) = List.nth (next, i)
    | play (Over, _) = raise Fail "played on after the end"
    | play (Skip, _) = skipped ()

  datatype kind = Win | Capture | Quiet

  (* Does not look at a Skip, only at the move that leads there. *)
  fun kind (At (_, next), i) =
        (case List.nth (next, i) of Over => Win | _ => Quiet)
    | kind _ = raise Fail "no moves here"

  fun moveNumber i = i

  (* Depends on the whole tree, so only equal trees share a hash. *)
  fun hash Over = 0w1
    | hash Skip = 0w2
    | hash (At (value, next)) =
        foldl (fn (pos, h) =>
                (Word64.xorb (h, Word64.>> (h, 0w31)) + hash pos)
                * 0wx94D049BB133111EB)
          ((Word64.fromInt value + 0w7) * 0wxBF58476D1CE4E5B9) next

  fun finished Over = true
    | finished (At _) = false
    | finished Skip = skipped ()

  fun evaluate (At (value, _)) = value
    | evaluate Over = raise Fail "evaluated a finished game"
    | evaluate Skip = skipped ()
end

structure EvaluateTest =
struct
  fun checkEvaluate (name, pos, expected) =
    Check.group name (fn () =>
      Check.equal Int.toString (name, expected, Breakthrough.evaluate pos))

  fun run () =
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
end

(* Tests that every search has to pass. *)
functor SearchTests
  (val name : string
   structure Trees : SEARCH where type position = TreeGame.position
                            where type move = TreeGame.move
   structure Real : SEARCH where type position = Board.position
                           where type move = Board.move) =
struct
  open TreeGame
  val searchName = name

  (* Scores near a win read as "win in 3" or "loss in 2". *)
  fun scoreName win score =
    if score > win div 2 then "win in " ^ Int.toString (win - score)
    else if score < ~win div 2 then "loss in " ^ Int.toString (score + win)
    else Int.toString score

  fun checkTree (name, pos, depth, expected) =
    let val name = searchName ^ ": " ^ name
    in
      Check.group name (fn () =>
        let val {score, move} = Trees.search (pos, depth)
        in
          Check.string (name, expected,
            scoreName Trees.win score ^ ", "
            ^ (case move of NONE => "no move"
                          | SOME i => "move " ^ Int.toString i))
        end)
    end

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
        String.concatWith " " [searchName ^ ":", kind, Int.toString n, size, best, "at depth",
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
      val name = searchName ^ ": winner of " ^ Int.toString cols ^ "x" ^ Int.toString rows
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
    ; Check.group (searchName ^ ": positions") runPositions
    ; app checkSolved [(2, 4, 8), (2, 5, 10), (3, 4, 12)]
    )
end

(* Breakthrough, counting the positions that a search looks at. *)
structure Counted =
struct
  open Breakthrough
  val count = ref 0
  fun play (pos, move) = (count := !count + 1; Breakthrough.play (pos, move))
end

structure SearchTest =
struct
  structure PlainTests = SearchTests
    (val name = "plain"
     structure Trees = Search (TreeGame)
     structure Real = BreakthroughSearch)

  structure TreesAlphaBeta = AlphaBeta (TreeGame)
  structure AlphaBetaTests = SearchTests
    (val name = "alpha-beta"
     structure Trees = TreesAlphaBeta
     structure Real = BreakthroughAlphaBeta)

  (* Moves that cannot change the answer, so must not be looked at. *)
  fun runSkips () =
    let
      open AlphaBetaTests TreeGame
    in
      ( checkTree ("skips after a better reply",
                   at [at [leaf 5, leaf 6], at [leaf 3, Skip]], 2,
                   "5, move 0")
      ; checkTree ("skips after an equal reply",
                   at [at [leaf 5, leaf 6], at [leaf 5, Skip]], 2,
                   "5, move 0")
      ; checkTree ("skips one level further down",
                   at [ at [at [leaf 0]]
                      , at [at [leaf ~4, leaf ~9], at [leaf ~9, Skip]] ], 3,
                   "9, move 1")
      ; checkTree ("skips because of a move two levels up",
                   at [ at [at [at [leaf 5]]]
                      , at [at [at [leaf 3, Skip]]] ], 4,
                   "5, move 0")
      )
    end

  structure Plain = Search (Counted)
  structure Pruned = AlphaBeta (Counted)

  (* xorshift with a fixed start, so every run gets the same positions. *)
  val state : Word64.word ref = ref 0wx9E3779B97F4A7C15
  fun below n =
    let
      val x = !state
      val x = Word64.xorb (x, Word64.<< (x, 0w13))
      val x = Word64.xorb (x, Word64.>> (x, 0w7))
      val x = Word64.xorb (x, Word64.<< (x, 0w17))
    in
      state := x; Word64.toInt (Word64.mod (x, Word64.fromInt n))
    end

  (* The position after up to n random moves, stopping before the game ends. *)
  fun wander (pos, 0) = pos
    | wander (pos, n) =
        let
          val moves = Board.moves pos
          val next = Board.play (pos, List.nth (moves, below (length moves)))
        in
          if Breakthrough.finished next then pos else wander (next, n - 1)
        end

  fun counted f = (Counted.count := 0; let val x = f () in (x, !Counted.count) end)

  (* The score that playing move leads to, looking depth moves ahead. *)
  fun reached (pos, move, depth) =
    let
      val s = ~(#score (Plain.search (Board.play (pos, move), depth - 1)))
    in
      (* a win or loss is one move further away from here *)
      if s > Plain.win div 2 then s - 1
      else if s < ~(Plain.win div 2) then s + 1
      else s
    end

  fun moveName NONE = "no move"
    | moveName (SOME m) = Notation.moveName m

  (* 250 random positions at each depth from 1 to 4, half of them on small
     boards. The scores must be the same, and playing the move that was found
     must really lead to that score. *)
  fun compare depth =
    let
      val name = "alpha-beta against plain at depth " ^ Int.toString depth
      val sizes = Vector.fromList [(3, 5), (4, 5), (5, 5), (4, 6), (6, 6)]

      fun one (i, (plainNodes, nodes)) =
        let
          val (cols, rows) =
            if i mod 2 = 0 then (8, 8)
            else Vector.sub (sizes, below (Vector.length sizes))
          val pos = wander (Board.start {cols = cols, rows = rows},
                            below (cols * rows))
          val here = name ^ ", position " ^ Int.toString i
          val (plain, n) = counted (fn () => Plain.search (pos, depth))
          val (pruned, m) = counted (fn () => Pruned.search (pos, depth))
          val scoreName = AlphaBetaTests.scoreName Plain.win
        in
          Check.string (here, scoreName (#score plain), scoreName (#score pruned));
          (case #move pruned of
             NONE => Check.fail (here, "no move")
           | SOME move =>
               Check.string (here ^ ", move " ^ Notation.moveName move,
                             scoreName (#score plain),
                             scoreName (reached (pos, move, depth))));
          (* plain search plays the first of the best moves in Board.moves *)
          Check.string (here ^ ", first of the best moves",
                        moveName (#move plain), moveName (#move pruned));
          if m <= n then ()
          else Check.fail (here, "looked at more positions than plain search");
          (plainNodes + n, nodes + m)
        end
    in
      Check.group name (fn () =>
        let
          val (n, m) = foldl one (0, 0) (List.tabulate (250, fn i => i))
        in
          if m < n orelse depth = 1 then ()
          else Check.fail (name, "did not skip anything");
          print (name ^ ": " ^ Int.toString m ^ " positions instead of "
                 ^ Int.toString n ^ ", " ^ Real.fmt (StringCvt.FIX (SOME 1))
                     (real n / real m) ^ " times fewer\n")
        end)
    end

  fun run () =
    ( EvaluateTest.run ()
    ; PlainTests.run ()
    ; AlphaBetaTests.run ()
    ; runSkips ()
    ; app compare [1, 2, 3, 4]
    )
end
