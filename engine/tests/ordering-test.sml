(* Trying good moves first: what each move does, the order, and the search
   using it. *)
structure OrderingTest =
struct
  structure Real = SearchTest.Pruned      (* counts positions *)
  structure Trees = SearchTest.TreesAlphaBeta
  structure Order = Ordering (Breakthrough)
  val scoreName = SearchTest.AlphaBetaTests.scoreName Real.win

  fun kindName Breakthrough.Win = "win"
    | kindName Breakthrough.Capture = "capture"
    | kindName Breakthrough.Quiet = "quiet"

  (* What a move does, found the slow way by playing it. *)
  fun slowKind (pos : Board.position, move) =
    let
      val next = Board.play (pos, move)
      fun enemy ({white, black, ...} : Board.position) =
        case #turn pos of Board.White => black | Board.Black => white
    in
      if isSome (Board.winner next) then Breakthrough.Win
      else if enemy next <> enemy pos then Breakthrough.Capture
      else Breakthrough.Quiet
    end

  fun names moves = String.concatWith " " (map Notation.moveName moves)

  fun checkKind (name, pos, move, expected) =
    Check.group ("kind: " ^ name) (fn () =>
      Check.string ("kind: " ^ name, expected,
                    kindName (Breakthrough.kind (pos, BoardTest.move move))))

  fun runKinds () =
    let
      val board = BoardTest.board
      open Board
    in
      checkKind ("White reaches the last row", board ("c7", "a8 h8", White),
                 "c7c8", "win");
      checkKind ("White captures on the last row", board ("b7", "a8 h8", White),
                 "b7a8", "win");
      checkKind ("Black reaches the first row", board ("a1 h1", "c2", Black),
                 "c2c1", "win");
      checkKind ("White takes the last pawn", board ("c3", "d4", White),
                 "c3d4", "win");
      checkKind ("Black takes the last pawn", board ("c3", "d4", Black),
                 "d4c3", "win");
      checkKind ("White captures", board ("c3", "d4 h8", White),
                 "c3d4", "capture");
      checkKind ("Black captures", board ("c3 h1", "d4", Black),
                 "d4c3", "capture");
      checkKind ("a diagonal move onto an empty square",
                 board ("c3", "d4 h8", White), "c3b4", "quiet");
      checkKind ("the last row of a small board",
                 BoardTest.boardOf (3, 5) ("b4", "a5 c5", White),
                 "b4b5", "win")
    end

  val sizes = Vector.fromList [(8, 8), (5, 5), (8, 8), (3, 4)]

  fun randomPosition i =
    let val (cols, rows) = Vector.sub (sizes, i mod 4)
    in
      SearchTest.wander (Board.start {cols = cols, rows = rows},
                         SearchTest.below (2 * cols * rows))
    end

  fun runRandomKinds () =
    let
      fun one i =
        let
          val pos = randomPosition i
          val moves = Board.moves pos
          val numbers = map Breakthrough.moveNumber moves
          fun distinct [] = true
            | distinct (x :: xs) =
                not (List.exists (fn y => x = y) xs) andalso distinct xs
          val name = "position " ^ Int.toString i
        in
          Check.string ("kind: " ^ name,
            String.concatWith " " (map (fn m => kindName (slowKind (pos, m))) moves),
            String.concatWith " "
              (map (fn m => kindName (Breakthrough.kind (pos, m))) moves));
          Check.equal Bool.toString ("moveNumber: all different, " ^ name,
                                     true, distinct numbers);
          Check.equal Bool.toString ("moveNumber: never below 0, " ^ name,
                                     true, List.all (fn n => n >= 0) numbers)
        end
    in
      app one (List.tabulate (400, fn i => i))
    end

  (* d4 can capture c5 or e5, a5 can only move quietly, and g7 can win. *)
  val pos = BoardTest.board ("a5 d4 g7", "b8 c5 e5", Board.White)
  val given = "a5a6 d4c5 g7g8 a5b6 d4d5 g7f8 d4e5 g7h8"

  fun checkOrder (name, hints, expected) =
    Check.group ("order: " ^ name) (fn () =>
      Check.string ("order: " ^ name, expected,
        names (Order.order (pos, map BoardTest.move (BoardTest.words given),
                 map (fn "none" => ~1
                       | m => Breakthrough.moveNumber (BoardTest.move m))
                     (BoardTest.words hints)))))

  fun runOrder () =
    ( checkOrder ("no hints", "",
                  "g7g8 g7f8 g7h8 d4c5 d4e5 a5a6 a5b6 d4d5")
    ; checkOrder ("a hint comes before other quiet moves", "d4d5",
                  "g7g8 g7f8 g7h8 d4c5 d4e5 d4d5 a5a6 a5b6")
    ; checkOrder ("hints keep their own order", "d4d5 a5b6",
                  "g7g8 g7f8 g7h8 d4c5 d4e5 d4d5 a5b6 a5a6")
    ; checkOrder ("a hint does not move a capture or a win", "d4e5 g7h8",
                  "g7g8 g7f8 g7h8 d4c5 d4e5 a5a6 a5b6 d4d5")
    ; checkOrder ("a repeated hint", "a5b6 a5b6",
                  "g7g8 g7f8 g7h8 d4c5 d4e5 a5b6 a5a6 d4d5")
    ; checkOrder ("hints that are not in the list", "none h2h3 a5b6 none",
                  "g7g8 g7f8 g7h8 d4c5 d4e5 a5b6 a5a6 d4d5")
    ; Check.group "order: no moves" (fn () =>
        Check.string ("order: no moves", "", names (Order.order (pos, [], [5]))))
    )

  (* Random positions and hints, against picking the groups out one by one. *)
  fun runRandomOrder () =
    let
      fun one i =
        let
          val pos = randomPosition i
          val moves = Board.moves pos
          val hinted = List.tabulate (SearchTest.below 4, fn _ =>
                         List.nth (moves, SearchTest.below (length moves)))
          fun of' kind = List.filter (fn m => slowKind (pos, m) = kind) moves
          val quiet = of' Breakthrough.Quiet
          fun has (ms, m) = List.exists (fn m' => m' = m) ms
          val first =
            rev (foldl (fn (m, found) =>
                          if has (quiet, m) andalso not (has (found, m))
                          then m :: found else found) [] hinted)
          val rest = List.filter (fn m => not (has (first, m))) quiet
        in
          Check.string ("order: position " ^ Int.toString i,
            names (of' Breakthrough.Win @ of' Breakthrough.Capture @ first @ rest),
            names (Order.order (pos, moves, map Breakthrough.moveNumber hinted)))
        end
    in
      app one (List.tabulate (400, fn i => i))
    end

  (* Each tree has a Skip that is only left alone if a better move is tried
     before it. *)
  fun checkTree (name, pos, maxDepth, expected) =
    let val name = "ordering in the search: " ^ name
    in
      Check.group name (fn () =>
        let
          val () = Trees.clear ()
          val {score, move, depth} = Trees.deepen (pos, maxDepth, fn () => false)
        in
          Check.string (name, expected,
            scoreName score ^ ", move " ^ Int.toString (valOf move)
            ^ ", depth " ^ Int.toString depth)
        end)
    end

  fun runTrees () =
    let
      open TreeGame
      fun leaf value = At (value, [])
    in
      checkTree ("a winning reply is tried first",
                 At (0, [At (~1, [leaf 5]), At (0, [Skip, Over])]), 2,
                 "5, move 0, depth 2");
      (* Move 1 is best at depth 1, so depth 2 should start with it. *)
      checkTree ("the best move of the last depth is tried first",
                 At (0, [At (5, [leaf 3, Skip]), At (~1, [leaf 4])]), 2,
                 "4, move 1, depth 2");
      (* The same one move further on: at depth 2 the best reply to move 1 is
         its second one, so depth 3 should start with that. *)
      checkTree ("the best reply of the last depth is tried first",
                 At (0, [ At (~10, [At (10, [leaf ~10])])
                        , At (0, [At (20, [Skip]), At (3, [leaf ~3])]) ]), 3,
                 "10, move 0, depth 3")
    end

  (* Without any ordering this takes about 4.5 million positions. Winning moves
     and captures first bring it down to about 300 thousand. *)
  fun runCount () =
    let
      val saved = !SearchTest.state
      val () = SearchTest.state := 0wx9E3779B97F4A7C15
      val positions = List.tabulate (24, fn _ =>
        SearchTest.wander (Board.start {cols = 8, rows = 8}, SearchTest.below 60))
      val () = SearchTest.state := saved
      fun one (pos, sum) =
        ( Real.clear ()
        ; sum + #2 (SearchTest.counted (fn () =>
                      Real.deepen (pos, 5, fn () => false))) )
      val count = foldl one 0 positions
    in
      print ("ordering: " ^ Int.toString count
             ^ " positions to reach depth 5 from 24 positions\n");
      if count <= 600000 then Check.equal Int.toString ("ordering", 0, 0)
      else Check.fail ("ordering makes the search look at fewer positions",
                       Int.toString count ^ ", and it should be under 600000")
    end

  fun run () =
    ( runKinds ()
    ; Check.group "kind of random moves" runRandomKinds
    ; runOrder ()
    ; Check.group "order of random moves" runRandomOrder
    ; runTrees ()
    ; Check.group "ordering makes the search smaller" runCount
    )
end
