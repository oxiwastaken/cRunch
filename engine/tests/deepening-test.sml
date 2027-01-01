(* Searching one move deeper at a time until the time is up. The tests decide
   when that is by counting calls of stop, so no real clock is involved. *)
structure DeepeningTest =
struct
  open TreeGame
  structure Trees = SearchTest.TreesAlphaBeta
  structure Real = SearchTest.Pruned      (* counts positions *)
  structure Plain = SearchTest.Plain
  val scoreName = SearchTest.AlphaBetaTests.scoreName Real.win

  fun never () = false

  fun checkTree (name, pos, maxDepth, expected) =
    let val name = "deepen: " ^ name
    in
      Check.group name (fn () =>
        let val {score, move, depth} = Trees.deepen (pos, maxDepth, never)
        in
          Check.string (name, expected,
            scoreName score ^ ", "
            ^ (case move of NONE => "no move"
                          | SOME i => "move " ^ Int.toString i)
            ^ ", depth " ^ Int.toString depth)
        end)
    end

  fun leaf value = At (value, [])
  fun at next = At (99, next)

  fun runTrees () =
    ( checkTree ("a finished game", Over, 5, "loss in 0, no move, depth 0")
    ; checkTree ("stops at the greatest depth", at [leaf 5, leaf ~3], 1,
                 "3, move 1, depth 1")
    ; checkTree ("uses the deepest search",
                 at [At (~5, [leaf 1]), At (5, [leaf 2])], 2,
                 "2, move 1, depth 2")
    ; checkTree ("a win ends the search", at [leaf ~50, Over], 50,
                 "win in 1, move 1, depth 1")
    ; checkTree ("a win in three ends the search",
                 at [at [at [leaf ~50]], at [at [leaf 0, Over]]], 50,
                 "win in 3, move 1, depth 3")
    ; checkTree ("a certain loss ends the search",
                 at [at [Over], at [at [at [Over]]]], 50,
                 "loss in 4, move 1, depth 4")
    )

  (* Runs deepen, saying stop after the first `allowed` calls. Also returns
     the number of calls, the positions looked at after the first stop, and
     the most positions looked at without asking. *)
  fun deepen (pos, maxDepth, allowed) =
    let
      val count = Counted.count
      val calls = ref 0
      val asked = ref 0                     (* count at the last call *)
      val longest = ref 0
      val stopped = ref (NONE : int option) (* count at the first stop *)
      fun look () = ( longest := Int.max (!longest, !count - !asked)
                    ; asked := !count )
      fun stop () =
        ( look ()
        ; calls := !calls + 1
        ; if !calls <= allowed then false
          else ( if isSome (!stopped) then () else stopped := SOME (!count)
               ; true ) )
      (* so that repeating a search takes the same number of calls *)
      val () = Real.clear ()
      val () = count := 0
      val result = Real.deepen (pos, maxDepth, stop)
      val late = case !stopped of NONE => 0 | SOME n => !count - n
    in
      look ();
      {result = result, calls = !calls, late = late, longest = !longest}
    end

  val forever = valOf Int.maxInt
  val deepest = 4

  fun checkPosition i =
    let
      val sizes = Vector.fromList [(8, 8), (5, 5), (8, 8), (4, 6)]
      val (cols, rows) = Vector.sub (sizes, i mod 4)
      val pos = SearchTest.wander (Board.start {cols = cols, rows = rows},
                                   SearchTest.below (cols * rows))

      fun check (name, {result = {score, move, depth}, calls, late, longest}) =
        let
          val name = "deepen: position " ^ Int.toString i ^ ", " ^ name
          fun atMost (what, most, n) =
            if n <= most then ()
            else Check.fail (name, Int.toString n ^ " positions " ^ what)
        in
          if depth < 1 orelse depth > deepest then
            Check.fail (name, "depth is " ^ Int.toString depth)
          else
            let
              val found = Plain.search (pos, depth)
              val plain = scoreName (#score found)
            in
              (* the same move as searching this depth alone, so the depths
                 before it do not affect the choice *)
              Check.string (name ^ ", first of the best moves",
                            SearchTest.moveName (#move found),
                            SearchTest.moveName move);
              Check.string (name ^ ", score", plain, scoreName score);
              case move of
                NONE => Check.fail (name, "no move")
              | SOME move =>
                  Check.string (name ^ ", move " ^ Notation.moveName move,
                    plain, scoreName (SearchTest.reached (pos, move, depth)))
            end;
          (* No position has more than 48 moves. *)
          atMost ("after stop", 48, late);
          atMost ("without asking stop", 100, longest)
        end

      val full = deepen (pos, deepest, forever)
      val reached = #depth (#result full)

      (* Just enough calls to finish this depth, but not the next one. *)
      fun checkEnough depth =
        let
          val name = "time for depth " ^ Int.toString depth
          val {calls, ...} = deepen (pos, depth, forever)
          val cut = deepen (pos, deepest, calls)
        in
          check (name, cut);
          Check.equal Int.toString
            ("deepen: position " ^ Int.toString i ^ ", " ^ name, depth,
             #depth (#result cut))
        end
    in
      check ("no limit", full);
      check ("no time at all", deepen (pos, deepest, 0));
      check ("stopped part way",
             deepen (pos, deepest, SearchTest.below (#calls full + 1)));
      app checkEnough (List.tabulate (reached - 1, fn d => d + 1));
      if reached = deepest then ()
      else
        (* It may only stop early once it has found a win or a loss. *)
        Check.equal Bool.toString
          ("deepen: position " ^ Int.toString i ^ " stopped early", true,
           String.isSubstring " in " (scoreName (#score (#result full))))
    end

  fun run () =
    ( runTrees ()
    ; Check.group "deepen: random positions" (fn () =>
        app checkPosition (List.tabulate (100, fn i => i)))
    )
end
