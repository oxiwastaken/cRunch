(* The table of seen positions: the hash, the table, and the search using it. *)
structure TableTest =
struct
  structure Real = SearchTest.Pruned      (* counts positions *)
  structure Plain = SearchTest.Plain
  val scoreName = SearchTest.AlphaBetaTests.scoreName Plain.win
  val hash = Breakthrough.hash

  fun isTrue (name, value) = Check.equal Bool.toString (name, true, value)

  (* Every position of a random game, the last one first. *)
  fun game (pos, seen) =
    case Board.moves pos of
      [] => pos :: seen
    | moves =>
        game (Board.play (pos, List.nth (moves, SearchTest.below (length moves))),
              pos :: seen)

  fun runHash () =
    let
      val pos as {cols, rows, white, black, turn} =
        BoardTest.board ("a1 c3 h7", "b8 d4", Board.White)
      fun differs (name, other) =
        isTrue ("hash: " ^ name, hash pos <> hash other)

      val games = List.tabulate (300, fn _ =>
                    game (Board.start {cols = 8, rows = 8}, []))
      (* Every game starts from the same position, so count that one once. *)
      val positions = Board.start {cols = 8, rows = 8}
                      :: List.concat (map (fn g => List.take (g, length g - 1)) games)

      (* Positions by the low bits of their hash, as a table would use them. *)
      val places = 4096
      val buckets = Array.array (places, [] : Board.position list)
      fun place pos =
        Word64.toInt (Word64.andb (hash pos, Word64.fromInt (places - 1)))
      fun add pos =
        let
          val i = place pos
          val others = Array.sub (buckets, i)
        in
          if List.exists (fn p => p = pos) others then ()
          else
            ( if List.exists (fn p => hash p = hash pos) others
              then Check.fail ("hash", "two positions have the same hash")
              else ()
            ; Array.update (buckets, i, pos :: others) )
        end
    in
      differs ("the side to move matters",
               {cols = cols, rows = rows, white = white, black = black,
                turn = Board.Black});
      differs ("colours matter",
               {cols = cols, rows = rows, white = black, black = white, turn = turn});
      differs ("one pawn matters",
               {cols = cols, rows = rows, white = white, black = black - 0w1,
                turn = turn});
      differs ("the board size matters",
               {cols = 7, rows = rows, white = white, black = black, turn = turn});
      isTrue ("hash: the same position has the same hash",
              hash pos = hash {cols = cols, rows = rows, white = white,
                               black = black, turn = turn});
      app add positions;
      (* About 5 positions for each place, so 40 in one means a poor mix. *)
      isTrue ("hash: the low bits are well mixed",
              Array.foldl (fn (ps, most) => Int.max (length ps, most)) 0 buckets
              <= 40)
    end

  fun entryName NONE = "nothing"
    | entryName (SOME {depth, score, bound}) =
        String.concatWith " "
          [ "depth", Int.toString depth, "score", Int.toString score
          , case bound of Table.Exact => "exact" | Table.AtLeast => "at least"
                        | Table.AtMost => "at most" ]

  fun runTable () =
    let
      fun check (name, expected, actual) =
        Check.string ("table: " ^ name, entryName expected, entryName actual)
      val table = Table.create 4
      val a = {depth = 3, score = ~7, bound = Table.AtMost}
      val b = {depth = 0, score = 999990, bound = Table.AtLeast}

      (* Hashes with the high and low bits all used, and an entry for each. *)
      fun hashOf i = (Word64.fromInt i + 0w1) * 0wx9E3779B97F4A7C15
      fun entryOf i = {depth = i mod 50, score = i, bound = Table.Exact}
      val many = List.tabulate (1000, fn i => i)
      fun store i =
        ( Table.store (table, hashOf i, entryOf i)
        ; check ("the newest entry is there", SOME (entryOf i),
                 Table.find (table, hashOf i)) )
      fun kept i =
        case Table.find (table, hashOf i) of
          NONE => false
        | found => (check ("only its own entry", SOME (entryOf i), found); true)
    in
      check ("starts empty", NONE, Table.find (table, 0wx1234));
      check ("starts empty for hash 0", NONE, Table.find (table, 0w0));
      Table.store (table, 0wx1234, a);
      check ("finds an entry", SOME a, Table.find (table, 0wx1234));
      check ("another hash in the same place", NONE,
             Table.find (table, 0wxFF00000000001234));
      Table.store (table, 0wx1234, b);
      check ("a new entry replaces the old one", SOME b,
             Table.find (table, 0wx1234));
      Table.store (table, 0w0, a);
      check ("finds hash 0", SOME a, Table.find (table, 0w0));
      app store many;
      Check.equal Int.toString ("table: 1000 entries fill all 16 places", 16,
                                length (List.filter kept many));
      Table.clear table;
      isTrue ("table: clear empties it", not (List.exists kept many));
      check ("clear empties hash 0", NONE, Table.find (table, 0w0))
    end

  fun same (name, pos, depth) =
    Check.string ("with the table: " ^ name ^ " at depth " ^ Int.toString depth,
                  scoreName (#score (Plain.search (pos, depth))),
                  scoreName (#score (Real.search (pos, depth))))

  (* The table keeps what earlier searches stored, so search positions that
     share entries: the same one at several depths, and the ones after it. *)
  fun checkShared i =
    let
      val name = "position " ^ Int.toString i
      val size = if i mod 2 = 0 then {cols = 4, rows = 5} else {cols = 5, rows = 5}
      val pos = SearchTest.wander (Board.start size, SearchTest.below 25)
      fun next pos = map (fn m => Board.play (pos, m)) (Board.moves pos)
    in
      app (fn depth => same (name, pos, depth)) [4, 2, 5, 3, 1];
      app (fn p => (same (name ^ ", next move", p, 4);
                    same (name ^ ", next move", p, 2))) (next pos);
      app (fn p => same (name ^ ", two moves on", p, 3))
        (List.concat (map next (next pos)))
    end

  fun runSearch () =
    let
      val pos = Board.start {cols = 8, rows = 8}
      fun nodes () = #2 (SearchTest.counted (fn () => Real.search (pos, 6)))
      val first = (Real.clear (); nodes ())
      val second = nodes ()
      val cleared = (Real.clear (); nodes ())
    in
      (* All that is left to look at is the position after each move. *)
      if second <= 22 then ()
      else Check.fail ("searching again uses the table",
                       "looked at " ^ Int.toString second ^ " positions, and "
                       ^ Int.toString first ^ " the first time");
      Check.equal Int.toString ("clear forgets earlier searches", first, cleared);
      app checkShared (List.tabulate (40, fn i => i))
    end

  (* Too big to solve like the other boards. This takes 7 million positions
     without a table. *)
  fun runSolved () =
    let
      val calls = ref 0
      fun stop () = (calls := !calls + 1; !calls > 3000000)
      val () = Real.clear ()
      val {score, ...} =
        Real.deepen (Board.start {cols = 4, rows = 4}, 208, stop)
    in
      Check.string ("winner of 4x4, in 3 million positions", "loss in 14",
                    scoreName score)
    end

  fun run () =
    ( Check.group "hash" runHash
    ; Check.group "table" runTable
    ; Check.group "with the table" runSearch
    ; Check.group "winner of 4x4" runSolved
    )
end
