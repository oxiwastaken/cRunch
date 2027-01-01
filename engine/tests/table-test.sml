(* The table of seen positions: the hash, the table, and the search using it. *)
structure TableTest =
struct
  structure Real = SearchTest.Pruned      (* counts positions *)
  structure Plain = SearchTest.Plain
  structure Trees = SearchTest.TreesAlphaBeta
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
               {cols = cols, rows = rows, white = white,
                black = Word64.xorb (black, Word64.<< (0w1, 0w57)), turn = turn});
      differs ("the board size matters",
               {cols = 7, rows = rows, white = white, black = black, turn = turn});
      differs ("the number of rows matters",
               {cols = cols, rows = 7, white = white, black = black, turn = turn});
      isTrue ("hash: 7x8 is not 8x7",
              hash {cols = 7, rows = 8, white = white, black = black, turn = turn}
              <> hash {cols = 8, rows = 7, white = white, black = black, turn = turn});
      isTrue ("hash: the same position has the same hash",
              hash pos = hash {cols = cols, rows = rows, white = white,
                               black = black, turn = turn});
      app add positions;
      (* About 5 positions for each place, so 40 in one means a poor mix. *)
      isTrue ("hash: the low bits are well mixed",
              Array.foldl (fn (ps, most) => Int.max (length ps, most)) 0 buckets
              <= 40)
    end

  fun squareName n =
    String.substring (Notation.moveName {from = n, to = n}, 0, 2)

  fun countBits (0w0 : Word64.word) = 0
    | countBits w = 1 + countBits (Word64.andb (w, w - 0w1))

  (* The table uses the lowest 20 bits. *)
  val placeBits : Word64.word = 0wxFFFFF

  (* Adding or removing one pawn should change each bit half of the time: 32
     of all 64, and 10 of the lowest 20. Checks the average for each square. *)
  fun runPawns () =
    let
      val positions = List.tabulate (100, fn _ =>
        SearchTest.wander (Board.start {cols = 8, rows = 8}, SearchTest.below 60))
      fun flip ({cols, rows, white, black, turn} : Board.position, side, bit) =
        case side of
          Board.White => {cols = cols, rows = rows, black = black, turn = turn,
                          white = Word64.xorb (white, bit)}
        | Board.Black => {cols = cols, rows = rows, white = white, turn = turn,
                          black = Word64.xorb (black, bit)}
      fun changed (side, square, mask) =
        let
          val bit = Word64.<< (0w1, Word.fromInt square)
          fun one pos =
            countBits (Word64.andb (mask, Word64.xorb (hash pos,
                                                       hash (flip (pos, side, bit)))))
        in
          foldl (fn (pos, sum) => one pos + sum) 0 positions div length positions
        end
      (* The square whose pawn changes the fewest bits. *)
      fun weakest (side, mask) =
        foldl (fn (square, (least, worst)) =>
                let val n = changed (side, square, mask)
                in if n < least then (n, square) else (least, worst) end)
          (64, 0) (List.tabulate (64, fn i => i))
      fun check (side, what, mask, least) =
        let val (n, square) = weakest (side, mask)
        in
          if n >= least then Check.equal Int.toString ("hash", 0, 0)
          else Check.fail ("hash: every pawn changes about half of " ^ what,
                 "a " ^ Notation.sideName side ^ " pawn on "
                 ^ squareName square ^ " changes only " ^ Int.toString n)
        end
    in
      app (fn side => ( check (side, "the 64 bits", Word64.notb 0w0, 26)
                      ; check (side, "the lowest 20 bits", placeBits, 7) ))
        [Board.White, Board.Black]
    end

  (* All 65536 ways to fill Black's two home rows. They differ only in the
     highest bits of black, and should still spread over the table. *)
  fun runHomeRows () =
    let
      val {cols, rows, white, ...} = Board.start {cols = 8, rows = 8}
      val used = Array.array (Word64.toInt placeBits + 1, false)
      fun add i =
        let
          val black = Word64.<< (Word64.fromInt i, 0w48)
          val h = hash {cols = cols, rows = rows, white = white, black = black,
                        turn = Board.Black}
        in
          Array.update (used, Word64.toInt (Word64.andb (h, placeBits)), true)
        end
      val () = app add (List.tabulate (65536, fn i => i))
      val places = Array.foldl (fn (u, n) => if u then n + 1 else n) 0 used
    in
      (* A good hash uses about 63500. *)
      if places >= 60000 then Check.equal Int.toString ("hash", 0, 0)
      else Check.fail ("hash: similar positions get different places",
                       "65536 positions share " ^ Int.toString places ^ " places")
    end

  (* The same position, first 2 or 3 moves into a search and then after a
     different number of moves. Each search already has a slower or an equal
     win, so what is stored is only a limit on the score. *)
  fun runLimits () =
    let
      open TreeGame
      (* Won or lost in n moves, with no choices. The label keeps positions of
         different lines apart. *)
      fun line (_, 0) = Over
        | line (label, n) = At (label, [line (label, n - 1)])
      fun via (label, pos) = At (label, [pos])
      fun at2 (a, b) = At (99, [a, b])
      fun check (name, pos, depth, expected) =
        let val {score, move} = Trees.search (pos, depth)
        in
          Check.string ("limits in the table: " ^ name, expected,
                        scoreName score ^ ", move " ^ Int.toString (valOf move))
        end
      val won = line (50, 3)
      val lost = line (60, 4)
    in
      Trees.clear ();
      check ("at most, first", at2 (line (1, 4), via (2, won)), 7,
             "win in 5, move 0");
      check ("at most, later", at2 (line (3, 6), via (4, won)), 7,
             "win in 5, move 1");
      Trees.clear ();
      check ("at least, first", at2 (line (5, 6), via (6, via (7, lost))), 9,
             "win in 7, move 0");
      check ("at least, later", at2 (line (8, 6), lost), 7, "win in 5, move 1")
    end

  fun entryName NONE = "nothing"
    | entryName (SOME {depth, score, bound, best}) =
        String.concatWith " "
          [ "depth", Int.toString depth, "score", Int.toString score
          , case bound of Table.Exact => "exact" | Table.AtLeast => "at least"
                        | Table.AtMost => "at most"
          , "best", Int.toString best ]

  fun runTable () =
    let
      fun check (name, expected, actual) =
        Check.string ("table: " ^ name, entryName expected, entryName actual)
      val table = Table.create 4
      val a = {depth = 3, score = ~7, bound = Table.AtMost, best = 612}
      val b = {depth = 0, score = 999990, bound = Table.AtLeast, best = ~1}

      (* Hashes with the high and low bits all used, and an entry for each. *)
      fun hashOf i = (Word64.fromInt i + 0w1) * 0wx9E3779B97F4A7C15
      fun entryOf i = {depth = i mod 50, score = i, bound = Table.Exact,
                       best = 5000 - i}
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
      val {score, depth, ...} =
        Real.deepen (Board.start {cols = 4, rows = 4}, 208, stop)
    in
      Check.string ("winner of 4x4, in 3 million positions",
                    "loss in 14 at depth 14",
                    scoreName score ^ " at depth " ^ Int.toString depth)
    end

  fun run () =
    ( Check.group "hash" runHash
    ; Check.group "hash of each pawn" runPawns
    ; Check.group "hash of the home rows" runHomeRows
    ; Check.group "limits in the table" runLimits
    ; Check.group "table" runTable
    ; Check.group "with the table" runSearch
    ; Check.group "winner of 4x4" runSolved
    )
end
