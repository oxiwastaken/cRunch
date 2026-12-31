structure BoardTest =
struct
  open Board

  (* Exact move counts from the start, for depths 1, 2, 3 and so on. A
     finished game has no moves, so it adds nothing at deeper levels. *)
  val perftCounts : ((int * int) * Int64.int list) list =
    [ ((8, 8), [22, 484, 11132, 256036, 6182818])
    , ((5, 5), [13, 156, 1924, 23084, 289828])
    , ((4, 5), [10, 90, 848, 7794, 75378])
    , ((3, 5), [7, 42, 276, 1776, 11860, 75966, 471314])
    , ((3, 4), [4, 20, 112, 500, 2422, 9526, 40172])
    , ((2, 4), [2, 6, 20, 50, 128, 220])
    , ((6, 5), [16, 240, 3666, 54448])
    , ((7, 6), [19, 361, 7167, 140751])
    ]

  fun perft (pos, 1) = Int64.fromInt (length (moves pos))
    | perft (pos, depth) =
        foldl (fn (move, sum) => sum + perft (play (pos, move), depth - 1))
          0 (moves pos)

  fun square name =
    (ord (String.sub (name, 1)) - ord #"1") * 8
    + ord (String.sub (name, 0)) - ord #"a"

  fun squareName n = str (chr (ord #"a" + n mod 8)) ^ Int.toString (n div 8 + 1)

  fun words s = String.tokens Char.isSpace s

  fun move text : move =
    {from = square (String.substring (text, 0, 2)),
     to = square (String.substring (text, 2, 2))}

  fun bits names =
    foldl (fn (name, set) =>
            Word64.orb (set, Word64.<< (0w1, Word.fromInt (square name))))
      0w0 (words names)

  fun boardOf (cols, rows) (white, black, turn) : position =
    {cols = cols, rows = rows, white = bits white, black = bits black,
     turn = turn}

  val board = boardOf (8, 8)

  fun insert (x : string, []) = [x]
    | insert (x, y :: ys) = if x <= y then x :: y :: ys else y :: insert (x, ys)

  fun moveNames pos =
    String.concatWith " "
      (foldl insert []
        (map (fn {from, to} => squareName from ^ squareName to) (moves pos)))

  fun sideName White = "White"
    | sideName Black = "Black"

  fun winnerName pos =
    case winner pos of SOME side => sideName side | NONE => "nobody"

  fun describe ({cols, rows, white, black, turn} : position) =
    Int.toString cols ^ "x" ^ Int.toString rows
    ^ " white " ^ Word64.toString white ^ " black " ^ Word64.toString black
    ^ " turn " ^ sideName turn

  (* Each check is its own group, so one exception hides nothing else. *)
  fun checkMoves (name, pos, expected) =
    Check.group name (fn () => Check.string (name, expected, moveNames pos))

  fun checkWinner (name, pos, expected) =
    Check.group name (fn () => Check.string (name, expected, winnerName pos))

  fun checkPlay (name, pos, text, expected) =
    Check.group name (fn () =>
      Check.string (name, describe expected, describe (play (pos, move text))))

  (* Plays the winning move, then expects a winner and no more moves. *)
  fun checkWin (name, pos, text, expected) =
    Check.group name (fn () =>
      let val after = play (pos, move text)
      in
        Check.string (name, expected, winnerName after);
        Check.string (name ^ ", no moves after", "", moveNames after)
      end)

  fun runPerft ((cols, rows), counts) =
    ignore (foldl (fn (expected, depth) =>
      let
        val name = "perft " ^ Int.toString cols ^ "x" ^ Int.toString rows
                   ^ " depth " ^ Int.toString depth
      in
        Check.group name (fn () =>
          Check.equal Int64.toString
            (name, expected, perft (start {cols = cols, rows = rows}, depth)));
        depth + 1
      end) 1 counts)

  (* The opening, built one named square at a time. *)
  fun checkStart (cols, rows) =
    let
      val name = "start " ^ Int.toString cols ^ "x" ^ Int.toString rows
      fun row r =
        String.concatWith " "
          (List.tabulate (cols, fn c => squareName ((r - 1) * 8 + c)))
    in
      Check.group name (fn () =>
        Check.string (name,
          describe (boardOf (cols, rows)
            (row 1 ^ " " ^ row 2, row (rows - 1) ^ " " ^ row rows, White)),
          describe (start {cols = cols, rows = rows})))
    end

  fun run () =
    ( Check.group "start 8x8" (fn () =>
        Check.string ("start 8x8",
          describe {cols = 8, rows = 8, white = 0wxFFFF,
                    black = Word64.<< (0wxFFFF, 0w48), turn = White},
          describe (start {cols = 8, rows = 8})))
    ; Check.group "start 3x5" (fn () =>
        Check.string ("start 3x5",
          describe (boardOf (3, 5) ("a1 b1 c1 a2 b2 c2", "a4 b4 c4 a5 b5 c5",
                                    White)),
          describe (start {cols = 3, rows = 5})))

    ; app checkStart
        (List.concat (List.tabulate (8, fn c =>
           List.tabulate (5, fn r => (c + 1, r + 4)))))

    ; checkMoves ("one white pawn", board ("d4", "a8", White),
                  "d4c5 d4d5 d4e5")
    ; checkMoves ("one black pawn", board ("a1", "d5", Black),
                  "d5c4 d5d4 d5e4")

    ; checkMoves ("white never captures straight ahead",
                  board ("d4", "c5 d5 e5", White), "d4c5 d4e5")
    ; checkMoves ("black never captures straight ahead",
                  board ("c4 d4 e4", "d5", Black), "d5c4 d5e4")

    ; checkMoves ("white blocked by its own pawns",
                  board ("d4 c5 d5 e5", "a8", White),
                  "c5b6 c5c6 c5d6 d5c6 d5d6 d5e6 e5d6 e5e6 e5f6")
    ; checkMoves ("black blocked by its own pawns",
                  board ("a1", "d5 c4 d4 e4", Black),
                  "c4b3 c4c3 c4d3 d4c3 d4d3 d4e3 e4d3 e4e3 e4f3")

    ; checkMoves ("white edge columns do not wrap",
                  board ("a4 h4", "d8", White), "a4a5 a4b5 h4g5 h4h5")
    ; checkMoves ("black edge columns do not wrap",
                  board ("d1", "a5 h5", Black), "a5a4 a5b4 h5g4 h5h4")
    ; checkMoves ("edge columns of a narrow board",
                  boardOf (3, 5) ("a2 c2", "b5", White),
                  "a2a3 a2b3 c2b3 c2c3")

    ; checkMoves ("a board with one column", boardOf (1, 5) ("a2", "a5", White),
                  "a2a3")

    ; checkPlay ("white captures", board ("d4", "a8 e5", White), "d4e5",
                 board ("e5", "a8", Black))
    ; checkPlay ("black captures", board ("a1 e4", "d5", Black), "d5e4",
                 board ("a1", "e4", White))

    (* A capture in each corner takes the pawn off and wins. *)
    ; app (fn (text, pos, after, side) =>
             ( checkPlay ("capture " ^ text, pos, text, after)
             ; checkWinner ("winner after " ^ text, after, side) ))
        [ ("b7a8", board ("b7", "a8 d5", White), board ("a8", "d5", Black),
           "White")
        , ("g7h8", board ("g7", "h8 d5", White), board ("h8", "d5", Black),
           "White")
        , ("b2a1", board ("a1 d4", "b2", Black), board ("d4", "a1", White),
           "Black")
        , ("g2h1", board ("h1 d4", "g2", Black), board ("d4", "h1", White),
           "Black") ]

    ; checkWin ("white reaches the home row", board ("d7", "a8", White),
                "d7d8", "White")
    ; checkWin ("black reaches the home row", board ("a1", "d2", Black),
                "d2d1", "Black")
    ; checkWin ("white reaches the home row of a small board",
                boardOf (3, 5) ("b4", "a5", White), "b4b5", "White")
    ; checkWin ("white captures every pawn", board ("d4", "e5", White),
                "d4e5", "White")
    ; checkWin ("black captures every pawn", board ("e4", "d5", Black),
                "d5e4", "Black")
    ; checkWinner ("one step from winning is not a win",
                   board ("d7", "e2", White), "nobody")

    ; app runPerft perftCounts
    )
end
