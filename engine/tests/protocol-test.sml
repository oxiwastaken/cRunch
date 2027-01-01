structure ProtocolTest =
struct
  (* The replies to some lines, one after another, joined by " | ". *)
  fun talk lines =
    let
      fun go (_, []) = []
        | go (pos, line :: rest) =
            case Protocol.respond (pos, line) of
              Protocol.Quit => ["(quit)"]
            | Protocol.Reply (pos, NONE) => go (pos, rest)
            | Protocol.Reply (pos, SOME text) => text :: go (pos, rest)
    in
      String.concatWith " | " (go (Protocol.newGame, lines))
    end

  fun check (name, lines, expected) =
    Check.group name (fn () => Check.string (name, expected, talk lines))

  fun checkError line =
    Check.group ("error for " ^ line) (fn () =>
      Check.equal Bool.toString
        ("error for " ^ line, true, String.isPrefix "error " (talk [line])))

  (* White runs a pawn to the last row while Black shuffles on the far side. *)
  val whiteWins =
    "position start moves a2a3 h7h6 a3a4 h6h5 a4a5 h5h4 a5a6 h4g3 a6b7 g7g6 b7a8"

  fun checkFirstMove go =
    Check.group go (fn () =>
      let
        val legal = map (fn move => "bestmove " ^ Notation.moveName move)
                      (Board.moves Protocol.newGame)
        val reply = talk [go]
      in
        Check.equal Bool.toString
          (go ^ " replies " ^ reply, true, List.exists (fn m => m = reply) legal)
      end)

  fun run () =
    ( check ("perft", ["perft 1", "perft 3"], "22 | 11132")
    ; check ("silent commands", ["newgame", "position start", "", "  \r\n"], "")
    ; check ("quit", ["quit", "perft 1"], "(quit)")
    ; check ("extra spaces and line ends", ["  perft \t 1 \r\n"], "22")
    ; check ("moves change the position",
             ["position start moves a2a3", "perft 1", "newgame", "perft 2"],
             "22 | 484")
    ; check ("an illegal move changes nothing",
             ["position start moves b2b3 b7b6 b3b4 b6b5", "perft 1",
              "position start moves a2a3 a7a4", "perft 1"],
             "24 | error illegal move: a7a4 | 24")
    ; check ("position start goes back to the first position",
             ["position start moves b2b3 b7b6 b3b4 b6b5", "position start",
              "perft 1"],
             "22")
    ; app (fn bad =>
             check ("the position survives " ^ bad,
                    ["position start moves b2b3 b7b6 b3b4 b6b5", bad ^ " 1",
                     "perft 1"],
                    talk [bad ^ " 1"] ^ " | 24"))
        ["hello", "position start moves a2", "go depth x", "newgame"]
    ; check ("quoted input is escaped", ["\000\255"],
             "error unknown command: '\\^@\\255'")
    ; check ("a blocked pawn cannot capture straight ahead",
             ["position start moves b2b3 b7b6 b3b4 b6b5 b4b5"],
             "error illegal move: b4b5")
    ; check ("no move once the game is over",
             [whiteWins, "go depth 1", "go movetime 100", "perft 1"],
             "error the game is over | error the game is over | 0")
    ; Check.group "go plays a winning move" (fn () =>
        Check.string ("go plays a winning move", "bestmove b7",
          String.substring
            (talk ["position start moves a2a3 h7h6 a3a4 h6h5 a4a5 h5h4 a5a6 h4g3 a6b7 g7g6",
                   "go depth 3"], 0, 11)))
    ; check ("no moves after the end", [whiteWins ^ " h8h7"],
             "error illegal move: h8h7")
    ; app checkFirstMove ["go movetime 100", "go depth 3"]
    ; app checkError
        [ "hello", "NEWGAME", "newgame now", "quit now", "position"
        , "position a2a3", "position start a2a3", "position start moves a2"
        , "position start moves a2a9", "position start moves i2i3"
        , "position start moves a2a3a4", "position start moves a7a6"
        , "go", "go fast", "go depth", "go depth x", "go depth 0"
        , "go depth -1", "go depth ~1", "go depth 5x", "go depth 1 2"
        , "go movetime", "go movetime x", "go movetime 0", "go movetime -1"
        , "go movetime 5x", "go movetime 99999999999999999999"
        , "perft", "perft 0", "perft two"
        , "\000\255" ]
    )
end
