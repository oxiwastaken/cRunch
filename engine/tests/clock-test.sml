(* The clock, and the commands that depend on it or on the table. *)
structure ClockTest =
struct
  fun isTrue (name, value) = Check.equal Bool.toString (name, true, value)

  fun since start = Time.toMilliseconds (Time.- (Time.now (), start))

  fun wait ms =
    let val start = Time.now ()
        fun loop () = if since start < ms then loop () else ()
    in loop () end

  (* How many calls until stop says true, at most limit. *)
  fun callsUntil (stop, limit) =
    let fun go n = if n >= limit orelse stop () then n else go (n + 1)
    in go 1 end

  fun runClock () =
    let
      (* A busy computer can only make this longer, so take the best of 3. *)
      fun timed _ =
        let
          val start = Time.now ()
          val stop = Clock.after 100
          fun loop () = if stop () then () else loop ()
        in loop (); since start end
      val times = map timed [1, 2, 3]
      val shortest = foldl LargeInt.min (hd times) times

      val early = Clock.after 1000
      val late = Clock.after 1
      val quiet = Clock.after 20
      val _ = quiet ()
    in
      isTrue ("clock: not over at once", not (early ()));
      isTrue ("clock: never early", List.all (fn t => t >= 99) times);
      isTrue ("clock: 100 ms took " ^ LargeInt.toString shortest, shortest < 150);
      wait 30;
      isTrue ("clock: the first call looks at the time", late ());
      isTrue ("clock: over within 1000 calls", callsUntil (quiet, 1002) <= 1000);
      isTrue ("clock: stays over",
              List.all (fn _ => quiet ()) (List.tabulate (3000, fn i => i)))
    end

  fun reply (pos, line) =
    case Protocol.respond (pos, line) of
      Protocol.Reply (_, SOME text) => text
    | _ => "nothing"

  (* Looking even one move less far ahead finds a different move. *)
  fun runDepth () =
    let
      val in3 = BoardTest.board ("e1 e4 h2", "b8 h3", Board.Black)
      val in5 = BoardTest.boardOf (6, 6) ("a2 d2", "a5 c4", Board.Black)
      fun check (go, pos, best) =
        (BreakthroughAlphaBeta.clear ();
         Check.string (go ^ " finds the win", "bestmove " ^ best, reply (pos, go)))
    in
      check ("go depth 3", in3, "h3g2");
      check ("go depth 5", in5, "c4d3");
      check ("go movetime 300", in3, "h3g2");
      check ("go movetime 300", in5, "c4d3")
    end

  (* A search that finds its positions in the table asks stop less often. *)
  fun runTable () =
    let
      fun calls () =
        let
          val n = ref 0
          fun stop () = (n := !n + 1; false)
        in
          BreakthroughAlphaBeta.deepen (Protocol.newGame, 5, stop); !n
        end
      val first = (BreakthroughAlphaBeta.clear (); calls ())
      val again = calls ()
      val moved = (reply (Protocol.newGame, "position start moves a2a3"); calls ())
      val fresh = (reply (Protocol.newGame, "newgame"); calls ())
      val _ = reply (Protocol.newGame, "newgame")
      val afterGo = (reply (Protocol.newGame, "go depth 5"); calls ())
    in
      isTrue ("a second search uses the table", again < first div 2);
      Check.equal Int.toString ("position keeps the table", again, moved);
      Check.equal Int.toString ("newgame empties the table", first, fresh);
      isTrue ("go depth fills the table", afterGo < first)
    end

  fun run () =
    ( Check.group "clock" runClock
    ; Check.group "go finds wins" runDepth
    ; Check.group "commands and the table" runTable
    )
end
