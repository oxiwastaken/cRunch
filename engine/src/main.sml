fun usage () =
  ( TextIO.output (TextIO.stdErr,
      "usage: crunch                        read commands from stdin\n\
      \       crunch play [side] [depth]    play against the engine\n\
      \side is white or black: yours, white by default. depth is how many\n\
      \moves the engine looks ahead, 1 to 9: 5 by default, and slow above 6.\n")
  ; OS.Process.exit OS.Process.failure )

fun play (side, depth) =
  case (side, explode depth) of
    ("white", [d]) => playAt (Board.White, d)
  | ("black", [d]) => playAt (Board.Black, d)
  | _ => usage ()
and playAt (side, d) =
  if #"1" <= d andalso d <= #"9"
  then Terminal.run (side, ord d - ord #"0")
  else usage ()

val () =
  case CommandLine.arguments () of
    [] => Protocol.run ()
  | ["play"] => play ("white", "5")
  | ["play", side] => play (side, "5")
  | ["play", side, depth] => play (side, depth)
  | _ => usage ()
