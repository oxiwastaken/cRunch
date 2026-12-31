fun usage () =
  ( TextIO.output (TextIO.stdErr,
      "usage: crunch                      read commands from stdin\n\
      \       crunch play [white|black]   play against the engine\n")
  ; OS.Process.exit OS.Process.failure )

val () =
  case CommandLine.arguments () of
    [] => Protocol.run ()
  | ["play"] => Terminal.run Board.White
  | ["play", "white"] => Terminal.run Board.White
  | ["play", "black"] => Terminal.run Board.Black
  | _ => usage ()
