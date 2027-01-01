(* What the search needs to know about a game. Two sides take turns, and
   there are no draws. *)
signature GAME =
sig
  type position
  type move

  (* Every legal move, in any order. Empty once the game is over. *)
  val moves : position -> move list

  (* The position after a legal move, with the other side to move. *)
  val play : position * move -> position

  (* What a move does at once: win the game, capture without winning, or
     neither. *)
  datatype kind = Win | Capture | Quiet

  (* What a legal move does. *)
  val kind : position * move -> kind

  (* A number for a move, 0 or more, so that moves can be kept in arrays. Two
     different moves in the same position never have the same one. *)
  val moveNumber : move -> int

  (* True once the game is over. The side to move has then lost. *)
  val finished : position -> bool

  (* How good a position looks for the side to move, without looking ahead:
     above 0 is good for it, below 0 is bad. Only for unfinished positions. *)
  val evaluate : position -> int

  (* A number that stands for the position. Equal positions have the same one,
     and two different positions almost never do. *)
  val hash : position -> Word64.word
end
