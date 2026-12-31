(* Moves and boards as text. A move is its two squares, such as a2a3. *)
signature NOTATION =
sig
  val moveName : Board.move -> string

  (* The move that a text describes, or NONE if it isn't two squares of an
     8x8 board. It says nothing about whether the move is legal. *)
  val parseMove : string -> Board.move option

  val sideName : Board.side -> string

  (* A picture of the board, with White at the bottom. *)
  val draw : Board.position -> string
end

structure Notation :> NOTATION =
struct
  open Board

  fun colName c = str (chr (ord #"a" + c))
  fun squareName n = colName (n mod 8) ^ Int.toString (n div 8 + 1)

  fun moveName {from, to} = squareName from ^ squareName to

  fun parseSquare (col, row) =
    if #"a" <= col andalso col <= #"h" andalso #"1" <= row andalso row <= #"8"
    then SOME ((ord row - ord #"1") * 8 + ord col - ord #"a")
    else NONE

  fun parseMove text =
    if size text <> 4 then NONE
    else
      case (parseSquare (String.sub (text, 0), String.sub (text, 1)),
            parseSquare (String.sub (text, 2), String.sub (text, 3))) of
        (SOME from, SOME to) => SOME {from = from, to = to}
      | _ => NONE

  fun sideName White = "White"
    | sideName Black = "Black"

  fun draw ({cols, rows, white, black, ...} : position) =
    let
      fun has (word, r, c) =
        Word64.andb (word, Word64.<< (0w1, Word.fromInt (r * 8 + c))) <> 0w0
      fun square r c =
        if has (white, r, c) then " W" else if has (black, r, c) then " B"
        else " ."
      fun row i =
        let val r = rows - 1 - i
        in Int.toString (r + 1) ^ concat (List.tabulate (cols, square r)) ^ "\n"
        end
    in
      concat (List.tabulate (rows, row))
      ^ " " ^ concat (List.tabulate (cols, fn c => " " ^ colName c)) ^ "\n"
    end
end
