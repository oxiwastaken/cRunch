(* A table of positions that have already been searched, found again by their
   hash. It has a fixed size, so new entries push out old ones. *)
signature TABLE =
sig
  (* What an entry knows about the real score: it is exactly the entry's
     score, at least that, or at most that. *)
  datatype bound = Exact | AtLeast | AtMost

  (* depth is how many moves ahead the position was searched. best is the
     number of the best move found, or ~1 if there is none to remember. *)
  type entry = {depth : int, score : int, bound : bound, best : int}

  type table

  (* An empty table with room for 2^bits entries. *)
  val create : int -> table

  (* The entry stored for this hash, or NONE. *)
  val find : table * Word64.word -> entry option

  val store : table * Word64.word * entry -> unit

  (* Empties the table. *)
  val clear : table -> unit
end

structure Table :> TABLE =
struct
  datatype bound = Exact | AtLeast | AtMost
  type entry = {depth : int, score : int, bound : bound, best : int}

  (* An entry is spread over five arrays, at the same index in each. Arrays
     of plain numbers are quick to read, and the garbage collector does not
     have to look inside them. One array of records would make it stop the
     search for too long.
     hashes holds the whole hash, to tell apart positions that share an index *)
  type table =
    { hashes : Word64.word array, depths : int array
    , scores : int array, bounds : bound array
    , bests : int array
    }

  (* create bits
     REQUIRES: 0 <= bits <= 24
     ENSURES: returns a table with 2^bits places, where find gives NONE for
     every hash, 0 included *)
  fun create (bits : int) : table =
    let
      val size = Word.toInt (Word.<< (0w1, Word.fromInt bits))
    in
      {
        hashes = Array.array (size, 0w0 : Word64.word),
        (* ~1 marks an empty place, since a real depth is never below 0 *)
        depths = Array.array (size, ~1 : int),
        scores = Array.array (size, 0 : int),
        bounds = Array.array (size, Exact : bound),
        bests = Array.array (size, ~1 : int)
      }
    end

  (* the index of the place for hash, from its lowest bits *)
  fun hashToPlace (hashes : Word64.word array, hash : Word64.word) =
    Word64.toInt (Word64.andb (Word64.fromInt (Array.length hashes - 1), hash))

  (* find (table, hash)
     ENSURES: returns
       - SOME of the entry last stored for hash, if it is still there
       - NONE if nothing was stored for hash, or if an entry for another hash
         has taken its place *)
  fun find ({hashes, depths, scores, bounds, bests} : table, hash : Word64.word)
      : entry option =
    let
      val i : int = hashToPlace (hashes, hash)
    in
      if (Array.sub (hashes, i) = hash andalso Array.sub (depths, i) <> ~1)
      then SOME {depth = Array.sub (depths, i), score = Array.sub (scores, i),
                 bound = Array.sub (bounds, i),
                 best = Array.sub (bests, i)}
      else NONE
    end

  (* store (table, hash, entry)
     REQUIRES: #depth entry >= 0
     ENSURES: find (table, hash) is now SOME entry. The place for it is chosen
     by hash alone, and whatever was there is replaced *)
  fun store ({hashes, depths, scores, bounds, bests} : table, hash : Word64.word,
             {depth, score, bound, best} : entry) : unit =
    let
      val i : int = hashToPlace (hashes, hash)
    in
      Array.update (hashes, i, hash);
      Array.update (depths, i, depth);
      Array.update (scores, i, score);
      Array.update (bounds, i, bound);
      Array.update (bests, i, best)
    end

  (* clear table
     ENSURES: find gives NONE for every hash again *)
  fun clear ({hashes, depths, scores, bounds, bests} : table) : unit =
    Array.modify (fn _ => ~1) depths
end
