(* Tells a search when its time is up. *)
structure Clock :
sig
  (* after ms starts a clock. The function it returns says false until ms
     milliseconds have passed, and true from then on. It is cheap enough to
     call at every position, because it only looks at the real time once in
     every 1000 calls. *)
  val after : int -> (unit -> bool)
end =
struct
  fun after ms =
    let
      val finish = Time.+ (Time.now (), Time.fromMilliseconds (Int.toLarge ms))
      val calls = ref 0
      val over = ref false
    in
      fn () =>
        ( if !calls > 0 then calls := !calls - 1
          else ( calls := 999
               ; if Time.>= (Time.now (), finish) then over := true else () )
        ; !over )
    end
end
