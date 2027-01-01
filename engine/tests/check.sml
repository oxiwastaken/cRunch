(* Minimal test harness. Failures are reported and counted, not raised,
   so one run shows all of them. *)
structure Check =
struct
  val passed = ref 0
  val failed = ref 0

  fun fail (name, why) =
    ( failed := !failed + 1
    ; print ("FAIL " ^ name ^ ": " ^ why ^ "\n")
    ; TextIO.flushOut TextIO.stdOut )

  fun equal toString (name, expected, actual) =
    if expected = actual then passed := !passed + 1
    else fail (name, "expected " ^ toString expected
                     ^ ", got " ^ toString actual)

  val string = equal (fn s => "\"" ^ String.toString s ^ "\"")

  (* Runs a group of tests, turning a stray exception into a failure. *)
  fun group name f =
    f () handle e => fail (name, "raised " ^ exnMessage e)

  fun finish () =
    ( print ("engine: " ^ Int.toString (!passed) ^ " passed, "
             ^ Int.toString (!failed) ^ " failed\n")
    ; OS.Process.exit (if !failed = 0 andalso !passed > 0
                       then OS.Process.success else OS.Process.failure)
    )
end
