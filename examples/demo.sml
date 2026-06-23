(* examples/demo.sml — sml-puzzles *)
val () =
  let
    val () = print "=== N-Queens ===\n"
    val counts = List.map Puzzles.queensCount (List.tabulate (8, fn i => i+1))
    val () = print ("Counts n=1..8: " ^
      String.concatWith "," (List.map Int.toString counts) ^ "\n")
    val () = (case Puzzles.queensOne 6 of
                NONE => print "no solution for 6\n"
              | SOME qs => print ("One solution for 6: [" ^
                  String.concatWith "," (List.map Int.toString qs) ^ "]\n"))

    val () = print "\n=== Tower of Hanoi (3 discs) ===\n"
    val moves = Puzzles.hanoi 3
    val () = print (Int.toString (List.length moves) ^ " moves:\n")
    val () = List.app (fn (f,t) =>
      print ("  peg " ^ Int.toString f ^ " -> peg " ^ Int.toString t ^ "\n")) moves

    val () = print "\n=== 15-puzzle solvability ===\n"
    val solved = List.tabulate (15, fn i => i+1) @ [0]
    val () = print ("Solved state: " ^ (if Puzzles.fifteenSolvable 4 solved then "solvable" else "not") ^ "\n")

    val () = print "\n=== Lights Out (press pattern for all-on 5x5) ===\n"
    val allOn = List.tabulate (25, fn _ => true)
    val () = (case Puzzles.lightsOutSolve allOn of
                NONE => print "unsolvable\n"
              | SOME sol =>
                  let val pressed = List.length (List.filter (fn b => b) sol)
                  in  print ("Solution: press " ^ Int.toString pressed ^ " buttons\n")
                  end)
  in () end
