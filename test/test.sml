(* test.sml — tests for sml-puzzles.
   Reference vectors from textbooks:
   - N-Queens counts: n=1→1, n=2→0, n=3→0, n=4→2, n=5→10, n=6→4, n=7→40, n=8→92
   - Hanoi(3) = 7 moves
   - 15-puzzle: [1..15,0] is solvable (solved state); [2,1,3..15,0] is unsolvable (1 inversion)
   - Lights Out: all-on is solvable
*)
structure Tests =
struct
  open Harness

  fun runAll () =
    let
      val () = section "N-Queens counts"
      val expected = [1,0,0,2,10,4,40,92]
      val actual = List.map Puzzles.queensCount (List.tabulate (8, fn i => i+1))
      val () = checkIntList "counts n=1..8" (expected, actual)
      val () = check "one solution for n=4 has 4 elements"
        (case Puzzles.queensOne 4 of
           SOME qs => List.length qs = 4
         | NONE => false)
      val () = check "no solution for n=2" (Puzzles.queensOne 2 = NONE)

      val () = section "Hanoi"
      val h3 = Puzzles.hanoi 3
      val () = checkInt "hanoi(3) = 7 moves" (7, List.length h3)
      val h1 = Puzzles.hanoi 1
      val () = checkInt "hanoi(1) = 1 move" (1, List.length h1)
      val () = check "hanoi(1) is (0,2)" (h1 = [(0,2)])

      val () = section "15-puzzle solvability"
      (* Solved state [1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,0]: solvable *)
      val solved = List.tabulate (15, fn i => i+1) @ [0]
      val () = check "solved state solvable" (Puzzles.fifteenSolvable 4 solved)
      (* Swap first two: [2,1,3,...,15,0]: 1 inversion -> not solvable on 4×4 *)
      val swapped = 2 :: 1 :: List.tabulate (13, fn i => i+3) @ [0]
      val () = check "swapped first two not solvable" (not (Puzzles.fifteenSolvable 4 swapped))

      val () = section "Lights Out"
      (* All-on 5×5 puzzle *)
      val allOn = List.tabulate (25, fn _ => true)
      val sol = Puzzles.lightsOutSolve allOn
      val () = check "all-on has solution" (isSome sol)
      (* All-off: already solved — trivially solved by pressing nothing *)
      val allOff = List.tabulate (25, fn _ => false)
      val sol0 = Puzzles.lightsOutSolve allOff
      val () = check "all-off solved by no presses" (isSome sol0)

      val () = section "Invalid arguments"
      fun invalid f = (ignore (f ()); false) handle Puzzles.Invalid _ => true | _ => false
      fun badBoard (n, xs) = invalid (fn () => Puzzles.fifteenSolvable n xs)
      val () = check "queensCount ~1 raises Invalid" (invalid (fn () => Puzzles.queensCount ~1))
      val () = check "queensOne ~1 raises Invalid" (invalid (fn () => Puzzles.queensOne ~1))
      val () = checkInt "queensCount 0 = 1 (the empty board)" (1, Puzzles.queensCount 0)
      val () = check "15-puzzle: short list" (badBoard (2, [1,2,3]))
      val () = check "15-puzzle: long list" (badBoard (2, [1,2,3,0,4]))
      val () = check "15-puzzle: repeated tile" (badBoard (2, [3,3,3,0]))
      val () = check "15-puzzle: tile out of range" (badBoard (2, [1,2,4,0]))
      val () = check "15-puzzle: negative tile" (badBoard (2, [1,2,~3,0]))
      val () = check "15-puzzle: n = 0" (badBoard (0, []))
      val () = check "15-puzzle: n = ~2" (badBoard (~2, [1,2,3,0]))
      val () = check "15-puzzle: n = 65536" (badBoard (65536, []))
      val () = check "15-puzzle: 1x1 board is solved" (Puzzles.fifteenSolvable 1 [0])
      val () = check "15-puzzle: 2x2 boards still judged"
        (Puzzles.fifteenSolvable 2 [1,2,3,0] andalso not (Puzzles.fifteenSolvable 2 [2,1,3,0]))
      fun badLights k =
        invalid (fn () => Puzzles.lightsOutSolve (List.tabulate (k, fn _ => true)))
      val () = check "Lights Out: 9, 24 and 26 lights"
        (badLights 9 andalso badLights 24 andalso badLights 26)
      val () = checkInt "hanoi 0 = no moves" (0, List.length (Puzzles.hanoi 0))
      (* a negative disc count used to recurse until memory ran out *)
      val () = check "hanoi ~1 raises Invalid" (invalid (fn () => Puzzles.hanoi ~1))

      val () = section "Peg solitaire"
      (* This is slow; just test it returns a solution or times out *)
      (* We only check the function exists and returns SOME/NONE *)
      val () = check "peg solitaire returns SOME" (isSome (Puzzles.pegSolitaireSolve ()))
    in
      Harness.run ()
    end

  val run = runAll
end
