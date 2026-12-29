(* puzzles.sml — N-Queens, Hanoi, 15-puzzle solvability, Lights Out, Peg Solitaire *)
structure Puzzles :> PUZZLES =
struct

  exception Invalid of string

  (* ------------------------------------------------------------------ *)
  (* N-Queens: backtracking                                               *)
  fun queensSolve n =
    let
      val () = if n < 0 then raise Invalid "queens: negative board size" else ()
      (* cols.(r) = column of queen in row r; -1 = not placed *)
      val cols = Array.array (n, ~1)
      fun safe row col =
        let fun check r =
              if r < 0 then true
              else let val c = Array.sub (cols, r)
                   in  c <> col andalso
                       abs (c - col) <> abs (r - row) andalso
                       check (r - 1)
                   end
        in check (row - 1) end
      val solutions = ref []
      fun solve row =
        if row = n
        then solutions := (Array.foldr (fn (c, acc) => c :: acc) [] cols) :: !solutions
        else
          List.app (fn col =>
            if safe row col then (
              Array.update (cols, row, col) ;
              solve (row + 1) ;
              Array.update (cols, row, ~1)
            ) else ()) (List.tabulate (n, fn i => i))
    in solve 0 ; !solutions end

  fun queensCount n = List.length (queensSolve n)

  fun queensOne n =
    let val ss = queensSolve n
    in  if null ss then NONE else SOME (hd ss) end

  (* ------------------------------------------------------------------ *)
  (* Tower of Hanoi: recursive                                            *)
  fun hanoi n =
    let
      val () = if n < 0 then raise Invalid "hanoi: negative disc count" else ()
      fun go 0 _ _ _ acc = acc
        | go k from aux toP acc =
            let val acc1 = go (k-1) from toP aux acc
                val acc2 = (from, toP) :: acc1
                val acc3 = go (k-1) aux from toP acc2
            in acc3 end
    in List.rev (go n 0 1 2 []) end

  (* ------------------------------------------------------------------ *)
  (* 15-puzzle solvability (n×n sliding puzzle, blank=0)                 *)
  fun isBoard n perm =
    let
      val len = List.length perm
      val seen = Array.array (len, false)
      fun fresh v =
        v >= 0 andalso v < len andalso not (Array.sub (seen, v))
        andalso (Array.update (seen, v, true) ; true)
    in
      (* len = n*n, written so that a large n cannot overflow *)
      n >= 1 andalso len mod n = 0 andalso len div n = n
      andalso List.all fresh perm
    end

  fun fifteenSolvable n perm =
    let
      val () = if isBoard n perm then ()
               else raise Invalid "fifteenSolvable: not a permutation of 0..n*n-1"
      val arr = Array.fromList perm
      val size = n * n
      (* Count inversions (ignoring blank) *)
      fun inversions () =
        let val cnt = ref 0
            val () = List.app (fn i =>
              let val vi = Array.sub (arr, i)
              in  if vi = 0 then ()
                  else List.app (fn j =>
                    let val vj = Array.sub (arr, j)
                    in  if vj <> 0 andalso vi > vj then cnt := !cnt + 1
                        else ()
                    end) (List.tabulate (size - i - 1, fn k => i + k + 1))
              end) (List.tabulate (size, fn i => i))
        in !cnt end
      val inv = inversions ()
      val blankRow = List.foldl (fn (i, acc) =>
                       if Array.sub (arr, i) = 0 then i div n else acc)
                       0 (List.tabulate (size, fn i => i))
      val blankFromBottom = n - 1 - blankRow
    in
      if n mod 2 = 1 then inv mod 2 = 0
      else (inv + blankFromBottom) mod 2 = 0
    end

  (* ------------------------------------------------------------------ *)
  (* Lights Out: GF(2) Gaussian elimination on 5×5 = 25 variables        *)
  fun lightsOutSolve lights =
    let
      val () = if List.length lights = 25 then ()
               else raise Invalid "lightsOutSolve: expected 25 lights"
      val n = 5
      val size = n * n   (* 25 *)
      (* Adjacency matrix A: A.(i).(j) = 1 if pressing j affects cell i *)
      fun adj i j =
        let val ri = i div n  val ci = i mod n
            val rj = j div n  val cj = j mod n
        in  i = j orelse
            (ri = rj andalso abs (ci - cj) = 1) orelse
            (ci = cj andalso abs (ri - rj) = 1)
        end
      (* Build augmented matrix [A | b] over GF(2) *)
      (* Row i: coefficients for equation i, augmented with b_i *)
      val mat = Array.tabulate (size, fn i =>
        Array.tabulate (size + 1, fn j =>
          if j < size then (if adj i j then 1 else 0)
          else (if List.nth (lights, i) then 1 else 0)))
      (* Gaussian elimination over GF(2) *)
      val pivotCols = Array.array (size, ~1)
      val pivotRow = ref 0
      val ok = ref true
      val () =
        List.app (fn col =>
          if !pivotRow >= size then ()
          else
            let
              (* Find pivot row *)
              fun findPivot r =
                if r >= size then ~1
                else if Array.sub (Array.sub (mat, r), col) = 1 then r
                else findPivot (r + 1)
              val pr = findPivot (!pivotRow)
            in
              if pr < 0 then ()  (* no pivot in this column *)
              else
                let
                  (* Swap rows pr and pivotRow *)
                  val tmp = Array.sub (mat, pr)
                  val () = Array.update (mat, pr, Array.sub (mat, !pivotRow))
                  val () = Array.update (mat, !pivotRow, tmp)
                  val () = Array.update (pivotCols, !pivotRow, col)
                  (* Eliminate other rows *)
                  val () = List.app (fn r =>
                    if r = !pivotRow then ()
                    else if Array.sub (Array.sub (mat, r), col) = 1 then
                      (* XOR row r with pivotRow *)
                      List.app (fn j =>
                        let val v = Word.xorb (Word.fromInt (Array.sub (Array.sub (mat, r), j)),
                                               Word.fromInt (Array.sub (Array.sub (mat, !pivotRow), j)))
                        in  Array.update (Array.sub (mat, r), j, Word.toInt v)
                        end) (List.tabulate (size + 1, fn j => j))
                    else ()) (List.tabulate (size, fn r => r))
                  val () = pivotRow := !pivotRow + 1
                in () end
            end) (List.tabulate (size, fn j => j))
      (* Check consistency: any row [0...0 | 1] ? *)
      val consistent =
        List.all (fn r =>
          let val row = Array.sub (mat, r)
          in  not (List.all (fn j => Array.sub (row, j) = 0)
                             (List.tabulate (size, fn j => j))
                   andalso Array.sub (row, size) = 1)
          end) (List.tabulate (size, fn r => r))
      (* Back-substitute: free variables = 0 *)
      val sol = Array.array (size, 0)
      val () = if consistent then
        List.app (fn r =>
          let val pc = Array.sub (pivotCols, r)
          in  if pc >= 0 then
                Array.update (sol, pc, Array.sub (Array.sub (mat, r), size))
              else ()
          end) (List.tabulate (size, fn r => r))
        else ()
    in
      if not consistent then NONE
      else SOME (List.tabulate (size, fn i => Array.sub (sol, i) = 1))
    end

  (* ------------------------------------------------------------------ *)
  (* Peg Solitaire (English cross board, 33 pegs, centre empty)          *)
  (*
     Board layout (indices 0..32):
     Rows 0-1 (cols 2-4):   0  1  2
                             3  4  5
     Rows 2-4 (cols 0-6):   6  7  8  9 10 11 12
                            13 14 15 16 17 18 19
                            20 21 22 23 24 25 26
     Rows 5-6 (cols 2-4):  27 28 29
                            30 31 32
  *)
  val PEG_HOLES = 33
  (* Jump triples: (from, over, to) *)
  val JUMPS = ref ([] : (int * int * int) list)
  val () =
    let
      (* Build coordinate array *)
      val coords = Array.array (PEG_HOLES, (0,0))
      val () = List.app (fn (i, r, c) => Array.update (coords, i, (r,c)))
        [(0,0,2),(1,0,3),(2,0,4),
         (3,1,2),(4,1,3),(5,1,4),
         (6,2,0),(7,2,1),(8,2,2),(9,2,3),(10,2,4),(11,2,5),(12,2,6),
         (13,3,0),(14,3,1),(15,3,2),(16,3,3),(17,3,4),(18,3,5),(19,3,6),
         (20,4,0),(21,4,1),(22,4,2),(23,4,3),(24,4,4),(25,4,5),(26,4,6),
         (27,5,2),(28,5,3),(29,5,4),
         (30,6,2),(31,6,3),(32,6,4)]
      val posOf = Array.tabulate (7, fn r =>
                    Array.tabulate (7, fn c => ~1))
      val () = List.app (fn (i,(r,c)) =>
        Array.update (Array.sub (posOf, r), c, i))
        (List.tabulate (PEG_HOLES, fn i => (i, Array.sub (coords, i))))
      val js = ref []
      val () = List.app (fn i =>
        let val (r,c) = Array.sub (coords, i)
            val dirs = [(0,1),(0,~1),(1,0),(~1,0)]
        in  List.app (fn (dr,dc) =>
              let val r2 = r+dr  val c2 = c+dc
                  val r3 = r+2*dr  val c3 = c+2*dc
              in  if r2 >= 0 andalso r2 < 7 andalso c2 >= 0 andalso c2 < 7 andalso
                     r3 >= 0 andalso r3 < 7 andalso c3 >= 0 andalso c3 < 7 then
                    let val mid = Array.sub (Array.sub (posOf, r2), c2)
                        val dst = Array.sub (Array.sub (posOf, r3), c3)
                    in  if mid >= 0 andalso dst >= 0
                        then js := (i, mid, dst) :: !js
                        else ()
                    end
                  else ()
              end) dirs
        end) (List.tabulate (PEG_HOLES, fn i => i))
      val () = JUMPS := !js
    in () end

  fun pegSolitaireSolve () =
    let
      (* Standard start: all pegs except centre (index 16 = hole 16 = pos (3,3)) *)
      val start = Array.tabulate (PEG_HOLES, fn i => i <> 16)
      fun countPegs b = Array.foldl (fn (v, acc) => if v then acc+1 else acc) 0 b
      fun legalJumps b =
        List.filter (fn (f, m, t) =>
          Array.sub (b, f) andalso Array.sub (b, m) andalso not (Array.sub (b, t)))
          (!JUMPS)
      fun applyJump b (f, m, t) =
        let val b2 = Array.tabulate (PEG_HOLES, fn i => Array.sub (b, i))
            val () = Array.update (b2, f, false)
            val () = Array.update (b2, m, false)
            val () = Array.update (b2, t, true)
        in b2 end
      (* DFS: solve if 1 peg remains *)
      fun dfs b history =
        let val cnt = countPegs b
        in  if cnt = 1 then SOME (List.rev history)
            else
              let val js = legalJumps b
              in  if null js then NONE
                  else
                    let fun tryAll [] = NONE
                          | tryAll ((j as (f,m,t))::rest) =
                              case dfs (applyJump b j) ((f,m,t)::history) of
                                SOME sol => SOME sol
                              | NONE => tryAll rest
                    in tryAll js end
              end
        end
    in dfs start [] end

end
