(* puzzles.sig — classic single-player combinatorial puzzles *)
signature PUZZLES =
sig
  (* Raised on arguments that describe no board: a negative size, or a list
     that does not have the documented shape. *)
  exception Invalid of string

  (* ---- N-Queens (n >= 0) ---- *)
  (* Count all distinct solutions for n queens on an n×n board *)
  val queensCount : int -> int
  (* One solution: list of column indices (row 0..n-1 -> column) *)
  val queensOne   : int -> int list option

  (* ---- Tower of Hanoi ---- *)
  (* Return the sequence of moves (from, to) for n >= 0 discs, 3 pegs *)
  val hanoi       : int -> (int * int) list

  (* ---- 15-puzzle (sliding puzzle) ---- *)
  (* A permutation is solvable on an n×n board iff
     inversions + (blank_row_from_bottom * (n+1)) is even.
     Blank is represented by 0.  n >= 1, and the list must be a permutation
     of 0..n*n-1. *)
  val fifteenSolvable : int -> int list -> bool

  (* ---- Lights Out ---- *)
  (* Solve a 5×5 Lights-Out puzzle via GF(2) Gaussian elimination.
     Input: list of 25 booleans (true=on).  Output: list of 25 booleans
     (true=press that button) or NONE if unsolvable. *)
  val lightsOutSolve : bool list -> bool list option

  (* ---- Peg Solitaire ---- *)
  (* English (cross-shaped) board: 33 pegs, standard layout.
     A peg at position i can jump over an adjacent peg j to land at k
     (j must be occupied, k must be empty).
     Solve from the standard start (centre empty) by DFS. *)
  val pegSolitaireSolve : unit -> (int * int * int) list option
end
