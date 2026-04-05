;;;; ============================================================
;;;; eight-queens.lisp -- The Eight Queens Puzzle
;;;; ============================================================
;;;;
;;;; WHAT YOU'LL LEARN (Lisp concepts):
;;;;   - cons / car / cdr : the fundamental list operations
;;;;   - recursion        : building solutions one piece at a time
;;;;   - every / some     : test predicates across a list
;;;;   - remove-if        : filter out unwanted elements
;;;;   - null             : check for empty list (base case)
;;;;   - length           : list length (also useful for row tracking)
;;;;   - accumulator pattern : building up results recursively
;;;;
;;;; WHAT YOU'LL LEARN (domain math / algorithms):
;;;;   - Constraint satisfaction: rules that must ALL be true
;;;;   - Queen attacks: rows, columns, and diagonals
;;;;   - Diagonal check: |row1 - row2| = |col1 - col2|
;;;;   - Systematic search: try every possibility, prune failures
;;;;   - 8x8 has exactly 92 solutions (12 unique under symmetry)
;;;;
;;;; Load this file:
;;;;   (load "src/puzzles/eight-queens.lisp")
;;;; Then try the expressions at the bottom!
;;;; ============================================================


;;; ------------------------------------------------------------------
;;; 0. THE LIST FUNDAMENTALS: cons, car, cdr
;;; ------------------------------------------------------------------
;;; Lists in Lisp are built from PAIRS called "cons cells":
;;;
;;;   (cons 1 nil)        => (1)          -- a single-element list
;;;   (cons 1 (cons 2 nil)) => (1 2)     -- a two-element list
;;;   '(1 2 3)            => (1 2 3)     -- shorthand for nested cons
;;;
;;;   (car '(1 2 3))  => 1              -- the FIRST element
;;;   (cdr '(1 2 3))  => (2 3)          -- EVERYTHING AFTER the first
;;;
;;; `car` and `cdr` are weird names from the 1950s (they stood for
;;; "Contents of Address Register" and "Contents of Decrement Register"
;;; on the IBM 704). You can also use `first` and `rest`.
;;;
;;; We represent a queens solution as a list of column positions:
;;;   (0 4 7 5 2 6 1 3) means:
;;;     Row 0: queen at column 0
;;;     Row 1: queen at column 4
;;;     Row 2: queen at column 7
;;;     ...etc.


;;; ------------------------------------------------------------------
;;; 1. BUILDING BLOCKS -- attack detection
;;; ------------------------------------------------------------------

(defun attacks-p (row1 col1 row2 col2)
  "Do two queens at (ROW1,COL1) and (ROW2,COL2) attack each other?

Queens attack along:
  - Same row:     row1 = row2
  - Same column:  col1 = col2
  - Same diagonal: |row1-row2| = |col1-col2|

The diagonal check is the clever one. If two queens are
the same number of rows apart as columns apart, they're
on a diagonal. Think of it as: a diagonal has slope +1 or -1,
so the absolute differences must be equal."
  (or (= row1 row2)                              ; same row
      (= col1 col2)                              ; same column
      (= (abs (- row1 row2))                     ; same diagonal
         (abs (- col1 col2)))))


(defun safe-p (col placed-queens)
  "Is it safe to place a queen at column COL in the NEXT row?

PLACED-QUEENS is a list of column positions for queens already
placed (from row 0 onward). The new queen goes in the next row
(which is the length of the placed list).

We check the new queen against EVERY already-placed queen.

`loop for ... from ... downto` counts backwards.
`never` means 'return NIL as soon as any iteration is true'
-- it's the opposite of `always`."
  (let ((new-row (length placed-queens)))
    (loop for queen-col in placed-queens
          for queen-row from (1- new-row) downto 0
          ;; `never` = the condition must NEVER be true
          ;; If any existing queen attacks the new position, it's not safe
          never (attacks-p new-row col queen-row queen-col))))


;;; ------------------------------------------------------------------
;;; 2. THE SOLVER -- recursive backtracking
;;; ------------------------------------------------------------------

(defun solve-queens (n)
  "Find ALL solutions to the N-Queens problem.

Returns a list of solutions. Each solution is a list of N column
positions (one per row).

THE ALGORITHM:
  solve(placed-queens):
    if length(placed) = N: we found a solution! collect it.
    for each column 0 to N-1:
      if safe to place at this column:
        solve(placed + this column)    <- recurse with one more queen

This builds the solution one row at a time. For row 0, try every
column. For row 1, try every column that doesn't conflict. Etc.
Failed branches are automatically abandoned (backtracking)."
  (labels ((solve (placed)
             (if (= (length placed) n)
                 ;; Base case: all queens placed! Return this solution.
                 ;; We wrap it in a list because we're collecting solutions.
                 (list (reverse placed))
                 ;; Recursive case: try each column in the current row
                 (loop for col from 0 below n
                       ;; Only try safe positions
                       when (safe-p col placed)
                       ;; `nconc` is like `append` but more efficient
                       ;; (it modifies the list in place)
                       nconc (solve (cons col placed))))))
    (solve '())))


(defun solve-queens-first (n)
  "Find just the FIRST solution to N-Queens.
Much faster than finding all 92 solutions for 8x8."
  (labels ((solve (placed)
             (if (= (length placed) n)
                 (reverse placed)
                 (loop for col from 0 below n
                       when (safe-p col placed)
                       do (let ((result (solve (cons col placed))))
                            (when result
                              (return-from solve result)))))))
    (solve '())))


(defun count-solutions (n)
  "Count how many solutions exist for an NxN board.
  (count-solutions 8) => 92"
  (length (solve-queens n)))


;;; ------------------------------------------------------------------
;;; 3. DISPLAY
;;; ------------------------------------------------------------------

(defun print-queens-board (solution)
  "Print a chessboard with queens marked as Q and empty squares as .

SOLUTION is a list of column positions, one per row.

  (print-queens-board '(0 4 7 5 2 6 1 3))
  prints:
    Q . . . . . . .
    . . . . Q . . .
    . . . . . . . Q
    . . . . . Q . .
    . . Q . . . . .
    . . . . . . Q .
    . Q . . . . . .
    . . . Q . . . ."
  (let ((n (length solution)))
    (format t "~%")
    ;; Column numbers header
    (format t "    ")
    (dotimes (c n) (format t "~2d" c))
    (format t "~%    ")
    (dotimes (c n) (format t "--"))
    (format t "~%")
    ;; Each row
    (loop for col in solution
          for row from 0
          do (format t "~2d |" row)
             (dotimes (c n)
               (if (= c col)
                   (format t " Q")
                   (format t " .")))
             (format t "~%")))
  (values))


(defun verify-solution (solution)
  "Verify that a queens solution is actually valid.
Checks that no two queens attack each other.
Returns T if valid, NIL if not.

`dotimes` with two counters lets us check every PAIR of queens.
We use `return-from` to exit early if we find a conflict."
  (let ((n (length solution)))
    (dotimes (i n t)  ; the `t` is the default return value (= valid)
      (dotimes (j n)
        (when (and (> j i)  ; only check each pair once
                   (attacks-p i (nth i solution)
                              j (nth j solution)))
          (format t "  CONFLICT: queens at (~d,~d) and (~d,~d)~%"
                  i (nth i solution) j (nth j solution))
          (return-from verify-solution nil))))))


(defun print-all-solutions (n &optional (max-display 4))
  "Find and display solutions to N-Queens.
Shows the first MAX-DISPLAY solutions with boards."
  (format t "~%=== ~d-Queens Problem ===~%" n)
  (let ((solutions (solve-queens n)))
    (format t "  Found ~d total solutions.~%"  (length solutions))
    (format t "  Showing first ~d:~%" (min max-display (length solutions)))
    (loop for sol in solutions
          for i from 1 to max-display
          do (format t "~%  --- Solution #~d ---" i)
             (print-queens-board sol))
    solutions))


;;; ------------------------------------------------------------------
;;; 4. STATISTICS
;;; ------------------------------------------------------------------

(defun n-queens-stats (min-n max-n)
  "Show solution counts for different board sizes.

This is a great way to see how the problem scales:
  4x4:   2 solutions
  5x5:  10 solutions
  6x6:   4 solutions  (fewer than 5x5!)
  7x7:  40 solutions
  8x8:  92 solutions

The numbers don't grow smoothly -- combinatorics is wild."
  (format t "~%=== N-Queens Solution Counts ===~%~%")
  (format t "  ~4a  ~12a  ~a~%" "N" "SOLUTIONS" "TIME")
  (format t "  ~4a  ~12a  ~a~%" "---" "---------" "----")
  (loop for n from min-n to max-n
        do (let* ((start-time (get-internal-real-time))
                  (count (count-solutions n))
                  (elapsed (/ (- (get-internal-real-time) start-time)
                              (float internal-time-units-per-second))))
             (format t "  ~4d  ~12d  ~,3fs~%" n count elapsed)))
  (values))


;;; ==================================================================
;;; 5. TRY THIS! -- paste into your REPL
;;; ==================================================================
;;;
;;; --- Check if two queens attack each other ---
;;;   (attacks-p 0 0 1 1)  ; => T (same diagonal)
;;;   (attacks-p 0 0 2 1)  ; => NIL (safe -- knight's move away)
;;;   (attacks-p 0 0 0 5)  ; => T (same row)
;;;
;;; --- Find the first 8-queens solution ---
;;;   (solve-queens-first 8)
;;;   ; => (0 4 7 5 2 6 1 3) or similar
;;;
;;; --- Display it ---
;;;   (print-queens-board (solve-queens-first 8))
;;;
;;; --- Verify it's correct ---
;;;   (verify-solution (solve-queens-first 8))
;;;   ; => T
;;;
;;; --- See all solutions for a small board ---
;;;   (print-all-solutions 5)
;;;
;;; --- Solution counts (shows exponential growth) ---
;;;   (n-queens-stats 4 10)
;;;
;;; --- Count all 8x8 solutions ---
;;;   (count-solutions 8)
;;;   ; => 92
;;;
;;; --- Try to break it with a bad solution ---
;;;   (verify-solution '(0 1 2 3 4 5 6 7))
;;;   ; => NIL (queens on the same diagonal)
;;;
;;; --- cons / car / cdr practice ---
;;;   (cons 'queen '(0 4 7))     ; => (QUEEN 0 4 7)
;;;   (car '(0 4 7 5 2 6 1 3))   ; => 0  (first element)
;;;   (cdr '(0 4 7 5 2 6 1 3))   ; => (4 7 5 2 6 1 3)  (the rest)


;;; ==================================================================
;;; 6. CHALLENGES
;;; ==================================================================
;;;
;;; Challenge 1: N-ROOKS
;;;   Rooks only attack along rows and columns (no diagonals).
;;;   Write (solve-rooks n) -- it's simpler than queens!
;;;   How many solutions does an 8x8 rooks problem have?
;;;
;;; Challenge 2: UNIQUE SOLUTIONS
;;;   Many of the 92 eight-queens solutions are rotations or
;;;   reflections of each other. Write functions to rotate and
;;;   reflect a solution, then filter to only unique ones.
;;;   You should get 12 fundamentally different solutions.
;;;
;;; Challenge 3: THREATEN COUNT
;;;   Write (threat-map n solution) that prints a board showing
;;;   how many queens threaten each empty square. Squares under
;;;   heavy attack show high numbers; safe squares show 0.
;;;
;;; Challenge 4: INTERACTIVE PLACEMENT
;;;   Write (place-queens-interactive n) where the user manually
;;;   places queens one at a time. After each placement, show
;;;   which squares are still safe. See if you can solve it!
;;;
;;; Challenge 5: SUPER QUEENS
;;;   A "super queen" also moves like a knight. Write the solver
;;;   for N super queens. How many solutions exist for 8x8?
;;;   (Hint: far fewer than 92!)
