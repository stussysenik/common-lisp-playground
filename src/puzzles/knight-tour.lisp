;;;; ============================================================
;;;; knight-tour.lisp -- The Knight's Tour Puzzle
;;;; ============================================================
;;;;
;;;; WHAT YOU'LL LEARN (Lisp concepts):
;;;;   - make-array / aref : 2D arrays (grids) -- like a chessboard
;;;;   - recursion         : a function calling itself
;;;;   - backtracking      : "undo and try another path"
;;;;   - loop with collect : build lists from iteration
;;;;   - let*              : sequential local bindings
;;;;   - dotimes           : simple counted loop
;;;;   - block / return-from : early exit from a function
;;;;
;;;; WHAT YOU'LL LEARN (domain math / algorithms):
;;;;   - Knight moves in an L-shape: 2+1 squares
;;;;   - Visit every square exactly once (Hamiltonian path)
;;;;   - Warnsdorff's heuristic: move to the square with fewest exits
;;;;   - Backtracking: try, fail, undo, try next option
;;;;
;;;; Load this file:
;;;;   (load "src/puzzles/knight-tour.lisp")
;;;; Then try the expressions at the bottom!
;;;; ============================================================


;;; ------------------------------------------------------------------
;;; 0. THE KNIGHT'S MOVES
;;; ------------------------------------------------------------------
;;; A chess knight moves in an L-shape: 2 squares in one direction
;;; and 1 square perpendicular. From any position, there are up to
;;; 8 possible moves (fewer near the edges).

(defparameter *knight-offsets*
  '((-2 -1) (-2 1) (-1 -2) (-1 2) (1 -2) (1 2) (2 -1) (2 1))
  "The 8 possible L-shaped moves a knight can make.
Each entry is (row-offset col-offset).
For example, (-2 1) means 'go 2 rows up and 1 column right.'")


;;; ------------------------------------------------------------------
;;; 1. BUILDING BLOCKS
;;; ------------------------------------------------------------------

(defun make-board (size)
  "Create an empty SIZE x SIZE chessboard.

`make-array` creates a multi-dimensional array.
  (make-array '(8 8)) creates an 8x8 grid.
:initial-element 0 fills every cell with 0.

0 means 'unvisited'. We'll fill in move numbers (1, 2, 3...)
as the knight visits each square."
  (make-array (list size size) :initial-element 0))


(defun valid-position-p (row col size)
  "Check if (ROW, COL) is within the board boundaries.
Row and column must both be >= 0 and < SIZE.

The `-p` suffix means this is a predicate (returns T or NIL)."
  (and (>= row 0) (< row size)
       (>= col 0) (< col size)))


(defun unvisited-p (board row col)
  "Check if the square at (ROW, COL) hasn't been visited yet.

`aref` reads a value from an array:
  (aref board 3 5) reads row 3, column 5.
An unvisited square has value 0."
  (zerop (aref board row col)))


(defun valid-move-p (board row col size)
  "Check if moving to (ROW, COL) is both in-bounds AND unvisited.
A move is only valid if:
  1. The position is on the board
  2. The knight hasn't already been there"
  (and (valid-position-p row col size)
       (unvisited-p board row col)))


(defun knight-moves (row col)
  "Generate all 8 possible knight moves from (ROW, COL).

`mapcar` applies a function to every element of a list.
Here, it adds each offset to the current position.
This returns positions that might be off the board --
we filter those out later."
  (mapcar (lambda (offset)
            (list (+ row (first offset))
                  (+ col (second offset))))
          *knight-offsets*))


(defun valid-moves (board row col size)
  "Return only the VALID moves from (ROW, COL).

`remove-if-not` keeps only elements where the test is true.
It's the opposite of `remove-if` (which removes matches).
Think of it as 'filter' in Python/JavaScript."
  (remove-if-not (lambda (move)
                   (valid-move-p board (first move) (second move) size))
                 (knight-moves row col)))


;;; ------------------------------------------------------------------
;;; 2. WARNSDORFF'S HEURISTIC
;;; ------------------------------------------------------------------
;;; Warnsdorff's rule (1823): always move to the square that has
;;; the FEWEST onward moves. This greedy strategy works surprisingly
;;; well -- it solves most board sizes without any backtracking!
;;;
;;; The intuition: visit "corner" squares early (they have few exits)
;;; so you don't get trapped later.

(defun count-onward-moves (board row col size)
  "Count how many valid moves exist FROM position (ROW, COL).
This is the key to Warnsdorff's heuristic."
  (length (valid-moves board row col size)))


(defun sort-by-warnsdorff (board moves size)
  "Sort MOVES by Warnsdorff's heuristic: fewest onward moves first.

`sort` with :key extracts the comparison value from each element.
Here, the key is 'how many moves can you make from this square?'
We want the FEWEST first, so we use #'< (ascending order)."
  (sort (copy-list moves) #'<
        :key (lambda (move)
               (count-onward-moves board (first move) (second move) size))))


;;; ------------------------------------------------------------------
;;; 3. THE SOLVER
;;; ------------------------------------------------------------------

(defun solve-knight-tour (size &optional (start-row 0) (start-col 0))
  "Solve the Knight's Tour on a SIZE x SIZE board.

Uses Warnsdorff's heuristic with backtracking fallback.
Returns the completed board (or NIL if no solution found).

THE RECURSION EXPLAINED:
  solve-from(board, row, col, move-number):
    1. Place the knight at (row, col) with move-number
    2. If move-number = size*size, we're done! (base case)
    3. Get all valid next moves, sorted by Warnsdorff
    4. For each candidate move:
       a. Try it (recurse)
       b. If recursion succeeds, return the solution
       c. If it fails, UNDO the move (set square back to 0)
       d. Try the next candidate
    5. If all candidates fail, return NIL (backtrack)

This is BACKTRACKING: try, fail, undo, try next."
  (let ((board (make-board size))
        (total-squares (* size size)))

    ;; Local recursive function using `labels`
    ;; `labels` is like `defun` but creates a function that only
    ;; exists inside this let block. It can call itself (recurse).
    (labels ((solve-from (row col move-num)
               ;; Place the knight
               (setf (aref board row col) move-num)

               ;; Base case: all squares visited!
               (when (= move-num total-squares)
                 (return-from solve-from t))

               ;; Get moves sorted by Warnsdorff's heuristic
               (let ((next-moves (sort-by-warnsdorff
                                   board
                                   (valid-moves board row col size)
                                   size)))
                 ;; Try each move
                 (dolist (move next-moves)
                   (when (solve-from (first move) (second move) (1+ move-num))
                     ;; Success! Propagate it up.
                     (return-from solve-from t)))

                 ;; All moves failed -- BACKTRACK
                 ;; Undo this move by setting the square back to 0
                 (setf (aref board row col) 0)
                 nil)))

      ;; Start the recursion
      (if (solve-from start-row start-col 1)
          board
          nil))))


;;; ------------------------------------------------------------------
;;; 4. DISPLAY
;;; ------------------------------------------------------------------

(defun print-knight-board (board size)
  "Pretty-print the board with aligned move numbers.

Each cell shows which move number visited that square.
Square 1 is where the knight started; the highest number
is where it ended."
  (format t "~%")
  ;; Column headers
  (format t "    ")
  (dotimes (col size)
    (format t "~4d" col))
  (format t "~%    ")
  (dotimes (col size)
    (format t "----"))
  (format t "~%")
  ;; Board rows
  (dotimes (row size)
    (format t "~2d |" row)
    (dotimes (col size)
      (let ((val (aref board row col)))
        (if (zerop val)
            (format t "   .")
            (format t "~4d" val))))
    (format t "~%"))
  (values))


(defun print-path (board size)
  "Show the knight's path as a sequence of positions.

We collect all (move-number row col) triples, sort by move number,
and print them as algebraic notation (a1, b3, etc.)."
  (let ((moves '()))
    ;; Collect all moves
    (dotimes (row size)
      (dotimes (col size)
        (let ((val (aref board row col)))
          (when (> val 0)
            (push (list val row col) moves)))))
    ;; Sort by move number
    (setf moves (sort moves #'< :key #'first))
    ;; Print the path
    (format t "~%Knight's path (~d moves):~%  " (length moves))
    (loop for (num row col) in moves
          for i from 1
          do (format t "(~d,~d)" row col)
          when (< i (length moves))
          do (format t " -> ")
          ;; Line break every 8 moves for readability
          when (and (< i (length moves)) (zerop (mod i 8)))
          do (format t "~%  ")))
  (format t "~%")
  (values))


(defun knight-tour-demo (&optional (size 8) (start-row 0) (start-col 0))
  "Solve and display a Knight's Tour -- the main entry point.

  (knight-tour-demo)       ; 8x8 from (0,0)
  (knight-tour-demo 5)     ; 5x5 board
  (knight-tour-demo 8 3 3) ; start from center"
  (format t "~%=== Knight's Tour (~dx~d) ===~%" size size)
  (format t "  Starting at (~d, ~d)...~%" start-row start-col)
  (let ((board (solve-knight-tour size start-row start-col)))
    (if board
        (progn
          (format t "  SOLVED!~%")
          (print-knight-board board size)
          (print-path board size)
          board)
        (progn
          (format t "  No solution found from this starting position.~%")
          (format t "  Try a different start square!~%")
          nil))))


;;; ==================================================================
;;; 5. TRY THIS! -- paste into your REPL
;;; ==================================================================
;;;
;;; --- Solve the classic 8x8 board ---
;;;   (knight-tour-demo)
;;;
;;; --- Try a smaller board (faster) ---
;;;   (knight-tour-demo 5)
;;;   (knight-tour-demo 6)
;;;
;;; --- Start from different positions ---
;;;   (knight-tour-demo 8 3 3)  ; center-ish
;;;   (knight-tour-demo 8 0 0)  ; corner
;;;
;;; --- See what moves a knight has from a position ---
;;;   (knight-moves 3 3)
;;;   ; => all 8 L-shaped moves from (3,3)
;;;
;;; --- How many valid moves from each corner vs center? ---
;;;   (let ((board (make-board 8)))
;;;     (format t "Corner (0,0): ~d moves~%"
;;;             (length (valid-moves board 0 0 8)))
;;;     (format t "Edge (0,3):   ~d moves~%"
;;;             (length (valid-moves board 0 3 8)))
;;;     (format t "Center (3,3): ~d moves~%"
;;;             (length (valid-moves board 3 3 8))))
;;;
;;; --- Time it! ---
;;;   (time (solve-knight-tour 8))
;;;   ; `time` is built in -- it measures how long an expression takes


;;; ==================================================================
;;; 6. CHALLENGES
;;; ==================================================================
;;;
;;; Challenge 1: CLOSED TOUR
;;;   A "closed" knight's tour ends one knight-move away from the
;;;   start. Modify the solver to check if the last position can
;;;   reach the first. How much harder is this to find?
;;;
;;; Challenge 2: ANIMATION
;;;   Write (knight-tour-animated size) that prints the board after
;;;   EVERY move, showing the knight's progress step by step.
;;;   Use (sleep 0.1) to pause between frames.
;;;
;;; Challenge 3: COUNT SOLUTIONS
;;;   For a 5x5 board, how many different tours exist from (0,0)?
;;;   Modify the solver to count ALL solutions instead of stopping
;;;   at the first one. (Warning: this gets slow for larger boards!)
;;;
;;; Challenge 4: VISUALIZATION
;;;   Add a function that prints the board with the CURRENT position
;;;   highlighted and shows arrows for possible next moves.
;;;
;;; Challenge 5: LARGEST BOARD
;;;   What's the largest board you can solve? Time each size:
;;;   5x5, 6x6, 8x8, 10x10, 12x12. Plot the times. Is the growth
;;;   linear, polynomial, or exponential?
