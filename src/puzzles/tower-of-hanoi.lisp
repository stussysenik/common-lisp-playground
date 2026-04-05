;;;; ============================================================
;;;; tower-of-hanoi.lisp -- Tower of Hanoi
;;;; ============================================================
;;;;
;;;; WHAT YOU'LL LEARN (Lisp concepts):
;;;;   - Pure recursion   : THE recursive thinking module
;;;;   - format           : ~A, ~D, ~%, ~V for dynamic formatting
;;;;   - labels           : local recursive helper functions
;;;;   - incf             : increment a variable in place
;;;;   - defvar           : global state for move counting
;;;;   - time             : benchmark how long code takes
;;;;   - assert           : check invariants (catch bugs early)
;;;;   - list operations  : push, pop, reverse, length
;;;;
;;;; WHAT YOU'LL LEARN (domain math / algorithms):
;;;;   - Minimum moves = 2^n - 1 (exponential growth!)
;;;;   - The recursive insight: move N = move N-1, move 1, move N-1
;;;;   - Why this proves there's no faster solution
;;;;   - Exponential growth: 64 disks = 18 quintillion moves
;;;;
;;;; Load this file:
;;;;   (load "src/puzzles/tower-of-hanoi.lisp")
;;;; Then try the expressions at the bottom!
;;;; ============================================================


;;; ------------------------------------------------------------------
;;; 0. THE PUZZLE
;;; ------------------------------------------------------------------
;;; Three pegs (A, B, C) hold a stack of disks of decreasing size.
;;; All disks start on peg A. Goal: move them all to peg C.
;;;
;;; Rules:
;;;   1. Only move one disk at a time (the top disk of a peg)
;;;   2. Never place a larger disk on top of a smaller one
;;;
;;; The beautiful insight: to move N disks from A to C:
;;;   1. Move the top N-1 disks from A to B (using C as helper)
;;;   2. Move the bottom disk from A to C
;;;   3. Move the N-1 disks from B to C (using A as helper)
;;;
;;; This is recursion in its purest form: the problem IS its own
;;; subproblem, just smaller.


;;; ------------------------------------------------------------------
;;; 1. THE CLASSIC RECURSIVE SOLUTION
;;; ------------------------------------------------------------------

(defun hanoi (n source target auxiliary)
  "Solve Tower of Hanoi: move N disks from SOURCE to TARGET.

N         : number of disks
SOURCE    : peg to move from (e.g., 'A')
TARGET    : peg to move to (e.g., 'C')
AUXILIARY : helper peg (e.g., 'B')

THE RECURSION:
  To move 3 disks from A to C:
    Move 2 disks from A to B (using C)     <- recursive call
      Move 1 disk from A to C (using B)    <- recursive call
        Move disk A -> C                   <- base case!
      Move disk A -> B                     <- base case!
      Move 1 disk from C to B (using A)   <- recursive call
        Move disk C -> B                   <- base case!
    Move disk A -> C                       <- the BIG disk
    Move 2 disks from B to C (using A)     <- recursive call
      ... (same pattern, reversed)

Each call handles a SMALLER problem until n=1 (base case)."
  ;; Base case: with 1 disk, just move it directly
  (when (> n 0)
    (when (> n 1)
      ;; Step 1: Move top n-1 disks to auxiliary peg
      (hanoi (1- n) source auxiliary target))
    ;; Step 2: Move the bottom disk to target
    (format t "  Move disk ~d: ~a -> ~a~%" n source target)
    (when (> n 1)
      ;; Step 3: Move n-1 disks from auxiliary to target
      (hanoi (1- n) auxiliary target source))))


;;; ------------------------------------------------------------------
;;; 2. COUNTING MOVES
;;; ------------------------------------------------------------------

(defun hanoi-count (n)
  "Count how many moves are needed for N disks.

Mathematical answer: 2^n - 1
But let's PROVE it by counting recursively!

This shows exponential growth:
  1 disk:  1 move
  2 disks: 3 moves
  3 disks: 7 moves
  4 disks: 15 moves
  5 disks: 31 moves
  10 disks: 1023 moves
  20 disks: 1,048,575 moves
  64 disks: 18,446,744,073,709,551,615 moves

At 1 move per second, 64 disks takes ~585 BILLION years."
  (if (<= n 0)
      0
      ;; Count = moves-for-top-part + 1 + moves-for-top-part
      ;; Which is: 2 * hanoi-count(n-1) + 1
      (+ (* 2 (hanoi-count (1- n))) 1)))


(defun hanoi-collect (n source target auxiliary)
  "Return the moves as a list instead of printing them.

Each move is a list of (disk-number from-peg to-peg).
This is useful for analysis, verification, or animation."
  (if (<= n 0)
      '()
      (append
        ;; Moves to get n-1 disks to auxiliary
        (hanoi-collect (1- n) source auxiliary target)
        ;; The move of the big disk
        (list (list n source target))
        ;; Moves to get n-1 disks from auxiliary to target
        (hanoi-collect (1- n) auxiliary target source))))


;;; ------------------------------------------------------------------
;;; 3. VISUAL DISPLAY -- ASCII art towers
;;; ------------------------------------------------------------------

(defun make-pegs (n)
  "Create the initial peg state: all disks on peg A.

We represent each peg as a list of disk sizes.
Disk 1 is the smallest, disk N is the largest.
The first element of each list is the TOP disk.

  (make-pegs 3) => ((1 2 3) NIL NIL)
  Peg A has disks 1,2,3 (1 on top). Pegs B and C are empty."
  (list (loop for i from 1 to n collect i) ; Peg A: all disks
        '()                                 ; Peg B: empty
        '()))                               ; Peg C: empty


(defun draw-disk (disk-size max-size)
  "Draw one disk as an ASCII art string.

   |       <- the pole (no disk here)
  =|=      <- disk size 1
 ==|==     <- disk size 2
===|===    <- disk size 3"
  (if (null disk-size)
      ;; Empty pole
      (let ((padding (make-string max-size :initial-element #\Space)))
        (format nil "~a|~a" padding padding))
      ;; Disk: == characters proportional to size
      (let ((disk-str (make-string disk-size :initial-element #\=))
            (padding (make-string (- max-size disk-size) :initial-element #\Space)))
        (format nil "~a~a|~a~a" padding disk-str disk-str padding))))


(defun draw-pegs (pegs n)
  "Draw the current state of all three pegs.

We draw from top to bottom. Each peg's list is padded with
NILs at the top (for rows above the top disk), then we draw
each row across all three pegs."
  (let ((peg-a (first pegs))
        (peg-b (second pegs))
        (peg-c (third pegs)))
    ;; Pad each peg to N rows (NIL = empty row)
    (let ((a-padded (append (make-list (- n (length peg-a))) peg-a))
          (b-padded (append (make-list (- n (length peg-b))) peg-b))
          (c-padded (append (make-list (- n (length peg-c))) peg-c)))
      ;; Draw each row
      (dotimes (row n)
        (format t "  ~a  ~a  ~a~%"
                (draw-disk (nth row a-padded) n)
                (draw-disk (nth row b-padded) n)
                (draw-disk (nth row c-padded) n)))
      ;; Draw the base
      (let ((base (make-string (1+ (* 2 n)) :initial-element #\-)))
        (format t "  ~a  ~a  ~a~%" base base base))
      ;; Peg labels
      (let ((label-pad (make-string n :initial-element #\Space)))
        (format t "  ~a~a  ~a~a  ~a~a~%"
                label-pad "A" label-pad "B" label-pad "C")))))


(defun move-disk (pegs from-peg to-peg)
  "Move the top disk from FROM-PEG to TO-PEG.

Pegs are numbered 0=A, 1=B, 2=C.
`pop` removes and returns the first element of a list.
`push` adds an element to the front of a list."
  (let ((disk (pop (nth from-peg pegs))))
    (push disk (nth to-peg pegs)))
  pegs)


(defun peg-index (peg-name)
  "Convert peg name (A, B, C) to index (0, 1, 2)."
  (case peg-name
    (A 0) (B 1) (C 2)
    (t (error "Unknown peg: ~a" peg-name))))


(defun hanoi-visual (n)
  "Solve Tower of Hanoi with step-by-step ASCII visualization.

This is the showpiece function -- it solves the puzzle and
draws the towers after every single move."
  (format t "~%=== Tower of Hanoi (n=~d) ===~%" n)
  (format t "  Minimum moves needed: ~d~%~%" (hanoi-count n))
  (let ((pegs (make-pegs n))
        (moves (hanoi-collect n 'A 'C 'B))
        (move-num 0))
    ;; Show initial state
    (format t "  --- Start ---~%")
    (draw-pegs pegs n)
    ;; Execute each move
    (dolist (move moves)
      (incf move-num)
      (let ((from-idx (peg-index (second move)))
            (to-idx (peg-index (third move))))
        (move-disk pegs from-idx to-idx)
        (format t "~%  --- Move ~d: disk ~d from ~a to ~a ---~%"
                move-num (first move) (second move) (third move))
        (draw-pegs pegs n)))
    (format t "~%  SOLVED in ~d moves!~%" move-num))
  (values))


;;; ------------------------------------------------------------------
;;; 4. STATISTICS -- exponential growth
;;; ------------------------------------------------------------------

(defun hanoi-stats (min-n max-n)
  "Show move counts for different numbers of disks.
Demonstrates exponential growth: each extra disk DOUBLES the work."
  (format t "~%=== Tower of Hanoi Statistics ===~%~%")
  (format t "  ~4a  ~15a  ~15a  ~a~%" "N" "MOVES" "FORMULA" "RATIO")
  (format t "  ~4a  ~15a  ~15a  ~a~%" "---" "-----" "-------" "-----")
  (let ((prev-count 0))
    (loop for n from min-n to max-n
          for count = (hanoi-count n)
          for formula = (1- (expt 2 n))
          do (format t "  ~4d  ~15d  ~15d  ~a~%"
                     n count formula
                     (if (> prev-count 0)
                         (format nil "~,1fx" (/ (float count) prev-count))
                         "-"))
             (setf prev-count count)))
  ;; Fun fact
  (format t "~%  Fun fact: 64 disks would take ~:d moves~%"
          (1- (expt 2 64)))
  (format t "  At 1 move/second = ~,1f billion years~%"
          (/ (1- (expt 2 64)) (* 365.25 24 3600 1e9)))
  (values))


(defun verify-hanoi (n)
  "Verify that the solution is legal: no illegal moves.
Replays all moves and checks that no larger disk is placed on smaller."
  (format t "~%Verifying ~d-disk solution...~%" n)
  (let ((pegs (make-pegs n))
        (moves (hanoi-collect n 'A 'C 'B))
        (valid t))
    (dolist (move moves)
      (let* ((from-idx (peg-index (second move)))
             (to-idx (peg-index (third move)))
             (disk (first (nth from-idx pegs)))
             (top-of-target (first (nth to-idx pegs))))
        ;; Check: disk being moved must be the one claimed
        (unless (= disk (first move))
          (format t "  ERROR: Expected disk ~d but top of ~a is ~d~%"
                  (first move) (second move) disk)
          (setf valid nil))
        ;; Check: can't place on smaller disk
        (when (and top-of-target (> disk top-of-target))
          (format t "  ERROR: Disk ~d placed on smaller disk ~d at peg ~a~%"
                  disk top-of-target (third move))
          (setf valid nil))
        ;; Execute the move
        (move-disk pegs from-idx to-idx)))
    ;; Check final state: all disks on peg C
    (unless (and (null (first pegs))
                 (null (second pegs))
                 (= (length (third pegs)) n))
      (format t "  ERROR: Not all disks on peg C~%")
      (setf valid nil))
    (if valid
        (format t "  VALID! All ~d moves are legal.~%" (length moves))
        (format t "  INVALID: found errors above.~%"))
    valid))


;;; ==================================================================
;;; 5. TRY THIS! -- paste into your REPL
;;; ==================================================================
;;;
;;; --- Classic text solution ---
;;;   (hanoi 3 'A 'C 'B)
;;;
;;; --- Visual solution (the fun one!) ---
;;;   (hanoi-visual 3)
;;;   (hanoi-visual 4)
;;;
;;; --- Count moves ---
;;;   (hanoi-count 3)    ; => 7
;;;   (hanoi-count 10)   ; => 1023
;;;   (hanoi-count 20)   ; => 1048575
;;;
;;; --- Prove the formula: moves = 2^n - 1 ---
;;;   (loop for n from 1 to 10
;;;         do (format t "  n=~2d: count=~6d  formula=~6d  match=~a~%"
;;;                    n (hanoi-count n) (1- (expt 2 n))
;;;                    (= (hanoi-count n) (1- (expt 2 n)))))
;;;
;;; --- Statistics table ---
;;;   (hanoi-stats 1 15)
;;;
;;; --- Verify correctness ---
;;;   (verify-hanoi 5)
;;;
;;; --- Get moves as data ---
;;;   (hanoi-collect 3 'A 'C 'B)
;;;   ; => ((1 A C) (2 A B) (1 C B) (3 A C) (1 B A) (2 B C) (1 A C))
;;;
;;; --- Time the recursive counting ---
;;;   (time (hanoi-count 20))
;;;   (time (hanoi-count 25))
;;;   ; See how exponential growth affects computation time!


;;; ==================================================================
;;; 6. CHALLENGES
;;; ==================================================================
;;;
;;; Challenge 1: FOUR PEGS (Frame-Stewart)
;;;   With 4 pegs instead of 3, you can solve it in fewer moves.
;;;   The Frame-Stewart algorithm: split N disks into two groups,
;;;   move the top group to a spare peg, solve the bottom group
;;;   with 3 pegs, then move the top group to the target.
;;;   Implement this and compare move counts with 3-peg solution.
;;;
;;; Challenge 2: ITERATIVE SOLUTION
;;;   The recursive solution is elegant but uses stack space.
;;;   Write (hanoi-iterative n) that solves it with a loop:
;;;   - On odd moves, move the smallest disk one peg right
;;;   - On even moves, make the only legal move that doesn't
;;;     involve the smallest disk
;;;
;;; Challenge 3: MOVE VALIDATOR GAME
;;;   Write an interactive version where the user specifies each move.
;;;   The program checks legality and tracks the state.
;;;   Congratulate them when they solve it!
;;;
;;; Challenge 4: GRAPHICAL ANIMATION
;;;   Make hanoi-visual print each state, wait briefly (sleep 0.5),
;;;   then clear the screen before the next frame.
;;;   This creates a "movie" of the solution.
;;;
;;; Challenge 5: OPTIMAL MOVE FINDER
;;;   Given an arbitrary (possibly illegal) tower state, find the
;;;   minimum number of moves to reach the solved state. This is
;;;   MUCH harder than solving from the start!
