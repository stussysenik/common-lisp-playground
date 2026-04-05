;;;; ============================================================
;;;; playground.lisp -- Common Lisp Playground Master Loader
;;;; ============================================================
;;;;
;;;; This file loads all modules and greets you with a menu of
;;;; everything available to explore.
;;;;
;;;; Usage:
;;;;   sbcl --load playground.lisp
;;;;
;;;; Or from an already-running REPL:
;;;;   (load "playground.lisp")
;;;; ============================================================

;;; Figure out where this file lives so we can load relative paths
(defparameter *playground-root*
  (make-pathname :directory (pathname-directory *load-truename*))
  "Root directory of the playground project.")

(defun playground-path (relative-path)
  "Build an absolute path relative to the playground root."
  (merge-pathnames relative-path *playground-root*))

;;; ------------------------------------------------------------------
;;; Load all modules
;;; ------------------------------------------------------------------

(format t "~%")
(format t "  Loading Common Lisp Playground...~%~%")

(handler-case
    (progn
      (load (playground-path "src/01-virality.lisp"))
      (format t "    [OK] 01-virality.lisp    -- Social Media Virality Engine~%")

      (load (playground-path "src/02-projectile.lisp"))
      (format t "    [OK] 02-projectile.lisp  -- Projectile Physics~%")

      (load (playground-path "src/03-beats.lisp"))
      (format t "    [OK] 03-beats.lisp       -- Beat-Making DSL~%")

      (load (playground-path "src/04-restaurant.lisp"))
      (format t "    [OK] 04-restaurant.lisp  -- Restaurant Logistics~%")

      (load (playground-path "src/05-grades.lisp"))
      (format t "    [OK] 05-grades.lisp      -- Grade Simulator~%")

      (load (playground-path "src/puzzles/knight-tour.lisp"))
      (format t "    [OK] knight-tour.lisp    -- Knight's Tour~%")

      (load (playground-path "src/puzzles/eight-queens.lisp"))
      (format t "    [OK] eight-queens.lisp   -- Eight Queens~%")

      (load (playground-path "src/puzzles/tower-of-hanoi.lisp"))
      (format t "    [OK] tower-of-hanoi.lisp -- Tower of Hanoi~%"))
  (error (e)
    (format t "~%  ERROR loading modules: ~a~%" e)
    (format t "  Make sure you're running from the project root directory.~%")))

;;; ------------------------------------------------------------------
;;; Welcome message
;;; ------------------------------------------------------------------

(format t "~%")
(format t "========================================================~%")
(format t "        COMMON LISP PLAYGROUND                          ~%")
(format t "        Learn Lisp by building things that matter       ~%")
(format t "========================================================~%")
(format t "~%")
(format t "  CALCULATORS (napkin math -> real models):~%")
(format t "    (analyze-feed *sample-posts*)        -- virality report~%")
(format t "    (compare-planets 20 45)              -- physics on 4 worlds~%")
(format t "    (print-grid (beat-pattern 120 kick hihat snare hihat) 4)~%")
(format t "    (simulate-rush-hour 60 30 3)         -- restaurant sim~%")
(format t "    (print-transcript *my-courses*)       -- your grades~%")
(format t "~%")
(format t "  PUZZLES (classic CS challenges):~%")
(format t "    (knight-tour-demo 8)                 -- Knight's Tour~%")
(format t "    (print-all-solutions 8)              -- Eight Queens~%")
(format t "    (hanoi-visual 4)                     -- Tower of Hanoi~%")
(format t "~%")
(format t "  QUICK START:~%")
(format t "    Pick any expression above, paste it, press Enter.~%")
(format t "    Edit the numbers. See what changes. That's the REPL.~%")
(format t "~%")
(format t "  Each src/ file has a TRY THIS section at the bottom~%")
(format t "  with copy-paste examples and CHALLENGES to try yourself.~%")
(format t "~%")
(format t "========================================================~%")
(format t "~%")
