;;;; ============================================================
;;;; 02-projectile.lisp -- Projectile Physics for Game Design
;;;; ============================================================
;;;;
;;;; WHAT YOU'LL LEARN (Lisp concepts):
;;;;   - sin, cos       : built-in trig functions (they use radians!)
;;;;   - defconstant    : values that NEVER change (like gravity)
;;;;   - let / let*     : local variables (* means sequential binding)
;;;;   - values         : return MULTIPLE values from one function
;;;;   - multiple-value-bind : capture those multiple values
;;;;   - loop           : Lisp's Swiss Army knife for iteration
;;;;   - format         : building formatted tables
;;;;   - &optional      : parameters with default values
;;;;
;;;; WHAT YOU'LL LEARN (domain math):
;;;;   - Degrees-to-radians conversion
;;;;   - Range = (v^2 * sin(2*theta)) / g
;;;;   - Max height = (v^2 * sin^2(theta)) / (2g)
;;;;   - Flight time = (2v * sin(theta)) / g
;;;;   - Parametric position: x(t), y(t) at any moment
;;;;   - Why 45 degrees is optimal (and proving it with code)
;;;;
;;;; Load this file:
;;;;   (load "src/02-projectile.lisp")
;;;; Then try the expressions at the bottom!
;;;; ============================================================


;;; ------------------------------------------------------------------
;;; 0. CONSTANTS
;;; ------------------------------------------------------------------
;;; `defconstant` creates a value that can NEVER be changed.
;;; Once gravity is 9.8, it's 9.8 forever (on Earth, anyway).
;;; We use +plus-signs+ around constants -- a Common Lisp convention.

(defconstant +earth-gravity+ 9.8
  "Earth's gravitational acceleration in m/s^2.")

(defconstant +mars-gravity+ 3.7
  "Mars gravity -- about 38% of Earth's. Throws go much farther!")

(defconstant +moon-gravity+ 1.6
  "Moon gravity -- 16% of Earth's. A ball barely comes down.")

(defconstant +jupiter-gravity+ 24.8
  "Jupiter gravity -- 2.5x Earth's. Good luck getting any height.")


;;; ------------------------------------------------------------------
;;; 1. BUILDING BLOCKS
;;; ------------------------------------------------------------------

(defun deg->rad (degrees)
  "Convert DEGREES to radians.
Lisp trig functions use radians, not degrees.
A full circle = 360 degrees = 2*pi radians.
Common Lisp has `pi` built in -- no imports needed.

  (deg->rad 90)   => ~1.5708  (pi/2)
  (deg->rad 180)  => ~3.1416  (pi)"
  (* degrees (/ pi 180)))


(defun projectile-range (velocity angle-deg &optional (gravity +earth-gravity+))
  "Horizontal distance a projectile travels before hitting the ground.

Formula: range = (v^2 * sin(2*theta)) / g

VELOCITY  : launch speed in m/s
ANGLE-DEG : launch angle in degrees (0=horizontal, 90=straight up)
GRAVITY   : gravitational acceleration (defaults to Earth)

The `&optional` keyword means GRAVITY has a default value.
Call (projectile-range 20 45) and gravity is automatically 9.8.
Call (projectile-range 20 45 3.7) and you're on Mars!"
  (let ((angle-rad (deg->rad angle-deg)))
    ;; sin(2*theta) peaks at theta=45 degrees (sin(90)=1).
    ;; That's why 45 degrees gives maximum range!
    (/ (* velocity velocity (sin (* 2 angle-rad)))
       gravity)))


(defun max-height (velocity angle-deg &optional (gravity +earth-gravity+))
  "Peak height reached by the projectile.

Formula: h = (v^2 * sin^2(theta)) / (2g)

At 90 degrees you get maximum height but zero range.
At 0 degrees you get zero height and zero range."
  (let* ((angle-rad (deg->rad angle-deg))
         ;; `let*` (with the star) binds variables SEQUENTIALLY --
         ;; each binding can refer to previous ones.
         ;; Plain `let` binds them all at once (in parallel).
         (sin-squared (expt (sin angle-rad) 2)))
    (/ (* velocity velocity sin-squared)
       (* 2 gravity))))


(defun flight-time (velocity angle-deg &optional (gravity +earth-gravity+))
  "Total time in the air before the projectile lands.

Formula: t = (2 * v * sin(theta)) / g"
  (let ((angle-rad (deg->rad angle-deg)))
    (/ (* 2 velocity (sin angle-rad))
       gravity)))


;;; --- position-at-time ----------------------------------------------
;;; Lisp can return MULTIPLE VALUES from one function using `values`.
;;; Unlike a list, `values` returns truly separate outputs.

(defun position-at-time (velocity angle-deg gravity time)
  "Return the (x, y) position of the projectile at TIME seconds.

Parametric equations:
  x(t) = v * cos(theta) * t
  y(t) = v * sin(theta) * t  -  0.5 * g * t^2

`values` returns TWO separate values. The caller captures them
with `multiple-value-bind`. The REPL prints both automatically."
  (let ((angle-rad (deg->rad angle-deg)))
    (values
      ;; x position: constant horizontal velocity
      (* velocity (cos angle-rad) time)
      ;; y position: gravity pulls it down over time
      (- (* velocity (sin angle-rad) time)
         (* 0.5 gravity time time)))))


(defun trajectory (velocity angle-deg &optional (gravity +earth-gravity+) (steps 20))
  "Generate STEPS points along the projectile's path.
Returns a list of (x y) pairs from launch to landing.

Uses `loop` with `collect` to build a list of results.
`multiple-value-bind` captures both x and y from position-at-time."
  (let ((total-time (flight-time velocity angle-deg gravity)))
    (loop for i from 0 to steps
          for time = (* total-time (/ (float i) steps))
          collect (multiple-value-bind (x y)
                      (position-at-time velocity angle-deg gravity time)
                    (list (float x) (max 0.0 (float y)))))))


;;; ------------------------------------------------------------------
;;; 2. THE MAIN MODELS
;;; ------------------------------------------------------------------

(defun print-trajectory (velocity angle-deg &optional (gravity +earth-gravity+))
  "Print a formatted table of the projectile's path.

Format directives used:
  ~,1f  = float with 1 decimal place
  ~,2f  = float with 2 decimal places
  ~8,2f = float, 8 chars wide, 2 decimals (for aligned columns)
  ~%    = newline"
  (format t "~%=== Trajectory: v=~,1fm/s, angle=~,1f deg, g=~,1fm/s^2 ===~%"
          velocity angle-deg gravity)
  (format t "~%  Range:   ~,2f m~%" (projectile-range velocity angle-deg gravity))
  (format t "  Height:  ~,2f m~%" (max-height velocity angle-deg gravity))
  (format t "  Airtime: ~,2f s~%~%" (flight-time velocity angle-deg gravity))

  (let* ((points (trajectory velocity angle-deg gravity))
         (total-t (flight-time velocity angle-deg gravity))
         (n (length points))
         (dt (if (> n 1) (/ total-t (1- n)) 0)))
    (format t "  ~8a ~10a ~10a~%" "TIME(s)" "X(m)" "Y(m)")
    (format t "  ~8a ~10a ~10a~%" "-------" "-------" "-------")
    (loop for point in points
          for i from 0
          do (format t "  ~8,2f ~10,2f ~10,2f~%"
                     (* i dt) (first point) (second point))))
  (values))


(defun optimal-angle (&optional (gravity +earth-gravity+) (velocity 20.0))
  "Test every angle from 1 to 89 and find which gives the longest range.

Instead of calculus (d/d-theta of range = 0), we brute-force it.
Computers are fast -- just try them all!"
  (format t "~%Finding optimal launch angle (v=~,1f m/s, g=~,1f m/s^2):~%"
          velocity gravity)
  (let ((best-angle 0)
        (best-range 0.0))
    (loop for angle from 1 to 89
          for range = (projectile-range velocity angle gravity)
          do (when (> range best-range)
               (setf best-range range)
               (setf best-angle angle)))
    (format t "~%  Angle  |  Range (m)~%")
    (format t "  -------+-----------~%")
    (loop for angle in '(15 30 45 60 75)
          do (format t "  ~4d   |  ~,2f~%"
                     angle (projectile-range velocity angle gravity)))
    (format t "~%  Best angle: ~d deg -> range: ~,2f m~%" best-angle best-range)
    best-angle))


(defun compare-planets (velocity angle-deg)
  "Show the same throw on Earth, Mars, Moon, and Jupiter.

We wrote projectile-range, max-height, and flight-time ONCE,
and now we can explore any planet just by changing gravity.
That's the power of parameterized functions."
  (format t "~%=== Same throw on different worlds ===~%")
  (format t "  Velocity: ~,1f m/s    Angle: ~,1f deg~%~%" velocity angle-deg)
  (format t "  ~10a ~8a ~10a ~10a ~10a~%"
          "PLANET" "G(m/s2)" "RANGE(m)" "HEIGHT(m)" "TIME(s)")
  (format t "  ~10a ~8a ~10a ~10a ~10a~%"
          "------" "-------" "--------" "---------" "------")
  (dolist (planet (list (list "Earth"   +earth-gravity+)
                        (list "Mars"    +mars-gravity+)
                        (list "Moon"    +moon-gravity+)
                        (list "Jupiter" +jupiter-gravity+)))
    (let ((name (first planet))
          (g    (second planet)))
      (format t "  ~10a ~8,1f ~10,2f ~10,2f ~10,2f~%"
              name g
              (projectile-range velocity angle-deg g)
              (max-height velocity angle-deg g)
              (flight-time velocity angle-deg g))))
  (values))


(defun ascii-trajectory (velocity angle-deg &optional (gravity +earth-gravity+)
                                                       (width 60) (height 20))
  "Draw the trajectory as ASCII art in your terminal.
WIDTH and HEIGHT control the plot size in characters."
  (let* ((points (trajectory velocity angle-deg gravity 100))
         (max-x (reduce #'max (mapcar #'first points)))
         (max-y (reduce #'max (mapcar #'second points)))
         (grid (make-array (list height width) :initial-element #\Space)))
    (when (and (> max-x 0) (> max-y 0))
      (dolist (point points)
        (let ((gx (min (1- width) (round (* (/ (first point) max-x) (1- width)))))
              (gy (min (1- height) (round (* (/ (second point) max-y) (1- height))))))
          (setf (aref grid (- (1- height) gy) gx) #\*))))
    (format t "~%  ~,1fm/s @ ~,1f deg (g=~,1f)~%" velocity angle-deg gravity)
    (dotimes (row height)
      (format t "  |")
      (dotimes (col width)
        (write-char (aref grid row col)))
      (format t "~%"))
    (format t "  +~a~%" (make-string width :initial-element #\-))
    (format t "   Launch~a Landing~%"
            (make-string (max 0 (- width 14)) :initial-element #\Space)))
  (values))


;;; ==================================================================
;;; 3. TRY THIS! -- paste into your REPL
;;; ==================================================================
;;;
;;; --- Basic range ---
;;;   (projectile-range 20 45)
;;;   ; => ~40.8 meters
;;;
;;; --- Same throw on Mars ---
;;;   (projectile-range 20 45 3.7)
;;;   ; => ~108.1 meters -- almost 3x farther!
;;;
;;; --- Multiple return values ---
;;;   (position-at-time 20 45 9.8 1.0)
;;;   ; => 14.14 (x), 9.24 (y)
;;;
;;; --- Capture both values ---
;;;   (multiple-value-bind (x y)
;;;       (position-at-time 20 45 9.8 1.0)
;;;     (format t "At t=1s: x=~,2f m, y=~,2f m~%" x y))
;;;
;;; --- Full trajectory table ---
;;;   (print-trajectory 20 45)
;;;
;;; --- Prove 45 degrees is optimal ---
;;;   (optimal-angle)
;;;
;;; --- Planet comparison ---
;;;   (compare-planets 20 45)
;;;
;;; --- ASCII art trajectories ---
;;;   (ascii-trajectory 25 45)
;;;   (ascii-trajectory 25 30)     ; flatter arc
;;;   (ascii-trajectory 25 70)     ; higher but shorter
;;;   (ascii-trajectory 25 45 1.6) ; Moon shot!
;;;
;;; --- Design an Angry Birds level ---
;;; Target is 50m away. What angle at 25 m/s?
;;;   (projectile-range 25 30)
;;;   (projectile-range 25 45)
;;;   (projectile-range 25 35)


;;; ==================================================================
;;; 4. CHALLENGES
;;; ==================================================================
;;;
;;; Challenge 1: WIND RESISTANCE
;;;   Add a drag coefficient parameter. Subtract a drag term from x:
;;;     x_drag(t) = x(t) - 0.5 * drag * t^2
;;;   How does it change the range?
;;;
;;; Challenge 2: LAUNCHED FROM A CLIFF
;;;   What if you launch from height H above ground?
;;;   y(t) = H + v*sin(theta)*t - 0.5*g*t^2
;;;   Write `cliff-flight-time` using the quadratic formula.
;;;
;;; Challenge 3: FIND THE ANGLE
;;;   Write (find-angle velocity target-range gravity) that loops
;;;   through angles to find which one hits a target distance.
;;;
;;; Challenge 4: TRAJECTORY COMPARISON
;;;   Overlay multiple angles on the same ASCII grid using
;;;   different characters (*, o, +) for each angle.
;;;
;;; Challenge 5: BOUNCING BALL
;;;   After landing, the ball bounces with 70% of its velocity.
;;;   Write (bouncing-trajectory velocity angle bounces) that
;;;   chains multiple arcs together.
