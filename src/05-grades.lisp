;;;; ============================================================
;;;; 05-grades.lisp -- Grade Trajectory Simulator
;;;; ============================================================
;;;;
;;;; WHAT YOU'LL LEARN (Lisp concepts):
;;;;   - defstruct      : custom data types for courses and semesters
;;;;   - mapcar         : transform every element of a list
;;;;   - reduce / apply : collapse lists to single values
;;;;   - format         : advanced formatting (~,2f ~a ~d ~%)
;;;;   - cond / case    : multi-branch conditionals
;;;;   - setf           : modify struct fields in place
;;;;   - copy-structure : make a modified copy without changing original
;;;;   - &rest          : accept any number of arguments
;;;;
;;;; WHAT YOU'LL LEARN (domain math):
;;;;   - Weighted GPA = sum(grade-points * credits) / sum(credits)
;;;;   - Letter grade to points conversion (A=4.0, B=3.0, etc.)
;;;;   - What-if analysis: "if I get X, my GPA becomes..."
;;;;   - Solve for unknown: "what do I need on the final?"
;;;;   - Study time optimization: maximize GPA per hour invested
;;;;
;;;; Load this file:
;;;;   (load "src/05-grades.lisp")
;;;; Then try the expressions at the bottom!
;;;; ============================================================


;;; ------------------------------------------------------------------
;;; 0. DATA STRUCTURES
;;; ------------------------------------------------------------------

(defstruct course
  "A single course with a name, letter grade, and credit hours.
This is everything you need to calculate GPA."
  (name "Unnamed" :type string)
  (grade "B" :type string)         ; letter grade: A+, A, A-, B+, etc.
  (credits 3 :type integer))       ; credit hours (weight)


;;; ------------------------------------------------------------------
;;; 1. GRADE CONVERSION -- the mapping table
;;; ------------------------------------------------------------------
;;; Every school uses roughly the same scale:
;;;   A+ / A  = 4.0    (excellent)
;;;   A-      = 3.7
;;;   B+      = 3.3
;;;   B       = 3.0    (good)
;;;   B-      = 2.7
;;;   C+      = 2.3
;;;   C       = 2.0    (average)
;;;   C-      = 1.7
;;;   D+      = 1.3
;;;   D       = 1.0    (passing)
;;;   F       = 0.0    (failing)

(defun letter->points (letter)
  "Convert a letter grade string to grade points.

  (letter->points \"A\")   => 4.0
  (letter->points \"B+\")  => 3.3
  (letter->points \"C-\")  => 1.7

We use `cond` with `string=` to match each possible grade.
`string=` compares strings character-by-character.
`cond` tries each condition top-to-bottom and returns
the value of the first match."
  (cond
    ((string= letter "A+") 4.0)
    ((string= letter "A")  4.0)
    ((string= letter "A-") 3.7)
    ((string= letter "B+") 3.3)
    ((string= letter "B")  3.0)
    ((string= letter "B-") 2.7)
    ((string= letter "C+") 2.3)
    ((string= letter "C")  2.0)
    ((string= letter "C-") 1.7)
    ((string= letter "D+") 1.3)
    ((string= letter "D")  1.0)
    ((string= letter "D-") 0.7)
    ((string= letter "F")  0.0)
    ;; `t` in cond means "always true" (the default case)
    (t (error "Unknown grade: ~a" letter))))


(defun points->letter (points)
  "Convert grade points back to a letter grade.

  (points->letter 3.7) => \"A-\"
  (points->letter 2.5) => \"B-\"  (rounds down to nearest grade)

`cond` with >= checks: we go from highest to lowest,
and return the first grade whose threshold we meet."
  (cond
    ((>= points 3.85) "A+")
    ((>= points 3.5)  "A")
    ((>= points 3.15) "A-")
    ((>= points 2.85) "B+")
    ((>= points 2.5)  "B")
    ((>= points 2.15) "B-")
    ((>= points 1.85) "C+")
    ((>= points 1.5)  "C")
    ((>= points 1.15) "C-")
    ((>= points 0.85) "D+")
    ((>= points 0.5)  "D")
    ((>= points 0.15) "D-")
    (t                 "F")))


;;; ------------------------------------------------------------------
;;; 2. GPA CALCULATION
;;; ------------------------------------------------------------------

(defun calculate-gpa (courses)
  "Calculate weighted GPA from a list of course structs.

Formula: GPA = sum(grade_points * credits) / sum(credits)

This is a WEIGHTED average -- a 4-credit A counts more than
a 3-credit A. That's why hard classes with more credits
have a bigger impact on your GPA.

`mapcar` transforms each course into its contribution.
`reduce` sums up the results."
  (if (null courses)
      0.0
      ;; Calculate total quality points (grade * credits for each course)
      (let ((total-quality-points
              (reduce #'+
                      (mapcar (lambda (c)
                                (* (letter->points (course-grade c))
                                   (course-credits c)))
                              courses)))
            ;; Calculate total credits
            (total-credits
              (reduce #'+
                      (mapcar #'course-credits courses))))
        (if (zerop total-credits)
            0.0
            (/ total-quality-points total-credits)))))


;;; ------------------------------------------------------------------
;;; 3. WHAT-IF ANALYSIS
;;; ------------------------------------------------------------------

(defun what-if (courses course-name new-grade)
  "Calculate GPA if you got NEW-GRADE in COURSE-NAME.

  (what-if *my-courses* \"Math\" \"A\")
  'If I got an A in Math, my GPA would be...'

This creates a MODIFIED COPY of your courses -- the original
list is untouched. We use `mapcar` to transform: for the
matching course, swap in the new grade; for everything else,
keep the original."
  (let ((modified (mapcar (lambda (c)
                            (if (string= (course-name c) course-name)
                                ;; `copy-course` was auto-generated by defstruct.
                                ;; We copy, then modify the copy with setf.
                                (let ((new-c (copy-course c)))
                                  (setf (course-grade new-c) new-grade)
                                  new-c)
                                c))
                          courses)))
    (let ((new-gpa (calculate-gpa modified))
          (old-gpa (calculate-gpa courses)))
      (format t "~%  Current GPA:  ~,3f~%" old-gpa)
      (format t "  If ~a -> ~a: ~,3f (~,3@f)~%"
              course-name new-grade new-gpa (- new-gpa old-gpa))
      new-gpa)))


(defun final-grade-needed (current-grade final-weight target-grade)
  "Calculate what score you need on the final exam.

CURRENT-GRADE : your grade so far (as a percentage, e.g., 82.5)
FINAL-WEIGHT  : how much the final is worth (e.g., 0.30 for 30%)
TARGET-GRADE  : the grade you want to end up with (percentage)

The algebra:
  target = current * (1 - final_weight) + final * final_weight
  final  = (target - current * (1 - final_weight)) / final_weight

Returns the score needed on the final (may be > 100 if impossible)."
  (let ((needed (/ (- target-grade (* current-grade (- 1.0 final-weight)))
                   final-weight)))
    (format t "~%  Current average: ~,1f%~%" current-grade)
    (format t "  Final worth:     ~d%~%" (round (* 100 final-weight)))
    (format t "  Target grade:    ~,1f%~%" target-grade)
    (format t "  You need:        ~,1f% on the final~%" needed)
    (when (> needed 100)
      (format t "  WARNING: You need over 100%% -- mathematically impossible!~%"))
    (when (< needed 0)
      (format t "  GOOD NEWS: You could score 0%% and still hit your target!~%"))
    needed))


;;; ------------------------------------------------------------------
;;; 4. TRANSCRIPT AND DISPLAY
;;; ------------------------------------------------------------------

(defun print-transcript (courses &optional (title "TRANSCRIPT"))
  "Pretty-print a grade report with GPA summary.

`format` directives used here:
  ~20a  = left-aligned, padded to 20 characters
  ~6a   = left-aligned, padded to 6 characters
  ~,3f  = float with 3 decimal places
  ~~    = literal tilde (for display)"
  (format t "~%+--------------------------------------+~%")
  (format t "| ~36a |~%" title)
  (format t "+--------------------------------------+~%~%")
  (format t "  ~20a ~6a ~7a ~8a~%" "COURSE" "GRADE" "CREDITS" "POINTS")
  (format t "  ~20a ~6a ~7a ~8a~%" "------" "-----" "-------" "------")
  (dolist (c courses)
    (let ((pts (letter->points (course-grade c))))
      (format t "  ~20a ~6a ~7d ~8,1f~%"
              (course-name c)
              (course-grade c)
              (course-credits c)
              (* pts (course-credits c)))))
  (let ((total-credits (reduce #'+ (mapcar #'course-credits courses))))
    (format t "~%  ~20a ~6a ~7d~%" "" "TOTAL" total-credits)
    (format t "  ~20a ~6a ~7a ~8,3f~%" "" "GPA" "" (calculate-gpa courses)))
  (format t "~%+--------------------------------------+~%")
  (values))


;;; ------------------------------------------------------------------
;;; 5. SEMESTER TRENDS
;;; ------------------------------------------------------------------

(defun semester-trend (semesters)
  "Show GPA trajectory across multiple semesters.

SEMESTERS is a list of (name . courses) pairs.
Each name is like 'Fall 2024' and courses is a list of course structs.

This shows cumulative GPA over time -- the number that colleges
and employers actually look at."
  (format t "~%=== GPA Trend ===~%~%")
  (format t "  ~15a ~10a ~10a ~10a~%" "SEMESTER" "SEM GPA" "CUM GPA" "CREDITS")
  (format t "  ~15a ~10a ~10a ~10a~%" "--------" "-------" "-------" "-------")
  (let ((all-courses '()))
    (dolist (sem semesters)
      (let* ((name (car sem))
             (courses (cdr sem))
             (sem-gpa (calculate-gpa courses))
             ;; Accumulate all courses for cumulative GPA
             (new-all (append all-courses courses))
             (cum-gpa (calculate-gpa new-all))
             (sem-credits (reduce #'+ (mapcar #'course-credits courses))))
        (setf all-courses new-all)
        (format t "  ~15a ~10,3f ~10,3f ~10d~%"
                name sem-gpa cum-gpa sem-credits)))
    ;; Visual bar chart of semester GPAs
    (format t "~%  GPA over time:~%")
    (dolist (sem semesters)
      (let ((gpa (calculate-gpa (cdr sem))))
        (format t "  ~15a |~a ~,2f~%"
                (car sem)
                (make-string (round (* gpa 10)) :initial-element #\#)
                gpa)))))


;;; ------------------------------------------------------------------
;;; 6. STUDY TIME OPTIMIZER
;;; ------------------------------------------------------------------

(defun study-optimizer (courses available-hours)
  "Allocate study time across courses for maximum GPA impact.

Strategy: courses with the lowest grades AND highest credits
have the most GPA improvement potential. We allocate more
study time to those.

This uses a simple heuristic:
  impact = credits * (4.0 - current_grade_points)
  study_hours = available_hours * (impact / total_impact)

Courses where you're already getting an A get almost no extra time.
Courses where you have a C in a 4-credit class get lots of time."
  (format t "~%=== Study Time Optimizer ===~%")
  (format t "  Available hours: ~d~%~%" available-hours)

  (let* ((impacts (mapcar (lambda (c)
                            (let ((pts (letter->points (course-grade c))))
                              ;; Impact = room for improvement * credit weight
                              (cons c (* (course-credits c)
                                         (max 0.1 (- 4.0 pts))))))
                          courses))
         (total-impact (reduce #'+ (mapcar #'cdr impacts))))

    (format t "  ~20a ~6a ~7a ~8a ~8a~%"
            "COURSE" "GRADE" "CREDITS" "IMPACT" "HOURS")
    (format t "  ~20a ~6a ~7a ~8a ~8a~%"
            "------" "-----" "-------" "------" "-----")

    ;; Sort by impact (highest first) and allocate hours
    (let ((sorted (sort (copy-list impacts) #'> :key #'cdr)))
      (dolist (entry sorted)
        (let* ((c (car entry))
               (impact (cdr entry))
               (hours (* available-hours (/ impact total-impact))))
          (format t "  ~20a ~6a ~7d ~8,1f ~8,1f~%"
                  (course-name c)
                  (course-grade c)
                  (course-credits c)
                  impact
                  hours)))))
  (values))


;;; ------------------------------------------------------------------
;;; 7. GPA FORECAST
;;; ------------------------------------------------------------------

(defun gpa-forecast (current-gpa credits-completed planned-courses)
  "Project your cumulative GPA after future courses.

CURRENT-GPA        : your GPA so far
CREDITS-COMPLETED  : total credits earned
PLANNED-COURSES    : list of course structs for upcoming semesters

The cumulative GPA formula:
  new_gpa = (old_gpa * old_credits + new_points) / total_credits"
  (format t "~%=== GPA Forecast ===~%")
  (format t "  Current: ~,3f GPA with ~d credits~%~%" current-gpa credits-completed)

  (let ((running-gpa current-gpa)
        (running-credits credits-completed))
    (dolist (c planned-courses)
      (let* ((pts (letter->points (course-grade c)))
             (new-credits (+ running-credits (course-credits c)))
             (new-gpa (/ (+ (* running-gpa running-credits)
                             (* pts (course-credits c)))
                          new-credits)))
        (format t "  + ~20a (~a, ~dc): GPA -> ~,3f~%"
                (course-name c) (course-grade c) (course-credits c) new-gpa)
        (setf running-gpa new-gpa)
        (setf running-credits new-credits)))
    (format t "~%  Final projected GPA: ~,3f (~d credits)~%"
            running-gpa running-credits)
    running-gpa))


;;; ==================================================================
;;; 8. SAMPLE DATA
;;; ==================================================================

(defparameter *my-courses*
  (list (make-course :name "English 101"  :grade "B+"  :credits 3)
        (make-course :name "Algebra II"   :grade "B-"  :credits 4)
        (make-course :name "Biology"      :grade "A-"  :credits 4)
        (make-course :name "History"      :grade "B"   :credits 3)
        (make-course :name "Art"          :grade "A"   :credits 2)
        (make-course :name "Phys Ed"      :grade "A"   :credits 1))
  "A typical 9th-grade course load.")

(defparameter *semester-history*
  (list
    (cons "Fall 2024"
          (list (make-course :name "English 101"  :grade "B+"  :credits 3)
                (make-course :name "Algebra II"   :grade "B-"  :credits 4)
                (make-course :name "Biology"      :grade "A-"  :credits 4)))
    (cons "Spring 2025"
          (list (make-course :name "English 102"  :grade "A-"  :credits 3)
                (make-course :name "Geometry"     :grade "B"   :credits 4)
                (make-course :name "Chemistry"    :grade "B+"  :credits 4))))
  "Two semesters of history for trend analysis.")


;;; ==================================================================
;;; 9. TRY THIS! -- paste into your REPL
;;; ==================================================================
;;;
;;; --- Grade conversion ---
;;;   (letter->points "A")    ; => 4.0
;;;   (letter->points "B+")   ; => 3.3
;;;   (points->letter 3.5)    ; => "A"
;;;   (points->letter 2.8)    ; => "B+"
;;;
;;; --- Calculate your GPA ---
;;;   (calculate-gpa *my-courses*)
;;;   ; => ~3.2 (weighted by credits)
;;;
;;; --- Pretty transcript ---
;;;   (print-transcript *my-courses* "FALL 2024")
;;;
;;; --- What-if scenarios ---
;;;   (what-if *my-courses* "Algebra II" "A")
;;;   ; "If I got an A in Algebra, my GPA would be..."
;;;
;;;   (what-if *my-courses* "Algebra II" "A+")
;;;   (what-if *my-courses* "History" "A-")
;;;
;;; --- What do I need on the final? ---
;;;   (final-grade-needed 78.0 0.30 90.0)
;;;   ; "I have a 78, final is worth 30%, I want a 90..."
;;;
;;;   (final-grade-needed 85.0 0.20 90.0)
;;;   ; Much more achievable!
;;;
;;; --- Semester trends ---
;;;   (semester-trend *semester-history*)
;;;
;;; --- Study time optimizer ---
;;;   (study-optimizer *my-courses* 20)
;;;   ; "I have 20 hours this week -- where should I focus?"
;;;
;;; --- GPA forecast ---
;;;   (gpa-forecast 3.2 17
;;;     (list (make-course :name "Pre-Calc" :grade "A-" :credits 4)
;;;           (make-course :name "Physics"  :grade "B+" :credits 4)
;;;           (make-course :name "English"  :grade "A"  :credits 3)))


;;; ==================================================================
;;; 10. CHALLENGES
;;; ==================================================================
;;;
;;; Challenge 1: HONOR ROLL CHECK
;;;   Write (honor-roll-p courses) that returns T if GPA >= 3.5.
;;;   Also check that no individual grade is below B-.
;;;
;;; Challenge 2: WORST-CASE / BEST-CASE
;;;   Write (gpa-range courses) that shows your GPA if you get
;;;   the worst possible grade (D) vs best (A+) in each remaining
;;;   course. Show the range.
;;;
;;; Challenge 3: GRADE DISTRIBUTION
;;;   Write (grade-distribution courses) that counts how many
;;;   A's, B's, C's, D's, and F's you have, and prints a bar chart.
;;;
;;; Challenge 4: SMART SCHEDULE
;;;   Given a list of available courses (with expected difficulty),
;;;   write a function that picks the best combination to maximize
;;;   your GPA while meeting credit requirements.
;;;
;;; Challenge 5: MULTI-SEMESTER WHAT-IF
;;;   Extend what-if to work across multiple future semesters.
;;;   "If I get all A's next semester and B+'s the semester after,
;;;   what's my cumulative GPA after 4 semesters?"
