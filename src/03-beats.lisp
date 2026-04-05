;;;; ================================================================
;;;; 03-beats.lisp -- A Beat-Making DSL in Common Lisp
;;;; ================================================================
;;;;
;;;; WHAT YOU'LL LEARN:
;;;;   Lisp concepts:
;;;;     - defmacro          -- writing code that writes code
;;;;     - backquote (`)     -- template syntax for building forms
;;;;     - comma (,)         -- insert a value into a template
;;;;     - comma-at (,@)     -- splice a list into a template
;;;;     - code-as-data      -- the philosophical heart of Lisp
;;;;     - gensym            -- hygienic macros (avoiding variable capture)
;;;;     - symbols as data   -- using symbols like :kick, :snare as values
;;;;     - property lists    -- lightweight key-value structures
;;;;     - case statements   -- multi-branch dispatch on symbols
;;;;     - keyword arguments -- optional named parameters with defaults
;;;;
;;;;   Domain math (music / rhythm):
;;;;     - BPM to milliseconds:  beat-duration-ms = 60000 / BPM
;;;;     - Subdivision:           16th note = beat-duration / 4
;;;;     - Swing:                 offset even-indexed notes by swing%
;;;;         50% = perfectly straight, ~66% = triplet feel
;;;;     - Time signature:        beats per measure, note value
;;;;     - Pattern duration:      beats-in-pattern * beat-duration-ms
;;;;
;;;; HOW TO USE:
;;;;   Load this file in your REPL:
;;;;     (load "src/03-beats.lisp")
;;;;   Then try the expressions in the "TRY THIS" section at the bottom.
;;;;
;;;; ================================================================


;;; ----------------------------------------------------------------
;;; PART 0: THE BIG IDEA -- CODE IS DATA
;;; ----------------------------------------------------------------
;;; In most languages, code and data are completely different things.
;;; In Lisp, code IS data. The expression (+ 1 2) is simultaneously:
;;;   - A function call that returns 3
;;;   - A list of three elements: the symbol +, the number 1, the number 2
;;;
;;; You can QUOTE a list to prevent evaluation:
;;;   '(+ 1 2)  =>  (+ 1 2)   -- just a list, not a calculation
;;;
;;; This means you can write programs that MANIPULATE other programs,
;;; because programs are just lists. That is what macros do.


;;; ----------------------------------------------------------------
;;; PART 1: Building Blocks -- Functions First
;;; ----------------------------------------------------------------
;;; Before we get to macros, we need plain functions. A macro is
;;; only worth writing when a function CAN'T do what you need --
;;; namely, when you need to control evaluation or generate new
;;; syntax. We build the computational foundation first.


;; --- BPM to Milliseconds ---
;; The fundamental conversion in all rhythm programming.
;; A beat at 120 BPM lasts 500ms. At 60 BPM, exactly 1000ms (one second).
;;
;; LISP CONCEPT: This is a plain function. `defun` defines it.
;; The `/` is just division -- Lisp uses prefix notation for everything,
;; including arithmetic: (/ 60000 120) means 60000 / 120.

(defun bpm->ms (bpm)
  "Convert beats-per-minute to milliseconds-per-beat.
   Formula: 60000 / BPM (there are 60000 ms in one minute)."
  (/ 60000.0 bpm))


;; --- Subdivision ---
;; A quarter note at 120 BPM = 500ms. Divide that into 4 for 16th notes
;; (125ms each). This is how drum machines slice time.
;;
;; LISP CONCEPT: `loop` with `for` and `collect` builds a list.
;; (loop for i from 0 below 4 collect (* i 125))  =>  (0 125 250 375)
;; Each `collect` appends to the result list automatically.

(defun subdivide (duration divisions)
  "Split a beat DURATION into DIVISIONS equal parts.
   Returns a list of timestamps (offsets from zero).
   Example: (subdivide 500 4) => (0.0 125.0 250.0 375.0)"
  (let ((step (/ (float duration) divisions)))
    ;; `let` creates a local variable. `step` is the gap between hits.
    ;; We use `loop` to count from 0 to (divisions - 1), collecting
    ;; each timestamp into a list.
    (loop for i from 0 below divisions
          collect (* i step))))


;; --- Apply Swing ---
;; Swing is what makes a beat "groove" instead of sounding robotic.
;; In straight time, notes land on a perfect grid. Swing pushes
;; every other note later in time.
;;
;; At 50% swing, notes are evenly spaced (straight).
;; At 66.7% swing, you get a triplet shuffle (like jazz or hip-hop).
;; The formula: shift odd-indexed notes by (swing% - 0.5) * step-size * 2.
;;
;; LISP CONCEPT: `let*` is like `let`, but each binding can see the
;; previous ones. Regular `let` evaluates all bindings in parallel
;; (conceptually). `oddp` returns T for odd numbers.

(defun apply-swing (timestamps swing-percent)
  "Apply swing to a list of TIMESTAMPS. SWING-PERCENT ranges 0.0-1.0.
   0.5 = straight, 0.667 = triplet feel. Even-indexed hits stay put;
   odd-indexed hits get pushed later.
   Example: (apply-swing '(0 125 250 375) 0.667)"
  (if (< (length timestamps) 2)
      timestamps  ; Can't swing fewer than 2 notes
      (let* ((step (- (second timestamps) (first timestamps)))
             (swing-offset (* step (- swing-percent 0.5) 2)))
        ;; Loop through each timestamp with its index.
        ;; Odd-indexed notes get the swing offset added.
        (loop for time in timestamps
              for i from 0
              collect (if (oddp i)
                         (+ time swing-offset)
                         time)))))


;; --- Sound Symbol Helpers ---
;; We represent drum sounds as Lisp SYMBOLS: :kick, :snare, :hihat, etc.
;; Symbols are one of Lisp's great ideas -- they are interned, unique,
;; fast to compare, and self-documenting. A keyword symbol (starting
;; with :) is accessible from any package.
;;
;; LISP CONCEPT: `case` dispatches on a value, like switch/case in
;; other languages, but it compares with `eql` (identity for symbols).
;; The `otherwise` clause is the default.

(defun sound-short-name (sound)
  "Return a single-character abbreviation for a drum SOUND symbol.
   Used for grid display."
  (case sound
    (:kick    "K")
    (:snare   "S")
    (:hihat   "H")
    (:clap    "C")
    (:tom     "T")
    (:ride    "R")
    (:crash   "!")
    (:cowbell "B")
    (:rest    ".")
    (otherwise (string (char (symbol-name sound) 0)))))
    ;; `symbol-name` returns the string name of a symbol.
    ;; `char` gets a character from a string. `string` converts it back.
    ;; So for an unknown sound, we just use its first letter.


;;; ----------------------------------------------------------------
;;; PART 2: Property Lists -- Lisp's Lightweight Data Structures
;;; ----------------------------------------------------------------
;;; A property list (plist) is a flat list alternating keys and values:
;;;   (:sound :kick :time-ms 0.0)
;;; You read values with (getf plist :key).
;;;
;;; Plists are NOT hash tables -- they are just lists, searched linearly.
;;; For small records (like our beat events), they are perfect: simple,
;;; readable, and they print nicely in the REPL.

(defun make-beat-event (sound time-ms)
  "Create a beat event as a property list.
   A plist is just a flat list: (:key1 val1 :key2 val2 ...).
   You read it with (getf event :sound) => :kick"
  (list :sound sound :time-ms time-ms))

(defun beat-event-sound (event)
  "Get the sound from a beat EVENT plist."
  ;; `getf` searches a plist for a key and returns its value.
  ;; It is like a tiny, zero-overhead dictionary lookup.
  (getf event :sound))

(defun beat-event-time (event)
  "Get the time-ms from a beat EVENT plist."
  (getf event :time-ms))


;;; ----------------------------------------------------------------
;;; PART 3: THE MACROS -- Lisp's Superpower
;;; ----------------------------------------------------------------
;;;
;;; Here is the big idea: IN LISP, CODE IS DATA.
;;;
;;; When you write (+ 1 2), that is a list with three elements:
;;; the symbol +, the number 1, and the number 2. Before Lisp
;;; evaluates it, it is just a list. You can build that list
;;; yourself and ask Lisp to evaluate it.
;;;
;;; A MACRO is a function that runs at COMPILE TIME. It receives
;;; your source code as data (unevaluated lists and symbols),
;;; transforms it, and returns new source code that Lisp then
;;; compiles/evaluates.
;;;
;;; Think of it as a code template engine built into the language.
;;; The backquote (`) creates a template.
;;; The comma (,) inserts a value into the template.
;;; The comma-at (,@) splices a list into the template.
;;;
;;; Example:
;;;   (let ((x 42))
;;;     `(the answer is ,x))          => (THE ANSWER IS 42)
;;;     `(numbers ,@(list 1 2 3)))    => (NUMBERS 1 2 3)
;;;
;;; The difference between , and ,@:
;;;   ,x   inserts x as a single element
;;;   ,@x  splices x -- the elements of x are inserted individually
;;;
;;;   `(a ,(list 1 2 3) b)   => (A (1 2 3) B)    -- list nested inside
;;;   `(a ,@(list 1 2 3) b)  => (A 1 2 3 B)      -- list contents merged in


;; --- beat-pattern: THE teaching macro ---
;; This is the centerpiece. It transforms:
;;
;;   (beat-pattern 120 :kick :snare :kick :kick)
;;
;; into a list of beat events:
;;
;;   ((:SOUND :KICK :TIME-MS 0.0)
;;    (:SOUND :SNARE :TIME-MS 500.0)
;;    (:SOUND :KICK :TIME-MS 1000.0)
;;    (:SOUND :KICK :TIME-MS 1500.0))
;;
;; WHY A MACRO, NOT A FUNCTION?
;; We COULD write this as a function that takes a list of symbols.
;; But as a macro, we get nicer syntax -- no quoting needed.
;; You write (beat-pattern 120 :kick :snare) instead of
;; (make-beat-pattern 120 '(:kick :snare)). The macro receives
;; :kick and :snare as unevaluated symbols and builds the code
;; that creates the event list.
;;
;; LISP CONCEPT: `defmacro` -- the &body parameter captures all
;; remaining forms. The backquote template builds a `list` call,
;; and `loop` at macro-expansion time generates the individual
;; `make-beat-event` calls.
;;
;; GENSYM: `gensym` creates a unique symbol that can never collide
;; with user code. This is called a HYGIENIC macro -- it avoids
;; accidentally capturing a variable from the calling code.
;; Without gensym, if the user had a variable named `beat-dur`,
;; our macro could silently shadow it and cause baffling bugs.

(defmacro beat-pattern (bpm &body pattern)
  "Create a beat pattern from BPM and a sequence of sound symbols.
   Usage: (beat-pattern 120 :kick :snare :kick :kick)
   Each symbol becomes one beat at the given BPM."
  (let ((beat-dur-sym (gensym "BEAT-DUR")))
    ;; The backquote below creates our code template.
    ;; Everything inside ` is literal code, EXCEPT:
    ;;   ,bpm           -- inserts the BPM value
    ;;   ,beat-dur-sym  -- inserts our gensym'd variable name
    ;;   ,@(...)        -- splices in generated code
    `(let ((,beat-dur-sym (bpm->ms ,bpm)))
       ;; At macro-expansion time, we loop over the pattern and
       ;; generate a (make-beat-event ...) call for each sound.
       (list
        ,@(loop for sound in pattern
                for i from 0
                collect `(make-beat-event ',sound
                                          (* ,i ,beat-dur-sym)))))))

;; TIP: Use macroexpand-1 to SEE what a macro generates:
;;   (macroexpand-1 '(beat-pattern 120 :kick :snare :hihat :kick))
;; This is one of Lisp's killer features -- total transparency.
;; You can always inspect the generated code.


;; --- drum-sequence: Multi-measure patterns ---
;; A more advanced macro that supports measures separated by the
;; pipe symbol. This shows how macros can implement custom syntax:
;;
;;   (drum-sequence 120
;;     :kick :snare :kick :kick BAR :kick :snare :hihat :kick)
;;
;; LISP READER LESSON: The | character is special in Common Lisp.
;; It is a "multiple escape" character -- |foo bar| creates a symbol
;; named "foo bar" (with the space). To use a literal pipe as a
;; symbol name, you write |\|| (outer pipes are escape delimiters,
;; inner \| is the escaped pipe). For readability, we also accept
;; the symbol BAR as a measure separator.
;;
;; LISP CONCEPT: Macros can implement ANY syntax you want. The
;; BAR separator does not exist in Lisp -- we invented it right here.
;; This is what people mean when they say Lisp is a "programmable
;; programming language."

(defun measure-separator-p (item)
  "Check if ITEM is a measure separator symbol (BAR or the pipe symbol).
   `symbolp` checks that the item is a symbol before we call
   `symbol-name`. We accept both BAR and the pipe character."
  (and (symbolp item)
       (let ((name (symbol-name item)))
         (or (string= name "BAR")
             (string= name "|")))))

(defun split-measures (pattern)
  "Split a PATTERN list on separator symbols into a list of measures.
   Example: (:kick :snare BAR :hihat :kick) => ((:kick :snare) (:hihat :kick))
   This is a helper for drum-sequence -- it runs at macro-expansion time."
  ;; We accumulate sounds into `current-measure`, and when we hit a
  ;; separator, we push the finished measure onto `measures` and start fresh.
  (let ((measures '())
        (current-measure '()))
    (dolist (item pattern)
      ;; `dolist` iterates over a list. It is simpler than `loop`
      ;; for straightforward iteration.
      (if (measure-separator-p item)
          ;; `nreverse` destructively reverses a list (efficient, since
          ;; we built it backwards with `push`).
          (progn
            (push (nreverse current-measure) measures)
            (setf current-measure '()))
          ;; `push` adds to the FRONT of a list (it is O(1)).
          ;; That is why we reverse at the end.
          (push item current-measure)))
    ;; Don't forget the last measure (no trailing separator).
    (when current-measure
      (push (nreverse current-measure) measures))
    (nreverse measures)))

(defmacro drum-sequence (bpm &body pattern)
  "Create a multi-measure drum sequence. Use BAR to separate measures.
   Usage: (drum-sequence 120
            :kick :snare :kick :kick BAR :kick :snare :hihat :kick)
   Returns a flat list of beat events with correct timing across measures."
  (let ((beat-dur-sym (gensym "BEAT-DUR"))
        (measures (split-measures pattern)))
    ;; The outer let computes beat duration once at runtime.
    ;; Then we generate all the make-beat-event calls at macro-expansion time.
    `(let ((,beat-dur-sym (bpm->ms ,bpm)))
       (list
        ,@(let ((global-beat 0))
            ;; This loop runs at MACRO-EXPANSION TIME (compile time).
            ;; It builds the list of forms that will appear in the
            ;; generated code.
            (loop for measure in measures
                  append
                  (loop for sound in measure
                        for beat-index = global-beat then (1+ beat-index)
                        collect `(make-beat-event ',sound
                                                  (* ,beat-index ,beat-dur-sym))
                        ;; `do` lets us run side effects inside a loop clause.
                        do (incf global-beat))))))))


;;; ----------------------------------------------------------------
;;; PART 4: Visualization -- Print the Beat
;;; ----------------------------------------------------------------

(defun print-pattern (pattern)
  "Print an ASCII timeline of a beat PATTERN.
   Each event shows its time and sound on a horizontal line."
  (format t "~%~A~%" (make-string 40 :initial-element #\-))
  (format t "  BEAT TIMELINE~%")
  (format t "~A~%" (make-string 40 :initial-element #\-))
  ;; `dolist` walks through each event in the pattern.
  (dolist (event pattern)
    (let ((sound (beat-event-sound event))
          (time  (beat-event-time event)))
      ;; `format` is Lisp's printf on steroids.
      ;; ~7,1F = floating point, 7 chars wide, 1 decimal place
      ;; ~A    = print anything human-readably (like toString)
      ;; ~%    = newline
      (format t "  ~7,1Fms  |~A| ~A~%"
              time
              (sound-short-name sound)
              sound)))
  (format t "~A~%" (make-string 40 :initial-element #\-))
  (values))  ; Return no values -- this is for side effects only.


(defun collect-unique-sounds (pattern)
  "Return a list of unique sound symbols in PATTERN, in first-seen order.
   Skips :rest."
  ;; `remove-duplicates` keeps only unique items. `:key` extracts what
  ;; to compare, `:from-end t` keeps the FIRST occurrence (not last).
  (remove :rest
          (remove-duplicates (mapcar #'beat-event-sound pattern)
                             :from-end t)))

(defun print-grid (pattern &key (steps 16) (bpm 120))
  "Print a TR-808-style grid. Each row is an instrument, each column is
   a time step. 'x' = hit, '.' = silence.
   Example output:
     BPM: 120 | Steps: 16
     K: x . . . x . . . x . . . x . . .
     S: . . . . x . . . . . . . x . . .
     H: x x x x x x x x x x x x x x x x

   KEYWORD ARGUMENTS (&key) let callers specify named optional parameters:
     (print-grid my-pattern :steps 8 :bpm 140)
   If omitted, they use the defaults specified after the parameter name."
  (when (null pattern) (return-from print-grid nil))
  (let* ((beat-dur (bpm->ms bpm))
         (step-dur (/ beat-dur (/ steps 4.0)))  ; Assume 4 steps per beat
         (sounds (collect-unique-sounds pattern))
         ;; Build a hash table mapping (sound, step-index) to T.
         ;; This lets us quickly check if a sound plays at a given step.
         (grid (make-hash-table :test 'equal)))
    ;; Populate the grid: for each event, figure out which step it falls on.
    (dolist (event pattern)
      (let* ((sound (beat-event-sound event))
             (time  (beat-event-time event))
             ;; `round` does rounding; `min` clamps to valid range.
             (step  (min (1- steps) (round (/ time step-dur)))))
        (unless (eq sound :rest)
          ;; `setf` + `gethash` sets a hash table entry.
          (setf (gethash (list sound step) grid) t))))
    ;; Print the grid header.
    (format t "~%  BPM: ~A | Steps: ~A~%" bpm steps)
    (format t "  ~A~%" (make-string (+ 4 (* steps 2)) :initial-element #\-))
    ;; Print one row per instrument.
    (dolist (sound sounds)
      (format t "  ~A: " (sound-short-name sound))
      (dotimes (step steps)
        ;; `gethash` returns the value and a second value (found-p).
        ;; We only care whether the key exists.
        (if (gethash (list sound step) grid)
            (format t "x ")
            (format t ". ")))
      (format t "~%"))
    (format t "  ~A~%" (make-string (+ 4 (* steps 2)) :initial-element #\-))
    (values)))


;;; ----------------------------------------------------------------
;;; PART 5: Euclidean Rhythms -- A Real Music Algorithm
;;; ----------------------------------------------------------------
;;; The Euclidean algorithm (yes, THAT Euclid -- GCD) can generate
;;; rhythms. Distribute HITS as evenly as possible across STEPS.
;;;
;;; (euclidean-rhythm 3 8) => (1 0 0 1 0 0 1 0)
;;;   -- 3 hits in 8 steps, spaced as evenly as possible
;;;
;;; This produces rhythms found worldwide:
;;;   (3 8)  = Cuban tresillo
;;;   (5 8)  = Cuban cinquillo
;;;   (7 16) = West African bell pattern
;;;   (4 12) = standard 4-on-the-floor
;;;
;;; The algorithm is Bjorklund's method, which is equivalent to
;;; Bresenham's line-drawing algorithm (and Euclid's GCD).

(defun euclidean-rhythm (hits steps)
  "Generate a Euclidean rhythm: distribute HITS evenly across STEPS.
   Returns a list of 1 (hit) and 0 (rest).
   Examples:
     (euclidean-rhythm 3 8)  => (1 0 0 1 0 0 1 0)  ; tresillo
     (euclidean-rhythm 5 8)  => (1 0 1 0 1 1 0 1)  ; cinquillo"
  (when (zerop steps) (return-from euclidean-rhythm '()))
  (when (>= hits steps) (return-from euclidean-rhythm
                          (make-list steps :initial-element 1)))
  ;; Euclidean distribution via modular arithmetic:
  ;; A hit lands at position i when (mod (* i hits) steps) < hits.
  ;; Think of it as: place HITS points evenly around a circle of
  ;; STEPS positions. Each position i maps to angle (i * hits) on
  ;; the circle. If the fractional part (mod) falls within the first
  ;; `hits` slots, we place a hit. This always starts with a hit at
  ;; position 0 (since mod(0, steps) = 0, and 0 < hits when hits > 0).
  ;; No floating point needed -- pure integer modular arithmetic.
  (loop for i from 0 below steps
        collect (if (< (mod (* i hits) steps) hits)
                    1
                    0)))


(defun apply-euclidean (sound hits steps bpm)
  "Generate a beat pattern from a Euclidean rhythm.
   Returns a list of beat events where 1 positions get SOUND
   and 0 positions get :rest.
   Example: (apply-euclidean :kick 3 8 120)"
  (let ((rhythm (euclidean-rhythm hits steps))
        (step-dur (/ (bpm->ms bpm) (/ steps 4.0))))
    (loop for hit-val in rhythm
          for i from 0
          collect (make-beat-event (if (= hit-val 1) sound :rest)
                                   (* i step-dur)))))


;;; ----------------------------------------------------------------
;;; PART 6: Combining Patterns -- Layering the Beat
;;; ----------------------------------------------------------------
;;; A real beat has multiple instruments playing simultaneously.
;;; We merge pattern lists and sort by time.

(defun merge-patterns (&rest patterns)
  "Merge multiple beat patterns into one, sorted by time.
   Usage: (merge-patterns kick-pattern snare-pattern hihat-pattern)
   The &rest parameter collects all arguments into a list --
   you can pass any number of patterns."
  ;; `apply #'append` flattens one level of nesting.
  ;; `stable-sort` preserves order of equal elements (important
  ;; so instruments at the same time keep their original ordering).
  ;; `#'<` is a function reference -- shorthand for (function <).
  (stable-sort (copy-list (apply #'append patterns))
               #'<
               :key #'beat-event-time))

(defun remove-rests (pattern)
  "Remove :rest events from a pattern. Clean up for display."
  ;; `remove-if` keeps items where the predicate returns NIL.
  ;; `lambda` creates an anonymous function right here.
  (remove-if (lambda (event)
               (eq (beat-event-sound event) :rest))
             pattern))


;;; ----------------------------------------------------------------
;;; PART 7: One More Macro -- `defbeat`
;;; ----------------------------------------------------------------
;;; This macro lets you define named, reusable beat patterns.
;;; It shows how macros compose with functions and create new
;;; top-level definitions.

(defmacro defbeat (name bpm &body pattern)
  "Define a named beat pattern as a global variable.
   Usage: (defbeat my-groove 120 :kick :rest :snare :kick)
   This expands to a defparameter + beat-pattern, creating a
   variable *MY-GROOVE* that holds the pattern.

   LISP CONVENTION: Global/special variables are named with
   'earmuffs' -- *asterisks* -- to signal they are dynamic."
  ;; `intern` + `format` builds the *EARMUFFED* variable name.
  ;; `string-upcase` + `symbol-name` gets the string form.
  (let ((var-name (intern (format nil "*~A*" (symbol-name name)))))
    ;; The expansion defines a global variable with the pattern.
    `(progn
       (defparameter ,var-name
         (beat-pattern ,bpm ,@pattern)
         ,(format nil "Beat pattern '~A' at ~A BPM" name bpm))
       ;; Return the variable name so the REPL shows what was defined.
       ',var-name)))


;;; ----------------------------------------------------------------
;;; PART 8: Time Signature Utilities
;;; ----------------------------------------------------------------

(defun beats-per-measure (time-sig)
  "Extract beats from a time signature given as a list (beats note-value).
   Example: (beats-per-measure '(4 4)) => 4"
  ;; `first` and `second` access list elements -- they are just
  ;; synonyms for `car` and `cadr`, the classic Lisp accessors.
  (first time-sig))

(defun note-value (time-sig)
  "Extract the note value from a time signature.
   Example: (note-value '(3 4)) => 4 (meaning quarter note gets one beat)"
  (second time-sig))

(defun measure-duration-ms (bpm time-sig)
  "Calculate how long one measure lasts in milliseconds.
   Formula: beats-per-measure * (4 / note-value) * beat-duration-ms
   Example: (measure-duration-ms 120 '(4 4)) => 2000.0
   In 3/4 time at 120 BPM: (measure-duration-ms 120 '(3 4)) => 1500.0"
  (* (beats-per-measure time-sig)
     (/ 4 (note-value time-sig))
     (bpm->ms bpm)))

(defun pattern-duration-ms (pattern)
  "Calculate the last trigger time of a pattern in ms.
   Returns the time of the last event."
  (if (null pattern)
      0
      ;; `reduce` folds a function across a list. #'max finds the
      ;; largest value. `:key` extracts the value to compare.
      (reduce #'max pattern :key #'beat-event-time)))


;;; ================================================================
;;; TRY THIS -- Copy-paste these into your REPL
;;; ================================================================

#|
;;; --- Basic conversions ---
(bpm->ms 120)                          ; => 500.0 (half a second per beat)
(bpm->ms 60)                           ; => 1000.0 (one second per beat)
(bpm->ms 140)                          ; => ~428.6ms (drum & bass tempo)

;;; --- Subdivision ---
(subdivide (bpm->ms 120) 4)            ; => (0.0 125.0 250.0 375.0) -- 16th notes
(subdivide (bpm->ms 120) 3)            ; => triplets

;;; --- Swing it ---
(apply-swing (subdivide (bpm->ms 120) 4) 0.5)    ; Straight -- no change
(apply-swing (subdivide (bpm->ms 120) 4) 0.667)  ; Triplet swing

;;; --- Your first beat ---
(beat-pattern 120 :kick :snare :kick :kick)
;; => ((:SOUND :KICK :TIME-MS 0.0) (:SOUND :SNARE :TIME-MS 500.0) ...)

;;; --- SEE the macro expansion (this is Lisp's superpower!) ---
(macroexpand-1 '(beat-pattern 120 :kick :snare :hihat :kick))
;; See the actual code the macro generates. No magic -- just lists.

;;; --- Print the timeline ---
(print-pattern (beat-pattern 120 :kick :snare :kick :kick))

;;; --- Multi-measure sequence (BAR separates measures) ---
(print-pattern (drum-sequence 120
                 :kick :hihat :snare :hihat BAR :kick :hihat :snare :kick))

;;; --- See the drum-sequence macro expansion too ---
(macroexpand-1 '(drum-sequence 120 :kick :snare BAR :hihat :kick))

;;; --- Euclidean rhythms ---
(euclidean-rhythm 3 8)                 ; => (1 0 0 1 0 0 1 0) -- tresillo
(euclidean-rhythm 5 8)                 ; => Cuban cinquillo
(euclidean-rhythm 4 12)               ; => 4-on-the-floor in 12 steps
(euclidean-rhythm 7 16)               ; => West African bell

;;; --- Build a full beat with Euclidean rhythms ---
(let* ((kick  (apply-euclidean :kick  4 16 120))
       (snare (apply-euclidean :snare 2 16 120))
       (hihat (apply-euclidean :hihat 7 16 120))
       (beat  (remove-rests (merge-patterns kick snare hihat))))
  (print-grid beat :steps 16 :bpm 120))

;;; --- TR-808 style grid output will look like ---
;;; K: x . . . x . . . x . . . x . . .
;;; S: . . . . . . . . x . . . . . . .
;;; H: x . . x . x . x . . x . x . x .

;;; --- Named beats with defbeat ---
(defbeat four-on-floor 120 :kick :rest :kick :rest)
(print-pattern *FOUR-ON-FLOOR*)

;;; --- See defbeat macro expansion ---
(macroexpand-1 '(defbeat groovy 140 :kick :snare :kick :kick))

;;; --- Time signature math ---
(measure-duration-ms 120 '(4 4))      ; => 2000.0 (standard 4/4)
(measure-duration-ms 120 '(3 4))      ; => 1500.0 (waltz time)
(measure-duration-ms 120 '(7 8))      ; => 1750.0 (progressive rock!)

;;; --- Combine everything: a boom-bap beat ---
(let* ((bpm 90)
       ;; Lay down the foundation
       (kick-pattern  (beat-pattern bpm :kick :rest :rest :kick
                                        :rest :rest :kick :rest))
       (snare-pattern (beat-pattern bpm :rest :rest :snare :rest
                                        :rest :rest :snare :rest))
       ;; Euclidean hi-hats for flavor
       (hihat-pattern (apply-euclidean :hihat 5 8 bpm))
       ;; Merge and clean up
       (full-beat (remove-rests (merge-patterns kick-pattern
                                                snare-pattern
                                                hihat-pattern))))
  (print-pattern full-beat)
  (print-grid full-beat :steps 8 :bpm bpm))
|#


;;; ================================================================
;;; CHALLENGES -- Modify and extend!
;;; ================================================================

#|
;;; CHALLENGE 1: Velocity (dynamics)
;;; Add a :velocity field (0.0-1.0) to beat events. Modify
;;; make-beat-event to accept an optional velocity argument.
;;; Update print-grid to show velocity: 'X' for loud, 'x' for
;;; medium, 'o' for soft (ghost notes are a real drumming technique).

;;; CHALLENGE 2: Rotation
;;; Write (rotate-rhythm rhythm n) that shifts a Euclidean rhythm
;;; by n steps. Rotating Euclidean rhythms produces interesting
;;; variations -- (euclidean-rhythm 3 8) rotated by 1 gives the
;;; "son clave" pattern used in Afro-Cuban music.
;;; Hint: use `append`, `subseq`, and `length`.

;;; CHALLENGE 3: A `with-tempo` macro
;;; Write a macro that sets a dynamic variable *current-bpm* and
;;; lets you write beats without repeating the BPM:
;;;   (with-tempo 120
;;;     (beat :kick :snare :kick :kick))
;;; This teaches dynamic (special) variables and `let` binding them.

;;; CHALLENGE 4: Pattern algebra
;;; Implement (pattern-repeat pattern n) to loop a pattern n times,
;;; adjusting all timestamps. Then try:
;;;   (pattern-repeat (beat-pattern 120 :kick :snare) 4)

;;; CHALLENGE 5: Export to text
;;; Write (export-pattern pattern filename) that writes the pattern
;;; to a file in a simple text format. This teaches `with-open-file`
;;; and `format` to streams -- real I/O in Lisp.

;;; CHALLENGE 6: The ultimate macro
;;; Write a `defsong` macro that defines an entire song structure:
;;;   (defsong my-song 120
;;;     (intro  4 :kick :rest :hihat :rest)
;;;     (verse  8 :kick :snare :hihat :hihat)
;;;     (chorus 4 :kick :snare :crash :snare))
;;; Where the number is how many times to repeat each section.
;;; This will test everything you have learned about macros.
|#


;;; ================================================================
;;; KEY TAKEAWAYS
;;; ================================================================
;;;
;;; 1. CODE IS DATA: (+ 1 2) is a list. Macros manipulate these lists.
;;;    This is not just a feature -- it is why Lisp is fundamentally
;;;    different from other languages.
;;;
;;; 2. MACROS vs FUNCTIONS: Use functions by default. Reach for macros
;;;    only when you need to:
;;;      - Control evaluation (delay or skip evaluation of arguments)
;;;      - Create new syntax (like our BAR measure separator)
;;;      - Generate repetitive code at compile time
;;;
;;; 3. BACKQUOTE IS A TEMPLATE: ` creates the structure, , fills in
;;;    values, ,@ splices in lists. Master this and you master macros.
;;;
;;; 4. GENSYM PREVENTS BUGS: Always use gensym for local variables in
;;;    macro expansions. Variable capture is a real, subtle bug class.
;;;
;;; 5. MACROEXPAND-1 IS YOUR DEBUGGER: Always inspect what your macros
;;;    generate. If the expansion looks wrong, the macro is wrong.
;;;
;;; 6. PROPERTY LISTS are great for small, ad-hoc data structures.
;;;    No need to define a class or struct for simple records.
;;;
;;; 7. SYMBOLS ARE DATA: :kick is not a string -- it is an interned
;;;    symbol. Fast to compare, meaningful in code, perfect for
;;;    representing categories and enumerations.
;;; ================================================================
