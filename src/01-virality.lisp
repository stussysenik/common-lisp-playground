;;;; ============================================================
;;;; 01-virality.lisp -- Social Media Virality Engine
;;;; ============================================================
;;;;
;;;; WHAT YOU'LL LEARN (Lisp concepts):
;;;;   - defun         : how to define named functions
;;;;   - parameters    : how functions receive inputs
;;;;   - arithmetic    : +  *  /  expt  (exponentiation)
;;;;   - let           : creating local variables that exist only inside a block
;;;;   - defvar/defparameter : creating global constants and defaults
;;;;   - lambda        : anonymous (unnamed) throw-away functions
;;;;   - mapcar        : apply a function to EVERY element of a list
;;;;   - reduce        : collapse a list down to a single value
;;;;   - format        : printing formatted text (Lisp's printf)
;;;;   - property lists: lightweight key-value data (like mini JSON objects)
;;;;
;;;; WHAT YOU'LL LEARN (domain math):
;;;;   - Viral scoring with weighted interactions
;;;;   - Engagement rate calculation
;;;;   - Exponential time-decay (things go stale!)
;;;;   - Compound growth (how follower counts snowball)
;;;;   - Comparing and ranking posts
;;;;
;;;; Load this file in your REPL:
;;;;   (load "src/01-virality.lisp")
;;;; Then try the expressions at the bottom!
;;;; ============================================================


;;; ------------------------------------------------------------------
;;; 0. GLOBAL PARAMETERS
;;; ------------------------------------------------------------------
;;; `defparameter` creates a global variable that you can change later.
;;; Unlike `defvar` (which only sets the value ONCE), `defparameter`
;;; will always update the value when you reload the file.  We use it
;;; for tuning knobs we might want to tweak during a REPL session.

(defparameter *like-weight*    1.0
  "How much a single 'like' contributes to virality.
Every post gets tons of likes, so they count the least.")

(defparameter *comment-weight* 2.0
  "Comments require effort -- someone typed words! -- so they
count double compared to a simple like.")

(defparameter *share-weight*   5.0
  "Shares broadcast your post to an entirely new audience.
That's the holy grail of virality, so they count the most.")

(defparameter *decay-exponent* 1.5
  "Controls how aggressively a post's score drops over time.
Higher = faster decay.  The value 1.5 means time hurts a lot
but not as brutally as squaring (2.0).")

;;; `defvar` is the gentler cousin of `defparameter`.  If the variable
;;; already exists, `defvar` leaves it alone.  Good for things you
;;; set once and don't want accidentally overwritten on reload.

(defvar *default-half-life* 24.0
  "Default half-life in hours for time-decay calculations.
After 24 hours a post retains half its original score.")


;;; ------------------------------------------------------------------
;;; 1. BUILDING BLOCKS -- small functions, big ideas
;;; ------------------------------------------------------------------

;;; --- viral-score ------------------------------------------------
;;; `defun` is how you create a named function in Lisp.
;;; The general shape is:
;;;   (defun NAME (PARAM1 PARAM2 ...) BODY)
;;;
;;; Inside the body, arithmetic looks different from math class:
;;;   math class:  a + b * c
;;;   Lisp:        (+ a (* b c))
;;; The operator always comes FIRST inside the parentheses.
;;; This is called "prefix notation" and it means you never need
;;; to remember order-of-operations rules -- it's always explicit.

(defun viral-score (likes comments shares hours)
  "Calculate a virality score for a social-media post.

Formula:
  (likes * 1.0 + comments * 2.0 + shares * 5.0)
  -----------------------------------------------
              hours-since-post ^ 1.5

The numerator rewards engagement (shares >> comments >> likes).
The denominator punishes old posts -- newer posts score higher."
  ;; `let` creates LOCAL variables.  They only exist between the
  ;; opening and closing parentheses of the `let` block.
  ;; Think of them like scratch paper you throw away afterward.
  (let ((weighted-interactions (+ (* likes    *like-weight*)
                                  (* comments *comment-weight*)
                                  (* shares   *share-weight*)))
        ;; `max` ensures we never divide by zero or get a negative
        ;; time value.  A post that's 0 hours old counts as 0.1h.
        (safe-hours (max hours 0.1)))
    ;; `expt` is Lisp for exponentiation: (expt base power)
    ;; So (expt 4 1.5) = 4^1.5 = 8.0
    (/ weighted-interactions
       (expt safe-hours *decay-exponent*))))


;;; --- engagement-rate --------------------------------------------
;;; This is the simplest meaningful metric: what fraction of your
;;; followers actually did something with your post?

(defun engagement-rate (interactions followers)
  "Return engagement as a ratio (0.0 to 1.0+).
INTERACTIONS is the total count of likes + comments + shares.
FOLLOWERS is how many people follow the account.

An engagement rate above 0.05 (5%) is considered excellent
on most platforms."
  ;; We guard against zero followers to avoid a division-by-zero error.
  ;; `if` is Lisp's simplest conditional:
  ;;   (if TEST THEN-FORM ELSE-FORM)
  (if (zerop followers)
      0.0
      (/ (float interactions) (float followers))))


;;; --- time-decay -------------------------------------------------
;;; Real content doesn't just lose points linearly -- it decays
;;; exponentially, like radioactive material.  After one half-life
;;; the score is halved; after two half-lives it's at 25%, etc.

(defun time-decay (score half-life hours)
  "Apply exponential decay to SCORE.

  result = score * (0.5 ^ (hours / half-life))

HALF-LIFE is how many hours until the score drops to 50%.
HOURS is how long since the event.

Example: a score of 100 with a 24-hour half-life after 48 hours
         = 100 * 0.5^2 = 25."
  ;; `expt` again -- raising 0.5 to a fractional power gives us
  ;; the smooth exponential curve that makes feeds feel "fresh."
  (* score (expt 0.5 (/ (float hours) (float half-life)))))


;;; --- simulate-growth --------------------------------------------
;;; If you gain followers at a steady daily percentage, your total
;;; grows via compound interest -- the same math behind savings
;;; accounts and population growth.

(defun simulate-growth (initial-followers daily-rate days)
  "Simulate compound follower growth and return a list of daily totals.

INITIAL-FOLLOWERS : starting count (e.g. 1000)
DAILY-RATE        : fractional daily growth (0.02 = 2% per day)
DAYS              : how many days to simulate

Returns a list of follower counts, one per day.

The formula each day:  followers_tomorrow = followers_today * (1 + rate)

This uses `loop`, one of Lisp's iteration tools.  `loop` reads
almost like English:
  - `for day from 0 below days`  -> count from 0 up to (days - 1)
  - `collect ...`                -> gather each result into a list"
  (loop for day from 0 below days
        ;; `round` turns a float into the nearest integer, because
        ;; you can't have 1032.7 followers -- it's 1033 people.
        collect (round (* initial-followers
                         (expt (+ 1.0 daily-rate) day)))))


;;; ------------------------------------------------------------------
;;; 2. HIGHER-ORDER FUNCTIONS -- functions that use functions
;;; ------------------------------------------------------------------
;;; This is where Lisp gets its superpower.  A "higher-order function"
;;; is a function that takes ANOTHER function as an argument.
;;; `mapcar` and `reduce` are the two you'll use most.

;;; --- compare-posts ----------------------------------------------
;;; We represent each post as a "property list" (plist).  A plist is
;;; just a flat list that alternates between keys and values:
;;;   (:title "My Post" :likes 200 :comments 15 :shares 8 :hours 3)
;;; You read a value with `getf`:
;;;   (getf post :likes)  =>  200

(defun post-viral-score (post)
  "Extract fields from a post plist and compute its viral score.
This is a helper so we don't repeat ourselves in compare-posts."
  (viral-score (getf post :likes)
               (getf post :comments)
               (getf post :shares)
               (getf post :hours)))

(defun compare-posts (posts)
  "Take a list of post plists, sort them by viral score (highest first),
and return the sorted list.

Here's the magic:

  (sort ... #'> :key #'post-viral-score)

Breaking that down:
  sort       -- built-in sorting function (WARNING: destructive -- it
                may modify the original list, so we copy first)
  #'>        -- 'use the > function to compare' (descending order)
  :key       -- 'but first, transform each element with this function'
  #'post-viral-score -- 'that function is post-viral-score'

So Lisp sorts the posts by comparing their viral scores in
descending order.  The #' (sharp-quote) is how you refer to a
function by name when passing it as an argument."
  ;; `copy-list` makes a shallow copy so `sort` doesn't destroy
  ;; the caller's original list.  Always be careful with `sort`!
  (sort (copy-list posts) #'> :key #'post-viral-score))


;;; --- best-posting-time ------------------------------------------
;;; Given posts with a :time-slot field (e.g. "morning", "afternoon"),
;;; figure out which time slot produces the highest average engagement.

(defun best-posting-time (posts)
  "Analyze a list of posts and return the time slot with the highest
average viral score.

This function demonstrates several powerful Lisp ideas at once:

  mapcar  -- apply a function to every element in a list, returning
             a new list of results.  Like 'map' in Python/JS.

  lambda  -- an anonymous function.  Instead of giving it a name with
             `defun`, you write it inline:
               (lambda (x) (* x 2))
             means 'a function that takes x and returns x*2'.

  reduce  -- collapse a list into one value by repeatedly applying
             a two-argument function.  (reduce #'+ '(1 2 3)) = 6."
  ;; Step 1: Collect all unique time slots.
  ;; `remove-duplicates` does what it says; `:test #'string=` tells it
  ;; to compare using string equality (not pointer equality).
  (let* ((time-slots (remove-duplicates
                       (mapcar (lambda (post) (getf post :time-slot))
                               posts)
                       :test #'string=))
         ;; Step 2: For each time slot, compute the average viral score.
         ;; `mapcar` transforms each slot into a (:slot name :avg score) plist.
         (slot-averages
           (mapcar
             (lambda (slot)
               ;; Filter posts to just this slot
               (let* ((slot-posts (remove-if-not
                                    (lambda (post)
                                      (string= (getf post :time-slot) slot))
                                    posts))
                      ;; `mapcar` again! This time we map each post to
                      ;; its viral score, producing a list of numbers.
                      (scores (mapcar #'post-viral-score slot-posts))
                      ;; `reduce` with #'+ sums the list.
                      ;; (reduce #'+ '(10 20 30)) => 60
                      (total  (reduce #'+ scores))
                      (avg    (/ total (length slot-posts))))
                 (list :slot slot :avg avg)))
             time-slots)))
    ;; Step 3: Find the slot with the highest average.
    ;; We sort descending by :avg and take the first one.
    (first (sort slot-averages #'> :key (lambda (s) (getf s :avg))))))


;;; ------------------------------------------------------------------
;;; 3. THE MAIN MODEL -- putting it all together
;;; ------------------------------------------------------------------

(defun analyze-feed (posts &optional (half-life *default-half-life*))
  "Run a full virality analysis on a list of posts and print a report.

This is the payoff -- it combines every function above into one
cohesive analysis.

The &optional keyword means HALF-LIFE has a default value.  If
the caller doesn't provide it, it uses *default-half-life* (24h)."
  ;; `format` is Lisp's Swiss Army knife for output.
  ;; ~%  = newline
  ;; ~a  = print any object in a human-readable way (like toString)
  ;; ~,2f = print a floating-point number with 2 decimal places
  ;; ~d  = print an integer in decimal
  ;; ~30a = print, padding to 30 characters (for aligned columns)
  (format t "~%========================================~%")
  (format t "   SOCIAL MEDIA VIRALITY REPORT~%")
  (format t "========================================~%~%")

  (let ((ranked (compare-posts posts)))
    ;; Print each post with its stats
    (format t "~30a ~10a ~10a ~12a~%"
            "TITLE" "VIRAL" "DECAYED" "ENGAGE%")
    (format t "~30a ~10a ~10a ~12a~%"
            "-----" "-----" "-------" "-------")

    ;; `dolist` iterates over a list.  On each pass, POST is bound
    ;; to the current element.  It's the simplest loop in Lisp.
    (dolist (post ranked)
      (let* ((score     (post-viral-score post))
             (decayed   (time-decay score half-life (getf post :hours)))
             (total-int (+ (getf post :likes)
                           (getf post :comments)
                           (getf post :shares)))
             (followers (getf post :followers 1000))
             (eng       (* 100.0 (engagement-rate total-int followers))))
        (format t "~30a ~10,2f ~10,2f ~10,2f%~%"
                (getf post :title)
                score
                decayed
                eng)))

    ;; Best posting time
    (let ((best-time (best-posting-time posts)))
      (when best-time
        (format t "~%Best time slot: ~a (avg score: ~,2f)~%"
                (getf best-time :slot)
                (getf best-time :avg))))

    ;; Growth simulation for the top post's account
    (let* ((top-post   (first ranked))
           (followers  (getf top-post :followers 1000))
           (growth     (simulate-growth followers 0.02 7)))
      (format t "~%7-day follower projection for \"~a\" (2%/day):~%  "
              (getf top-post :title))
      ;; Print the day-by-day numbers separated by arrows
      (format t "~{~d~^ -> ~}~%" growth)))

  (format t "~%========================================~%")
  (values))  ; return nothing (cleaner REPL output)


;;; ------------------------------------------------------------------
;;; 4. SAMPLE DATA -- realistic posts to play with
;;; ------------------------------------------------------------------

(defparameter *sample-posts*
  (list
    (list :title "10 Lisp tricks"
          :likes 450  :comments 67  :shares 38
          :hours 2    :followers 5000
          :time-slot "morning")

    (list :title "My cat compilation"
          :likes 1200 :comments 89  :shares 210
          :hours 6    :followers 12000
          :time-slot "evening")

    (list :title "Hot take on AI"
          :likes 3400 :comments 520 :shares 95
          :hours 1    :followers 25000
          :time-slot "afternoon")

    (list :title "Recipe: 5min ramen"
          :likes 800  :comments 45  :shares 120
          :hours 12   :followers 8000
          :time-slot "evening")

    (list :title "Unpopular opinion thread"
          :likes 2100 :comments 340 :shares 55
          :hours 4    :followers 15000
          :time-slot "morning")

    (list :title "Sunset photo"
          :likes 600  :comments 12  :shares 25
          :hours 0.5  :followers 3000
          :time-slot "afternoon"))
  "A set of sample posts for testing.  Each post is a property list (plist)
with keys for :title, :likes, :comments, :shares, :hours, :followers,
and :time-slot.")


;;; ==================================================================
;;; 5. TRY THIS! -- paste these into your REPL one at a time
;;; ==================================================================
;;;
;;; First, load the file:
;;;   (load "src/01-virality.lisp")
;;;
;;; --- Basic viral score ---
;;; A post with 500 likes, 30 comments, 10 shares, posted 2 hours ago:
;;;   (viral-score 500 30 10 2)
;;;
;;; --- See how time kills virality ---
;;; Same post but 24 hours later:
;;;   (viral-score 500 30 10 24)
;;;
;;; --- Engagement rate ---
;;; 540 total interactions from an account with 10,000 followers:
;;;   (engagement-rate 540 10000)
;;;   ; => 0.054  (5.4% -- that's great!)
;;;
;;; --- Time decay in action ---
;;; Start with a score of 100, half-life of 24 hours:
;;;   (time-decay 100 24 0)    ; => 100.0   (just posted)
;;;   (time-decay 100 24 24)   ; => 50.0    (one half-life)
;;;   (time-decay 100 24 48)   ; => 25.0    (two half-lives)
;;;   (time-decay 100 24 72)   ; => 12.5    (three half-lives)
;;;
;;; --- Watch followers grow ---
;;; Start with 1000 followers, 3% daily growth, 30 days:
;;;   (simulate-growth 1000 0.03 30)
;;;
;;; --- mapcar demo (apply a function to every element) ---
;;; Double every number in a list:
;;;   (mapcar (lambda (x) (* x 2)) '(1 2 3 4 5))
;;;   ; => (2 4 6 8 10)
;;;
;;; --- reduce demo (collapse a list to one value) ---
;;; Sum a list of numbers:
;;;   (reduce #'+ '(10 20 30 40))
;;;   ; => 100
;;;
;;; --- Score all sample posts ---
;;;   (mapcar (lambda (post)
;;;             (list (getf post :title)
;;;                   (post-viral-score post)))
;;;           *sample-posts*)
;;;
;;; --- Run the full report ---
;;;   (analyze-feed *sample-posts*)
;;;
;;; --- Tweak the weights and re-run ---
;;;   (setf *share-weight* 10.0)    ; shares now worth 10x a like
;;;   (analyze-feed *sample-posts*)
;;;   (setf *share-weight* 5.0)     ; reset to default
;;;
;;; --- Find the best posting time ---
;;;   (best-posting-time *sample-posts*)


;;; ==================================================================
;;; 6. CHALLENGES -- try these yourself!
;;; ==================================================================
;;;
;;; Challenge 1: SENTIMENT BONUS
;;;   Add a :sentiment field to posts (a float from -1.0 to 1.0).
;;;   Modify `viral-score` to multiply the result by (1 + sentiment).
;;;   A positive-sentiment post should score higher; negative, lower.
;;;
;;; Challenge 2: FOLLOWER-WEIGHTED VIRAL SCORE
;;;   A post from a 100-follower account going viral is more impressive
;;;   than one from a 1M-follower account.  Create a new function
;;;   `normalized-viral-score` that divides the viral score by
;;;   (log followers 10) -- the base-10 logarithm of followers.
;;;   Hint: (log 1000 10) => 3.0
;;;
;;; Challenge 3: WEEKLY REPORT
;;;   Write a function (weekly-report posts) that groups posts by
;;;   day (add a :day field like "Mon", "Tue", ...) and prints the
;;;   total engagement for each day.  Use `remove-if-not` to filter.
;;;
;;; Challenge 4: VIRAL THRESHOLD ALERT
;;;   Write (check-viral-alerts posts threshold) that uses `remove-if-not`
;;;   to find posts whose viral-score exceeds THRESHOLD, then prints
;;;   a warning for each one using `format`.
;;;
;;; Challenge 5: DECAY RACE
;;;   Create two posts with different engagement levels.  Use
;;;   `simulate-growth` as inspiration to write a function that
;;;   prints both posts' decayed scores hour-by-hour for 48 hours.
;;;   At what hour does the lower-engagement post overtake?  (It might
;;;   never happen -- that's an interesting result too!)
;;;
;;; Challenge 6: MAPCAR CHAIN
;;;   Using only `mapcar`, `reduce`, and `lambda` (no loops!), write
;;;   a single expression that takes *sample-posts*, extracts the
;;;   :shares from each one, and returns the total shares across all
;;;   posts.  This is the "functional programming" style.
;;;   Hint: (reduce #'+ (mapcar (lambda (p) (getf p :shares)) ...))
