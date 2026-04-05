;;;; ============================================================
;;;; 04-restaurant.lisp -- Restaurant Logistics Optimizer
;;;; ============================================================
;;;;
;;;; WHAT YOU'LL LEARN (Lisp concepts):
;;;;   - defstruct      : create custom data types (like classes, simpler)
;;;;   - association lists (alists) : key-value pairs
;;;;   - reduce         : collapse a list to one value
;;;;   - remove-if / remove-if-not : filter lists
;;;;   - sort           : with custom comparison functions
;;;;   - &key           : named keyword arguments
;;;;   - random         : generate random numbers for simulation
;;;;   - push / pop     : stack operations on lists
;;;;   - dotimes        : simple counted loops
;;;;   - progn          : group multiple expressions into one block
;;;;
;;;; WHAT YOU'LL LEARN (domain math):
;;;;   - Delivery feasibility: N orders, D drivers, T minutes
;;;;   - Kitchen throughput: orders/hour from prep time and stations
;;;;   - Newton's cooling law: temp(t) = ambient + (initial-ambient)*e^(-kt)
;;;;   - Monte Carlo simulation: random arrivals, statistical results
;;;;   - Greedy assignment: nearest-neighbor driver dispatch
;;;;
;;;; Load this file:
;;;;   (load "src/04-restaurant.lisp")
;;;; Then try the expressions at the bottom!
;;;; ============================================================


;;; ------------------------------------------------------------------
;;; 0. DATA STRUCTURES -- defstruct
;;; ------------------------------------------------------------------
;;; `defstruct` creates a new data type with named fields.
;;; It automatically generates:
;;;   - A constructor: (make-order :id 1 :prep-time 8 ...)
;;;   - Accessors:     (order-id my-order) => 1
;;;   - A predicate:   (order-p thing) => T or NIL
;;;   - A copier:      (copy-order my-order) => a new copy
;;;   - A printer:     prints as #S(ORDER :ID 1 :PREP-TIME 8 ...)
;;;
;;; Think of it like a class with only data fields -- no methods.
;;; The methods are separate functions that TAKE the struct as input.

(defstruct order
  "A delivery order with timing and location info."
  (id 0 :type integer)
  (item "pizza" :type string)
  (prep-time 10 :type number)      ; minutes to prepare
  (distance 3.0 :type number)      ; km from restaurant
  (priority :normal :type symbol)  ; :normal, :rush, or :vip
  (timestamp 0 :type number))      ; minute of day order was placed

(defstruct driver
  "A delivery driver with location and availability."
  (id 0 :type integer)
  (name "Driver" :type string)
  (speed 30.0 :type number)        ; km/h average speed
  (available-at 0 :type number)    ; minute when driver is free
  (deliveries 0 :type integer))    ; count of completed deliveries


;;; ------------------------------------------------------------------
;;; 1. BUILDING BLOCKS -- simple calculations
;;; ------------------------------------------------------------------

(defun travel-time (distance speed)
  "Calculate travel time in minutes for a given distance and speed.

  (travel-time 5.0 30.0)  =>  10.0 minutes
  (travel-time 10.0 60.0) =>  10.0 minutes

Simple: time = distance / speed, converted to minutes."
  (* 60.0 (/ distance speed)))


(defun delivery-feasible-p (num-orders num-drivers avg-time-per-order deadline)
  "The napkin check: can we deliver NUM-ORDERS in DEADLINE minutes?

The -P suffix is a Lisp convention for predicates (functions that
return true or false). In Lisp, T means true and NIL means false.

Napkin math: total-work = orders * avg-time
             capacity = drivers * deadline
             feasible if total-work <= capacity"
  (let ((total-work (* num-orders avg-time-per-order))
        (total-capacity (* num-drivers deadline)))
    (format t "  Orders: ~d x ~,1f min = ~,1f min of work~%"
            num-orders avg-time-per-order total-work)
    (format t "  Drivers: ~d x ~d min = ~,1f min of capacity~%"
            num-drivers deadline total-capacity)
    (format t "  Feasible: ~a~%" (if (<= total-work total-capacity) "YES" "NO"))
    (<= total-work total-capacity)))


(defun kitchen-throughput (stations avg-prep-time)
  "Calculate maximum orders per hour the kitchen can handle.

STATIONS is how many prep stations are working in parallel.
AVG-PREP-TIME is minutes per order.

  (kitchen-throughput 3 10) => 18.0 orders/hour
  Three stations, each doing an order every 10 minutes."
  (/ (* stations 60.0) avg-prep-time))


;;; ------------------------------------------------------------------
;;; 2. PHYSICS OF FOOD -- Newton's cooling law
;;; ------------------------------------------------------------------
;;; Hot food cools toward room temperature following Newton's law:
;;;   T(t) = T_ambient + (T_initial - T_ambient) * e^(-k*t)
;;;
;;; k is the cooling constant (depends on container, food type, etc.)

(defun pizza-temperature (initial-temp ambient-temp minutes
                          &key (cooling-rate 0.05))
  "Calculate pizza temperature after MINUTES using Newton's cooling law.

INITIAL-TEMP : temperature when it leaves the oven (e.g., 95 C)
AMBIENT-TEMP : outside temperature (e.g., 20 C)
MINUTES      : time since leaving the oven
COOLING-RATE : how fast heat escapes (higher = faster cooling)

`&key` creates NAMED arguments. You call it like:
  (pizza-temperature 95 20 30 :cooling-rate 0.08)

The :cooling-rate part is optional and has a default."
  (+ ambient-temp
     (* (- initial-temp ambient-temp)
        (exp (* (- cooling-rate) minutes)))))


(defun quality-score (temp-at-delivery)
  "Rate food quality from 0-100 based on delivery temperature.
Above 60C = excellent (90-100)
45-60C = acceptable (60-89)
Below 45C = poor (0-59)"
  (cond
    ;; `cond` tests conditions in order, returns the first match.
    ;; It's like a chain of if/else-if statements.
    ((>= temp-at-delivery 70) 100)
    ((>= temp-at-delivery 60) (+ 90 (round (* 10 (/ (- temp-at-delivery 60) 10)))))
    ((>= temp-at-delivery 45) (+ 60 (round (* 29 (/ (- temp-at-delivery 45) 15)))))
    (t (round (* 59 (/ (max temp-at-delivery 20) 45))))))


(defun print-cooling-curve (initial-temp ambient-temp &optional (max-minutes 60))
  "Print a table showing temperature over time."
  (format t "~%=== Pizza Cooling Curve ===~%")
  (format t "  Initial: ~dC, Ambient: ~dC~%~%" initial-temp ambient-temp)
  (format t "  ~8a ~8a ~8a~%" "MIN" "TEMP(C)" "QUALITY")
  (format t "  ~8a ~8a ~8a~%" "---" "-------" "-------")
  (loop for min from 0 to max-minutes by 5
        for temp = (pizza-temperature initial-temp ambient-temp min)
        do (format t "  ~8d ~8,1f ~8d~%" min temp (quality-score temp)))
  (values))


;;; ------------------------------------------------------------------
;;; 3. DRIVER ASSIGNMENT -- greedy algorithm
;;; ------------------------------------------------------------------

(defun order-total-time (order driver)
  "Estimate total time for a DRIVER to complete an ORDER.
Sum of: prep time remaining + travel time (there and back)."
  (+ (order-prep-time order)
     (* 2 (travel-time (order-distance order) (driver-speed driver)))))


(defun assign-drivers (orders drivers)
  "Assign orders to drivers using a greedy nearest-first strategy.

Strategy: for each order (sorted by priority), assign to the
driver who will be available soonest.

`sort` with a custom predicate:
  (sort list #'< :key #'driver-available-at)
  means: sort by available-at, smallest first.

`push` adds to the front of a list (like array.unshift in JS).
It modifies the list in place."
  (let ((assignments '())
        ;; Copy drivers so we don't modify the originals
        (driver-pool (mapcar #'copy-driver drivers))
        ;; Sort orders: :vip first, then :rush, then :normal
        (sorted-orders (sort (copy-list orders)
                             (lambda (a b)
                               (let ((pa (position (order-priority a)
                                                   '(:vip :rush :normal)))
                                     (pb (position (order-priority b)
                                                   '(:vip :rush :normal))))
                                 (< pa pb))))))
    (dolist (order sorted-orders)
      ;; Find the driver available soonest
      (let* ((best-driver (first (sort (copy-list driver-pool) #'<
                                       :key #'driver-available-at)))
             (total-time (order-total-time order best-driver))
             (start-time (driver-available-at best-driver))
             (end-time (+ start-time total-time)))
        ;; Update driver's availability
        (setf (driver-available-at best-driver) end-time)
        (incf (driver-deliveries best-driver))
        ;; Record the assignment
        (push (list :order-id (order-id order)
                    :driver (driver-name best-driver)
                    :start start-time
                    :end end-time
                    :item (order-item order))
              assignments)))
    ;; Return assignments in order (push builds in reverse)
    (nreverse assignments)))


;;; ------------------------------------------------------------------
;;; 4. SIMULATION -- Monte Carlo rush hour
;;; ------------------------------------------------------------------

(defun simulate-rush-hour (duration-minutes orders-per-hour num-drivers
                           &key (avg-prep 10) (avg-distance 4.0)
                                (driver-speed 30.0))
  "Simulate a restaurant rush hour with random order arrivals.

DURATION-MINUTES : how long the rush lasts
ORDERS-PER-HOUR  : average order arrival rate
NUM-DRIVERS      : number of delivery drivers
AVG-PREP         : average preparation time (minutes)
AVG-DISTANCE     : average delivery distance (km)

This is a Monte Carlo simulation: we use `random` to generate
random order arrivals and prep times, then see how the kitchen
and drivers handle the load.

`random` in Lisp:
  (random 10)   => integer 0-9
  (random 10.0) => float 0.0 to 9.999..."
  (format t "~%=== Rush Hour Simulation ===~%")
  (format t "  Duration: ~d min | Rate: ~d orders/hr | Drivers: ~d~%~%"
          duration-minutes orders-per-hour num-drivers)

  (let* ((order-interval (/ 60.0 orders-per-hour))
         (orders '())
         (order-count 0)
         ;; Generate random orders
         (current-time 0.0))
    ;; Generate orders arriving at random intervals
    (loop while (< current-time duration-minutes)
          do (progn
               (incf order-count)
               ;; `progn` groups multiple forms into one block.
               ;; It returns the value of the last form.
               (push (make-order
                       :id order-count
                       :item (nth (random 4) '("pizza" "burger" "pasta" "salad"))
                       :prep-time (+ (/ avg-prep 2)
                                     (random (float avg-prep)))
                       :distance (+ 1.0 (random (* 2.0 avg-distance)))
                       :priority (nth (random 10)
                                      '(:normal :normal :normal :normal :normal
                                        :normal :normal :rush :rush :vip))
                       :timestamp current-time)
                     orders)
               ;; Next order arrives after a random interval
               ;; (exponentially distributed -- realistic for arrivals)
               (incf current-time (* order-interval
                                     (max 0.1 (- (log (max 0.001
                                                           (random 1.0)))))))))
    (setf orders (nreverse orders))

    ;; Create drivers
    (let ((drivers (loop for i from 1 to num-drivers
                         collect (make-driver :id i
                                              :name (format nil "Driver-~d" i)
                                              :speed driver-speed))))
      ;; Run the assignment algorithm
      (let ((assignments (assign-drivers orders drivers)))
        ;; Print results
        (format t "  Orders generated: ~d~%" (length orders))
        (format t "  Assignments made: ~d~%~%" (length assignments))

        ;; Stats
        (let* ((end-times (mapcar (lambda (a) (getf a :end)) assignments))
               (max-end (reduce #'max end-times))
               (avg-end (/ (reduce #'+ end-times) (length end-times)))
               ;; Calculate delivery temperatures
               (temps (mapcar (lambda (a)
                                (pizza-temperature 95 20 (- (getf a :end)
                                                            (getf a :start))))
                              assignments))
               (avg-temp (/ (reduce #'+ temps) (length temps))))
          (format t "  --- Results ---~%")
          (format t "  Last delivery at:    ~,1f min~%" max-end)
          (format t "  Avg delivery time:   ~,1f min~%" avg-end)
          (format t "  Avg delivery temp:   ~,1fC~%" avg-temp)
          (format t "  Avg quality score:   ~d/100~%" (quality-score avg-temp))
          (format t "  All done in time:    ~a~%"
                  (if (<= max-end (* 1.5 duration-minutes)) "YES" "NO"))

          ;; Per-driver stats
          (format t "~%  --- Driver Stats ---~%")
          (dolist (driver drivers)
            (let ((driver-assignments
                    (remove-if-not (lambda (a)
                                    (string= (getf a :driver)
                                             (driver-name driver)))
                                  assignments)))
              (format t "  ~a: ~d deliveries~%"
                      (driver-name driver)
                      (length driver-assignments)))))))))


;;; ------------------------------------------------------------------
;;; 5. DASHBOARD
;;; ------------------------------------------------------------------

(defun print-kitchen-dashboard (orders drivers)
  "Print a formatted dashboard showing kitchen status."
  (format t "~%+========================================+~%")
  (format t "|        KITCHEN DASHBOARD               |~%")
  (format t "+========================================+~%~%")

  ;; Order summary
  (let ((vip (count :vip orders :key #'order-priority))
        (rush (count :rush orders :key #'order-priority))
        (normal (count :normal orders :key #'order-priority)))
    (format t "  ORDERS: ~d total (~d VIP, ~d RUSH, ~d normal)~%"
            (length orders) vip rush normal))

  ;; Prep time stats
  (let* ((prep-times (mapcar #'order-prep-time orders))
         (avg-prep (if prep-times
                       (/ (reduce #'+ prep-times) (length prep-times))
                       0)))
    (format t "  AVG PREP: ~,1f min~%" avg-prep))

  ;; Driver status
  (format t "~%  DRIVERS:~%")
  (dolist (d drivers)
    (format t "    ~a: ~a (speed: ~,0f km/h, deliveries: ~d)~%"
            (driver-name d)
            (if (zerop (driver-available-at d)) "READY" "BUSY")
            (driver-speed d)
            (driver-deliveries d)))

  ;; Throughput estimate
  (format t "~%  THROUGHPUT: ~,0f orders/hour (estimated)~%"
          (kitchen-throughput 3 10))
  (format t "+========================================+~%")
  (values))


;;; ==================================================================
;;; 6. SAMPLE DATA
;;; ==================================================================

(defparameter *sample-orders*
  (list (make-order :id 1 :item "Margherita" :prep-time 8 :distance 2.5 :priority :vip)
        (make-order :id 2 :item "Pepperoni"  :prep-time 10 :distance 5.0 :priority :normal)
        (make-order :id 3 :item "Veggie"     :prep-time 12 :distance 3.0 :priority :rush)
        (make-order :id 4 :item "Hawaiian"   :prep-time 9 :distance 7.0 :priority :normal)
        (make-order :id 5 :item "BBQ Chicken":prep-time 11 :distance 4.0 :priority :rush))
  "Sample orders for testing.")

(defparameter *sample-drivers*
  (list (make-driver :id 1 :name "Alex"  :speed 35.0)
        (make-driver :id 2 :name "Blake" :speed 30.0)
        (make-driver :id 3 :name "Casey" :speed 40.0))
  "Sample drivers for testing.")


;;; ==================================================================
;;; 7. TRY THIS! -- paste into your REPL
;;; ==================================================================
;;;
;;; --- Napkin feasibility check ---
;;;   (delivery-feasible-p 50 5 12 30)
;;;   ; Can 5 drivers deliver 50 orders in 30 min at 12 min each?
;;;
;;; --- Kitchen throughput ---
;;;   (kitchen-throughput 3 10)
;;;   ; => 18.0 orders/hour with 3 stations
;;;
;;; --- Pizza cooling ---
;;;   (pizza-temperature 95 20 0)    ; => 95.0C (just out of oven)
;;;   (pizza-temperature 95 20 15)   ; => ~66C (15 min later)
;;;   (pizza-temperature 95 20 30)   ; => ~46C (30 min -- getting cold!)
;;;
;;; --- Cooling curve table ---
;;;   (print-cooling-curve 95 20)
;;;
;;; --- Assign drivers to orders ---
;;;   (let ((assignments (assign-drivers *sample-orders* *sample-drivers*)))
;;;     (dolist (a assignments)
;;;       (format t "Order ~d (~a) -> ~a [~,1f - ~,1f min]~%"
;;;               (getf a :order-id) (getf a :item) (getf a :driver)
;;;               (getf a :start) (getf a :end))))
;;;
;;; --- Kitchen dashboard ---
;;;   (print-kitchen-dashboard *sample-orders* *sample-drivers*)
;;;
;;; --- Rush hour simulation ---
;;;   (simulate-rush-hour 60 30 3)
;;;   ; 60 minutes, 30 orders/hour, 3 drivers
;;;
;;; --- Stress test: what if we're slammed? ---
;;;   (simulate-rush-hour 60 60 3)   ; double the orders!
;;;   (simulate-rush-hour 60 60 6)   ; add more drivers


;;; ==================================================================
;;; 8. CHALLENGES
;;; ==================================================================
;;;
;;; Challenge 1: INSULATED BAGS
;;;   Modify pizza-temperature to accept an :insulated keyword.
;;;   When true, cut the cooling-rate in half. How much longer
;;;   does the pizza stay above 60C?
;;;
;;; Challenge 2: DYNAMIC PRICING
;;;   Write (surge-price base-price orders-per-hour threshold)
;;;   When orders exceed threshold, price increases by 20%.
;;;   This is how Uber/DoorDash surge pricing works.
;;;
;;; Challenge 3: DRIVER ROUTING
;;;   Write (optimize-route orders) that takes multiple orders
;;;   and finds the best delivery sequence (shortest total distance).
;;;   For N orders, try all permutations and pick the shortest.
;;;   Hint: for small N (< 8), brute force works fine.
;;;
;;; Challenge 4: REAL-TIME DISPLAY
;;;   Write (animate-rush duration rate drivers) that prints
;;;   the dashboard every simulated minute, showing orders arriving,
;;;   being prepared, and going out for delivery.
;;;
;;; Challenge 5: QUALITY GUARANTEE
;;;   Add a constraint: if quality-score would drop below 60,
;;;   reject the order. Modify simulate-rush-hour to track
;;;   rejected orders and report the rejection rate.
