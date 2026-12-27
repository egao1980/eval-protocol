(in-package #:eval-protocol)

;;; Fitted corrections for one (backend, model version, cohort), and label-free
;;; checks of decision-model answers. Fit on one split, measure on another.

(defun %clip (p)
  (min (max (float p 1d0) 1d-6) (- 1 1d-6)))

(defun %logit (p)
  (let ((p (%clip p)))
    (log (/ p (- 1 p)))))

(defun %sigmoid (x)
  (if (minusp x)
      (let ((e (exp (max x -700d0)))) (/ e (+ 1 e)))
      (/ 1 (+ 1 (exp (- (min x 700d0)))))))

(defclass platt-map ()
  ((slope :initarg :slope :reader platt-map-slope)
   (intercept :initarg :intercept :reader platt-map-intercept))
  (:documentation
   "p → sigmoid(SLOPE * logit(p) + INTERCEPT). Store both numbers with the
    model version they were fitted on; another version needs its own map."))

(defun make-platt-map (&key (slope 1) (intercept 0))
  (make-instance 'platt-map :slope slope :intercept intercept))

(defun calibrate (map p)
  "The corrected probability of P. 0 and 1 are read as 1e-6 and 1 - 1e-6."
  (%sigmoid (+ (* (platt-map-slope map) (%logit p)) (platt-map-intercept map))))

(defun %platt-loss (points slope intercept)
  "Cross entropy of POINTS, a list of (logit . target)."
  (loop for (x . target) in points
        for z = (+ (* slope x) intercept)
        ;; log(1 + e^z) - target * z, without overflow
        sum (- (+ (max z 0) (log (+ 1 (exp (- (min (abs z) 700d0))))))
               (* target z))))

(defun %platt-step (points slope intercept)
  "The Newton step (values d-slope d-intercept) at SLOPE, INTERCEPT."
  (let ((g1 0d0) (g0 0d0) (h11 1d-9) (h10 0d0) (h00 1d-9))
    (loop for (x . target) in points
          for q = (%sigmoid (+ (* slope x) intercept))
          for w = (* q (- 1 q))
          do (incf g1 (* x (- q target)))
             (incf g0 (- q target))
             (incf h11 (* w x x))
             (incf h10 (* w x))
             (incf h00 w))
    (let ((det (- (* h11 h00) (* h10 h10))))
      (values (/ (- (* h10 g0) (* h00 g1)) det)
              (/ (- (* h10 g1) (* h11 g0)) det)))))

(defun fit-platt-map (predictions)
  "Fit a PLATT-MAP to PREDICTIONS, (predicted-p . correct-p) pairs as in
   EXPECTED-CALIBRATION-ERROR. Uses Platt's smoothed targets, so separable data
   still gives a finite map."
  (let* ((pairs (%normalize-predictions predictions))
         (positive (count-if #'cdr pairs))
         (negative (- (length pairs) positive))
         ;; In a vector, not two variables: SBCL 2.6.7 (fixed by 2.6.10) keeps two
         ;; floats in registers and (if correct high low) in the loop
         ;; overwrites HIGH with LOW after the first incorrect pair.
         (targets (vector (/ 1d0 (+ negative 2))
                          (/ (+ positive 1d0) (+ positive 2))))
         (points (loop for (p . correct) in pairs
                       collect (cons (%logit p) (svref targets (if correct 1 0)))))
         (slope 1d0)
         (intercept 0d0))
    (unless pairs
      (error 'eval-error :message "no predictions to fit a calibration map"))
    (loop repeat 100
          for loss = (%platt-loss points slope intercept)
          do (multiple-value-bind (ds di) (%platt-step points slope intercept)
               (let ((scale (loop for s = 1d0 then (/ s 2)
                                  while (> s 1d-10)
                                  when (< (%platt-loss points (+ slope (* s ds))
                                                       (+ intercept (* s di)))
                                          loss)
                                    return s)))
                 (unless scale (return))
                 (incf slope (* scale ds))
                 (incf intercept (* scale di)))))
    (make-platt-map :slope slope :intercept intercept)))

(defun temper-mass (mass temperature)
  "MASS with each p raised to 1/TEMPERATURE and normalized. Above 1 flattens,
   below 1 sharpens; the winner stays."
  (check-type temperature (real (0)))
  (let* ((logs (loop for (key . p) in (%mass-pairs mass)
                     collect (cons key (/ (log (max (float p 1d0) 1d-12))
                                          temperature))))
         (top (reduce #'max logs :key #'cdr))
         (weights (loop for (key . l) in logs
                        collect (cons key (exp (max -700d0 (- l top))))))
         (sum (reduce #'+ weights :key #'cdr)))
    (loop for (key . w) in weights collect (cons key (/ w sum)))))

(defun fit-temperature (items)
  "The temperature, 0.05 to 100, with the least LOG-LOSS over ITEMS, a list of
   (mass . outcome). Use it with TEMPER-MASS."
  (unless items
    (error 'eval-error :message "no items to fit a temperature"))
  (flet ((loss (inverse)
           (loop for (mass . outcome) in items
                 sum (log-loss (temper-mass mass (/ inverse)) outcome))))
    ;; The loss is convex in 1/temperature.
    (let ((low 0.01d0) (high 20d0))
      (loop repeat 80
            do (let ((a (+ low (/ (- high low) 3)))
                     (b (- high (/ (- high low) 3))))
                 (if (<= (loss a) (loss b))
                     (setf high b)
                     (setf low a))))
      (/ 2 (+ low high)))))

(defun coherence-gap (groups)
  "How far a model breaks the probability axioms. Each group has the yes
   probabilities of statements of which exactly one is true, asked one by one:
   a statement and its negation, or every label of a partition.
   → (values mean max) of |sum - 1|."
  (unless groups
    (error 'eval-error :message "no groups to check for coherence"))
  (let ((gaps (loop for group in groups
                    collect (abs (- (reduce #'+ group) 1)))))
    (values (/ (reduce #'+ gaps) (length gaps))
            (reduce #'max gaps))))

(defun %winners (table)
  (let ((top (loop for p being the hash-values of table maximize p)))
    (loop for key being the hash-keys of table using (hash-value p)
          when (= p top) collect key)))

(defun decision-flip-rate (packed separate)
  "The fraction of questions whose winner differs between two results, for
   example one bundled request and one request per question. Arguments as in
   ISOLATION-DELTA. A tie that shares an option is no flip. The second value is
   the ids that flipped."
  (let* ((left (%answer-tables packed 0))
         (right (%answer-tables separate 0))
         (shared (loop for id being the hash-keys of left
                       when (gethash id right) collect id))
         (flipped (remove-if (lambda (id)
                               (intersection (%winners (gethash id left))
                                             (%winners (gethash id right))
                                             :test #'equal))
                             shared)))
    (unless shared
      (error 'eval-error :message "the two results have no question in common"))
    (values (/ (length flipped) (length shared)) flipped)))
