(in-package #:eval-protocol/tests)

(defun %boom-dataset ()
  (eval-protocol:make-eval-dataset
   :name "boom"
   :cases (list (eval-protocol:make-eval-case :input 1 :expected 1)
                (eval-protocol:make-eval-case :input :boom :expected 0))))

(defun %boom-target (x)
  (if (eq x :boom)
      (error "boom")
      x))

(deftest scorer-error-signals
  (ok (signals (eval-protocol:run-eval (%boom-dataset) #'%boom-target)
               'eval-protocol:scorer-error)))

(deftest skip-case-restart
  (let ((run (handler-bind ((eval-protocol:scorer-error
                             (lambda (c)
                               (declare (ignore c))
                               (invoke-restart 'eval-protocol:skip-case))))
               (eval-protocol:run-eval (%boom-dataset) #'%boom-target))))
    (ok (= 1 (eval-protocol:eval-run-n run)))
    (ok (= 1 (eval-protocol:eval-run-pass-count run)))
    (ok (= 1 (eval-protocol:eval-run-mean run)))
    (ok (eval-protocol:eval-case-result-skipped-p
         (second (eval-protocol:eval-run-results run))))))

(deftest score-as-failure-restart
  (let ((run (handler-bind ((eval-protocol:scorer-error
                             (lambda (c)
                               (declare (ignore c))
                               (invoke-restart 'eval-protocol:score-as-failure))))
               (eval-protocol:run-eval (%boom-dataset) #'%boom-target))))
    (ok (= 2 (eval-protocol:eval-run-n run)))
    (ok (= 1 (eval-protocol:eval-run-pass-count run)))
    (ok (= 1/2 (eval-protocol:eval-run-mean run)))
    (ok (eq :fail
            (eval-protocol:eval-score-verdict
             (eval-protocol:eval-case-result-score
              (second (eval-protocol:eval-run-results run))))))))

(deftest retry-case-restart
  (let ((attempts 0)
        (run nil))
    (setf run
          (handler-bind ((eval-protocol:scorer-error
                          (lambda (c)
                            (declare (ignore c))
                            (if (< attempts 2)
                                (invoke-restart 'eval-protocol:retry-case)
                                (invoke-restart 'eval-protocol:score-as-failure)))))
            (eval-protocol:run-eval
             (%boom-dataset)
             (lambda (x)
               (when (eq x :boom)
                 (incf attempts)
                 (error "boom"))
               x))))
    (ok (>= attempts 2))
    (ok (= 2 (eval-protocol:eval-run-n run)))))

;;; #4: SCORER-ERROR names the scorer and is signalled with the failing
;;; scorer's frames still live.
(defvar *inside-scorer* nil)

(defclass %exploding-scorer (eval-protocol:eval-scorer) ())

(defmethod eval-protocol:score-case ((scorer %exploding-scorer) case actual)
  (declare (ignore case actual))
  (let ((*inside-scorer* t))
    (error "scorer exploded")))

(deftest scorer-error-names-scorer-on-live-stack
  (let* ((scorer (make-instance '%exploding-scorer))
         (seen nil)
         (run (handler-bind ((eval-protocol:scorer-error
                               (lambda (c)
                                 (push (list (eval-protocol:scorer-error-scorer c)
                                             *inside-scorer*
                                             (eval-protocol:eval-case-input
                                              (eval-protocol:scorer-error-case c))
                                             (princ-to-string
                                              (eval-protocol:scorer-error-cause c)))
                                       seen)
                                 (invoke-restart 'eval-protocol:score-as-failure))))
                (eval-protocol:run-eval
                 (eval-protocol:make-eval-dataset
                  :name "s" :cases (list (eval-protocol:make-eval-case :input 7 :expected 7)))
                 #'identity
                 :scorers (list (eval-protocol:make-exact-match-scorer) scorer)))))
    (ok (equal (list (list scorer t 7 "scorer exploded")) seen))
    (ok (search "scorer exploded"
                (eval-protocol:eval-score-rationale
                 (eval-protocol:eval-case-result-score
                  (first (eval-protocol:eval-run-results run))))))))

(deftest target-error-has-no-scorer
  (let ((seen :unset))
    (handler-bind ((eval-protocol:scorer-error
                     (lambda (c)
                       (setf seen (eval-protocol:scorer-error-scorer c))
                       (invoke-restart 'eval-protocol:skip-case))))
      (eval-protocol:run-eval (%boom-dataset) #'%boom-target))
    (ok (null seen))))

(deftest scorer-own-scorer-error-passes-through
  (let ((seen nil))
    (handler-bind ((eval-protocol:scorer-error
                     (lambda (c)
                       (push (eval-protocol:scorer-error-scorer c) seen)
                       (invoke-restart 'eval-protocol:skip-case))))
      (eval-protocol:run-eval
       (eval-protocol:make-eval-dataset
        :name "n" :cases (list (eval-protocol:make-eval-case :input "x" :expected 1)))
       #'identity
       :scorers (list (eval-protocol:make-numeric-tolerance-scorer))))
    (ok (= 1 (length seen)))
    (ok (typep (first seen) 'eval-protocol:numeric-tolerance-scorer))))
