(in-package #:eval-protocol/tests)

(defun %near (a b tolerance)
  (<= (abs (- a b)) tolerance))

(defun %cohort (&rest groups)
  "Each group is (p n-correct n): N predictions of P, N-CORRECT of them right."
  (loop for (p correct n) in groups
        append (loop for i below n collect (cons p (< i correct)))))

(deftest platt-map-corrects-an-overconfident-model
  ;; Two distinct scores: the fit can meet both observed rates.
  (let* ((cohort (%cohort '(0.9 660 1000) '(0.2 100 1000)))
         (map (eval-protocol:fit-platt-map cohort))
         (after (loop for (p . correct) in cohort
                      collect (cons (eval-protocol:calibrate map p) correct))))
    (ok (%near 0.66 (eval-protocol:calibrate map 0.9) 0.005))
    (ok (%near 0.10 (eval-protocol:calibrate map 0.2) 0.005))
    (ok (< (eval-protocol:expected-calibration-error after)
           0.01
           (eval-protocol:expected-calibration-error cohort)))
    (testing "order is kept"
      (ok (< (eval-protocol:calibrate map 0.3) (eval-protocol:calibrate map 0.6))))))

(deftest platt-map-edge-cases
  (testing "the identity map"
    (ok (%near 0.3 (eval-protocol:calibrate (eval-protocol:make-platt-map) 0.3) 1e-6)))
  (testing "exact 0 and 1, and separable data, stay finite"
    (let ((map (eval-protocol:fit-platt-map (%cohort '(1 20 20) '(0 0 20)))))
      (ok (< 0.9 (eval-protocol:calibrate map 1) 1))
      (ok (< 0 (eval-protocol:calibrate map 0) 0.1))))
  (testing "one distinct score"
    (let ((map (eval-protocol:fit-platt-map (%cohort '(0.9 500 1000)))))
      (ok (%near 0.5 (eval-protocol:calibrate map 0.9) 0.005))))
  (ok (signals (eval-protocol:fit-platt-map nil) 'eval-protocol:eval-error)))

(deftest temperature
  ;; 0.8 is right 60 times in 100: T = logit(0.8) / logit(0.6).
  (let* ((mass '((:a . 0.8) (:b . 0.2)))
         (items (loop for i below 100 collect (cons mass (if (< i 60) :a :b))))
         (temperature (eval-protocol:fit-temperature items))
         (tempered (eval-protocol:temper-mass mass temperature)))
    (ok (%near 3.419 temperature 0.01))
    (ok (%near 0.6 (cdr (assoc :a tempered)) 0.001))
    (ok (%near 1 (reduce #'+ tempered :key #'cdr) 1e-9)))
  (testing "a zero stays usable"
    (ok (%near 1 (reduce #'+ (eval-protocol:temper-mass '((:a . 1) (:b . 0)) 2) :key #'cdr)
               1e-9)))
  (ok (signals (eval-protocol:fit-temperature nil) 'eval-protocol:eval-error)))

(deftest coherence
  (multiple-value-bind (mean max)
      (eval-protocol:coherence-gap '((7/10 3/10) (8/10 4/10) (1/2 1/4 1/8)))
    (ok (= max 1/5))
    (ok (= mean 13/120)))
  (ok (signals (eval-protocol:coherence-gap nil) 'eval-protocol:eval-error)))

(deftest flip-rate
  (flet ((result (&rest answers)
           (list :answers (loop for (id mass) in answers
                                collect (list :id id :mass mass)))))
    (multiple-value-bind (rate ids)
        (eval-protocol:decision-flip-rate
         (result '(:x ((:a . 0.6) (:b . 0.4))) '(:y ((:a . 0.9) (:b . 0.1)))
                 '(:tie ((:a . 0.5) (:b . 0.5))) '(:z ((:a . 1) (:b . 0))))
         (result '(:x ((:a . 0.4) (:b . 0.6))) '(:y ((:a . 0.7) (:b . 0.3)))
                 '(:tie ((:a . 0.4) (:b . 0.6))) '(:z ((:a . 1) (:b . 0)))))
      (ok (= 1/4 rate))
      (ok (equal '(:x) ids)))
    (ok (signals (eval-protocol:decision-flip-rate (result '(:x ((:a . 1))))
                                                   (result '(:y ((:a . 1)))))
                 'eval-protocol:eval-error))))
