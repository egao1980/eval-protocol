(defsystem "eval-protocol"
  :version "0.4.0"
  :description "CLOS evaluation protocol for cl-stack (datasets, scorers, gates)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.2.0") (:version "json-protocol" "0.22.0"))
  :properties (:cl-repo
               (:ci (:with ("eval-protocol/judge"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "protocol")
               (:file "calibration")
               (:file "calibration-map"))
  :in-order-to ((test-op (test-op "eval-protocol/tests"))))

(defsystem "eval-protocol/judge"
  :version "0.4.0"
  :description "LLM-judge scorer for eval-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("eval-protocol" (:version "llm-protocol" "0.14.1") (:version "json-protocol" "0.22.0"))
  :serial t
  :pathname "src/judge"
  :components ((:file "scorer"))
  :in-order-to ((test-op (test-op "eval-protocol/tests"))))

(defsystem "eval-protocol/tests"
  :depends-on ("eval-protocol" "eval-protocol/judge" "llm-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               (:file "gates-test")
               (:file "restarts-test")
               (:file "roles-test")
               (:file "calibration-test")
               (:file "calibration-map-test")
               (:file "judge-test")
               (:file "demo-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
