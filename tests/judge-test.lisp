(in-package #:eval-protocol/tests)

(deftest llm-judge-mock-json
  (let* ((backend (llm-protocol:make-mock-llm-backend
                   :handler (lambda (b turns &key &allow-other-keys)
                              (declare (ignore b turns))
                              (llm-protocol:make-llm-response
                               :parts (list (llm-protocol:make-llm-text-part
                                             :text "{\"score\":1,\"verdict\":\"pass\",\"rationale\":\"ok\"}"))))))
         (scorer (eval-protocol:make-llm-judge-scorer :backend backend))
         (case (eval-protocol:make-eval-case :input "q" :expected "a"))
         (score (eval-protocol:score-case scorer case "a")))
    (ok (eval-protocol:eval-score-p score))
    (ok (= 1 (eval-protocol:eval-score-value score)))
    (ok (eq :pass (eval-protocol:eval-score-verdict score)))
    (ok (equal "ok" (eval-protocol:eval-score-rationale score)))))

(defun %judge-says (text)
  (let* ((backend (llm-protocol:make-mock-llm-backend
                   :handler (lambda (b turns &key &allow-other-keys)
                              (declare (ignore b turns))
                              (llm-protocol:make-llm-response
                               :parts (list (llm-protocol:make-llm-text-part
                                             :text text))))))
         (scorer (eval-protocol:make-llm-judge-scorer :backend backend)))
    (eval-protocol:score-case scorer
                              (eval-protocol:make-eval-case :input "q" :expected "a")
                              "a")))

(deftest llm-judge-json-escapes
  (let ((score (%judge-says
                "{\"score\":0.5,\"verdict\":\"fail\",\"rationale\":\"caf\\u00e9 \\ud83d\\ude00\"}")))
    (ok (= 0.5 (eval-protocol:eval-score-value score)))
    (ok (eq :fail (eval-protocol:eval-score-verdict score)))
    (ok (equal (format nil "caf~C ~C" (code-char #xe9) (code-char #x1f600))
               (eval-protocol:eval-score-rationale score)))))

(deftest llm-judge-garbage-is-scorer-error
  (ok (signals (%judge-says "{\"score\": 1,") 'eval-protocol:scorer-error)))

(deftest dataset-hash-stable-utf8
  ;; FNV-1a over UTF-8: value frozen from 0.3.1.
  (let ((d (eval-protocol:make-eval-dataset
            :name "h"
            :cases (list (eval-protocol:make-eval-case
                          :input (format nil "na~Cve ~C" (code-char #xef) (code-char #x1f600))
                          :expected "ok")))))
    (ok (equal "9f78adae1128362a" (eval-protocol:eval-dataset-version d)))))

(deftest dump-load-dataset-json
  (let* ((d (eval-protocol:make-eval-dataset
             :name "j"
             :cases (list (eval-protocol:make-eval-case :input "q" :expected "a"))))
         (text (eval-protocol:dump-dataset d :format :json))
         (loaded (eval-protocol:load-dataset text :format :json)))
    (ok (stringp text))
    (ok (equal "j" (eval-protocol:eval-dataset-name loaded)))
    (ok (equal (eval-protocol:eval-dataset-version d)
               (eval-protocol:eval-dataset-version loaded)))))

(deftest load-dataset-json-not-an-object
  (dolist (text '("false" "null" "[1]" "{"))
    (ok (signals (eval-protocol:load-dataset text :format :json) 'eval-protocol:eval-error)
        text)))
