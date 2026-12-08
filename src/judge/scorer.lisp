(in-package #:eval-protocol)

;;; LLM-as-judge. Core stays LLM-free; this subsystem depends on llm-protocol.
;;; Structured output is a JSON Schema hash-table (no schema-protocol).

(defclass llm-judge-scorer (eval-scorer)
  ((backend :initarg :backend :accessor llm-judge-scorer-backend :initform nil)
   (prompt :initarg :prompt :accessor llm-judge-scorer-prompt :initform nil)))

(defun make-llm-judge-scorer (&key backend prompt)
  (make-instance 'llm-judge-scorer :backend backend :prompt prompt))

(defun %judge-output-schema ()
  (let ((schema (make-hash-table :test 'equal))
        (props (make-hash-table :test 'equal))
        (score (make-hash-table :test 'equal))
        (verdict (make-hash-table :test 'equal))
        (rationale (make-hash-table :test 'equal)))
    (setf (gethash "type" score) "number"
          (gethash "minimum" score) 0
          (gethash "maximum" score) 1
          (gethash "type" verdict) "string"
          (gethash "type" rationale) "string"
          (gethash "score" props) score
          (gethash "verdict" props) verdict
          (gethash "rationale" props) rationale
          (gethash "type" schema) "object"
          (gethash "properties" schema) props
          (gethash "required" schema) '("score" "verdict" "rationale"))
    schema))

(defun %judge-prompt (scorer case actual)
  (or (llm-judge-scorer-prompt scorer)
      (format nil
              (concatenate
               'string
               "You are an evaluation judge. Score ACTUAL against EXPECTED."
               "~%"
               "Return JSON with keys score (number 0..1), verdict (\"pass\" or \"fail\"), "
               "rationale (short string)."
               "~%~%"
               "Input: ~s"
               "~%"
               "Expected: ~s"
               "~%"
               "Actual: ~s")
              (eval-case-input case)
              (eval-case-expected case)
              actual)))

(defun %try-parse-json (source)
  "SOURCE as a hash-table: a hash-table as is, or a string holding a JSON
object (json-protocol). NIL for anything else, malformed JSON included."
  (cond
    ((hash-table-p source) source)
    ((not (stringp source)) nil)
    (t
     (let ((s (string-trim '(#\Space #\Tab #\Newline #\Return) source)))
       (when (and (plusp (length s)) (char= (char s 0) #\{))
         (handler-case (json-protocol:decode s)
           (json-protocol:json-parse-error () nil)))))))

(defun %payload-get (payload &rest keys)
  (dolist (key keys)
    (let ((v (cond
               ((hash-table-p payload)
                (or (gethash key payload)
                    (gethash (string-downcase (string key)) payload)
                    (gethash (intern (string-upcase (string key)) :keyword)
                             payload)))
               ((listp payload)
                (or (getf payload key)
                    (getf payload (intern (string-upcase (string key))
                                          :keyword)))))))
      (when v (return v)))))

(defun %coerce-judge-score (raw)
  (cond
    ((null raw) 0)
    ((numberp raw)
     (min 1 (max 0 raw)))
    ((stringp raw)
     (min 1 (max 0 (read-from-string raw))))
    (t 0)))

(defun %coerce-judge-verdict (raw score)
  (let ((v (cond
             ((keywordp raw) raw)
             ((stringp raw) (intern (string-upcase raw) :keyword))
             ((symbolp raw) (intern (string-upcase (symbol-name raw)) :keyword))
             (t nil))))
    (or v (if (>= score 1) :pass :fail))))

(defun %score-from-judge-payload (payload)
  (unless payload
    (error 'scorer-error :message "judge returned unparseable output"))
  (let* ((value (%coerce-judge-score (%payload-get payload "score" :score)))
         (verdict (%coerce-judge-verdict
                   (%payload-get payload "verdict" :verdict)
                   value))
         (rationale (let ((r (%payload-get payload "rationale" :rationale)))
                      (if r (princ-to-string r) ""))))
    (make-eval-score :value value :verdict verdict :rationale rationale)))

(defun %score-from-judge-response (response)
  (let* ((out (llm-protocol:llm-response-output response))
         (text (llm-protocol:llm-response-text response))
         (payload (or (and (hash-table-p out) out)
                      (%try-parse-json out)
                      (%try-parse-json text))))
    (%score-from-judge-payload payload)))

(defmethod score-case ((scorer llm-judge-scorer) case actual)
  (let* ((backend (llm-judge-scorer-backend scorer))
         (schema (%judge-output-schema))
         (prompt (%judge-prompt scorer case actual))
         (response (llm-protocol:generate backend prompt :output schema)))
    (%score-from-judge-response response)))
