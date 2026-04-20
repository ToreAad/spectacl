(defpackage #:risky-live-image.core
  (:use #:cl)
  (:export #:*risk-limit*
           #:with-risk-context
           #:define-risk-function
           #:generated-risk-score
           #:risk-limit-snapshot
           #:risk-limit-message))

(defpackage #:risky-live-image.model
  (:use #:cl #:risky-live-image.core)
  (:export #:*model-default-label*
           #:risk-item
           #:special-risk-item
           #:make-risk-item
           #:risk-name
           #:risk-level
           #:risk-tag
           #:risk-score
           #:risk-summary))
