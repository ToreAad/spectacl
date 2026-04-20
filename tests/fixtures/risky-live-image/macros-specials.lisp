(in-package #:risky-live-image.core)

(defparameter *risk-limit* 10
  "Default threshold used by the fixture risk helpers.")

(defmacro with-risk-context ((limit) &body body)
  `(let ((*risk-limit* ,limit))
     ,@body))

(defmacro define-risk-function (name (value) &body body)
  `(defun ,name (,value)
     (with-risk-context (*risk-limit*)
       ,@body)))

(define-risk-function generated-risk-score (value)
  (+ value *risk-limit*))

(defun risk-limit-snapshot ()
  *risk-limit*)

(defun risk-limit-message (value)
  (if (> value *risk-limit*)
      "above-limit"
      "within-limit"))
