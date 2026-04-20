(in-package #:risky-live-image.model)

(defparameter *model-default-label* "fixture-risk")

(defclass risk-item ()
  ((name :initarg :name :initform *model-default-label* :accessor risk-name)
   (level :initarg :level :initform *risk-limit* :accessor risk-level)))

(defclass special-risk-item (risk-item)
  ((tag :initarg :tag :initform :special :accessor risk-tag)))

(defgeneric risk-score (item)
  (:documentation "Return the fixture risk score for ITEM."))

(defmethod risk-score ((item risk-item))
  (with-risk-context ((risk-level item))
    (+ (risk-level item) *risk-limit*)))

(defmethod risk-score ((item special-risk-item))
  (+ (call-next-method) (generated-risk-score 1)))

(defun make-risk-item (&key (name *model-default-label*) (level *risk-limit*) special)
  (make-instance (if special 'special-risk-item 'risk-item)
                 :name name
                 :level level))

(defun risk-summary (item)
  (format nil "~A:~D:~A"
          (risk-name item)
          (risk-score item)
          (risk-limit-message (risk-score item))))
