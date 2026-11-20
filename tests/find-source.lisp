(in-package #:spectacl-tests)

(in-suite structured-suite)

(defvar *find-source-handlers* (make-hash-table :test #'equal))

(defun call-with-find-source-fixture (thunk)
  "Call THUNK with the path of a source file and a stubbed Slynk backend
that places every function at offset 18 of that file."
  (let ((path (merge-pathnames (format nil "spectacl-find-source-~A.lisp" (gensym))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (stream path :direction :output :if-exists :supersede)
             (format stream "(in-package :foo)~%(lambda () :handled)~%"))
           (call-with-remote-function-stubs
            (list (list "SLYNK-BACKEND" "FIND-SOURCE-LOCATION"
                        (lambda (object)
                          (declare (ignore object))
                          `(:location (:file ,(namestring path)) (:position 19) nil))))
            (lambda () (funcall thunk path))))
      (when (probe-file path)
        (delete-file path)))))

(test find-source-reports-lambda-in-table
  (setf (gethash "x" *find-source-handlers*) (lambda () :handled))
  (call-with-find-source-fixture
   (lambda (path)
     (multiple-value-bind (exit-code stdout stderr)
         (call-main-with-stub
          '("--format" "json" "find-source"
            "(gethash \"x\" spectacl-tests::*find-source-handlers*)")
          #'local-structured-eval-stub)
       (is (= 0 exit-code))
       (is (search "\"status\":\"ok\"" stdout))
       (is (search (format nil "\"file\":\"~A\"" (namestring path)) stdout))
       (is (search "\"line\":2" stdout))
       (is (search "\"function\":\"#<FUNCTION" stdout))
       (is (string= "" stderr)))
     (multiple-value-bind (exit-code stdout stderr)
         (call-main-with-stub
          '("find-source" "(gethash \"x\" spectacl-tests::*find-source-handlers*)")
          #'local-structured-eval-stub)
       (is (= 0 exit-code))
       (is (search (format nil "~A:19" (namestring path)) stdout))
       (is (string= "" stderr))))))

(test find-source-non-function-is-not-found
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub '("--format" "json" "find-source" "(+ 1 2)")
                           #'local-structured-eval-stub)
    (is (= 0 exit-code))
    (is (search "\"status\":\"not-found\",\"reason\":\"not-a-function\"" stdout))
    (is (string= "" stderr))))

(test find-source-without-location-is-no-source
  (call-with-remote-function-stubs
   (list (list "SLYNK-BACKEND" "FIND-SOURCE-LOCATION"
               (lambda (object)
                 (declare (ignore object))
                 '(:error "No source location"))))
   (lambda ()
     (multiple-value-bind (exit-code stdout stderr)
         (call-main-with-stub '("find-source" "(lambda () 1)")
                              #'local-structured-eval-stub)
       (is (= 0 exit-code))
       (is (search "No source location for #<FUNCTION" stdout))
       (is (string= "" stderr))))))

(test find-source-eval-error-is-reported
  (multiple-value-bind (exit-code stdout stderr)
      (call-main-with-stub '("--format" "json" "find-source" "(error \"nope\")")
                           #'local-structured-eval-stub)
    (declare (ignore stderr))
    (is (= 1 exit-code))
    (is (search "\"status\":\"eval-error\"" stdout))
    (is (search "\"message\":\"nope\"" stdout))))
