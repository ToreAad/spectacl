(in-package #:spectacl-tests)

(in-suite edit-suite)

(defun call-with-temp-edit-files (source-content new-form-content thunk)
  (call-main-with-temp-source
   source-content
   (lambda (source-path)
     (call-main-with-temp-source
      new-form-content
      (lambda (new-form-path)
        (funcall thunk source-path new-form-path))))))

(test replace-symbol-command-updates-source-file
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun smoke-target () 2)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))))
         (declare (ignore forms))
         (is (= 0 exit-code))
         (is (string=
              (format nil "Replaced CL-USER:SMOKE-TARGET in ~A~%" (namestring source-path))
              stdout))
         (is (string= "" stderr))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () 2)~%")
                      (uiop:read-file-string source-path))))))))

(test insert-before-command-adds-blank-line-separation
  (call-with-temp-edit-files
   (format nil "(defun alpha () 1)~%(defun beta () 2)~%")
   "(defun inserted () 0)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:20" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "insert-before" "beta" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:BETA"
                                 :location ,location))))
         (declare (ignore forms))
         (is (= 0 exit-code))
         (is (string=
              (format nil "Inserted before CL-USER:BETA in ~A~%" (namestring source-path))
              stdout))
         (is (string= "" stderr))
         (is (null remaining))
         (is (string=
              (format nil "(defun alpha () 1)~%~%(defun inserted () 0)~%~%(defun beta () 2)~%")
              (uiop:read-file-string source-path))))))))

(test insert-after-command-preserves-crlf-separators
  (call-with-temp-edit-files
   (format nil "(defun alpha () 1)~C~C(defun beta () 2)~C~C" #\Return #\Newline #\Return #\Newline)
   "(defun inserted () 0)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "insert-after" "alpha" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:ALPHA"
                                 :location ,location))))
         (declare (ignore forms))
         (is (= 0 exit-code))
         (is (string=
              (format nil "Inserted after CL-USER:ALPHA in ~A~%" (namestring source-path))
              stdout))
         (is (string= "" stderr))
         (is (null remaining))
         (is (string=
              (format nil "(defun alpha () 1)~C~C~C~C(defun inserted () 0)~C~C~C~C(defun beta () 2)~C~C"
                      #\Return #\Newline
                      #\Return #\Newline
                      #\Return #\Newline
                      #\Return #\Newline
                      #\Return #\Newline)
              (uiop:read-file-string source-path))))))))

(test replace-symbol-command-recompiles-updated-form
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun smoke-target () 9)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "--recompile" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))
                  (list :value '(:status :ok
                                 :successp t
                                 :duration 0.1
                                 :notes nil))))
         (is (= 0 exit-code))
         (is (string=
              (format nil "Replaced CL-USER:SMOKE-TARGET in ~A~%Recompiled CL-USER:SMOKE-TARGET~%"
                      (namestring source-path))
              stdout))
         (is (string= "" stderr))
         (is (null remaining))
         (is (= 2 (length forms)))
         (is (search "FIND-DEFINITIONS-FOR-EMACS" (first forms)))
         (is (search "COMPILE-STRING-FOR-EMACS" (second forms)))
         (is (search "defun smoke-target () 9" (second forms))))))))

(test insert-before-command-recompiles-shifted-target-form
  (call-with-temp-edit-files
   (format nil "(defun alpha () 1)~%(defun beta () 2)~%")
   "(defun inserted () 0)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:20" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "insert-before" "--recompile" "beta" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:BETA"
                                 :location ,location))
                  (list :value '(:status :ok
                                 :successp t
                                 :duration 0.1
                                 :notes nil))))
         (is (= 0 exit-code))
         (is (string=
              (format nil "Inserted before CL-USER:BETA in ~A~%Recompiled CL-USER:BETA~%"
                      (namestring source-path))
              stdout))
         (is (string= "" stderr))
         (is (null remaining))
         (is (= 2 (length forms)))
         (is (search "defun beta () 2" (second forms)))
         (is-false (search "defun inserted () 0" (second forms))))))))

(test replace-symbol-command-keeps-edit-when-recompile-fails
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun smoke-target () (missing-call))"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "--recompile" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))
                  (list :value '(:status :compile-failed
                                 :successp nil
                                 :duration 0.2
                                 :notes ((:message "undefined function"
                                          :severity :error
                                          :location "sample.lisp:1"))))))
         (declare (ignore forms))
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "Replaced CL-USER:SMOKE-TARGET in" stderr))
         (is (search "recompilation failed for CL-USER:SMOKE-TARGET" stderr))
         (is (search "error: undefined function (sample.lisp:1)" stderr))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () (missing-call))~%")
                      (uiop:read-file-string source-path))))))))

(test replace-symbol-command-rejects-multi-form-input
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   (format nil "(defun smoke-target () 2)~%(defun extra () 3)~%")
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))))
         (declare (ignore forms))
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "must contain exactly one top-level form" stderr))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () 1)~%")
                      (uiop:read-file-string source-path))))))))

(test replace-symbol-command-no-source-location
  (multiple-value-bind (exit-code stdout stderr forms remaining)
      (capture-main-run-with-scripted-slynk
       '("replace-symbol" "smoke-target" "unused.lisp")
       (list (list :value '(:status :no-source-location))))
    (declare (ignore forms))
    (is (= 0 exit-code))
    (is (string= (format nil "No source location for smoke-target~%") stdout))
    (is (string= "" stderr))
    (is (null remaining))))

(test replace-symbol-command-unknown-option-is-usage-error
  (multiple-value-bind (exit-code stdout stderr)
      (capture-main-run '("replace-symbol" "--bogus" "smoke-target" "new-form.lisp"))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "Unknown option: --bogus" stderr))
    (is (search "Usage: spectacl replace-symbol [--recompile] <symbol> <new-form-file>" stderr))))
