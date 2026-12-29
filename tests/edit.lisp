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

(defun edit-temp-artifacts (source-path)
  (directory
   (merge-pathnames ".spectacl-edit-*"
                    (make-pathname :name nil :type nil :defaults source-path))))

(test replace-symbol-command-updates-source-file
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun smoke-target () 2)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path)))
           (artifacts-before (length (edit-temp-artifacts source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))))
         (is (= 0 exit-code))
         (is (string=
              (format nil "Replaced CL-USER:SMOKE-TARGET in ~A~%" (namestring source-path))
              stdout))
         (is (string= "" stderr))
         (is (null remaining))
         (is (= 1 (length forms)))
         (is (string= (format nil "(defun smoke-target () 2)~%")
                      (uiop:read-file-string source-path)))
         (is (= artifacts-before
                (length (edit-temp-artifacts source-path)))))))))

(test replace-symbol-command-reads-new-form-from-stdin
  (call-main-with-temp-source
   (format nil "(defun smoke-target () 1)~%")
   (lambda (source-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            '("replace-symbol" "--stdin" "smoke-target")
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location)))
            :stdin (format nil "(defun smoke-target () 12)~%"))
         (is (= 0 exit-code))
         (is (string= (format nil "Replaced CL-USER:SMOKE-TARGET in ~A~%"
                              (namestring source-path))
                      stdout))
         (is (string= "" stderr))
         (is (= 1 (length forms)))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () 12)~%")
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
         (is (= 0 exit-code))
         (is (string=
              (format nil "Inserted before CL-USER:BETA in ~A~%" (namestring source-path))
              stdout))
         (is (string= "" stderr))
         (is (null remaining))
         (is (= 1 (length forms)))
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
         (is (= 0 exit-code))
         (is (string=
              (format nil "Inserted after CL-USER:ALPHA in ~A~%" (namestring source-path))
              stdout))
         (is (string= "" stderr))
         (is (null remaining))
         (is (= 1 (length forms)))
         (is (string=
              (format nil "(defun alpha () 1)~C~C~C~C(defun inserted () 0)~C~C~C~C(defun beta () 2)~C~C"
                      #\Return #\Newline
                      #\Return #\Newline
                      #\Return #\Newline
                      #\Return #\Newline
                      #\Return #\Newline)
              (uiop:read-file-string source-path))))))))

(test replace-symbol-command-dry-run-previews-without-writing
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun smoke-target () 2)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "--dry-run" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))))
         (is (= 0 exit-code))
         (is (string=
              (format nil "Would replace CL-USER:SMOKE-TARGET in ~A~%" (namestring source-path))
              stdout))
         (is (string= "" stderr))
         (is (= 1 (length forms)))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () 1)~%")
                      (uiop:read-file-string source-path))))))))

(test replace-symbol-command-diff-previews-unified-diff
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun smoke-target () 2)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "--diff" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))))
         (is (= 0 exit-code))
         (is (search "Would replace CL-USER:SMOKE-TARGET in" stdout))
         (is (search "--- current" stdout))
         (is (search "+++ updated" stdout))
         (is (search "-(defun smoke-target () 1)" stdout))
         (is (search "+(defun smoke-target () 2)" stdout))
         (is (string= "" stderr))
         (is (= 1 (length forms)))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () 1)~%")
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
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "Replaced CL-USER:SMOKE-TARGET in" stderr))
         (is (search "recompilation failed for CL-USER:SMOKE-TARGET" stderr))
         (is (search "error: undefined function (sample.lisp:1)" stderr))
         (is (null remaining))
         (is (= 2 (length forms)))
         (is (string= (format nil "(defun smoke-target () (missing-call))~%")
                      (uiop:read-file-string source-path))))))))

(test replace-symbol-command-rolls-back-when-requested
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun smoke-target () (missing-call))"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path)))
           (artifacts-before (length (edit-temp-artifacts source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol"
                  "--recompile"
                  "--rollback-on-compile-failure"
                  "smoke-target"
                  (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))
                  (list :value '(:status :compile-failed
                                 :successp nil
                                 :duration 0.2
                                 :notes ((:message "undefined function"
                                          :severity :error
                                          :location "sample.lisp:1"))))
                  ;; Recompiling the original form restores the image.
                  (list :value '(:status :ok
                                 :successp t
                                 :duration 0.1
                                 :notes ()))))
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "changes were rolled back" stderr))
         (is (search "error: undefined function (sample.lisp:1)" stderr))
         (is (= 3 (length forms)))
         (is (search "(defun smoke-target () 1)" (third forms)))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () 1)~%")
                      (uiop:read-file-string source-path)))
         (is (= artifacts-before
                (length (edit-temp-artifacts source-path)))))))))

(test replace-symbol-command-rejects-mismatched-definition-before-writing
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun other-target () 2)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))))
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "must preserve definition identity" stderr))
         (is (= 1 (length forms)))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () 1)~%")
                      (uiop:read-file-string source-path))))))))

(test replace-symbol-command-allows-same-defmethod-signature
  (let ((source-content
          (format nil "(defgeneric risk-score (item))~%(defmethod risk-score :around ((item risk-item)) (+ 1 (call-next-method)))~%"))
        (new-form-content
          "(defmethod risk-score :around ((item risk-item)) (+ 2 (call-next-method)))"))
    (call-with-temp-edit-files
     source-content
     new-form-content
     (lambda (source-path new-form-path)
       (let ((location (format nil "~A:~D"
                               (namestring source-path)
                               (1+ (search "(defmethod risk-score"
                                           source-content)))))
         (multiple-value-bind (exit-code stdout stderr forms remaining)
             (capture-main-run-with-scripted-slynk
              (list "replace-symbol" "risk-score" (namestring new-form-path))
              (list (list :value `(:status :ok
                                   :symbol "CL-USER:RISK-SCORE"
                                   :location ,location))))
           (is (= 0 exit-code))
           (is (search "Replaced CL-USER:RISK-SCORE" stdout))
           (is (string= "" stderr))
           (is (= 1 (length forms)))
           (is (null remaining))
           (is (search "(+ 2 (call-next-method))"
                       (uiop:read-file-string source-path)))))))))

(test replace-symbol-command-rejects-changed-defmethod-specializer
  (let ((source-content
          (format nil "(defgeneric risk-score (item))~%(defmethod risk-score :around ((item risk-item)) (+ 1 (call-next-method)))~%"))
        (new-form-content
          "(defmethod risk-score :around ((item other-risk-item)) (+ 2 (call-next-method)))"))
    (call-with-temp-edit-files
     source-content
     new-form-content
     (lambda (source-path new-form-path)
       (let ((location (format nil "~A:~D"
                               (namestring source-path)
                               (1+ (search "(defmethod risk-score"
                                           source-content)))))
         (multiple-value-bind (exit-code stdout stderr forms remaining)
             (capture-main-run-with-scripted-slynk
              (list "replace-symbol" "risk-score" (namestring new-form-path))
              (list (list :value `(:status :ok
                                   :symbol "CL-USER:RISK-SCORE"
                                   :location ,location))))
           (is (= 1 exit-code))
           (is (string= "" stdout))
           (is (search "must preserve definition identity" stderr))
           (is (= 1 (length forms)))
           (is (null remaining))
           (is (string= source-content
                        (uiop:read-file-string source-path)))))))))

(test replace-symbol-json-preview-envelope
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun smoke-target () 2)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "--format" "json"
                  "replace-symbol" "--dry-run" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))))
         (is (= 0 exit-code))
         (is (search "\"command\":\"replace-symbol\"" stdout))
         (is (search "\"status\":\"ok\"" stdout))
         (is (search "\"preview\":true" stdout))
         (is (search "\"edit-applied\":false" stdout))
         (is (search "\"write-succeeded\":false" stdout))
         (is (search "\"recompile-requested\":false" stdout))
         (is (string= "" stderr))
         (is (= 1 (length forms)))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () 1)~%")
                      (uiop:read-file-string source-path))))))))

(test replace-symbol-json-read-error-envelope
  (call-with-temp-edit-files
   (format nil "(defun smoke-target () 1)~%")
   "(defun other-target () 2)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            (list "--format" "json"
                  "replace-symbol" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))))
         (is (= 1 exit-code))
         (is (search "\"command\":\"replace-symbol\"" stdout))
         (is (search "\"status\":\"read-error\"" stdout))
         (is (search "\"reason\":\"replacement-form-mismatch\"" stdout))
         (is (string= "" stderr))
         (is (= 1 (length forms)))
         (is (null remaining))
         (is (string= (format nil "(defun smoke-target () 1)~%")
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
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "must contain exactly one top-level form" stderr))
         (is (= 1 (length forms)))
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
    (is (search "Usage: spectacl replace-symbol [--dry-run] [--diff] [--recompile] [--rollback-on-compile-failure] [--stdin] <symbol> [<new-form-file>]"
                stderr))))

(test replace-symbol-command-rollback-without-recompile-is-usage-error
  (multiple-value-bind (exit-code stdout stderr)
      (capture-main-run
       '("replace-symbol" "--rollback-on-compile-failure" "smoke-target" "new-form.lisp"))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "--rollback-on-compile-failure requires --recompile" stderr))))

(test replace-symbol-command-preview-and-recompile-is-usage-error
  (multiple-value-bind (exit-code stdout stderr)
      (capture-main-run
       '("replace-symbol" "--dry-run" "--recompile" "smoke-target" "new-form.lisp"))
    (is (= 1 exit-code))
    (is (string= "" stdout))
    (is (search "Preview options cannot be combined with --recompile" stderr))))

(test replace-symbol-command-empty-stdin-is-runtime-error
  (call-main-with-temp-source
   (format nil "(defun smoke-target () 1)~%")
   (lambda (source-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            '("replace-symbol" "--stdin" "smoke-target")
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location)))
            :stdin "")
         (declare (ignore forms))
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "Standard input does not contain a top-level form" stderr))
         (is (null remaining)))))))

(test replace-symbol-command-stdin-rejects-multiple-forms
  (call-main-with-temp-source
   (format nil "(defun smoke-target () 1)~%")
   (lambda (source-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            '("replace-symbol" "--stdin" "smoke-target")
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location)))
            :stdin (format nil "(defun smoke-target () 1)~%(defun helper () 2)~%"))
         (declare (ignore forms))
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "Standard input must contain exactly one top-level form" stderr))
         (is (null remaining)))))))

(test form-end-follows-the-reader
  (flet ((form-text (content)
           (subseq content 0 (spectacl::scan-top-level-form-end content 0 "test:1"))))
    (dolist (form '("(defun close-paren-p (c) (char= c #\\)))"
                    "(defun open-paren-p (c) (char= c #\\())"
                    "(defun quote-p (c) (char= c #\\\"))"
                    "(defun semi-p (c) (char= c #\\;))"
                    "(defun odd () '|a)b|)"
                    "(defun commented () #| ) |# 1 ; )
  2)"
                    "(defun texty () \"a ) \\\" b\")"
                    "(defun read-time () #.(+ 1 2) other-package::name)"))
      (is (string= form
                   (form-text (format nil "~A~%~%(defun next () 1)~%" form)))))
    (is (search "Unable to scan top-level form"
                (spectacl::spectacl-error-message
                 (capture-spectacl-error
                  (lambda ()
                    (spectacl::scan-top-level-form-end "(defun open (" 0 "test:1"))))))))

(test replace-symbol-command-handles-character-literals
  (call-with-temp-edit-files
   (format nil "(defun close-paren-p (c)~%  (char= c #\\)))~%~%(defun after () 1)~%")
   (format nil "(defun close-paren-p (c)~%  (eql c #\\)))~%")
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:1" (namestring source-path))))
       (multiple-value-bind (exit-code stdout stderr)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "close-paren-p" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:CLOSE-PAREN-P"
                                 :location ,location))))
         (declare (ignore stdout))
         (is (= 0 exit-code))
         (is (string= "" stderr))
         ;; The whole old form is replaced, and the newline that ends the
         ;; new-form file adds no blank line.
         (is (string= (format nil "(defun close-paren-p (c)~%  (eql c #\\)))~%~%(defun after () 1)~%")
                      (uiop:read-file-string source-path))))))))

(test replace-symbol-command-accepts-read-eval-in-new-form
  (call-with-read-eval-sentinel
   (lambda (sentinel)
     (call-with-temp-edit-files
      (format nil "(defun smoke-target () 1)~%")
      (format nil "(defun smoke-target () ~A)" (read-eval-sentinel-form-string))
      (lambda (source-path new-form-path)
        (let ((location (format nil "~A:1" (namestring source-path))))
          (multiple-value-bind (exit-code stdout stderr)
              (capture-main-run-with-scripted-slynk
               (list "replace-symbol" "smoke-target" (namestring new-form-path))
               (list (list :value `(:status :ok
                                    :symbol "CL-USER:SMOKE-TARGET"
                                    :location ,location))))
            (declare (ignore stdout))
            (is (= 0 exit-code))
            (is (string= "" stderr))
            (is (search "#.(setf" (uiop:read-file-string source-path)))
            (is (eq :unchanged (symbol-value sentinel))))))))))

(test replace-symbol-command-finds-moved-definition-by-name
  (call-with-temp-edit-files
   *shifted-source*
   "(defun smoke-target () :replaced)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:~D" (namestring source-path)
                             (shifted-source-offset "(define-condition"))))
       (multiple-value-bind (exit-code stdout stderr)
           (capture-main-run-with-scripted-slynk
            (list "replace-symbol" "smoke-target" (namestring new-form-path))
            (list (list :value `(:status :ok
                                 :symbol "CL-USER::SMOKE-TARGET"
                                 :name "SMOKE-TARGET"
                                 :location ,location
                                 :file-state :changed))))
         (declare (ignore stdout))
         (is (= 0 exit-code))
         (is (string= "" stderr))
         (let ((content (uiop:read-file-string source-path)))
           (is (search "(define-condition neighbour (error) ())" content))
           (is (search "(defun smoke-target () :replaced)" content))
           (is-false (search ":new" content))))))))

(test replace-symbol-command-refuses-unconfirmed-definition
  (call-with-temp-edit-files
   *shifted-source*
   "(defun neighbour-p (x) x)"
   (lambda (source-path new-form-path)
     (let ((location (format nil "~A:~D" (namestring source-path)
                             (shifted-source-offset "(define-condition"))))
       (dolist (format-arguments '(() ("--format" "json")))
         (multiple-value-bind (exit-code stdout stderr)
             (capture-main-run-with-scripted-slynk
              (append format-arguments
                      (list "replace-symbol" "neighbour-p" (namestring new-form-path)))
              (list (list :value `(:status :ok
                                   :symbol "CL-USER::NEIGHBOUR-P"
                                   :name "NEIGHBOUR-P"
                                   :location ,location
                                   :file-state :changed))))
           (is (= 1 exit-code))
           (is (search (if format-arguments "\"status\":\"stale-source\"" "Cannot confirm the definition")
                       (if format-arguments stdout stderr)))
           (is (string= *shifted-source* (uiop:read-file-string source-path)))))))))
