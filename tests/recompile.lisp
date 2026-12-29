(in-package #:spectacl-tests)

(in-suite recompile-suite)

(defun capture-main-run-with-scripted-slynk (arguments responses
                                            &key (stdin nil stdin-p))
  (let ((remaining (copy-list responses))
        (captured-forms '())
        (original (symbol-function 'spectacl::eval-with-slynk)))
    (unwind-protect
         (progn
           (setf (symbol-function 'spectacl::eval-with-slynk)
                 (lambda (host port form &key package-name timeout-ms)
                   (declare (ignore host port package-name))
                   (declare (ignore timeout-ms))
                   (push form captured-forms)
                   (unless remaining
                     (error "No scripted Slynk response available."))
                   (let ((response (pop remaining)))
                     (values (or (getf response :output) "")
                             (prin1-to-string (getf response :value))
                             '()))))
           (multiple-value-bind (exit-code stdout stderr)
               (if stdin-p
                   (capture-main-run arguments :stdin stdin)
                   (capture-main-run arguments))
             (values exit-code stdout stderr (nreverse captured-forms) remaining)))
      (setf (symbol-function 'spectacl::eval-with-slynk) original))))

(defun call-with-remote-function-stubs (bindings thunk)
  (let ((created-packages '())
        (original-bindings '()))
    (unwind-protect
         (progn
           (dolist (binding bindings)
             (destructuring-bind (package-name symbol-name function) binding
               (let* ((package (or (find-package package-name)
                                   (let ((new-package (make-package package-name :use '("CL"))))
                                     (push new-package created-packages)
                                     new-package)))
                      (symbol (or (find-symbol symbol-name package)
                                  (intern symbol-name package)))
                      (had-definition-p (fboundp symbol)))
                 (push (list symbol had-definition-p
                             (when had-definition-p
                               (symbol-function symbol)))
                       original-bindings)
                 (setf (symbol-function symbol) function))))
           (funcall thunk))
      (dolist (binding original-bindings)
        (destructuring-bind (symbol had-definition-p original-function) binding
          (if had-definition-p
              (setf (symbol-function symbol) original-function)
              (fmakunbound symbol))))
      (dolist (package created-packages)
        (delete-package package)))))

(defun evaluate-generated-remote-form (form-string)
  (eval (read-from-string form-string)))

(test recompile-command-renders-success-and-builds-compile-form
  (call-main-with-temp-source
   (format nil "(defun smoke-target () 1)~C~C" #\Return #\Newline)
   (lambda (path)
     (let ((location (format nil "~A:1" (namestring path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            '("recompile" "smoke-target")
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))
                  (list :value '(:status :ok
                                 :successp t
                                 :duration 0.1
                                 :notes nil))))
         (is (= 0 exit-code))
         (is (string= (format nil "Recompiled CL-USER:SMOKE-TARGET~%") stdout))
         (is (string= "" stderr))
         (is (null remaining))
         (is (= 2 (length forms)))
         (is (search "FIND-DEFINITIONS-FOR-EMACS" (first forms)))
         (is (search "COMPILE-STRING-FOR-EMACS" (second forms)))
         (is (search "defun smoke-target" (second forms)))
         (is-false (search (string #\Return) (second forms)))
         (is (search ":POSITION 1" (second forms)))
         (is (search ":LINE 1 1" (second forms))))))))

(test recompile-command-symbol-not-found
  (multiple-value-bind (exit-code stdout stderr forms remaining)
      (capture-main-run-with-scripted-slynk
       '("recompile" "missing")
       (list (list :value '(:status :symbol-not-found))))
    (declare (ignore forms))
    (is (= 0 exit-code))
    (is (string= (format nil "Symbol not found~%") stdout))
    (is (string= "" stderr))
    (is (null remaining))))

(test recompile-command-no-source-location
  (multiple-value-bind (exit-code stdout stderr forms remaining)
      (capture-main-run-with-scripted-slynk
       '("recompile" "smoke-target")
       (list (list :value '(:status :no-source-location))))
    (declare (ignore forms))
    (is (= 0 exit-code))
    (is (string= (format nil "No source location for smoke-target~%") stdout))
    (is (string= "" stderr))
    (is (null remaining))))

(test recompile-command-compile-failure-is-nonzero
  (call-main-with-temp-source
   "(defun smoke-target () 1)\n"
   (lambda (path)
     (let ((location (format nil "~A:1" (namestring path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            '("recompile" "smoke-target")
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))
                  (list :value '(:status :compile-failed
                                 :successp nil
                                 :duration 0.2
                                 :notes ((:message "unused variable"
                                          :severity :warning
                                          :location nil)
                                         (:message "boom"
                                          :severity :error
                                          :location "sample.lisp:2"))))))
         (declare (ignore forms))
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "Compilation failed for CL-USER:SMOKE-TARGET" stderr))
         (is (search "Compiler notes: 1 error, 1 warning" stderr))
         (is (search "error: boom (sample.lisp:2)" stderr))
         (is-false (search "warning: unused variable" stderr))
         (is-false (search "Usage: spectacl" stderr))
         (is (null remaining)))))))

(test recompile-file-success-loads-and-summarizes-notes
  (call-main-with-temp-source
   "(defun from-file () 1)\n"
   (lambda (path)
     (multiple-value-bind (exit-code stdout stderr forms remaining)
         (capture-main-run-with-scripted-slynk
          (list "recompile-file" (namestring path))
          (list (list :value '(:status :ok
                               :successp t
                               :duration 0.3
                               :loaded t
                               :faslfile "sample.fasl"
                               :notes ((:message "style"
                                        :severity :style-warning
                                        :location nil))))))
       (is (= 0 exit-code))
       (is (string=
            (format nil "Compiled and loaded ~A~%Compiler notes: 1 style warning~%"
                    (namestring path))
            stdout))
       (is (string= "" stderr))
       (is (null remaining))
       (is (= 1 (length forms)))
       (is (search "COMPILE-FILE-FOR-EMACS" (first forms)))
         (is (search "LOAD-FILE" (first forms)))))))

(test make-recompile-form-normalizes-notes-in-remote-context
  (let (captured-call)
    (call-with-remote-function-stubs
     (list
      (list "SLYNK"
            "COMPILE-STRING-FOR-EMACS"
            (lambda (form-text source-file location original-source load-p)
              (setf captured-call
                    (list form-text source-file location original-source load-p))
              (list :result
                    (list (list :message "style"
                                :severity :style-warning
                                :location
                                (list nil
                                      '(:file "sample.lisp")
                                      '(:position 17))))
                    t
                    0.25
                    nil
                    nil))))
     (lambda ()
       (let ((response
               (evaluate-generated-remote-form
                (spectacl::make-recompile-form "(defun sample () 1)"
                                               "sample.lisp"
                                               17
                                               3
                                               5))))
         ;; The buffer name (the source file) keeps the recorded definition
         ;; location at the form, not at the file's first form.
         (is (equal '("(defun sample () 1)"
                      "sample.lisp"
                      ((:position 17) (:line 3 5))
                      "sample.lisp"
                      nil)
                    captured-call))
          (is (equal '(:status :ok
                       :successp t
                       :duration 0.25
                       :notes ((:message "style"
                                 :severity :style-warning
                                 :source (:file "sample.lisp" :offset 17))))
                     response)))))))

(test make-recompile-file-form-loads-fasl-and-normalizes-notes
  (let (captured-compile-call loaded-fasl)
    (call-with-remote-function-stubs
     (list
      (list "SLYNK"
            "COMPILE-FILE-FOR-EMACS"
            (lambda (source-file load-p)
              (setf captured-compile-call (list source-file load-p))
              (list :result
                    (list (list :message "warning"
                                :severity :warning
                                :location
                                (list nil
                                      '(:file "sample.lisp")
                                      '(:position 41))))
                    t
                    0.5
                    nil
                    "sample.fasl")))
      (list "SLYNK"
            "LOAD-FILE"
            (lambda (faslfile)
              (setf loaded-fasl faslfile)
              :loaded)))
     (lambda ()
       (let ((response
               (evaluate-generated-remote-form
                (spectacl::make-recompile-file-form "sample.lisp"))))
         (is (equal '("sample.lisp" t) captured-compile-call))
         (is (string= "sample.fasl" loaded-fasl))
          (is (equal '(:status :ok
                       :successp t
                       :duration 0.5
                       :faslfile "sample.fasl"
                       :loaded t
                       :message nil
                       :notes ((:message "warning"
                                 :severity :warning
                                 :source (:file "sample.lisp" :offset 41))))
                     response)))))))

(test recompile-file-load-failure-is-nonzero
  (call-main-with-temp-source
   "(defun from-file () 1)\n"
   (lambda (path)
     (multiple-value-bind (exit-code stdout stderr forms remaining)
         (capture-main-run-with-scripted-slynk
          (list "recompile-file" (namestring path))
          (list (list :value '(:status :load-failed
                               :successp t
                               :duration 0.3
                               :loaded nil
                               :faslfile "sample.fasl"
                               :message "load boom"
                               :notes nil))))
       (declare (ignore forms))
       (is (= 1 exit-code))
       (is (string= "" stdout))
       (is (search "Load failed for" stderr))
       (is (search "load boom" stderr))
       (is (null remaining))))))

(test recompile-file-json-envelope
  (call-main-with-temp-source
   "(defun from-file () 1)\n"
   (lambda (path)
     (multiple-value-bind (exit-code stdout stderr forms remaining)
         (capture-main-run-with-scripted-slynk
          (list "--format" "json" "recompile-file" (namestring path))
          (list (list :value '(:status :ok
                               :successp t
                               :duration 0.3
                               :loaded t
                               :faslfile "sample.fasl"
                               :notes nil))))
       (declare (ignore forms))
       (is (= 0 exit-code))
       (is (search "\"command\":\"recompile-file\"" stdout))
       (is (search "\"status\":\"ok\"" stdout))
       (is (search "\"faslfile\":\"sample.fasl\"" stdout))
       (is (string= "" stderr))
       (is (null remaining))))))

(test recompile-json-failure-includes-structured-diagnostics
  (call-main-with-temp-source
   "(defun smoke-target () 1)\n"
   (lambda (path)
     (let ((location (format nil "~A:1" (namestring path))))
       (multiple-value-bind (exit-code stdout stderr forms remaining)
           (capture-main-run-with-scripted-slynk
            '("--format" "json" "recompile" "smoke-target")
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:SMOKE-TARGET"
                                 :location ,location))
                  (list :value `(:status :compile-failed
                                 :successp nil
                                 :duration 0.2
                                 :notes ((:message "boom"
                                          :severity :error
                                          :location ,location)
                                         (:message "unused variable"
                                          :severity :warning
                                          :location nil))))))
         (declare (ignore forms))
         (is (= 1 exit-code))
         (is (search "\"command\":\"recompile\"" stdout))
         (is (search "\"status\":\"compile-failed\"" stdout))
         (is (search "\"diagnostics\":[" stdout))
         (is (search "\"severity\":\"error\"" stdout))
         (is (search "\"message\":\"boom\"" stdout))
         (is (search "\"file\":\"" stdout))
         (is (search "\"offset\":1" stdout))
         (is (search "\"line\":1" stdout))
         (is (search "\"column\":1" stdout))
         (is (string= "" stderr))
         (is (null remaining)))))))

(test source-package-at-finds-preceding-in-package
  (let ((content (format nil "(defpackage #:alpha (:use #:cl))~%(in-package #:alpha)~%(defun one () 1)~%(in-package :beta)~%(defun two () 2)~%")))
    (is (null (spectacl::source-package-at content 5)))
    (is (string= "ALPHA" (spectacl::source-package-at content (search "(defun one" content))))
    (is (string= "BETA" (spectacl::source-package-at content (search "(defun two" content))))))

(test make-recompile-form-binds-buffer-package
  (let ((form (spectacl::make-recompile-form "(defun sample () 1)" "sample.lisp" 17 3 5 "ALPHA")))
    (is (search "\"*BUFFER-PACKAGE*\"" form))
    (is (search "\"ALPHA\"" form))))

(test recompile-command-sends-whole-form-with-character-literal
  (call-main-with-temp-source
   (format nil "(defun close-paren-p (c)~%  (char= c #\\)))~%~%(defun after () 1)~%")
   (lambda (path)
     (let ((location (format nil "~A:1" (namestring path))))
       (multiple-value-bind (exit-code stdout stderr forms)
           (capture-main-run-with-scripted-slynk
            '("recompile" "close-paren-p")
            (list (list :value `(:status :ok
                                 :symbol "CL-USER:CLOSE-PAREN-P"
                                 :location ,location))
                  (list :value '(:status :ok :successp t :duration 0.1 :notes nil))))
         (is (= 0 exit-code))
         (is (string= (format nil "Recompiled CL-USER:CLOSE-PAREN-P~%") stdout))
         (is (string= "" stderr))
         (is (search "(char= c #\\\\)))" (second forms)))
         (is-false (search "defun after" (second forms))))))))

(defparameter *shifted-source*
  (format nil "(in-package #:cl-user)~%~%(defvar *added* 2)~%~%(define-condition neighbour (error) ())~%~%(defun smoke-target ()~%  :new)~%"))

(defun shifted-source-offset (needle)
  (1+ (search needle *shifted-source*)))

(test locate-definition-start-confirms-or-finds-by-name
  (let* ((content *shifted-source*)
         (neighbour (search "(define-condition" content))
         (target (search "(defun smoke-target" content))
         (inside (search "(error)" content)))
    ;; The form at the anchor names the symbol.
    (is (= target (spectacl::locate-definition-start content target "SMOKE-TARGET" :changed)))
    ;; A neighbour is there: the single defining form with that name is found.
    (is (= target (spectacl::locate-definition-start content neighbour "SMOKE-TARGET" :changed)))
    (is (= target (spectacl::locate-definition-start content neighbour "SMOKE-TARGET" :unchanged)))
    (is (= target (spectacl::locate-definition-start content inside "SMOKE-TARGET" nil)))
    ;; No form names it (a defstruct accessor, a macro's expansion): the
    ;; image's word counts unless the file changed.
    (is (= neighbour (spectacl::locate-definition-start content neighbour "NEIGHBOUR-P" :unchanged)))
    (is (= neighbour (spectacl::locate-definition-start content neighbour "NEIGHBOUR-P" :unknown)))
    (is (null (spectacl::locate-definition-start content neighbour "NEIGHBOUR-P" :changed)))
    (is (null (spectacl::locate-definition-start content inside "NEIGHBOUR-P" :unknown)))
    ;; Two forms name it: no guess.
    (let ((twice (format nil "~A~%(defmethod smoke-target :after ())~%" content)))
      (is (null (spectacl::locate-definition-start twice neighbour "SMOKE-TARGET" :changed))))))

(test form-defined-name-reads-only-the-head
  (flet ((name (text)
           (multiple-value-list (spectacl::form-defined-name text 0))))
    (is (equal '("FOO" "DEFUN") (name "(defun foo () #.(error \"not evaluated\"))")))
    (is (equal '("FOO" "DEFUN") (name "(defun (setf foo) (value) value)")))
    (is (equal '("POINT" "DEFSTRUCT") (name "(defstruct (point (:conc-name p-)) x y)")))
    (is (equal '("FOO" "DEFMETHOD") (name "(defmethod other-package:foo ((x t)))")))
    (is (equal '(nil) (name "(let ((x 1)) x)")))
    (is (equal '(nil) (name "()")))
    (is (equal '(nil) (name "foo")))))

(test recompile-command-finds-moved-definition-by-name
  (call-main-with-temp-source
   *shifted-source*
   (lambda (path)
     ;; The image still places SMOKE-TARGET where the neighbour now is.
     (let ((location (format nil "~A:~D" (namestring path)
                             (shifted-source-offset "(define-condition"))))
       (multiple-value-bind (exit-code stdout stderr forms)
           (capture-main-run-with-scripted-slynk
            '("recompile" "smoke-target")
            (list (list :value `(:status :ok
                                 :symbol "CL-USER::SMOKE-TARGET"
                                 :name "SMOKE-TARGET"
                                 :location ,location
                                 :file-state :changed))
                  (list :value '(:status :ok :successp t :duration 0.1 :notes nil))))
         (is (= 0 exit-code))
         (is (string= (format nil "Recompiled CL-USER::SMOKE-TARGET~%") stdout))
         (is (string= "" stderr))
         (is (search "defun smoke-target" (second forms)))
         (is-false (search "define-condition" (second forms)))
         (is (search (format nil ":POSITION ~D" (shifted-source-offset "(defun smoke-target"))
                     (second forms))))))))

(test recompile-command-refuses-unconfirmed-definition
  (call-main-with-temp-source
   *shifted-source*
   (lambda (path)
     (let ((location (format nil "~A:~D" (namestring path)
                             (shifted-source-offset "(define-condition")))
           (target `(:status :ok
                     :symbol "CL-USER::NEIGHBOUR-P"
                     :name "NEIGHBOUR-P"
                     :file-state :changed)))
       (multiple-value-bind (exit-code stdout stderr forms)
           (capture-main-run-with-scripted-slynk
            '("recompile" "neighbour-p")
            (list (list :value (append target (list :location location)))))
         (is (= 1 exit-code))
         (is (string= "" stdout))
         (is (search "Cannot confirm the definition of CL-USER::NEIGHBOUR-P" stderr))
         (is (search "the file changed after it was loaded" stderr))
         (is (search "recompile-file" stderr))
         (is (= 1 (length forms))))
       (multiple-value-bind (exit-code stdout stderr)
           (capture-main-run-with-scripted-slynk
            '("--format" "json" "recompile" "neighbour-p")
            (list (list :value (append target (list :location location)))))
         (is (= 1 exit-code))
         (is (string= "" stderr))
         (is (search "\"status\":\"stale-source\"" stdout))
         (is (search "\"reason\":\"definition-not-confirmed\"" stdout)))))))
