(in-package #:spectacl)

(defun parse-printed-object (printed &optional context)
  (handler-case
      (multiple-value-bind (object position)
          (safe-read-from-string printed)
        (unless (loop for index from position below (length printed)
                      always (whitespace-character-p (char printed index)))
          (signal-detailed-transport-error
           :protocol-parse-failed
           (cli-context-transport-result context
                                         :phase :parse-response
                                         :payload printed)
           "Unexpected trailing data in remote response: ~A"
           printed))
        object)
    (transport-error (condition)
      (error condition))
    (error (condition)
      (signal-detailed-transport-error
       :protocol-parse-failed
       (cli-context-transport-result context
                                     :phase :parse-response
                                     :payload printed)
       "Unable to parse remote response: ~A~%Payload: ~A"
       condition
       printed))))

(defun execute-query-form (context form)
  "Evaluate the helper form FORM in the image and return its value, read
back. Whatever was printed to standard output meanwhile (by a user's form, a
print-object method, a warning) is not part of the answer and is dropped."
  (multiple-value-bind (output value)
      (eval-with-slynk (cli-context-host context)
                       (cli-context-port context)
                       form
                       :package-name (cli-context-package context)
                       :timeout-ms (cli-context-timeout-ms context))
    (declare (ignore output))
    (parse-printed-object value context)))

(defun normalize-response-status (response)
  (or (getf response :status)
      (signal-runtime-error "Malformed remote response: ~S" response)))

(defparameter +remote-package-name+ "SPECTACL-REMOTE"
  "Package, here and in the image, that holds the symbols of helper forms.")

(defun sanitize-remote-form (form)
  "FORM with its SPECTACL symbols replaced by SPECTACL-REMOTE ones."
  (let ((source-package (find-package "SPECTACL"))
        (target-package (find-package +remote-package-name+))
        (symbol-cache (make-hash-table :test #'eq)))
    (labels ((sanitize (node)
               (cond
                 ((consp node)
                  (cons (sanitize (car node))
                        (sanitize (cdr node))))
                 ((symbolp node)
                  (cond
                    ((or (keywordp node)
                         (null (symbol-package node))
                         (not (eq (symbol-package node) source-package)))
                     node)
                    (t
                     (or (gethash node symbol-cache)
                         (setf (gethash node symbol-cache)
                               (intern (symbol-name node) target-package))))))
                 (t
                  node))))
      (sanitize form))))

(defun remote-form-text (form)
  "Text of the helper form FORM for the image. Every symbol is printed with
its package, in standard syntax, so the text reads the same whatever the
image's current package and printer settings are. EVAL-WITH-SLYNK has the
image read it in SPECTACL-REMOTE."
  (with-standard-io-syntax
    (let ((*package* (find-package "KEYWORD"))
          (*print-readably* nil))
      (prin1-to-string (sanitize-remote-form form)))))

(defun remote-form-wire-text (form-text)
  "Text of a form that makes the image read FORM-TEXT (see REMOTE-FORM-TEXT)
in the SPECTACL-REMOTE package, creating it on first use, evaluate the
result, and return a one-element list holding the value's printed text.

The request's package (--package) therefore only applies to what the helper
code itself reads at run time: the user's symbols and forms. The value is
printed here, in standard syntax and in full, because Slynk's own echo of a
value cuts long lists and long top-level strings; a string inside a list it
leaves alone. DECODE-WIRE-VALUE undoes the wrapping."
  (with-standard-io-syntax
    (let ((*package* (find-package "KEYWORD"))
          (*print-readably* nil))
      (prin1-to-string
       `(progn
          (unless (find-package ,+remote-package-name+)
            (make-package ,+remote-package-name+ :use (list "COMMON-LISP")))
          (let ((value (eval (with-standard-io-syntax
                               (let ((*package* (find-package ,+remote-package-name+)))
                                 (read-from-string ,form-text))))))
            (list (with-standard-io-syntax
                    (let ((*package* (find-package "KEYWORD"))
                          (*print-readably* nil))
                      (prin1-to-string value))))))))))

(defun decode-wire-value (echo)
  "The printed text of a helper form's value, from Slynk's ECHO of the list
that REMOTE-FORM-WIRE-TEXT's form returns. NIL when ECHO is something else."
  (let ((object (ignore-errors (safe-read-from-string echo))))
    (and (consp object)
         (null (rest object))
         (stringp (first object))
         (first object))))

(defun remote-helper-remote-function-definition ()
  '(remote-function (package-name symbol-name)
    (let* ((package (find-package package-name))
           (symbol (and package (find-symbol symbol-name package))))
      (unless (and symbol (fboundp symbol))
        (error "Missing remote function ~A:~A" package-name symbol-name))
      (symbol-function symbol))))

(defun remote-helper-call-remote-definition ()
  '(call-remote (package-name symbol-name &rest arguments)
    (apply (remote-function package-name symbol-name) arguments)))

(defun remote-helper-resolve-package-definition ()
  '(resolve-package (package-name)
    (and package-name (find-package (string-upcase package-name)))))

(defun remote-helper-resolve-symbol-definition ()
  '(resolve-symbol (name default-package-name)
    (let ((double-colon (search "::" name))
          (single-colon (position #\: name)))
      (cond
        (double-colon
         (let ((package (resolve-package (subseq name 0 double-colon))))
           (and package
                (find-symbol (string-upcase (subseq name (+ double-colon 2)))
                             package))))
        (single-colon
         (let ((package (resolve-package (subseq name 0 single-colon))))
           (and package
                (find-symbol (string-upcase (subseq name (1+ single-colon)))
                             package))))
        (t
         (let ((package (resolve-package default-package-name)))
           (and package
                (find-symbol (string-upcase name) package))))))))

(defun remote-helper-canonical-symbol-name-definition ()
  '(canonical-symbol-name (symbol)
    (let ((package (symbol-package symbol)))
      (if (null package)
          (symbol-name symbol)
          (multiple-value-bind (present status)
              (find-symbol (symbol-name symbol) package)
            (declare (ignore present))
            (format nil "~A~A~A"
                    (package-name package)
                    (if (eq status :external) ":" "::")
                    (symbol-name symbol)))))))

(defun remote-helper-location-file-name-definition ()
  '(location-file-name (location)
    (let ((buffer (second location)))
      (cond
        ((and (consp buffer) (eq (first buffer) :file))
         (second buffer))
        ((and (consp buffer) (eq (first buffer) :buffer-and-file))
         (third buffer))
        (t
         nil)))))

(defun remote-helper-location-offset-definition ()
  '(location-offset (location)
    (let ((position (third location)))
      (cond
        ((and (consp position) (eq (first position) :position))
         (second position))
        ;; (:offset base relative), e.g. for definitions compiled from a
        ;; string with a buffer name: base is the string's position.
        ((and (consp position) (eq (first position) :offset))
         (and (integerp (second position))
              (+ (second position)
                 (if (integerp (third position)) (third position) 0))))
        ((listp position)
         (second (find :position position
                       :key (lambda (entry) (and (consp entry) (first entry))))))
        (t
         nil)))))

(defun remote-helper-location-source-definition ()
  '(location-source (location)
    (let ((file-name (and (consp location) (location-file-name location)))
          (offset (and (consp location) (location-offset location))))
      (when file-name
        (let ((source (list :file file-name)))
          (when offset
            (setf source (append source (list :offset offset))))
          source)))))

(defun remote-helper-definition-locations-definition ()
  '(definition-locations (symbol)
    (let ((definitions (call-remote "SLYNK"
                                    "FIND-DEFINITIONS-FOR-EMACS"
                                    (canonical-symbol-name symbol))))
      (remove nil
              (mapcar (lambda (entry) (location-source (second entry)))
                      definitions)))))

(defun remote-helper-definition-file-state-definition ()
  '(definition-file-state (symbol file-name)
    ;; :unchanged when every definition of SYMBOL recorded for FILE-NAME was
    ;; made from the file as it is now, :changed when one was not, :unknown
    ;; when the image has no write date to compare (a form compiled from a
    ;; string, or no SB-INTROSPECT).
    (flet ((introspect (name)
             (let* ((package (find-package "SB-INTROSPECT"))
                    (function-name (and package (find-symbol name package))))
               (and function-name
                    (fboundp function-name)
                    (symbol-function function-name)))))
      (let ((find-sources (introspect "FIND-DEFINITION-SOURCES-BY-NAME"))
            (source-pathname (introspect "DEFINITION-SOURCE-PATHNAME"))
            (source-write-date (introspect "DEFINITION-SOURCE-FILE-WRITE-DATE"))
            (current (ignore-errors (file-write-date file-name)))
            (dates '()))
        (when (and find-sources source-pathname source-write-date current)
          (dolist (type '(:variable :constant :function :generic-function
                          :method :macro :class :structure :condition :type
                          :compiler-macro :setf-expander :symbol-macro
                          :method-combination))
            (dolist (source (ignore-errors (funcall find-sources symbol type)))
              (let ((pathname (ignore-errors (funcall source-pathname source)))
                    (date (ignore-errors (funcall source-write-date source))))
                (when (and pathname
                           date
                           (equal file-name
                                  (ignore-errors
                                    (namestring
                                     (translate-logical-pathname pathname)))))
                  (push date dates))))))
        (cond
          ((null dates) :unknown)
          ((every (lambda (date) (= date current)) dates) :unchanged)
          (t :changed))))))

(defun remote-helper-xref-references-definition ()
  '(xref-references (symbol)
    (let ((xrefs (call-remote "SLYNK"
                              "XREF"
                              :calls
                              (canonical-symbol-name symbol))))
      (if (eq xrefs :not-implemented)
          :not-implemented
          (mapcar (lambda (entry)
                    (cons (first entry)
                          (location-source (second entry))))
                  xrefs)))))

(defun remote-helper-definitions ()
  (list (remote-helper-remote-function-definition)
        (remote-helper-call-remote-definition)
        (remote-helper-resolve-package-definition)
        (remote-helper-resolve-symbol-definition)
        (remote-helper-canonical-symbol-name-definition)
        (remote-helper-location-file-name-definition)
        (remote-helper-location-offset-definition)
        (remote-helper-location-source-definition)
        (remote-helper-definition-locations-definition)
        (remote-helper-definition-file-state-definition)
        (remote-helper-xref-references-definition)))

(defun remote-helper-form (body-form)
  (remote-form-text
   `(labels ,(remote-helper-definitions)
      ,body-form)))

(defun remote-helper-find-first-symbol-definition ()
  '(find-first-symbol (name package-names)
    (loop for package-name in package-names
          for package = (and package-name (find-package package-name))
          when package
            do (multiple-value-bind (symbol presentp)
                   (find-symbol name package)
                 (when presentp
                   (return symbol))))))

(defun remote-helper-cl-user-symbol-definition ()
  '(cl-user-symbol (name)
    (intern name (find-package "CL-USER"))))

(defun remote-helper-ensure-global-value-definition ()
  '(ensure-global-value (name initial-value)
    (let ((symbol (cl-user-symbol name)))
      (unless (boundp symbol)
        (set symbol initial-value))
      (symbol-value symbol))))

(defun remote-helper-debugger-session-table-definition ()
  '(debugger-session-table ()
    (ensure-global-value "*SPECTACL-DEBUGGER-SESSIONS*"
                         (make-hash-table :test #'equal))))

(defun remote-helper-next-debugger-session-id-definition ()
  '(next-debugger-session-id ()
    (let* ((symbol (cl-user-symbol "*SPECTACL-DEBUGGER-SESSION-COUNTER*"))
           (counter (if (boundp symbol)
                        (symbol-value symbol)
                        0)))
      (set symbol (1+ counter))
      (format nil "dbg-~D" (symbol-value symbol)))))

(defun remote-helper-store-debugger-session-definition ()
  '(store-debugger-session (snapshot)
    (let ((session-id (next-debugger-session-id)))
      (setf (gethash session-id (debugger-session-table)) snapshot)
      session-id)))

(defun remote-helper-lookup-debugger-session-definition ()
  '(lookup-debugger-session (session-id)
    (multiple-value-bind (session presentp)
        (gethash session-id (debugger-session-table))
      (values session presentp))))

(defun remote-helper-debugger-active-p-definition ()
  '(debugger-active-p ()
    (let ((stack-top-symbol
            (find-first-symbol "*SLY-DB-STACK-TOP*"
                               '("SLYNK-SBCL"
                                 "SLYNK-ABCL"
                                 "SLYNK-ALLEGRO"
                                 "SLYNK-CCL"
                                 "SLYNK-CLASP"
                                 "SLYNK-CLISP"
                                 "SLYNK-CMUCL"
                                 "SLYNK-CORMAN"
                                 "SLYNK-ECL"
                                 "SLYNK-LISPWORKS"
                                 "SLYNK-MKCL"
                                 "SLYNK-SCL")))
          (condition-symbol
            (find-first-symbol "*SLYNK-DEBUGGER-CONDITION*"
                               '("SLYNK"))))
      (or (and stack-top-symbol (boundp stack-top-symbol))
          (and condition-symbol (boundp condition-symbol))))))

(defun remote-helper-first-line-of-string-definition ()
  '(first-line-of-string (string)
    (let ((end (position #\Newline string)))
      (if end
          (subseq string 0 end)
          string))))

(defun remote-helper-normalize-debugger-condition-definition ()
  '(normalize-debugger-condition (condition)
    (let ((message (or (first condition) ""))
          (type (or (second condition) ""))
          (extra (third condition)))
      (let ((result (list :message message
                          :type type
                          :summary (first-line-of-string message))))
        (if extra
            (append result (list :extra extra))
            result)))))

(defun remote-helper-normalize-debugger-restarts-definition ()
  '(normalize-debugger-restarts (restarts)
    (loop for restart in restarts
          for index from 0
          collect (list :index index
                        :name (or (first restart) "")
                        :description (or (second restart) "")))))

(defun remote-helper-normalize-debugger-frame-definition ()
  '(normalize-debugger-frame (frame)
    (destructuring-bind (index description &rest properties) frame
      (let ((result (list :index index
                          :description description)))
        (when (getf properties :restartable)
          (setf result (append result
                               (list :restartable
                                     (getf properties :restartable)))))
        result))))

(defun remote-helper-normalize-debugger-frame-locals-definition ()
  '(normalize-debugger-frame-locals (locals)
    (loop for local in locals
          collect (list :name (or (getf local :name) "")
                        :id (getf local :id)
                        :value (or (getf local :value) "")))))

(defun remote-helper-normalize-debugger-frame-source-definition ()
  '(normalize-debugger-frame-source (index)
    (let ((location (handler-case
                        (call-remote "SLYNK" "FRAME-SOURCE-LOCATION" index)
                      (error ()
                        nil))))
      (cond
        ((null location)
         nil)
        ((and (consp location) (eq (first location) :error))
         nil)
        ((and (listp location)
              (keywordp (first location))
              (member (first location) '(:file :pathname)))
         location)
        (t
         (location-source location))))))

(defun remote-helper-capture-debugger-frame-snapshot-definition ()
  '(capture-debugger-frame-snapshot (frame)
    (let* ((normalized-frame (normalize-debugger-frame frame))
           (index (getf normalized-frame :index))
           (locals-and-tags (handler-case
                                (call-remote "SLYNK"
                                             "FRAME-LOCALS-AND-CATCH-TAGS"
                                             index)
                              (error ()
                                (list '() '()))))
           (locals (first locals-and-tags))
           (catch-tags (second locals-and-tags))
           (source (normalize-debugger-frame-source index))
           (snapshot normalized-frame))
      (setf snapshot
            (append snapshot
                    (list :locals (normalize-debugger-frame-locals locals)
                          :catch-tags catch-tags)))
      (when source
        (setf snapshot (append snapshot (list :source source))))
      snapshot)))

(defun remote-helper-capture-debugger-snapshot-definition ()
  '(capture-debugger-snapshot ()
    (handler-case
        (if (not (debugger-active-p))
            '(:status :no-debugger)
            (let* ((info (call-remote "SLYNK" "DEBUGGER-INFO-FOR-EMACS" 0 0))
                   (condition (normalize-debugger-condition (first info)))
                   (restarts (normalize-debugger-restarts (second info)))
                   (frames (mapcar #'capture-debugger-frame-snapshot
                                   (call-remote "SLYNK" "BACKTRACE" 0 nil)))
                   (snapshot (list :condition condition
                                   :restarts restarts
                                   :frames frames))
                   (session-id (store-debugger-session snapshot)))
              (list :status :ok
                    :session-id session-id
                    :condition condition
                    :restart-count (length restarts)
                    :frame-count (length frames))))
      (unbound-variable ()
        '(:status :no-debugger)))))

(defun remote-helper-find-session-frame-definition ()
  '(find-session-frame (session frame-index)
    (find frame-index
          (getf session :frames)
          :key (lambda (frame)
                 (getf frame :index)))))

(defun remote-helper-debugger-frame-public-view-definition ()
  '(debugger-frame-public-view (frame)
    (let ((result (list :index (getf frame :index)
                        :description (getf frame :description))))
      (when (getf frame :restartable)
        (setf result (append result
                             (list :restartable
                                   (getf frame :restartable)))))
      result)))

(defun remote-debugger-helper-definitions ()
  (append (remote-helper-definitions)
          (list (remote-helper-find-first-symbol-definition)
                (remote-helper-cl-user-symbol-definition)
                (remote-helper-ensure-global-value-definition)
                (remote-helper-debugger-session-table-definition)
                (remote-helper-next-debugger-session-id-definition)
                (remote-helper-store-debugger-session-definition)
                (remote-helper-lookup-debugger-session-definition)
                (remote-helper-debugger-active-p-definition)
                (remote-helper-first-line-of-string-definition)
                (remote-helper-normalize-debugger-condition-definition)
                (remote-helper-normalize-debugger-restarts-definition)
                (remote-helper-normalize-debugger-frame-definition)
                (remote-helper-normalize-debugger-frame-locals-definition)
                (remote-helper-normalize-debugger-frame-source-definition)
                (remote-helper-capture-debugger-frame-snapshot-definition)
                (remote-helper-capture-debugger-snapshot-definition)
                (remote-helper-find-session-frame-definition)
                (remote-helper-debugger-frame-public-view-definition))))

(defun remote-debugger-helper-form (body-form)
  (remote-form-text
   `(labels ,(remote-debugger-helper-definitions)
      ,body-form)))

(defun make-symbol-query-form (symbol-name default-package body-form)
  (remote-helper-form
   `(let ((resolved-symbol (resolve-symbol ,symbol-name ,default-package)))
      ,body-form)))

(defun make-signature-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      ((not (fboundp resolved-symbol))
       '(:status :no-function))
      (t
       (let ((arglist (ignore-errors
                        (call-remote "SLYNK-BACKEND" "ARGLIST" resolved-symbol))))
         (if (or (null arglist) (eq arglist :not-available))
             '(:status :no-function)
             (list :status :ok :signature (prin1-to-string arglist))))))))

(defun make-doc-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      (t
       (let ((documentation (and (fboundp resolved-symbol)
                                 (documentation resolved-symbol 'function))))
         (if documentation
             (list :status :ok :documentation documentation)
             '(:status :no-documentation)))))))

(defun make-describe-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(if resolved-symbol
        (list :status :ok
              :text (with-output-to-string (stream)
                      (describe resolved-symbol stream)))
        '(:status :symbol-not-found))))

(defun make-apropos-form (term)
  (remote-helper-form
   `(let ((matches '())
          (needle (string-upcase ,term)))
      (do-all-symbols (symbol)
        (let ((canonical-name (canonical-symbol-name symbol)))
          (when (search needle
                        (string-upcase canonical-name)
                        :test #'char=)
            (push canonical-name matches))))
      (list :status :ok
            :symbols (sort (remove-duplicates matches :test #'string=) #'string<)))))

(defun make-find-definition-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      (t
       (list :status :ok
             :name (symbol-name resolved-symbol)
             :locations (definition-locations resolved-symbol))))))

(defun make-source-location-target-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      (t
       (let ((location (first (definition-locations resolved-symbol))))
         (if location
             (list :status :ok
                   :symbol (canonical-symbol-name resolved-symbol)
                   :name (symbol-name resolved-symbol)
                   :location location
                   :file-state (definition-file-state resolved-symbol
                                                      (getf location :file)))
             '(:status :no-source-location)))))))

(defun make-find-refs-form (symbol-name default-package)
  (make-symbol-query-form
   symbol-name
   default-package
   `(cond
      ((null resolved-symbol)
       '(:status :symbol-not-found))
      (t
       (let ((references (xref-references resolved-symbol)))
         (if (eq references :not-implemented)
             '(:status :xref-not-implemented)
             (list :status :ok :references references)))))))

(defun make-debugger-attach-form ()
  (remote-debugger-helper-form
   '(capture-debugger-snapshot)))

(defun make-debugger-backtrace-form (session-id)
  (remote-debugger-helper-form
   `(multiple-value-bind (session presentp)
        (lookup-debugger-session ,session-id)
      (if (not presentp)
          '(:status :session-not-found)
          (list :status :ok
                :session-id ,session-id
                :frames (mapcar #'debugger-frame-public-view
                                (getf session :frames)))))))

(defun make-debugger-frame-locals-form (session-id frame-index)
  (remote-debugger-helper-form
   `(multiple-value-bind (session presentp)
        (lookup-debugger-session ,session-id)
      (if (not presentp)
          '(:status :session-not-found)
          (let ((frame (find-session-frame session ,frame-index)))
            (if (null frame)
                '(:status :frame-not-found)
                (list :status :ok
                      :session-id ,session-id
                      :frame-index ,frame-index
                      :locals (getf frame :locals)
                      :catch-tags (getf frame :catch-tags))))))))

(defun make-debugger-frame-source-form (session-id frame-index)
  (remote-debugger-helper-form
   `(multiple-value-bind (session presentp)
        (lookup-debugger-session ,session-id)
      (if (not presentp)
          '(:status :session-not-found)
          (let ((frame (find-session-frame session ,frame-index)))
            (cond
              ((null frame)
               '(:status :frame-not-found))
              ((null (getf frame :source))
               '(:status :no-source-location))
              (t
               (list :status :ok
                     :session-id ,session-id
                     :frame-index ,frame-index
                     :source (getf frame :source)))))))))

(defun make-debugger-restarts-form (session-id)
  (remote-debugger-helper-form
   `(multiple-value-bind (session presentp)
        (lookup-debugger-session ,session-id)
      (if (not presentp)
          '(:status :session-not-found)
          (list :status :ok
                :session-id ,session-id
                :restarts (getf session :restarts))))))

(defun make-debugger-condition-info-form (session-id)
  (remote-debugger-helper-form
   `(multiple-value-bind (session presentp)
        (lookup-debugger-session ,session-id)
      (if (not presentp)
          '(:status :session-not-found)
          (list :status :ok
                :session-id ,session-id
                :condition (getf session :condition))))))

(defun normalize-location-list (locations)
  (mapcar #'normalize-source-location locations))

(defun normalize-reference-records (references)
  (mapcar (lambda (reference)
            (list :name (car reference)
                  :source (normalize-source-location (cdr reference))))
          references))

(defun sort-reference-records (references)
  (sort (copy-list references)
        (lambda (left right)
          (let ((left-name (getf left :name))
                (right-name (getf right :name))
                (left-location (or (source-location-text (getf left :source)) ""))
                (right-location (or (source-location-text (getf right :source)) "")))
            (or (string< left-name right-name)
                (and (string= left-name right-name)
                     (string< left-location right-location)))))))

(defun render-reference-line (reference)
  (format nil "(~S . ~A)"
          (getf reference :name)
          (if (getf reference :source)
              (format nil "~S" (source-location-text (getf reference :source)))
              "NIL")))

(defun render-reference-lines (references)
  (mapcar #'render-reference-line (sort-reference-records references)))

(defun parse-non-negative-integer (value label)
  (handler-case
      (let ((number (parse-integer value)))
        (when (minusp number)
          (signal-cli-error "~A must be a non-negative integer: ~A" label value))
        number)
    (parse-error ()
      (signal-cli-error "~A must be a non-negative integer: ~A" label value))))

(defun normalize-debugger-condition-result (condition)
  (let ((result (list :message (or (getf condition :message) "")
                      :type (or (getf condition :type) "")
                      :summary (or (getf condition :summary)
                                   (getf condition :message)
                                   ""))))
    (if (getf condition :extra)
        (append result (list :extra (getf condition :extra)))
        result)))

(defun normalize-debugger-frame-summary (frame)
  (let ((result (list :index (getf frame :index)
                      :description (or (getf frame :description) ""))))
    (when (getf frame :restartable)
      (setf result (append result
                           (list :restartable (getf frame :restartable)))))
    result))

(defun normalize-debugger-locals-result (locals)
  (mapcar (lambda (local)
            (list :name (or (getf local :name) "")
                  :id (getf local :id)
                  :value (or (getf local :value) "")))
          locals))

(defun normalize-debugger-restarts-result (restarts)
  (mapcar (lambda (restart)
            (list :index (getf restart :index)
                  :name (or (getf restart :name) "")
                  :description (or (getf restart :description) "")))
          restarts))

(defun debugger-no-debugger-command-result ()
  (make-command-result
   "debugger-attach"
   :no-debugger
   :reason :no-active-debugger
   :message "No active debugger session in the connected image"))

(defun debugger-session-not-found-command-result (command session-id)
  (make-command-result
   command
   :session-not-found
   :reason :debugger-session-not-found
   :message (format nil "Debugger session not found: ~A" session-id)
   :result (list :session-id session-id)))

(defun debugger-frame-not-found-command-result (command session-id frame-index)
  (make-command-result
   command
   :frame-not-found
   :reason :debugger-frame-not-found
   :message (format nil
                    "Frame ~D not found in debugger session ~A"
                    frame-index
                    session-id)
   :result (list :session-id session-id
                 :frame-index frame-index)))

(defun debugger-no-source-command-result (command session-id frame-index)
  (make-command-result
   command
   :no-source
   :reason :no-source-location
   :message (format nil
                    "No source location for frame ~D in debugger session ~A"
                    frame-index
                    session-id)
   :result (list :session-id session-id
                 :frame-index frame-index
                 :source nil)))

(defun first-result-location-text (result)
  (source-location-text
   (first (getf (getf result :result) :locations))))

(defun emit-find-definition-text (result)
  (case (getf result :status)
    (:ok
     (emit-text (first-result-location-text result)))
    (t
     (emit-text (getf result :message)))))

(defun emit-find-refs-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines
      (render-reference-lines
       (getf (getf result :result) :references))))
    (:unsupported
     (signal-runtime-error "~A" (getf result :message)))
    (t
     (emit-text (getf result :message)))))

(defun debugger-attach-lines (payload)
  (let* ((condition (getf payload :condition))
         (summary (or (getf condition :summary)
                      (getf condition :message)
                      "")))
    (remove nil
            (list (format nil "Debugger session ~A attached"
                          (getf payload :session-id))
                  (and (plusp (length summary))
                       (format nil "Condition: ~A" summary))
                  (format nil "Frames: ~D  Restarts: ~D"
                          (getf payload :frame-count)
                          (getf payload :restart-count))))))

(defun emit-debugger-attach-text (result)
  (case (getf result :status)
    (:ok
     (emit-lines (debugger-attach-lines (getf result :result))))
    (t
     (emit-text (getf result :message)))))

(defun debugger-frame-line (frame)
  (format nil "[~D] ~A"
          (getf frame :index)
          (getf frame :description)))

(defun emit-debugger-frame-lines (payload frames)
  (if frames
      (emit-lines (mapcar #'debugger-frame-line frames))
      (emit-text (format nil
                         "No frames available in debugger session ~A"
                         (getf payload :session-id)))))

(defun emit-debugger-backtrace-text (result)
  (case (getf result :status)
    (:ok
     (let* ((payload (getf result :result))
            (frames (getf payload :frames)))
       (emit-debugger-frame-lines payload frames)))
    (t
     (emit-text (getf result :message)))))

(defun debugger-local-line (local)
  (format nil "~A = ~A"
          (getf local :name)
          (getf local :value)))

(defun debugger-catch-tag-line (tag)
  (format nil "catch-tag: ~A" tag))

(defun debugger-frame-locals-lines (locals catch-tags)
  (append (mapcar #'debugger-local-line locals)
          (mapcar #'debugger-catch-tag-line catch-tags)))

(defun emit-debugger-frame-locals-text (result)
  (case (getf result :status)
    (:ok
     (let* ((payload (getf result :result))
            (frame-index (getf payload :frame-index))
            (locals (getf payload :locals))
            (catch-tags (getf payload :catch-tags))
            (lines (debugger-frame-locals-lines locals catch-tags)))
       (if lines
           (emit-lines lines)
           (emit-text (format nil
                              "No locals or catch tags for frame ~D"
                              frame-index)))))
    (t
     (emit-text (getf result :message)))))

(defun result-source-location-text (result)
  (source-location-text
   (getf (getf result :result) :source)))

(defun emit-debugger-frame-source-text (result)
  (case (getf result :status)
    (:ok
     (emit-text (result-source-location-text result)))
    (t
     (emit-text (getf result :message)))))

(defun debugger-restart-line (restart)
  (format nil "[~D] ~A - ~A"
          (getf restart :index)
          (getf restart :name)
          (getf restart :description)))

(defun emit-debugger-restart-lines (payload restarts)
  (if restarts
      (emit-lines (mapcar #'debugger-restart-line restarts))
      (emit-text (format nil
                         "No restarts available in debugger session ~A"
                         (getf payload :session-id)))))

(defun emit-debugger-restarts-text (result)
  (case (getf result :status)
    (:ok
     (let* ((payload (getf result :result))
            (restarts (getf payload :restarts)))
       (emit-debugger-restart-lines payload restarts)))
    (t
     (emit-text (getf result :message)))))

(defun debugger-condition-extra-line (condition)
  (let ((extra (getf condition :extra)))
    (when extra
      (format nil "Extra: ~S" extra))))

(defun debugger-condition-lines (condition)
  (remove nil
          (list (getf condition :message)
                (format nil "Type: ~A" (getf condition :type))
                (debugger-condition-extra-line condition))))

(defun emit-debugger-condition-info-text (result)
  (case (getf result :status)
    (:ok
     (let* ((payload (getf result :result))
            (condition (getf payload :condition)))
       (emit-lines (debugger-condition-lines condition))))
    (t
     (emit-text (getf result :message)))))

(defun find-definition-command-result (symbol-name response)
  (case (normalize-response-status response)
    (:ok
     (let ((locations (normalize-location-list
                       (mapcar (lambda (location)
                                 (confirmed-source-location location
                                                            (getf response :name)))
                               (getf response :locations)))))
       (if locations
           (make-command-result
            "find-definition"
            :ok
            :result (list :symbol symbol-name
                          :locations locations))
           (make-command-result
            "find-definition"
            :no-source
            :reason :no-source-location
            :message (format nil "No source location for ~A" symbol-name)
            :result (list :symbol symbol-name
                          :locations '())))))
    (:symbol-not-found
     (make-command-result
      "find-definition"
      :not-found
      :reason :symbol-not-found
      :message "Symbol not found"
      :result (list :symbol symbol-name)))
    (t
     (signal-runtime-error "Unexpected find-definition response: ~S" response))))

(defun find-refs-command-result (symbol-name response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "find-refs"
      :ok
      :result (list :symbol symbol-name
                    :references (normalize-reference-records
                                 (getf response :references)))))
    (:symbol-not-found
     (make-command-result
      "find-refs"
      :not-found
      :reason :symbol-not-found
      :message "Symbol not found"
      :result (list :symbol symbol-name)))
    (:xref-not-implemented
     (make-command-result
      "find-refs"
      :unsupported
      :reason :xref-not-implemented
      :message "Xref support is not available in the connected image"
      :result (list :symbol symbol-name)))
    (t
     (signal-runtime-error "Unexpected find-refs response: ~S" response))))

(defun debugger-attach-command-result (response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "debugger-attach"
      :ok
      :result (list :session-id (getf response :session-id)
                    :frame-count (getf response :frame-count)
                    :restart-count (getf response :restart-count)
                    :condition (normalize-debugger-condition-result
                                (getf response :condition)))))
    (:no-debugger
     (debugger-no-debugger-command-result))
    (t
     (signal-runtime-error "Unexpected debugger-attach response: ~S" response))))

(defun debugger-backtrace-command-result (session-id response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "backtrace"
      :ok
      :result (list :session-id session-id
                    :frames (mapcar #'normalize-debugger-frame-summary
                                    (getf response :frames)))))
    (:session-not-found
     (debugger-session-not-found-command-result "backtrace" session-id))
    (t
     (signal-runtime-error "Unexpected backtrace response: ~S" response))))

(defun debugger-frame-locals-command-result (session-id frame-index response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "frame-locals"
      :ok
      :result (list :session-id session-id
                    :frame-index frame-index
                    :locals (normalize-debugger-locals-result
                             (or (getf response :locals) '()))
                    :catch-tags (or (getf response :catch-tags) '()))))
    (:session-not-found
     (debugger-session-not-found-command-result "frame-locals" session-id))
    (:frame-not-found
     (debugger-frame-not-found-command-result
      "frame-locals"
      session-id
      frame-index))
    (t
     (signal-runtime-error "Unexpected frame-locals response: ~S" response))))

(defun debugger-frame-source-command-result (session-id frame-index response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "frame-source"
      :ok
      :result (list :session-id session-id
                    :frame-index frame-index
                    :source (normalize-source-location
                             (getf response :source)))))
    (:session-not-found
     (debugger-session-not-found-command-result "frame-source" session-id))
    (:frame-not-found
     (debugger-frame-not-found-command-result
      "frame-source"
      session-id
      frame-index))
    (:no-source-location
     (debugger-no-source-command-result
      "frame-source"
      session-id
      frame-index))
    (t
     (signal-runtime-error "Unexpected frame-source response: ~S" response))))

(defun debugger-restarts-command-result (session-id response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "restarts"
      :ok
      :result (list :session-id session-id
                    :restarts (normalize-debugger-restarts-result
                               (or (getf response :restarts) '())))))
    (:session-not-found
     (debugger-session-not-found-command-result "restarts" session-id))
    (t
     (signal-runtime-error "Unexpected restarts response: ~S" response))))

(defun debugger-condition-info-command-result (session-id response)
  (case (normalize-response-status response)
    (:ok
     (make-command-result
      "condition-info"
      :ok
      :result (list :session-id session-id
                    :condition (normalize-debugger-condition-result
                                (getf response :condition)))))
    (:session-not-found
     (debugger-session-not-found-command-result
      "condition-info"
      session-id))
    (t
     (signal-runtime-error "Unexpected condition-info response: ~S" response))))

(defun handle-signature-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "signature <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form context
                                       (make-signature-form symbol-name
                                                            (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-text (getf response :signature)))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (:no-function
       (emit-text (format nil "No function binding for ~A" symbol-name)))
      (t
       (signal-runtime-error "Unexpected signature response: ~S" response)))))

(defun handle-doc-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "doc <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form context
                                       (make-doc-form symbol-name
                                                      (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-text (getf response :documentation)))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (:no-documentation
       (emit-text (format nil "No function documentation for ~A" symbol-name)))
      (t
       (signal-runtime-error "Unexpected doc response: ~S" response)))))

(defun handle-describe-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "describe <symbol>"))
         (symbol-name (first arguments))
         (response (execute-query-form context
                                       (make-describe-form symbol-name
                                                           (cli-context-package context)))))
    (case (normalize-response-status response)
      (:ok
       (emit-text (context-cut-text context (getf response :text))))
      (:symbol-not-found
       (emit-text "Symbol not found"))
      (t
       (signal-runtime-error "Unexpected describe response: ~S" response)))))

(defun handle-apropos-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "apropos <term>"))
         (response (execute-query-form context
                                       (make-apropos-form (first arguments)))))
    (case (normalize-response-status response)
      (:ok
       (emit-lines (getf response :symbols)))
      (t
       (signal-runtime-error "Unexpected apropos response: ~S" response)))))

(defun handle-find-definition-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "find-definition <symbol>"))
         (symbol-name (first arguments))
         (result (find-definition-command-result
                  symbol-name
                  (execute-query-form context
                                      (make-find-definition-form
                                       symbol-name
                                       (cli-context-package context))))))
    (emit-command-result context result #'emit-find-definition-text)))

(defun handle-find-refs-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "find-refs <symbol>"))
         (symbol-name (first arguments))
         (result (find-refs-command-result
                  symbol-name
                  (execute-query-form context
                                      (make-find-refs-form symbol-name
                                                           (cli-context-package context))))))
    (emit-command-result context result #'emit-find-refs-text)))

(defun handle-debugger-attach-command (context)
  (require-exact-command-arguments context 0 "debugger-attach")
  (emit-command-result
   context
   (debugger-attach-command-result
    (execute-query-form context (make-debugger-attach-form)))
   #'emit-debugger-attach-text))

(defun handle-debugger-backtrace-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "backtrace <session-id>"))
         (session-id (first arguments)))
    (emit-command-result
     context
     (debugger-backtrace-command-result
      session-id
      (execute-query-form context
                          (make-debugger-backtrace-form session-id)))
     #'emit-debugger-backtrace-text)))

(defun handle-debugger-frame-locals-command (context)
  (let* ((arguments (require-exact-command-arguments
                     context
                     2
                     "frame-locals <session-id> <frame-index>"))
         (session-id (first arguments))
         (frame-index (parse-non-negative-integer
                       (second arguments)
                       "Frame index")))
    (emit-command-result
     context
     (debugger-frame-locals-command-result
      session-id
      frame-index
      (execute-query-form context
                          (make-debugger-frame-locals-form
                           session-id
                           frame-index)))
     #'emit-debugger-frame-locals-text)))

(defun handle-debugger-frame-source-command (context)
  (let* ((arguments (require-exact-command-arguments
                     context
                     2
                     "frame-source <session-id> <frame-index>"))
         (session-id (first arguments))
         (frame-index (parse-non-negative-integer
                       (second arguments)
                       "Frame index")))
    (emit-command-result
     context
     (debugger-frame-source-command-result
      session-id
      frame-index
      (execute-query-form context
                          (make-debugger-frame-source-form
                           session-id
                           frame-index)))
     #'emit-debugger-frame-source-text)))

(defun handle-debugger-restarts-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "restarts <session-id>"))
         (session-id (first arguments)))
    (emit-command-result
     context
     (debugger-restarts-command-result
      session-id
      (execute-query-form context
                          (make-debugger-restarts-form session-id)))
     #'emit-debugger-restarts-text)))

(defun handle-debugger-condition-info-command (context)
  (let* ((arguments (require-exact-command-arguments
                     context
                     1
                     "condition-info <session-id>"))
         (session-id (first arguments)))
    (emit-command-result
     context
     (debugger-condition-info-command-result
      session-id
      (execute-query-form context
                          (make-debugger-condition-info-form session-id)))
     #'emit-debugger-condition-info-text)))

(defun handle-list-symbols-command (context)
  (let* ((arguments (require-exact-command-arguments context 1 "list-symbols <file>"))
         (entries (collect-top-level-definition-records-from-file
                   (first arguments)
                   :supported-operators +basic-top-level-definition-operators+)))
    (emit-lines
     (mapcar (lambda (entry)
               (format nil "~A ~A ~D"
                       (getf entry :kind)
                       (getf entry :name)
                       (getf entry :offset)))
             entries))))

(register-command "signature" #'handle-signature-command :description "argument list")
(register-command "doc" #'handle-doc-command :description "docstring")
(register-command "describe" #'handle-describe-command :description "full describe (good for classes/generics)")
(register-command "apropos" #'handle-apropos-command :description "search symbols by substring")
(register-command "find-definition"
                  #'handle-find-definition-command
                  :description "source file and offset"
                  :machine-readable-p t)
(register-command "find-refs"
                  #'handle-find-refs-command
                  :description "all call sites"
                  :machine-readable-p t)
(register-command "debugger-attach"
                  #'handle-debugger-attach-command
                  :description "capture the active debugger stop"
                  :machine-readable-p t)
(register-command "backtrace"
                  #'handle-debugger-backtrace-command
                  :description "show frames for a debugger session"
                  :machine-readable-p t)
(register-command "frame-locals"
                  #'handle-debugger-frame-locals-command
                  :description "show locals and catch tags for a frame"
                  :machine-readable-p t)
(register-command "frame-source"
                  #'handle-debugger-frame-source-command
                  :description "show source location for a frame"
                  :machine-readable-p t)
(register-command "restarts"
                  #'handle-debugger-restarts-command
                  :description "list available restarts for a debugger session"
                  :machine-readable-p t)
(register-command "condition-info"
                  #'handle-debugger-condition-info-command
                  :description "show the active debugger condition summary"
                  :machine-readable-p t)
(register-command "list-symbols" #'handle-list-symbols-command :description "all top-level definitions in a file")
