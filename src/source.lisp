(in-package #:spectacl)

(defparameter +source-trim-characters+
  '(#\Space #\Tab #\Newline #\Return #\Page))

(defparameter +single-form-eof+ (gensym "SOURCE-FORM-EOF"))
(defparameter +common-top-level-definition-operators+
  '(defun defmacro defclass defvar defparameter defconstant defgeneric defmethod))
(defparameter +basic-top-level-definition-operators+
  +common-top-level-definition-operators+)
(defparameter +discovery-top-level-definition-operators+
  +common-top-level-definition-operators+)

(defvar *source-data-readtable*
  (let ((readtable (copy-readtable nil)))
    (set-dispatch-macro-character
     #\# #\.
     (lambda (stream subchar argument)
       (declare (ignore subchar argument))
       (list :read-time-eval (read stream t nil t)))
     readtable)
    readtable)
  "Readtable for reading source forms as data in the CLI: #.FORM reads as
(:read-time-eval FORM) and is never evaluated.")

(defun source-location-plist-p (thing)
  (and (listp thing)
       (or (getf thing :file)
           (getf thing :pathname))))

(defun make-source-location (&key file offset line column form-path)
  (let ((location (list :file file)))
    (when offset
      (setf location (append location (list :offset offset))))
    (when line
      (setf location (append location (list :line line))))
    (when column
      (setf location (append location (list :column column))))
    (when form-path
      (setf location (append location (list :form-path form-path))))
    location))

(defun whitespace-character-p (character)
  (member character '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun newline-character-p (character)
  (member character '(#\Newline #\Return)))

(defun skip-line-comment (content position)
  (or (position #\Newline content :start position)
      (length content)))

(defun skip-block-comment (content position)
  ;; Support nested #| ... |# comments so offsets remain aligned with source.
  (let ((depth 1)
        (index (+ position 2))
        (limit (length content)))
    (loop while (< index limit)
          do (cond
               ((and (< (1+ index) limit)
                     (char= (char content index) #\#)
                     (char= (char content (1+ index)) #\|))
                (incf depth)
                (incf index 2))
               ((and (< (1+ index) limit)
                     (char= (char content index) #\|)
                     (char= (char content (1+ index)) #\#))
                (decf depth)
                (incf index 2)
                (when (zerop depth)
                  (return-from skip-block-comment index)))
               (t
                (incf index))))
    limit))

(defun skip-insignificant-content (content position)
  (let ((index position)
        (limit (length content)))
    (loop while (< index limit)
          for character = (char content index)
          do (cond
               ((whitespace-character-p character)
                (incf index))
               ((char= character #\;)
                (setf index (skip-line-comment content index))
                (when (< index limit)
                  (incf index)))
               ((and (< (1+ index) limit)
                     (char= character #\#)
                     (char= (char content (1+ index)) #\|))
                (setf index (skip-block-comment content index)))
               (t
                (return index)))
          finally (return index))))

(defun parse-file-offset (location-string)
  (let ((separator (position #\: location-string :from-end t)))
    (unless separator
      (signal-runtime-error "Malformed source location: ~A" location-string))
    (let ((file-name (subseq location-string 0 separator))
          (offset-string (subseq location-string (1+ separator))))
      (unless (plusp (length file-name))
        (signal-runtime-error "Malformed source location: ~A" location-string))
      (handler-case
          (let ((offset (parse-integer offset-string)))
            (unless (plusp offset)
              (signal-runtime-error "Malformed source location: ~A" location-string))
            (values file-name offset))
        (parse-error ()
          (signal-runtime-error "Malformed source location: ~A" location-string))))))

(defun location-string-for-error (location)
  (cond
    ((stringp location)
     location)
    ((source-location-plist-p location)
     (source-location-display-string location))
    (t
     (prin1-to-string location))))

(defun local-source-index (offset)
  (if (plusp offset)
      (1- offset)
      (signal-runtime-error "Malformed source offset: ~D" offset)))

(defun line-column-for-index (content index)
  (let ((line 1)
        (column 1))
    (loop for position from 0 below index
          for character = (char content position)
          do (if (char= character #\Newline)
                 (setf line (1+ line)
                       column 1)
                 (incf column)))
    (values line column)))

(defun resolve-existing-source-file (input-path)
  (let ((resolved (probe-file input-path)))
    (unless resolved
      (signal-runtime-error "Unable to read source file ~A: file does not exist"
                            input-path))
    (namestring (truename resolved))))

(defun detect-newline-style (content)
  (let ((newline-position (position #\Newline content)))
    (cond
      ((null newline-position)
       (string #\Newline))
      ((and (plusp newline-position)
            (char= (char content (1- newline-position)) #\Return))
       (format nil "~C~C" #\Return #\Newline))
      (t
       (string #\Newline)))))

(defun source-location-file-and-offset (location)
  (cond
    ((stringp location)
     (parse-file-offset location))
    ((source-location-plist-p location)
     (let ((file-name (or (getf location :file)
                          (getf location :pathname)))
           (offset (getf location :offset)))
       (unless (and (stringp file-name)
                    (plusp (length file-name))
                    (integerp offset)
                    (plusp offset))
         (signal-runtime-error "Malformed source location: ~A"
                               (location-string-for-error location)))
       (values file-name offset)))
    (t
     (signal-runtime-error "Malformed source location: ~A"
                           (location-string-for-error location)))))

(defun source-line-column-for-file-offset (file-name offset)
  (let ((content (uiop:read-file-string file-name)))
    (line-column-for-index content (local-source-index offset))))

(defun enrich-source-location (location)
  (let* ((file-name (getf location :file))
         (offset (getf location :offset))
         (line (getf location :line))
         (column (getf location :column)))
    (if (or (null file-name)
            (null offset)
            (and line column))
        location
        (handler-case
            (multiple-value-bind (computed-line computed-column)
                (source-line-column-for-file-offset file-name offset)
              (make-source-location :file file-name
                                    :offset offset
                                    :line computed-line
                                    :column computed-column
                                    :form-path (getf location :form-path)))
          (error ()
            location)))))

(defun normalize-source-location (location)
  (cond
    ((null location)
     nil)
    ((stringp location)
     (multiple-value-bind (file-name offset)
         (parse-file-offset location)
       (enrich-source-location
        (make-source-location :file file-name :offset offset))))
    ((source-location-plist-p location)
     (enrich-source-location
      (make-source-location :file (or (getf location :file)
                                      (getf location :pathname))
                            :offset (getf location :offset)
                            :line (getf location :line)
                            :column (getf location :column)
                            :form-path (getf location :form-path))))
    (t
     (signal-runtime-error "Malformed source location: ~A"
                           (location-string-for-error location)))))

(defun source-location-display-string (location)
  (let ((normalized
          (cond
            ((null location)
             nil)
            ((or (stringp location)
                 (source-location-plist-p location))
             (normalize-source-location location))
            (t
             nil))))
    (when normalized
      (let ((file-name (getf normalized :file))
            (offset (getf normalized :offset)))
        (if offset
            (format nil "~A:~D" file-name offset)
            file-name)))))

(defun scan-form-error (location-string)
  (signal-runtime-error "Unable to scan top-level form at ~A" location-string))

(defun read-suppressed-form-end (content start)
  "Index just after the object that starts at START in CONTENT, or NIL at the
end of CONTENT. The reader finds it under *READ-SUPPRESS*, so character
literals, strings, comments and |symbols| count as the reader counts them,
no symbol is interned, no package has to exist and nothing is evaluated.
Signals the reader's error for an incomplete form."
  (let ((*read-suppress* t))
    (multiple-value-bind (form end)
        (read-from-string content nil +single-form-eof+
                          :start start
                          :preserve-whitespace t)
      (unless (eq form +single-form-eof+)
        end))))

(defun scan-top-level-form-end (content start-index location-string)
  (let ((limit (length content)))
    (unless (< start-index limit)
      (signal-runtime-error "Malformed source location: ~A" location-string))
    (unless (char= (char content start-index) #\()
      (scan-form-error location-string))
    (or (handler-case (read-suppressed-form-end content start-index)
          (error ()
            nil))
        (scan-form-error location-string))))

(defun read-source-file-string (file-name location-string)
  (handler-case
      (uiop:read-file-string file-name)
    (error (condition)
      (signal-runtime-error "Unable to read top-level form at ~A: ~A"
                            location-string
                            condition))))

(defun source-form-values (file-name content start end)
  (multiple-value-bind (line column)
      (line-column-for-index content start)
    (values file-name
            (1+ start)
            line
            column
            content
            start
            end
            (subseq content start end))))

(define-condition unconfirmed-definition (spectacl-error)
  ()
  (:documentation "The form at the location the image gave for a definition
does not define it, and the definition could not be found by name."))

(defun canonical-symbol-name-part (canonical-name)
  "The symbol name in PACKAGE:NAME, PACKAGE::NAME or NAME."
  (let ((double-colon (search "::" canonical-name))
        (single-colon (position #\: canonical-name)))
    (cond
      (double-colon (subseq canonical-name (+ double-colon 2)))
      (single-colon (subseq canonical-name (1+ single-colon)))
      (t canonical-name))))

(defun definition-name-designator-name (designator)
  "Name of what a defining form's second element designates: NAME,
(setf NAME), or (NAME option...) as in defstruct."
  (cond
    ((null designator)
     nil)
    ((symbolp designator)
     (symbol-name designator))
    ((and (consp designator)
          (symbolp (first designator))
          (string= (symbol-name (first designator)) "SETF")
          (consp (rest designator))
          (symbolp (second designator)))
     (symbol-name (second designator)))
    ((and (consp designator)
          (symbolp (first designator))
          (first designator))
     (symbol-name (first designator)))
    (t
     nil)))

(defun form-defined-name (content head)
  "Name that the list form opening at HEAD in CONTENT appears to define (its
second element), and the name of its operator. NIL when HEAD does not open
such a form. Only the form's first two elements are read."
  (when (and (< head (length content))
             (char= (char content head) #\())
    (handler-case
        (let ((*readtable* *source-data-readtable*))
          (multiple-value-bind (operator position)
              (safe-read-from-string content :start (1+ head))
            (when (and operator (symbolp operator))
              (let ((name (definition-name-designator-name
                           (safe-read-from-string content :start position))))
                (and name
                     (values name (symbol-name operator)))))))
      (error ()
        nil))))

(defun conditional-form-head (content start)
  "START, or for a form behind #+FEATURE or #-FEATURE the index where the
form itself starts."
  (loop
    (unless (and (< (1+ start) (length content))
                 (char= (char content start) #\#)
                 (member (char content (1+ start)) '(#\+ #\-)))
      (return start))
    (let ((feature-end (ignore-errors
                        (read-suppressed-form-end content (+ start 2)))))
      (unless feature-end
        (return start))
      (setf start (skip-insignificant-content content feature-end)))))

(defun top-level-form-heads (content)
  "Indexes where the top-level forms of CONTENT start, as the reader delimits
them. Stops at the first form that does not read."
  (let ((offset 0)
        (heads '()))
    (loop
      (setf offset (skip-insignificant-content content offset))
      (when (>= offset (length content))
        (return))
      (let ((end (ignore-errors (read-suppressed-form-end content offset))))
        (unless (and end (> end offset))
          (return))
        (push (conditional-form-head content offset) heads)
        (setf offset end)))
    (nreverse heads)))

(defun defining-operator-name-p (operator-name)
  (and (>= (length operator-name) 3)
       (string= "DEF" operator-name :end2 3)))

(defun definition-candidate-heads (content name)
  "Top-level forms of CONTENT with a DEF... operator that name NAME."
  (loop for head in (top-level-form-heads content)
        when (multiple-value-bind (form-name operator-name)
                 (form-defined-name content head)
               (and form-name
                    (string= form-name name)
                    (defining-operator-name-p operator-name)))
          collect head))

(defun locate-definition-start (content anchor name file-state)
  "Index in CONTENT of the form to treat as the definition of NAME, which the
image places at ANCHOR, or NIL when that cannot be confirmed.

The image's location goes stale when the file is edited without loading it
again, so the form at ANCHOR is only taken when it names NAME. Otherwise the
single top-level defining form that names NAME is taken. A definition made by
a form that does not name it (a defstruct accessor, a macro's expansion) is
taken on the image's word, unless FILE-STATE says the file changed after it
was loaded (:changed), or says nothing (not :unchanged) and no top-level
form starts at ANCHOR."
  (if (or (null name)
          (equal name (form-defined-name content anchor)))
      anchor
      (let ((candidates (definition-candidate-heads content name)))
        (cond
          ((and candidates (null (rest candidates)))
           (first candidates))
          ((eq file-state :unchanged)
           anchor)
          ((eq file-state :changed)
           nil)
          ((member anchor (top-level-form-heads content))
           anchor)
          (t
           nil)))))

(defun signal-unconfirmed-definition (symbol-name location file-name file-state)
  (error 'unconfirmed-definition
         :message (format nil "Cannot confirm the definition of ~A at ~A: the form there does not define it~:[~;, and the file changed after it was loaded~]. Load the file again (spectacl recompile-file ~A), then retry."
                          symbol-name
                          (location-string-for-error location)
                          (eq file-state :changed)
                          file-name)))

(defun source-form-data-at-location (location &key symbol name file-state)
  "Values describing the form to act on for the definition the image places
at LOCATION: file, offset, line, column, file content, start, end and text.
With SYMBOL (a canonical symbol name) or NAME, the form is confirmed or
found by name first; see LOCATE-DEFINITION-START."
  (multiple-value-bind (file-name raw-offset)
      (source-location-file-and-offset location)
    (let* ((content (read-source-file-string file-name
                                             (location-string-for-error location)))
           (anchor (skip-insignificant-content content
                                               (local-source-index raw-offset)))
           (name (or name
                     (and symbol (canonical-symbol-name-part symbol))))
           (start (locate-definition-start content anchor name file-state)))
      (unless start
        (signal-unconfirmed-definition symbol location file-name file-state))
      (when (>= start (length content))
        (signal-runtime-error "Malformed source location: ~A"
                              (location-string-for-error location)))
      (let ((end (scan-top-level-form-end
                  content
                  start
                  (location-string-for-error location))))
        (source-form-values file-name content start end)))))

(defun target-source-form-data (target)
  "SOURCE-FORM-DATA-AT-LOCATION for a source-location target response."
  (source-form-data-at-location (getf target :location)
                                :symbol (getf target :symbol)
                                :name (getf target :name)
                                :file-state (getf target :file-state)))

(defun confirmed-source-location (location name)
  "LOCATION (a :file/:offset plist), moved to the single defining form that
names NAME when the form at LOCATION does not. For reporting: never refuses,
and returns LOCATION unchanged when its file cannot be read here."
  (or (ignore-errors
       (let* ((file-name (getf location :file))
              (offset (getf location :offset))
              (content (and file-name offset name
                            (uiop:read-file-string file-name))))
         (when content
           (let* ((anchor (skip-insignificant-content content
                                                      (local-source-index offset)))
                  (start (locate-definition-start content anchor name :unchanged)))
             (if (= start anchor)
                 location
                 (make-source-location :file file-name
                                       :offset (1+ start)))))))
      location))

(defun ensure-single-top-level-form-tail (content start next-offset input-path)
  (let ((tail (skip-insignificant-content content next-offset)))
    (unless (>= tail (length content))
      (signal-runtime-error "New form file ~A must contain exactly one top-level form"
                            input-path))
    (subseq content start next-offset)))

(defun ensure-single-top-level-stdin-tail (content start next-offset)
  (let ((tail (skip-insignificant-content content next-offset)))
    (unless (>= tail (length content))
      (signal-runtime-error "Standard input must contain exactly one top-level form"))
    (subseq content start next-offset)))

(defun single-top-level-form-text (content start next-offset input-path stdin-p)
  (if stdin-p
      (ensure-single-top-level-stdin-tail content start next-offset)
      (ensure-single-top-level-form-tail content start next-offset input-path)))

(defun call-with-source-read-package (package-name thunk)
  (let ((package (and package-name
                      (find-package package-name))))
    (let ((*package* (or package *package*)))
      (funcall thunk))))

(defun read-standard-input-string (&optional (stream *standard-input*))
  (with-output-to-string (output)
    (loop for character = (read-char stream nil nil)
          while character
          do (write-char character output))))

(defun read-source-form-from-string (content start)
  (let ((*readtable* *source-data-readtable*))
    (safe-read-from-string content
                           :eof-error-p nil
                           :eof-value +single-form-eof+
                           :start start)))

(defun signal-missing-top-level-form (input-path stdin-p)
  (if stdin-p
      (signal-runtime-error "Standard input does not contain a top-level form")
      (signal-runtime-error "New form file ~A does not contain a top-level form"
                            input-path)))

(defun read-single-top-level-form-string-data
    (content input-path &key package-name stdin-p (read-form-p t))
  "Return the text of the single top-level form in CONTENT and, when
READ-FORM-P, the form read as data. The text is delimited without reading
the form as data, so it may use reader syntax this CLI does not have."
  (let ((start (skip-insignificant-content content 0)))
    (when (>= start (length content))
      (signal-missing-top-level-form input-path stdin-p))
    (handler-case
        (let ((end (read-suppressed-form-end content start)))
          (unless end
            (signal-missing-top-level-form input-path stdin-p))
          (values (single-top-level-form-text content start end input-path stdin-p)
                  (and read-form-p
                       (call-with-source-read-package
                        package-name
                        (lambda ()
                          (nth-value 0 (read-source-form-from-string content
                                                                      start)))))))
      (spectacl-error (condition)
        (error condition))
      (error (condition)
        (if stdin-p
            (signal-runtime-error "Unable to read standard input: ~A"
                                  condition)
            (signal-runtime-error "Unable to read new form file ~A: ~A"
                                  input-path
                                  condition))))))

(defun read-single-top-level-form-file-data (input-path &key package-name)
  (let* ((resolved-path (resolve-existing-source-file input-path))
         (content (uiop:read-file-string resolved-path)))
    (multiple-value-bind (form-text form)
        (read-single-top-level-form-string-data content input-path
                                                :package-name package-name)
      (values form-text form resolved-path))))

(defun read-single-top-level-form-file (input-path &key package-name)
  (nth-value 0
             (read-single-top-level-form-file-data input-path
                                                  :package-name package-name)))

(defun read-single-top-level-form-stdin-data (&key package-name
                                                   (stream *standard-input*)
                                                   (read-form-p t))
  (let ((content (read-standard-input-string stream)))
    (multiple-value-bind (form-text form)
        (read-single-top-level-form-string-data content
                                                "<stdin>"
                                                :package-name package-name
                                                :stdin-p t
                                                :read-form-p read-form-p)
      (values (string-right-trim '(#\Space #\Tab #\Newline #\Return #\Page)
                                 form-text)
              form
              "<stdin>"))))

(defun top-level-definition-record (form offset supported-operators)
  (when (and (consp form)
             (symbolp (first form)))
    (let ((operator (first form))
          (name (second form)))
      (when (and (member operator supported-operators)
                 (symbolp name))
        (list :kind (string-downcase (symbol-name operator))
              :name (string-downcase (symbol-name name))
              :offset offset)))))

(defun collect-top-level-definition-records
    (content &key (supported-operators +basic-top-level-definition-operators+))
  (let ((offset 0)
        (records '()))
    (loop
      (setf offset (skip-insignificant-content content offset))
      (when (>= offset (length content))
        (return (nreverse records)))
      (multiple-value-bind (form next-offset)
          (read-source-form-from-string content offset)
        (when (eq form +single-form-eof+)
          (return (nreverse records)))
        (let ((record (top-level-definition-record form
                                                   offset
                                                   supported-operators)))
          (when record
            (push record records)))
        (setf offset next-offset)))))

(defun collect-top-level-definition-records-from-file
    (file-path &key
                 (supported-operators +basic-top-level-definition-operators+)
                 (resolve-path-p nil))
  (let ((effective-path (if resolve-path-p
                            (resolve-existing-source-file file-path)
                            file-path)))
    (handler-case
        (values (collect-top-level-definition-records
                 (uiop:read-file-string effective-path)
                 :supported-operators supported-operators)
                effective-path)
      (error (condition)
        (signal-runtime-error "Unable to read source file ~A: ~A"
                              file-path
                              condition)))))

(defun top-level-form-start-by-index (content target-index)
  (when (and (integerp target-index)
             (minusp target-index))
    (return-from top-level-form-start-by-index nil))
  (let ((offset 0)
        (index 0))
    (loop
      (setf offset (skip-insignificant-content content offset))
      (when (>= offset (length content))
        (return nil))
      (when (= index target-index)
        (return offset))
      (multiple-value-bind (form next-offset)
          (read-source-form-from-string content offset)
        (when (eq form +single-form-eof+)
          (return nil))
        (setf offset next-offset)
        (incf index)))))

(defun source-definition-offset-string (pathname source-index)
  (when source-index
    (format nil "~A:~D" pathname (1+ source-index))))

(defun source-definition-form-path-index (pathname form-path)
  (when (and (consp form-path)
             (integerp (first form-path))
             (not (minusp (first form-path))))
    (let ((content (uiop:read-file-string pathname)))
      (top-level-form-start-by-index content (first form-path)))))

(defun definition-start-index (pathname source-data)
  (let ((character-offset (getf source-data :character-offset))
        (form-path (getf source-data :form-path)))
    (cond
      ((and (integerp character-offset)
            (not (minusp character-offset)))
       character-offset)
      (t
       (source-definition-form-path-index pathname form-path)))))

(defun definition-source-location-string (source-data)
  (let ((pathname (getf source-data :pathname)))
    (when pathname
      (handler-case
          (source-definition-offset-string pathname
                                           (definition-start-index pathname source-data))
        (error ()
          nil)))))

(defun normalize-definition-source-location (source-data)
  (let* ((pathname (getf source-data :pathname))
         (start-index (and pathname
                           (handler-case
                               (definition-start-index pathname source-data)
                             (error ()
                               nil)))))
    (when pathname
      (let ((location (make-source-location :file pathname
                                            :offset (and start-index (1+ start-index))
                                            :form-path (getf source-data :form-path))))
        (if start-index
            (enrich-source-location location)
            location)))))

(defun in-package-designator-name (text start)
  "Return the package name designated right after START in TEXT, e.g. for
#:foo, :foo, \"FOO\" or foo, upcased unless it was a string."
  (let* ((begin (position-if-not (lambda (character)
                                   (member character '(#\Space #\Tab #\Newline #\Return)))
                                 text :start start))
         (end (and begin
                   (position-if (lambda (character)
                                  (member character '(#\Space #\Tab #\Newline #\Return #\))))
                                text :start begin))))
    (when (and begin end (< begin end))
      (let ((token (subseq text begin end)))
        (cond
          ((and (> (length token) 1) (char= (char token 0) #\"))
           (string-trim "\"" token))
          ((and (> (length token) 2) (string= "#:" token :end2 2))
           (string-upcase (subseq token 2)))
          ((and (> (length token) 1) (char= (char token 0) #\:))
           (string-upcase (subseq token 1)))
          (t
           (string-upcase token)))))))

(defun source-package-at (content index)
  "Name of the package of the last top-level (in-package ...) form that
starts a line before INDEX in CONTENT, or NIL."
  (loop with marker = "(in-package"
        for position = (search marker content :test #'char-equal :end2 index :from-end t)
          then (search marker content :test #'char-equal :end2 position :from-end t)
        while position
        when (or (zerop position)
                 (member (char content (1- position)) '(#\Newline #\Return)))
          return (in-package-designator-name content (+ position (length marker)))))
