(in-package #:spectacl)

(defparameter +source-trim-characters+
  '(#\Space #\Tab #\Newline #\Return #\Page))

(defparameter +single-form-eof+ (gensym "SOURCE-FORM-EOF"))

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

(defun scan-top-level-form-end (content start-index location-string)
  (let ((limit (length content))
        (index start-index)
        (depth 0)
        (in-string nil)
        (escaped nil)
        (line-comment nil)
        (block-comment-depth 0)
        (opened-list nil))
    (unless (< start-index limit)
      (signal-runtime-error "Malformed source location: ~A" location-string))
    (unless (char= (char content start-index) #\()
      (signal-runtime-error "Unable to scan top-level form at ~A" location-string))
    (loop while (< index limit)
          for character = (char content index)
          do (cond
               (line-comment
                (when (char= character #\Newline)
                  (setf line-comment nil))
                (incf index))
               (in-string
                (cond
                  (escaped
                   (setf escaped nil))
                  ((char= character #\\)
                   (setf escaped t))
                  ((char= character #\")
                   (setf in-string nil)))
                (incf index))
               ((plusp block-comment-depth)
                (cond
                  ((and (< (1+ index) limit)
                        (char= character #\#)
                        (char= (char content (1+ index)) #\|))
                   (incf block-comment-depth)
                   (incf index 2))
                  ((and (< (1+ index) limit)
                        (char= character #\|)
                        (char= (char content (1+ index)) #\#))
                   (decf block-comment-depth)
                   (incf index 2))
                  (t
                   (incf index))))
               ((char= character #\;)
                (setf line-comment t)
                (incf index))
               ((and (< (1+ index) limit)
                     (char= character #\#)
                     (char= (char content (1+ index)) #\|))
                (setf block-comment-depth 1)
                (incf index 2))
               ((char= character #\")
                (setf in-string t)
                (incf index))
               ((char= character #\()
                (setf opened-list t)
                (incf depth)
                (incf index))
               ((char= character #\))
                (unless opened-list
                  (signal-runtime-error "Unable to scan top-level form at ~A"
                                        location-string))
                (decf depth)
                (incf index)
                (when (zerop depth)
                  (return index)))
               (t
                (incf index)))
          finally
             (signal-runtime-error "Unable to scan top-level form at ~A"
                                   location-string))))

(defun source-form-data-at-location (location-string)
  (multiple-value-bind (file-name raw-offset)
      (parse-file-offset location-string)
    (let ((content
            (handler-case
                (uiop:read-file-string file-name)
              (error (condition)
                (signal-runtime-error "Unable to read top-level form at ~A: ~A"
                                      location-string
                                      condition)))))
      (let* ((anchor (local-source-index raw-offset))
             (start (skip-insignificant-content content anchor)))
        (when (>= start (length content))
          (signal-runtime-error "Malformed source location: ~A" location-string))
        (let ((end (scan-top-level-form-end content start location-string)))
          (multiple-value-bind (line column)
              (line-column-for-index content start)
            (values file-name
                    (1+ start)
                    line
                    column
                    content
                    start
                    end
                    (subseq content start end))))))))

(defun read-single-top-level-form-file (input-path)
  (let* ((resolved-path (resolve-existing-source-file input-path))
         (content (uiop:read-file-string resolved-path))
         (start (skip-insignificant-content content 0)))
    (when (>= start (length content))
      (signal-runtime-error "New form file ~A does not contain a top-level form"
                            input-path))
    (handler-case
        (multiple-value-bind (form next-offset)
            (read-from-string content nil +single-form-eof+ :start start)
          (declare (ignore form))
          (when (eq form +single-form-eof+)
            (signal-runtime-error "New form file ~A does not contain a top-level form"
                                  input-path))
          (let ((tail (skip-insignificant-content content next-offset)))
            (unless (>= tail (length content))
              (signal-runtime-error "New form file ~A must contain exactly one top-level form"
                                    input-path))
            (subseq content start next-offset)))
      (spectacl-error (condition)
        (error condition))
      (error (condition)
        (signal-runtime-error "Unable to read new form file ~A: ~A"
                              input-path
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
          (read-from-string content nil +single-form-eof+ :start offset)
        (when (eq form +single-form-eof+)
          (return nil))
        (setf offset next-offset)
        (incf index)))))

(defun definition-source-location-string (source-data)
  (let ((pathname (getf source-data :pathname))
        (character-offset (getf source-data :character-offset))
        (form-path (getf source-data :form-path)))
    (when pathname
      (handler-case
          (cond
            ((and (integerp character-offset)
                  (not (minusp character-offset)))
             (format nil "~A:~D" pathname (1+ character-offset)))
            ((and (consp form-path)
                  (integerp (first form-path))
                  (not (minusp (first form-path))))
             (let* ((content (uiop:read-file-string pathname))
                    (offset (top-level-form-start-by-index content (first form-path))))
               (when offset
                 (format nil "~A:~D" pathname (1+ offset)))))
            (t
             nil))
        (error ()
          nil)))))
