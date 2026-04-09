(in-package #:spectacl-tests)

(in-suite transport-suite)

(test make-eval-request
  (is (string=
       "(:emacs-rex (swank:eval-and-grab-output \"(+ 1 2)\") \"CL-USER\" T 1)"
       (spectacl::make-eval-request "(+ 1 2)" "CL-USER"))))

(test parse-return-frame-ok
  (multiple-value-bind (status output value)
      (spectacl::parse-return-frame
       "(:return :thread (:ok (\"\" \"3 (2 bits, #x3, #o3, #b11)\")) 1)")
    (is (eq :ok status))
    (is (string= "" output))
    (is (string= "3 (2 bits, #x3, #o3, #b11)" value))))

(test parse-return-frame-abort
  (multiple-value-bind (status output value)
      (spectacl::parse-return-frame
       "(:return :thread (:abort \"boom\") 1)")
    (is (eq :abort status))
    (is-false output)
    (is (search "boom" value))))

(test parse-return-frame-non-match
  (multiple-value-bind (status output value)
      (spectacl::parse-return-frame "(:message \"hello\")")
    (is-false status)
    (is-false output)
    (is-false value)))
