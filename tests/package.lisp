(defpackage #:spectacl-tests
  (:use #:cl #:fiveam)
  (:export #:run-tests))

(in-package #:spectacl-tests)

(def-suite spectacl-suite)
(def-suite cli-suite :in spectacl-suite)
(def-suite transport-suite :in spectacl-suite)
(def-suite query-suite :in spectacl-suite)
(def-suite eval-suite :in spectacl-suite)
(def-suite structured-suite :in spectacl-suite)
(def-suite recompile-suite :in spectacl-suite)
(def-suite fixture-suite :in spectacl-suite)
(def-suite edit-suite :in spectacl-suite)
(def-suite main-suite :in spectacl-suite)
