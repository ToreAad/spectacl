(defpackage #:spelunk-tests
  (:use #:cl #:fiveam)
  (:export #:run-tests))

(in-package #:spelunk-tests)

(def-suite spelunk-suite)
(def-suite cli-suite :in spelunk-suite)
(def-suite transport-suite :in spelunk-suite)
(def-suite main-suite :in spelunk-suite)
