(defpackage #:spectacl
  (:use #:cl)
  (:export #:main #:start-dev))

;;; Home of the symbols in the helper forms spectacl sends to the image. The
;;; image gets a package of the same name on first use (see
;;; REMOTE-FORM-WIRE-TEXT), so helper code never lands in a user's package.
(defpackage #:spectacl-remote
  (:use #:cl))
