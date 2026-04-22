(require :asdf)
(asdf:load-system "spectacl")

(defparameter *spectacl-executable*
  #+win32 "spectacl.exe"
  #-win32 "spectacl")

(defun spectacl-entry ()
  (sb-ext:exit :code (spectacl:main)))

(sb-ext:save-lisp-and-die
 *spectacl-executable*
 :toplevel #'spectacl-entry
 :save-runtime-options t
 :executable t)
