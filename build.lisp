(require :asdf)
(asdf:load-system "spectacl")

(defun spectacl-entry ()
  (sb-ext:exit :code (spectacl:main)))

(sb-ext:save-lisp-and-die
 "spectacl.exe"
 :toplevel #'spectacl-entry
 :save-runtime-options t
 :executable t)
