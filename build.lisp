(require :asdf)
(asdf:load-system "spelunk")

(defun spelunk-entry ()
  (sb-ext:exit :code (spelunk:main)))

(sb-ext:save-lisp-and-die
 "spelunk.exe"
 :toplevel #'spelunk-entry
 :save-runtime-options t
 :executable t)
