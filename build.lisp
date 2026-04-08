(require :asdf)
(asdf:load-system "spelunk")

(defun spelunk-entry ()
  (spelunk:main)
  (sb-ext:exit :code 0))

(sb-ext:save-lisp-and-die
 "spelunk.exe"
 :toplevel #'spelunk-entry
 :executable t)
