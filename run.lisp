(require :asdf)
(load "spectacl.asd")
(asdf:load-system "spectacl")

(sb-ext:exit :code (spectacl:main (uiop:command-line-arguments)))
