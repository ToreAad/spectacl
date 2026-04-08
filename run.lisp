(require :asdf)
(load "spelunk.asd")
(asdf:load-system "spelunk")

(sb-ext:exit :code (spelunk:main))
