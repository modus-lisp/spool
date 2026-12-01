;;;; spool.asd — a podcast client in pure Common Lisp.

(asdf:defsystem :spool
  :description "Podcast subscriptions, feed parsing, an episode cache, and playback
that hands out a reed source thunk — so the same object plays into a glass mixer, an
RTP sender, or a file.  Feeds are fetched over weft's pure-CL TLS and parsed by a
feed-shaped XML reader; audio is decoded incrementally by reed.  No FFI."
  :version "0.0.1"
  :author "ynniv"
  :license "MIT"
  :depends-on ("reed" "weft/fetch")
  :serial t
  :components ((:module "src" :serial t
                :components ((:file "packages")
                             (:file "xml")
                             (:file "feed")
                             (:file "library")
                             (:file "play")
                             (:file "radio"))))
  :in-order-to ((test-op (test-op "spool/test"))))

(asdf:defsystem :spool/test
  :description "spool's unit gate: XML, RSS and Atom parsing, the library, the player's
contract with a mixer.  No network, no audio, no library on disk."
  :depends-on ("spool")
  ;; inspect/spool-gate.lisp is a script of checks that run as it loads; it signals an
  ;; error if any failed, because test-op ignores what PERFORM returns.
  :perform (test-op (o c) (load (asdf:system-relative-pathname c "inspect/spool-gate.lisp"))))

(asdf:defsystem :spool/glass
  :description "spool's audio into a glass session mixer: the box plays the show, and
every listener the session has — a VNC viewer, a WebRTC peer — hears it."
  :depends-on ("spool" "glass/audio")
  :serial t
  :components ((:module "src" :serial t :components ((:file "glass")))))

(asdf:defsystem :spool/desk
  :description "The client as a plain glass window — the window manager's MAKE-FN
(SPOOL.DESK:PODCASTS-APP), drawn by hand into the window's framebuffer.  No McCLIM."
  :depends-on ("spool/glass" "glass/text" "glass/clipboard")
  :serial t
  :components ((:module "src" :serial t :components ((:file "desk")))))
