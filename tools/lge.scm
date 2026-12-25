;;; Resolve the package definition from the same LGE channel in every checkout.
;;; SPDX-License-Identifier: GPL-3.0-or-later
(use-modules (guix git))
(define channel-revision "7615a143abd102fd8d1131f5cb21f7a0906af8e9")
(define lge-channel
  (update-cached-checkout "https://github.com/bretfh/lge.git"
                          #:ref (cons 'commit channel-revision)))
(add-to-load-path (string-append lge-channel "/guix"))
(use-modules (lge2 packages embed))
lisp-graphics-embed
