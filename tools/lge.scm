;;; Resolve the package definition from the same LGE channel in every checkout.
;;; SPDX-License-Identifier: GPL-3.0-or-later
(use-modules (guix git))
(define channel-revision "fe61c01854bab942e96f1bbb911dbff0f1276c42")
(define lge-channel
  (update-cached-checkout "https://github.com/bretfh/lge.git"
                          #:ref (cons 'commit channel-revision)))
(add-to-load-path (string-append lge-channel "/guix"))
(use-modules (lge2 packages embed))
lisp-graphics-embed
