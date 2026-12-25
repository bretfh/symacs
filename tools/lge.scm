;;; Resolve the package definition from the same LGE channel in every checkout.
;;; SPDX-License-Identifier: GPL-3.0-or-later
(use-modules (guix git))
(define channel-revision "c45e2cbde48e152a56eda999041921e3ae9b1342")
(define lge-channel
  (update-cached-checkout "https://github.com/bretfh/lge.git"
                          #:ref (cons 'commit channel-revision)))
(add-to-load-path (string-append lge-channel "/guix"))
(use-modules (lge2 packages embed))
lisp-graphics-embed
