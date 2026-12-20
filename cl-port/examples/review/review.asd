;;;; SPDX-License-Identifier: GPL-3.0-or-later
(asdf:defsystem #:review
  :description "Review edits across live editor buffers."
  :depends-on (#:alexandria)
  :components ((:file "review" :pathname "review.sxcl")))
