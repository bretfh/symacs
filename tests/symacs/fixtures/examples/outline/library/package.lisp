(defpackage :outline-tools
  (:use :cl :editor)
  (:export :promote :demote :next-heading :previous-heading :heading-level
           :remember-heading :visit-heading :inspect-heading))
