;; Resolve the same package as dots without changing the user's profile.
(add-to-load-path
 (string-append (or (getenv "DOTS_SOURCE")
                    (string-append (getenv "HOME") "/dots"))
                "/src"))
(use-modules (dots packages miser))
miser
