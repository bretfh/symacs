;;; Build the working tree with "guix build -f guix.scm".
;;; SPDX-License-Identifier: GPL-3.0-or-later
(use-modules (ice-9 rdelim) (guix packages) (guix gexp) (guix git-download)
             (guix build-system gnu) (gnu packages)
             ((guix licenses) #:prefix license:))

(define root (canonicalize-path (dirname (current-filename))))

(define (archive-predicate manifest)
  ;; Include only the tree recorded by source-archive. Never recursively
  ;; import an unpacked directory with local builds or untracked files.
  (let ((paths (make-hash-table)))
    (hash-set! paths root #t)
    (call-with-input-file manifest
      (lambda (port)
        (read-line port)                ; commit
        (let loop ((path (read-line port)))
          (unless (eof-object? path)
            (hash-set! paths (string-append root "/" path) #t)
            (loop (read-line port))))))
    (lambda (file stat) (hash-ref paths file))))

(define select-source
  (let ((manifest (string-append root "/SXCL-SOURCES")))
    (if (file-exists? manifest)
        (archive-predicate manifest)
        (or (git-predicate root)
            (error "Use a Git checkout or a cl-port/source-archive release")))))

(define harbor
  ;; Import only the sources read by cl-port/harbor/import.el. Edits
  ;; elsewhere in the desktop checkout need not invalidate this package.
  (let ((path (or (getenv "SXCL_HARBOR") (string-append root "/cl-port/vendor/harbor"))))
    (file-union "harbor-pane-sources"
                (map (lambda (name)
                       (list name (local-file (canonicalize-path
                                               (string-append path "/" name)))))
                     '("src/ui/layout.lisp" "src/ui/widget.lisp"
                       "src/menu/menu.lisp" "src/wayland/pane.lisp")))))

(package
  (name "sxcl")
  (version "22.1.17-sxcl")
  (source (local-file root "sxcl-source" #:recursive? #t
                      #:select? select-source))
  (build-system gnu-build-system)
  (native-inputs
   (map specification->package
        '("autoconf" "automake" "libtool" "pkg-config" "texinfo@6.8"
          "emacs-minimal" "git-minimal" "gzip" "flex" "bison" "wayland-protocols" "perl" "util-linux")))
  (inputs
   (map specification->package
        '("bash" "coreutils" "ncurses" "gmp" "zlib" "libunistring" "nettle"
          "wayland" "libxkbcommon" "cairo" "pango" "fontconfig")))
  (arguments
   (list
    #:phases
    #~(modify-phases %standard-phases
        (replace 'bootstrap
          (lambda _
            ;; GNU Emacs locates source files only. Its site-start and
            ;; libraries must stay out of the SXCL bootstrap and dump.
            (unsetenv "EMACSLOADPATH")
            (unsetenv "EMACSNATIVELOADPATH")
            (setenv "HOME" (getcwd))
            (setenv "GIT" "false")
            (setenv "CONFIG_SHELL" (which "bash"))
            (setenv "SHELL" (which "bash"))
            (invoke "bash" "autogen.sh")))
        (replace 'configure
          (lambda _
            (setenv "SXCL_BUILD_ROOT" (string-append (dirname (getcwd)) "/build"))
            (let ((build (getenv "SXCL_BUILD_ROOT")))
              (mkdir-p (string-append build "/tty"))
              (symlink (getcwd) (string-append build "/source"))
              (with-directory-excursion (string-append build "/tty")
                (invoke "bash" "-ec"
                        "mapfile -t flags < ../source/cl-port/configure-flags
                         exec bash ../source/configure --prefix=$1 \"${flags[@]}\""
                        "configure" #$output)))))
        (replace 'build
          (lambda _
            (invoke "make" "-C" (string-append (getenv "SXCL_BUILD_ROOT") "/tty")
                    "-j" (number->string (min 6 (parallel-job-count))))
            (setenv "GNU_EMACS" (which "emacs"))
            (invoke "bash" "cl-port/stage-dired"
                    (string-append (getenv "SXCL_BUILD_ROOT") "/gnu-dired"))
            (invoke "bash" "cl-port/stage-editor"
                    (string-append (getenv "SXCL_BUILD_ROOT") "/gnu-editor")
                    #$(specification->package "emacs-consult"))
            (invoke "bash" "cl-port/stage-org"
                    (string-append (getenv "SXCL_BUILD_ROOT") "/org-runtime")
                    #$(specification->package "emacs-org"))
            ;; Guix Magit names its Git executable. GNU VC also runs
            ;; git by name when the commit message buffer is saved.
            (invoke "bash" "cl-port/stage-magit"
                    (string-append (getenv "SXCL_BUILD_ROOT") "/magit-runtime")
                    #$(specification->package "emacs-magit")
                    #$(specification->package "emacs-with-editor")
                    #$(specification->package "emacs-dash"))
            (setenv "SXCL_UNIFONT"
                    (string-append #$(specification->package "font-gnu-unifont")
                                   "/share/fonts/opentype"))
            (invoke "bash" "cl-port/harbor/build" "--inside")))
        (replace 'check
          (lambda* (#:key tests? #:allow-other-keys)
            (when tests?
              (invoke "bash" "cl-port/check")
              (invoke "bash" "cl-port/run" "-batch" "-l"
                      (string-append (getcwd) "/cl-port/extension-tests.el"))
              (invoke "bash" "cl-port/check-org")
              (invoke "bash" "cl-port/check-magit"))))
        (replace 'install
          (lambda* (#:key inputs #:allow-other-keys)
            (invoke "bash" "cl-port/install-image" #$output #$harbor
                    ;; Support With-Editor and GNU VC with an empty profile.
                    (string-append (dirname (search-input-file inputs "/bin/realpath"))
                                   ":" (dirname (search-input-file inputs "/bin/sh"))
                                   ":" #$(specification->package "git") "/bin"
                                   ":" #$(specification->package "findutils") "/bin"
                                   ":" #$(specification->package "ripgrep") "/bin"))
            (unsetenv "SXCL_BUILD_ROOT")))
        (add-after 'install 'test-installed-editor
          (lambda _
            (setenv "SXCL_TEST_EXECUTABLE" (string-append #$output "/bin/sxcl"))
            (invoke "bash" "cl-port/check-ert")
            (with-directory-excursion "/tmp"
              (invoke (string-append #$output "/bin/sxcl") "--compiled" "--batch"
                      "-eval" "(progn (unless sxcl-restored-p (error \"Missing saved CL heap\")) (require 'timer) (load (expand-file-name \"harbor/import.el\" sxcl-directory) nil t) (unless (equal (sxcl-eval-string \"(+ 40 2)\") '(42)) (error \"SXCL startup failed\")))")))))))
  (synopsis "SXCL programmable editor with a shared Lisp runtime")
  (description "SXCL runs Common Lisp and Emacs Lisp code against the same
editor objects, with a terminal frontend and a Wayland view using Harbor.")
  (home-page "https://www.sxemacs.org/")
  (license license:gpl3+))
