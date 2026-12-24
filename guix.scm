;;; Build the working tree with "guix build -f guix.scm".
;;; SPDX-License-Identifier: GPL-3.0-or-later
(use-modules (ice-9 rdelim) (ice-9 popen) (guix packages) (guix gexp)
             (guix build-system gnu) (gnu packages)
             ((guix licenses) #:prefix license:))

(define root (canonicalize-path (dirname (current-filename))))

(define (source-predicate port delimiter)
  ;; local-file visits directories before their children. Include parents
  ;; of listed files, but never recursively import an entire directory.
  (let ((paths (make-hash-table)))
    (define (include! file)
      (unless (hash-ref paths file)
        (hash-set! paths file #t)
        (include! (dirname file))))
    (hash-set! paths root #t)
    (let loop ((path (read-delimited delimiter port)))
      (unless (eof-object? path)
        (include! (string-append root "/" path))
        (loop (read-delimited delimiter port))))
    (lambda (file stat) (hash-ref paths file))))

(define select-source
  (let ((manifest (string-append root "/SXCL-SOURCES")))
    (if (file-exists? manifest)
        (call-with-input-file manifest
          (lambda (port)
            (read-line port)            ; commit
            (source-predicate port (string #\newline))))
        ;; Match tools/build, including new sources in the index.
        ;; The Guix git-predicate consults HEAD and omits those sources.
        (let* ((port (open-pipe* OPEN_READ "git" "-C" root "ls-files" "-z"))
               (select (source-predicate port (string #\nul))))
          (unless (zero? (close-pipe port))
            (error "Use a Git checkout or a tools/source-archive release"))
          select))))

(define lge
  ;; Keep the installed scene independent of the Studio checkout.
  (let ((path (or (getenv "SXCL_LGE") (string-append root "/runtime/vendor/lge2"))))
    (file-union "lge-ui-sources"
                (map (lambda (name)
                       (list name (local-file (canonicalize-path
                                               (string-append path "/" name)))))
                     '("src/core.lisp" "src/run/fault.lisp" "src/gl/registry.lisp"
                       "src/ui/metrics.lisp" "src/ui/widget.lisp" "src/ui/layout.lisp"
                       "src/ui/runtime.lisp" "src/ui/input.lisp" "src/ui/presentation.lisp")))))

(package
  (name "symacs")
  (version "22.1.17-symacs")
  (source (local-file root "symacs-source" #:recursive? #t
                      #:select? select-source))
  (build-system gnu-build-system)
  (native-inputs
   (map specification->package
        '("autoconf" "automake" "libtool" "pkg-config" "texinfo@6.8"
          "emacs-minimal" "patch" "git-minimal" "gzip" "flex" "bison" "wayland-protocols" "perl" "util-linux")))
  (inputs
   (map specification->package
        '("bash" "coreutils" "ncurses" "gmp" "zlib" "libunistring" "nettle"
          "tree-sitter" "wayland" "libxkbcommon" "cairo" "pango" "fontconfig")))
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
                        "mapfile -t flags < ../source/tools/configure-flags
                         exec bash ../source/configure --prefix=$1 \"${flags[@]}\""
                        "configure" #$output)))))
        (replace 'build
          (lambda _
            (invoke "make" "-C" (string-append (getenv "SXCL_BUILD_ROOT") "/tty")
                    "-j" (number->string (min 6 (parallel-job-count))))
            (setenv "GNU_EMACS" (which "emacs"))
            (invoke "bash" "tools/stage-asdf" (getenv "SXCL_BUILD_ROOT")
                    #$(package-source (specification->package "cl-asdf")))
            (invoke "bash" "tools/stage-dired"
                    (string-append (getenv "SXCL_BUILD_ROOT") "/gnu-dired"))
            (invoke "bash" "tools/stage-editor"
                    (string-append (getenv "SXCL_BUILD_ROOT") "/gnu-editor")
                    #$(specification->package "emacs-consult"))
            (invoke "bash" "tools/stage-org"
                    (string-append (getenv "SXCL_BUILD_ROOT") "/org-runtime")
                    #$(specification->package "emacs-org"))
            ;; Guix Magit names its Git executable. GNU VC also runs
            ;; git by name when the commit message buffer is saved.
            (invoke "bash" "tools/stage-magit"
                    (string-append (getenv "SXCL_BUILD_ROOT") "/magit-runtime")
                    #$(specification->package "emacs-magit")
                    #$(specification->package "emacs-with-editor")
                    #$(specification->package "emacs-dash"))
            (setenv "SXCL_UNIFONT"
                    (string-append #$(specification->package "font-gnu-unifont")
                                   "/share/fonts/opentype"))
            (invoke "bash" "runtime/wayland/build" "--inside")))
        (replace 'check
          (lambda* (#:key tests? #:allow-other-keys)
            (when tests?
              (invoke "bash" "tests/symacs/check")
              (invoke "bash" "tools/run" "-batch" "-l"
                      (string-append (getcwd) "/tests/symacs/extension-tests.el"))
              (invoke "bash" "tests/symacs/check-org")
              (invoke "bash" "tests/symacs/check-magit"))))
        (replace 'install
          (lambda* (#:key inputs #:allow-other-keys)
            (invoke "bash" "tools/install-image" #$output #$lge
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
            (invoke "bash" "tests/symacs/check-ert")
            (invoke "bash" "tests/symacs/check-asdf")
            (with-directory-excursion "/tmp"
              (invoke (string-append #$output "/bin/sxcl") "--compiled" "--batch"
                      "-eval" "(progn (unless sxcl-restored-p (error \"Missing saved CL heap\")) (require 'timer) (load (expand-file-name \"lge/import.el\" sxcl-directory) nil t) (unless (equal (sxcl-eval-string \"(+ 40 2)\") '(42)) (error \"SXCL startup failed\")))")))))))
  (synopsis "Emacs editor extensible in Common Lisp and Emacs Lisp")
  (description "Symacs is a standalone editor for Wayland and terminals.
Its Common Lisp and Emacs Lisp compilers share a bytecode VM, buffers, markers
and commands.  You can load Common Lisp systems with ASDF and redefine
commands while editing.  Symacs is a development fork of SXEmacs.")
  (home-page "https://github.com/bretfh/symacs")
  (license license:gpl3+))
