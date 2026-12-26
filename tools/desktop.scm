;;; Standalone SDL application exported by LGE Studio.
;;; SPDX-License-Identifier: GPL-3.0-or-later
(use-modules (gnu packages) (guix packages) (guix gexp) (guix profiles)
             (guix git) (guix store) (guix git-download) (guix hash) (guix base32) (guix build-system gnu)
             ((guix licenses) #:prefix license:))

(define desktop-root (canonicalize-path (string-append (dirname (current-filename)) "/..")))
(unless (resolve-module (quote (lge2 profiles)) #f #:ensure #f)
  (primitive-load (string-append desktop-root "/tools/lge.scm")))
(define engine-revision "9d13acc0b74f82759cd0c58f8d4b250c8e070374")
(define engine-name (string-append "lge-" (substring engine-revision 0 7) "-checkout"))
(define engine-hash "1rdz8rjbmglci0yab6rdyfbygw1bkqnsx5n0sy58sa2g02szmjcx")

;; A local mirror can supply a revision before it appears upstream. Always
;; read a checkout of the pinned commit, never the developer's working files.
(let ((mirror (getenv "LGE_ROOT")))
  (when (and mirror (not (string-null? mirror)))
    (let* ((dir (update-cached-checkout
                 (string-append "file://" (canonicalize-path mirror))
                 #:ref (cons 'commit engine-revision)))
           (select (git-predicate dir)))
      (unless (equal? engine-hash
                      (bytevector->nix-base32-string
                       (file-hash* dir #:recursive? #t #:select? select)))
        (error "LGE source differs from pinned commit" engine-revision))
      ;; Import under the same fixed-output name so the two routes share
      ;; one derivation and the same binary substitutes.
      (with-store store
        (add-to-store store engine-name #t "sha256" dir #:select? select)))))

(define engine
  (origin
    (method git-fetch)
    (uri (git-reference (url "https://github.com/bretfh/lge.git")
                        (commit engine-revision)))
    (file-name engine-name)
    (sha256 (nix-base32-string->bytevector engine-hash))))
(define miser-source
  (origin
    (method git-fetch)
    (uri (git-reference (url "https://github.com/coalton-lang/miser.git")
                        (commit "bd780c860505283998e5b43f3e8892ef234556e7")))
    (file-name "miser-bd780c8-checkout")
    (sha256 (base32 "1i9nbq8myb6l4ambma7wv6qzvn75zabgip9291jr5v3yrqx4m02d"))))

;; Use the channel's ASDF dependency walker for the build host.
(define desktop-profile
  (profile
   (content
    (packages->manifest
     ((module-ref (resolve-interface '(lge2 profiles)) 'asdf-closure)
      (map specification->package
           '("sbcl-alexandria" "sbcl-atomics" "sbcl-babel" "sbcl-bordeaux-threads"
             "sbcl-cffi" "sbcl-cl-ppcre" "sbcl-flexi-streams" "sbcl-fset"
             "sbcl-ironclad" "sbcl-jzon" "sbcl-opticl")))))
   (hooks '())))
(define runtime-profile
  (profile (content (specifications->manifest '("sdl3" "pango" "vulkan-loader")))
           (hooks '())))

(define studio-kit
  (package
   (name "symacs-studio-kit")
   (version "9d13acc")
   (source engine)
   (build-system gnu-build-system)
   (native-inputs (map specification->package
                       '("sbcl" "libffi" "pkg-config" "patch" "patchelf" "glslang" "spirv-cross")))
   (arguments
    (list
     #:tests? #f #:strip-binaries? #f
     #:phases
     #~(modify-phases %standard-phases
         (delete 'configure)
         (replace 'build
           (lambda _
             ;; Studio's bootstrap normally enters guix shell. Supply the same
             ;; inputs directly in the build container, including the pinned VM.
             (setenv "HOME" (getcwd))
             (setenv "GUIX_ENVIRONMENT" #$desktop-profile)
             (setenv "LGE_LOCAL" "1")
             (setenv "LGE_MISER_BUILD" (string-append (getcwd) "/output/miser-cl"))
             (setenv "CL_SOURCE_REGISTRY" (string-append #$desktop-profile "/share/common-lisp//"))
             (setenv "LD_LIBRARY_PATH" (string-append #$runtime-profile "/lib"))
             (copy-recursively #$miser-source (getenv "LGE_MISER_BUILD"))
             (substitute* "native/miser/bootstrap"
               (("^git -C .*") "")
               (("^guix shell .* -- make ") "make ")
               (("^cp .*guix build .*asdf.*")
                (string-append "cp " #$(package-source (specification->package "cl-asdf"))
                               " \"$dir/libs/asdf.lisp\"\n")))
             (invoke "sh" "native/miser/bootstrap")
             (setenv "GUIX_ENVIRONMENT" #$runtime-profile)
             (invoke "sh" "native/miser/runtimes")
             (setenv "LGE_LISP" "miser")
             (invoke "sh" "native/lisp" "--script" "native/canvas/bootstrap.lisp")))
         (replace 'install
           (lambda _
             (copy-recursively "output/lisp-distribution/kit" #$output))))))
   (home-page "https://github.com/bretfh/lge")
   (synopsis "Native export kit for Symacs")
   (description "Build the Miser runtime and application image used by LGE Studio.")
   (license license:gpl3+)))

(define client-source
  (local-file (string-append desktop-root "/client") "symacs-client-source"
              #:recursive? #t
              #:select? (lambda (file stat)
                          (or (string-suffix? ".lisp" file) (string-suffix? ".asd" file)))))
(define toolbar-source
  (local-file (string-append desktop-root "/etc/toolbar") "symacs-toolbar"
              #:recursive? #t
              #:select? (lambda (file stat) (string-suffix? "-up.xpm" file))))

(package
 (name "symacs-client")
 (version "22.1.17")
 (source engine)
 (build-system gnu-build-system)
 (native-inputs (map specification->package '("sbcl" "glslang" "spirv-cross")))
 (arguments
  (list
   #:strip-binaries? #f
   #:tests? #f
   #:phases
   #~(modify-phases %standard-phases
       (delete 'configure)
       (replace 'build
         (lambda _
           (setenv "HOME" (getcwd))
           (setenv "LGE_LOCAL" "1")
           (setenv "LD_LIBRARY_PATH" (string-append #$runtime-profile "/lib"))
           (setenv "CL_SOURCE_REGISTRY"
                   (string-append (getcwd) "/editor/client/:" #$desktop-profile "/share/common-lisp//"))
           (copy-recursively #$client-source "editor/client")
           (copy-recursively #$toolbar-source "editor/etc/toolbar")
           (copy-recursively #$studio-kit "output/lisp-distribution/kit")
           ;; The kit is an immutable input. Do not recursively invoke Guix.
           (substitute* "native/studio/bake" (("make output/lisp-distribution/kit/ready") ":"))
           (invoke "sh" "native/lisp" "--script" #$(local-file (string-append desktop-root "/tools/export-client.lisp")))))
       (replace 'install
         (lambda _
           (install-file "export/symacs-client-guix" (string-append #$output "/bin"))
           (rename-file (string-append #$output "/bin/symacs-client-guix")
                        (string-append #$output "/bin/symacs-client")))))))
 (home-page "https://github.com/bretfh/symacs")
 (synopsis "Graphical desktop client for Symacs")
 (description "Native LGE Studio export containing the Symacs interface, toolbar artwork, shaders and Lisp runtime.")
 (license license:gpl3+))
