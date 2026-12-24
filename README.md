# Symacs

Symacs is an Emacs editor with a Common Lisp compiler. You can write a
command in Common Lisp, bind it in an Emacs Lisp mode, and change its
definition while you edit. Both languages see the same live buffers,
markers, windows and undo history.

Symacs builds on SXEmacs. It runs on Linux in a terminal or on Wayland
with [LGE](runtime/vendor/README.org). The compiler and editor are in
active development. [Language coverage](SYMBOLS.org) and compatibility
with GNU Emacs packages are still incomplete.

## Try it

From a checkout with [GNU Guix](https://guix.gnu.org/), run

```sh
guix shell -f guix.scm -- symacs -Q
```

Add `-nw` for a terminal. For a development build, see [INSTALL](INSTALL).
In the editor, `C-h S` opens the manual and `C-h n` shows [what changed](etc/NEWS).

## Write a command you can use immediately

Run `M-x sxcl-scratch`. Enter the following forms in order, pressing
`C-x C-e` at the end of each form.

```lisp
(defpackage :draft (:use :cl :editor) (:export :tag))

(defun draft:tag ()
  (interactive)
  (insert "[draft] "))
```

Visit a file with `C-x C-f` and run `M-x draft:tag`. The text
`[draft] ` appears at point. Undo it with `C-x u`. Return to
`M-x sxcl-scratch`, change the string to `"[review] "` and press
`C-u C-M-x` inside the function to compile the new definition.
Run the same command in your file again.

An Elisp mode can call the command directly.

```elisp
(call-interactively 'draft:tag)
```

To keep your definition across sessions, put the two Common Lisp forms
in `~/.config/sxcl/init.lisp` and start Symacs without `-Q`.

## Develop Common Lisp

The compiler can rebuild itself in a running editor. Common Lisp and
Elisp have separate readers and function bindings. Compiled code shares
a bytecode VM and heap. You can inspect a live CLOS instance, redefine
its class or methods, and keep working with the same object.

* **Inside Symacs**, load a local system with [ASDF](info/sxcl.texi),
  compile definitions, expand macros and investigate conditions using
  the editor's inspector and debugger.
* **In a separate SBCL process**, the [experimental SLY setup](info/SLY.md)
  supports remote evaluation and ASDF operations. Objects in that process
  belong to SBCL.

You can also use the compiler and runtime from the shell. `--eval` reads
Common Lisp and `-eval` reads Elisp.

```sh
symacs --eval '(values (+ 40 2) 1/3)'
symacs --batch -eval '(princ (buffer-name))'
symacs --script report.lisp notes.txt
```

## Explore the source

* [User manual](info/sxcl.texi) · [Troubleshooting](PROBLEMS) · [Report a bug](BUGS)
* [Implementation and tests](SXCL.org) · [Compiler and runtime](runtime/) · [Integration tests](tests/symacs/)
* [Development history](ChangeLog) · [SXEmacs archives](info/history/)

See [COPYING](COPYING), the [Miser license](runtime/MISER-LICENSE)
and [third-party credits](runtime/vendor/README.org).
