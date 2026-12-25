# Symacs

Symacs is an Emacs editor with a Common Lisp compiler. You can write a
command in Common Lisp, bind it in an Emacs Lisp mode, and change its
definition while you edit. Both languages see the same live buffers,
markers, windows and undo history.

Symacs builds on SXEmacs. Its SDL3 and native Wayland windows share
an [LGE](https://github.com/bretfh/lge) scene with the editor. You can
also run it in a terminal. The compiler and editor are in active development. [Language coverage](SYMBOLS.org) and compatibility
with GNU Emacs packages are still incomplete.

## Try it

Both builds fetch the same pinned LGE sources. Start in the Symacs checkout.

**Linux with [GNU Guix](https://guix.gnu.org/)**

```sh
guix shell -f guix.scm -- symacs -Q --sdl3
```

**macOS with Homebrew** (experimental)

```sh
brew bundle install --no-upgrade
tools/build --host
./symacs -Q --sdl3
```

Replace `--sdl3` with `-nw` for a terminal or `--wayland` for native
Wayland on Linux. See [INSTALL](INSTALL) for build options and limitations.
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
