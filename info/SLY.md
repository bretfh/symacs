# Use SLY with an external SBCL image

For Lisp that changes the running editor, use `M-x sxcl-scratch`.
For a project that runs on SBCL, you can use [SLY](https://github.com/joaotavora/sly)
to evaluate code in that separate process. Each image has its own
packages, class definitions and ASDF registry.

## Start SLY

Use a [compiled Symacs checkout](../INSTALL), SBCL on `PATH` and a
trusted SLY source checkout. From the Symacs root, give the staging
tool the path to SLY and a new directory.

```sh
tools/stage-sly /path/to/sly runtime/.build/sly
./symacs -Q --compiled -l "$PWD/runtime/.build/sly/activate.el" \
  -eval '(setq inferior-lisp-program "sbcl")'
```

Run `M-x sly` and wait for the connection message. Visit a Lisp file.
Use `M-x lisp-mode` to select the external Lisp editing mode, then
enable `M-x sly-mode` if needed. Check `C-h k C-x C-e` before evaluating.
It should name `sly-eval-last-expression`. In `sxcl-mode` the same
keys normally evaluate in Symacs.

## Load a local system

Evaluate each form with `C-x C-e` after the closing parenthesis. Replace
the path and system name with your own.

```lisp
(lisp-implementation-type)
(require :asdf)
(asdf:load-asd #P"/home/me/src/example/example.asd")
(asdf:load-system :example)
(asdf:test-system :example)
```

The first form should return `"SBCL"`. Run the last form if the
system defines a test operation. Edit a function and evaluate the new
definition to update the running SBCL image.

## What works

With SLY 1.0.43 and SBCL 2.6.4, the [integration test](../tests/symacs/check-sly)
starts SBCL through SLY, loads and tests a temporary ASDF system, then
redefines a function from a Lisp buffer and checks its new result.

```sh
tests/symacs/check-sly /path/to/sly
```

This is experimental. Stock SLY rejects the inherited SXEmacs version
string. The [staging tool](../tools/stage-sly) adapts the check in a
private copy, loads GNU Elisp dependencies and uses plain text for
inferior process output. It leaves your SLY checkout unchanged and
links to its Slynk sources, so keep that checkout available.

The default `sly-fancy` extensions fail to initialize. This setup loads
SLY core only. The interactive REPL, inspector and debugger have not
been verified here.
