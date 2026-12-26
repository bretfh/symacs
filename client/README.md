# Symacs desktop client

Start **Symacs** from the applications menu or run `symacs [file]`.
The same command uses a terminal when no graphical display is available.
Use `-nw` to request a terminal and `-Q` to skip your init file.

From a development checkout, run `tools/build` and then `./symacs`.
The [Guix package](../guix.scm) and the checkout build both use
[Studio's native export](../tools/export-client.lisp). The executable
includes the Lisp runtime, interface, toolbar artwork and shaders.
It starts the matching Symacs editor over private pipes. See
[INSTALL](../INSTALL) for the pinned engine dependency.

## Work in Studio

To edit the interface, open [symacs-client.asd](symacs-client.asd) with
**Projects → Open** or launch Studio from the Symacs checkout.

```sh
export LGE_ROOT=/path/to/lisp-game-engine-v2
tools/client --studio
```

1. Choose **Load** if Studio asks to load the system. **Interface** opens
   the main window. Select a toolbar button and use **Style → Class** to
   change the tool buttons together. Choose `pane` from the window list
   to edit the buffer area, scrollbars and mode line.
2. Press **Run** to start a private `symacs --client-device -Q` session.
   The editor supplies the buffers, menu commands, faces and split layout.
   Interface previews have no editor process, so buffer text and dynamic
   menu entries appear when you run.
3. Click in the editor, type some Lisp and press `C-x 2`. Choose
   **Pick a control**, click the lower window, then **Open in the designer**.
   Its live pane has its own identity. Both splits use the same pane design.
4. In `main`, change the toolbar row's height and switch back to **Running**.
   The editor measures the space left for its windows. Undo restores the
   layout without restarting the editor.
5. Use **Test** or `tools/client --check` to run the Studio integration
   checks in an isolated offscreen SDL session.

**Stop** ends the private editor process. Save work before stopping it.
Use the ordinary Run mode for source picking.

To try a source edit before exporting, run `tools/client --development -Q`.
Run `tools/build` to refresh the installed client in the checkout. To test
the exported application with real keyboard and clipboard input, run
`tests/client/desktop ./symacs`. The test uses a private Sway session.

[Main window](view.lisp) and [pane](chrome.lisp) contain the two views and
their stylesheets. The editor [display device](../runtime/client/device.el)
sends redisplay data over private pipes. Only buffer text, backgrounds,
selection and the insertion cursor need custom text painting. The toolbar
uses Symacs's original [artwork](../etc/toolbar) in LGE buttons.
