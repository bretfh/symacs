;;; easymenu.el - Easy menu support for Emacs 19 and XEmacs.

;; Copyright (C) 1992, 1993, 1994, 1995 Free Software Foundation, Inc.

;; Author: Per Abrahamsen <abraham@dina.kvl.dk>
;; Maintainer: SXEmacs Development Team
;; Keywords: internal, extensions, dumped

;; This file is part of SXEmacs.

;; SXEmacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; SXEmacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Synched up with: Not synched with FSF but coordinated with the FSF
;;;                  easymenu maintainer for compatibility with FSF 20.4.
;;; Please: Coordinate changes with Inge Frick <inge@nada.kth.se>

;; Commentary:

;; This file is dumped with SXEmacs.

;; Easymenu allows you to define menus for both Emacs 19 and XEmacs.

;; This file
;; The advantages of using easymenu are:

;; - Easier to use than either the Emacs 19 and XEmacs menu syntax.

;; - Common interface for Emacs 18, Emacs 19, and XEmacs.
;;   (The code does nothing when run under Emacs 18).

;; The public functions are:

;; - Function: easy-menu-define SYMBOL MAPS DOC MENU
;;     SYMBOL is both the name of the variable that holds the menu and
;;            the name of a function that will present the menu.
;;     MAPS is a list of keymaps where the menu should appear in the menubar.
;;     DOC is the documentation string for the variable.
;;     MENU is an XEmacs style menu description.

;;     See the documentation for easy-menu-define for details.

;; - Function: easy-menu-change PATH NAME ITEMS
;;     Change an existing menu.
;;     The menu must already exist and be visible on the menu bar.
;;     PATH is a list of strings used for locating the menu on the menu bar.
;;     NAME is the name of the menu.
;;     ITEMS is a list of menu items, as defined in `easy-menu-define'.

;; - Function: easy-menu-add MENU [ MAP ]
;;     Add MENU to the current menubar in MAP.

;; - Function: easy-menu-remove MENU
;;     Remove MENU from the current menubar.

;; - Function: easy-menu-add-item
;;     Add item or submenu to existing menu

;; - Function: easy-menu-item-present-p
;;     Locate item

;; - Function: easy-menu-remove-item
;;     Delete item from menu.

;; Emacs 19 never uses `easy-menu-add' or `easy-menu-remove', menus
;; automatically appear and disappear when the keymaps specified by
;; the MAPS argument to `easy-menu-define' are activated.

;; XEmacs will bind the map to button3 in each MAPS, but you must
;; explicitly call `easy-menu-add' and `easy-menu-remove' to add and
;; remove menus from the menu bar.

;;; Code:

;; ;;;###autoload
(defmacro easy-menu-define (symbol maps doc menu)
  "Define a menu bar submenu in maps MAPS, according to MENU.
SYMBOL names the menu and DOC documents it.  A nil symbol installs
the menu without creating a global binding.

The first element of MENU must be a string.  It is the menu bar item name.
The rest of the elements are menu items.

A menu item is usually a vector of three elements:  [NAME CALLBACK ENABLE]

NAME is a string--the menu item name.

CALLBACK is a command to run when the item is chosen,
or a list to evaluate when the item is chosen.

ENABLE is an expression; the item is enabled for selection
whenever this expression's value is non-nil.

Alternatively, a menu item may have the form:

   [ NAME CALLBACK [ KEYWORD ARG ] ... ]

Where KEYWORD is one of the symbol defined below.

   :keys KEYS

KEYS is a string; a complex keyboard equivalent to this menu item.

   :active ENABLE

ENABLE is an expression; the item is enabled for selection
whenever this expression's value is non-nil.

   :suffix NAME

NAME is a string; the name of an argument to CALLBACK.

   :style STYLE

STYLE is a symbol describing the type of menu item.  The following are
defined:

toggle: A checkbox.
	Currently just prepend the name with the string \"Toggle \".
radio: A radio button.
nil: An ordinary menu item.

   :selected SELECTED

SELECTED is an expression; the checkbox or radio button is selected
whenever this expression's value is non-nil.
Currently just disable radio buttons, no effect on checkboxes.

A menu item can be a string.  Then that string appears in the menu as
unselectable text.  A string consisting solely of hyphens is displayed
as a solid horizontal line.

A menu item can be a list.  It is treated as a submenu.
The first element should be the submenu name.  That's used as the
menu item in the top-level menu.  The cdr of the submenu list
is a list of menu items, as above."
  `(progn
     ,@(when symbol (list `(defvar ,symbol nil ,doc)))
     (easy-menu-do-define (quote ,symbol) ,maps ,doc ,menu)))

;; In builds without the X menubar, put menus in the same keymaps
;; as GNU packages.  Define-key, lookup-key and map-keymap can then
;; update them after installation, even before a frame is created.
(defun easy-menu--event (title)
  (if (stringp title)
      ;; The native key reader reserves symbols of the form M-x.
      (intern (if (and (> (length title) 1) (eq (aref title 1) ?-))
                  (concat "menu-" title) title))
    title))

(defun easy-menu--entry (item)
  (cond
   ((stringp item) (list 'menu-item item nil))
   ((keymapp item) (list 'menu-item (or (keymap-prompt item) "Menu") item))
   ((vectorp item)
    (let ((props (nthcdr 2 (append item nil))))
      (when (and props (not (keywordp (car props))))
        (setq props (cons :enable props)))
      (append (list 'menu-item (aref item 0) (aref item 1)) props)))
   ((eq (car-safe item) 'menu-item) item)
   ((and (stringp (car-safe item)) (cdr item) (not (listp (cdr item))))
    (list 'menu-item (car item) (cdr item)))
   ((stringp (car-safe item))
    (let ((title (car item)) (tail (cdr item)) props)
      (while (and tail (keywordp (car tail)))
        (setq props (append props (list (car tail) (cadr tail))) tail (cddr tail)))
      (append (list 'menu-item title (easy-menu-create-menu title tail)) props)))))

(defun easy-menu-create-menu (title items)
  "Create an ordered keymap for TITLE from easy menu ITEMS."
  (let ((map (make-sparse-keymap title)) seen)
    (dolist (item items)
      (let* ((entry (easy-menu--entry item))
             (label (cadr entry))
             (key (and (stringp label) (easy-menu--event label))))
        (when entry
          (when (or (not key) (string-match "\\`-+" label)
                    (memq key seen))
            (setq key (make-symbol "menu-item")))
          (push key seen)
          (define-key-after map (vector key) entry))))
    map))

(defun easy-menu--install (map entry)
  ;; Do not mutate an inherited bar when installing a derived mode.
  (let ((bar (catch 'local
               (map-keymap (lambda (key binding)
                             (when (eq key 'menu-bar) (throw 'local binding))) map)
               nil)))
    (unless (keymapp bar)
      (setq bar (make-sparse-keymap))
      (define-key map [menu-bar] bar))
    (define-key-after bar (vector (easy-menu--event (downcase (cadr entry)))) entry)))

(defun easy-menu-do-define (symbol maps doc menu)
  (if (featurep 'menubar)
      (when symbol
        (set symbol menu)
        (fset symbol `(lambda (e)
                        ,doc
                        (interactive "@e")
                        (run-hooks 'activate-menubar-hook)
                        (setq zmacs-region-stays 't)
                        (popup-menu ,symbol))))
    (let* ((entry (easy-menu--entry menu)) (binding (nth 2 entry)))
      (when symbol (set symbol binding) (fset symbol binding))
      (dolist (map (if (keymapp maps) (list maps) maps))
        (when map (easy-menu--install map entry)))
      binding)))

(defun easy-menu--lookup (menu path)
  (let ((map (if menu (if (symbolp menu) (symbol-value menu) menu)
               (lookup-key (or (current-local-map) global-map) [menu-bar]))))
    (dolist (part path)
      (let ((entry (easy-menu--find map part)))
        (setq map (and entry (lookup-key map (vector (car entry)))))))
    (and (keymapp map) map)))

(defun easy-menu--find (map name)
  (when map
    (catch 'found
      (map-keymap (lambda (key binding)
                    (when (or (eq key name) (equal (car-safe (cdr-safe binding)) name))
                      (throw 'found (cons key binding))))
                  map)
      nil)))

(defun easy-menu--result (entry)
  (when entry (cons (nth 2 entry) (nth 3 entry))))

(defun easy-menu-binding (menu &optional item-name)
  "Return a mouse command which opens MENU at the current event."
  (list 'lambda '(event) (or item-name (car-safe menu) "Popup menu")
        '(interactive "@e")
        '(run-hooks 'activate-menubar-hook)
        (list 'popup-menu (list 'quote menu))))

(defun easy-menu-change (path name items &optional before)
  (if (featurep 'menubar)
      (add-menu path name items before)
    (easy-menu-add-item nil path (cons name items) before)))

;; This variable hold the easy-menu mode menus of all major and
;; minor modes currently in effect in the current buffer.
(defvar easy-menu-all-popups nil)
(make-variable-buffer-local 'easy-menu-all-popups)

(defun easy-menu-add (menu &optional map)
  "Add MENU to the current menu bar."
  (if (not (featurep 'menubar))
      (when (and menu (or map (current-local-map)))
        (easy-menu--install (or map (current-local-map)) (easy-menu--entry menu)))

    (unless (member menu easy-menu-all-popups)
      (push menu easy-menu-all-popups))
    (setq mode-popup-menu (if (> (length easy-menu-all-popups) 1)
			      (cons (easy-menu-title)
				    (reverse easy-menu-all-popups))
			    (let ((same-as-menu
				   (car easy-menu-all-popups)))
			      (cons (normalize-menu-item-name
				     (car same-as-menu))
				    (cdr same-as-menu)))))

    (cond ((null current-menubar)
	   ;; Don't add it to a non-existing menubar.
	   nil)
	  ((assoc (car menu) current-menubar)
	   ;; Already present.
	   nil)
	  ((equal current-menubar '(nil))
	   ;; Set at left if only contains right marker.
	   (set-buffer-menubar (list menu nil)))
	  (t
	   ;; Add at right.
	   (set-buffer-menubar (copy-sequence current-menubar))
	   (add-menu nil (car menu) (cdr menu))))))

(defun easy-menu-remove (menu)
  "Remove MENU from the current menu bar."
  (if (not (featurep 'menubar))
      (when (current-local-map)
        (easy-menu-remove-item nil nil (if (keymapp menu) (keymap-prompt menu) (car menu))))

    (setq easy-menu-all-popups (delq menu easy-menu-all-popups)
	  mode-popup-menu (if (< (length easy-menu-all-popups) 1)
			      (cons (easy-menu-title)
				    (reverse easy-menu-all-popups))
			    (let ((same-as-menu
				   (car easy-menu-all-popups)))
			      (cons (normalize-menu-item-name
				     (car same-as-menu))
				    (cdr same-as-menu)))))

    (and current-menubar
	 (assoc (car menu) current-menubar)
	 (delete-menu-item (list (car menu))))))

(defsubst easy-menu-normalize (menu)
  (if (symbolp menu)
      (symbol-value menu)
    menu))

(defun easy-menu-add-item (menu path item &optional before)
  "At the end of the submenu of MENU with path PATH, add ITEM.
If ITEM is already present in this submenu, then this item will be changed.
otherwise ITEM will be added at the end of the submenu, unless the optional
argument BEFORE is present, in which case ITEM will instead be added
before the item named BEFORE.
MENU is either a symbol, which have earlier been used as the first
argument in a call to `easy-menu-define', or the value of such a symbol
i.e. a menu, or nil, which stands for the current menubar.
PATH is a list of strings for locating the submenu where ITEM is to be
added.  If PATH is nil, MENU itself is used.  Otherwise, the first
element should be the name of a submenu directly under MENU.  This
submenu is then traversed recursively with the remaining elements of PATH.
ITEM is either defined as in `easy-menu-define', a menu defined earlier
by `easy-menu-define' or `easy-menu-create-menu' or an item returned
from `easy-menu-item-present-p' or `easy-menu-remove-item'."
  (if (featurep 'menubar)
      (add-menu-button path item before (easy-menu-normalize menu))
    (let* ((map (easy-menu--lookup menu path))
           (entry (easy-menu--entry item))
           (label (cadr entry))
           (old (easy-menu--find map label)))
      (when (and map entry)
        (cond (old (define-key map (vector (car old)) entry))
              ((and before (easy-menu--find map before))
               (let ((target (car (easy-menu--find map before))) previous)
                 (catch 'done
                   (map-keymap (lambda (key binding)
                                 (when (eq key target) (throw 'done t))
                                 (setq previous key)) map))
                 (if previous
                     (define-key-after map (vector (easy-menu--event label)) entry previous)
                   (define-key map (vector (easy-menu--event label)) entry))))
              (t (define-key-after map (vector (easy-menu--event label)) entry)))))))

(defun easy-menu-item-present-p (menu path name)
  "In submenu of MENU with path PATH, return true iff item NAME is present.
MENU and PATH are defined as in `easy-menu-add-item'.
NAME should be a string, the name of the element to be looked for.

The return value can be used as an argument to `easy-menu-add-item'."
  (if (featurep 'menubar)
      (car (find-menu-item (or (easy-menu-normalize menu) current-menubar)
			   (append path (list name))))
    (easy-menu--result (easy-menu--find (easy-menu--lookup menu path) name))))

(defun easy-menu-remove-item (menu path name)
  "From submenu of MENU with path PATH, remove item NAME.
MENU and PATH are defined as in `easy-menu-add-item'.
NAME should be a string, the name of the element to be removed.

The return value can be used as an argument to `easy-menu-add-item'."
  (if (featurep 'menubar)
      (delete-menu-item (append path (list name)) (easy-menu-normalize menu))
    (let* ((map (easy-menu--lookup menu path)) (old (easy-menu--find map name)))
      (when old (define-key map (vector (car old)) nil) (easy-menu--result old)))))




;; Think up a good title for the menu.  Take the major-mode of the
;; buffer, strip the -mode part, convert hyphens to spaces, and
;; capitalize it.
;;
;; If you can think of something smarter, feel free to replace it.
;; Don't forget to mail the change to xemacs@xemacs.org where everyone
;; can flame, er, praise your changes.
(defun easy-menu-title ()
  (capitalize (replace-in-string (replace-in-string
				  (symbol-name major-mode) "-mode$" "")
				 "-" " ")))

(provide 'easymenu)

;;; easymenu.el ends here
