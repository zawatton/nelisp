;;; emacs-cc-menu-1.el --- menu C-core primitives -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)

(defvar nemacs-main--backend)
(defvar nemacs-main--frame)
(defvar nemacs-main--redisplay)
(defvar nemacs-main--repaint-hint)

(declare-function emacs-redisplay-core--get-matrix "emacs-redisplay-core"
                  (handle window))
(declare-function emacs-redisplay-glyph-matrix-height "emacs-redisplay-core"
                  (matrix))
(declare-function emacs-redisplay-glyph-matrix-dirty-rows
                  "emacs-redisplay-core" (matrix))
(declare-function emacs-redisplay-flush-frame "emacs-redisplay-core"
                  (handle frame))
(declare-function emacs-redisplay-core-flush-frame "emacs-redisplay-core"
                  (handle frame))
(declare-function emacs-tui-backend-framep "emacs-tui-backend" (frame))
(declare-function emacs-tui-backend-frame-width "emacs-tui-backend" (frame))
(declare-function emacs-tui-backend-frame-height "emacs-tui-backend" (frame))
(declare-function emacs-window-p "emacs-window" (window))
(declare-function emacs-window-leaf-p "emacs-window" (window))
(declare-function emacs-window-window-list "emacs-window"
                  (&optional frame minibuf window))
(declare-function emacs-window-window-edges "emacs-window"
                  (&optional window body absolute pixelwise))

(defvar emacs-cc-menu-1--native-x-popup-menu
  (and (fboundp 'x-popup-menu) (symbol-function 'x-popup-menu))
  "Native `x-popup-menu' implementation saved before TTY dispatch.")

(defvar emacs-cc-menu-1--native-menu-bar-menu-at-x-y
  (and (fboundp 'menu-bar-menu-at-x-y)
       (symbol-function 'menu-bar-menu-at-x-y))
  "Native `menu-bar-menu-at-x-y' implementation saved before TTY dispatch.")

(defvar emacs-cc-menu-1--active-menu-bar-key nil
  "Top-level menu key highlighted while a TTY menu is open.")

(defvar emacs-cc-menu-1--menu-bar-paint-cache (make-hash-table :test 'eq)
  "Last menu-bar row painted for each TUI frame.")

(unless (fboundp 'menu-bar-menu-at-x-y)
  (defun menu-bar-menu-at-x-y (x y &optional frame)
    "Return the menu-bar menu on FRAME at pixel coordinates X, Y.
X and Y are frame-relative pixel coordinates, assumed to define
a location within the menu bar.
If FRAME is nil or omitted, it defaults to the selected frame.

Value is the symbol of the menu at X/Y, or nil if the specified
coordinates are not within the FRAME's menu bar.  The symbol can be
used to look up the menu like this:

     (lookup-key MAP [menu-bar SYMBOL])

where MAP is either the current global map or the current local map,
since menu-bar items come from both.

This function can return non-nil only on a text-terminal frame
or on an X frame that doesn't use any GUI toolkit.  Otherwise,
Emacs does not manage the menu bar and cannot convert coordinates
into menu items."
    (let ((target (or frame (selected-frame))))
      (unless (framep target)
        (signal 'wrong-type-argument (list 'framep target)))
      (emacs-cc-menu-1--menu-bar-menu-at-x-y x y target))))

(unless (fboundp 'x-popup-menu)
  (defun x-popup-menu (position menu)
    "Pop up a deck-of-cards menu and return user's selection.
POSITION is a position specification.  This is either a mouse button event
or a list ((XOFFSET YOFFSET) WINDOW)
where XOFFSET and YOFFSET are positions in pixels from the top left
corner of WINDOW.  (WINDOW may be a window or a frame object.)
This controls the position of the top left of the menu as a whole.
If POSITION is t, it means to use the current mouse position.

MENU is a specifier for a menu.  For the simplest case, MENU is a keymap.
The menu items come from key bindings that have a menu string as well as
a definition; actually, the \"definition\" in such a key binding looks like
(STRING . REAL-DEFINITION).  To give the menu a title, put a string into
the keymap as a top-level element.

If REAL-DEFINITION is nil, that puts a nonselectable string in the menu.
Otherwise, REAL-DEFINITION should be a valid key binding definition.

You can also use a list of keymaps as MENU.
  Then each keymap makes a separate pane.

When MENU is a keymap or a list of keymaps, the return value is the
list of events corresponding to the user's choice.  Note that
`x-popup-menu' does not actually execute the command bound to that
sequence of events.

Alternatively, you can specify a menu of multiple panes
  with a list of the form (TITLE PANE1 PANE2...),
where each pane is a list of form (TITLE ITEM1 ITEM2...).
Each ITEM is normally a cons cell (STRING . VALUE);
but a string can appear as an item--that makes a nonselectable line
in the menu.
With this form of menu, the return value is VALUE from the chosen item.

If POSITION is nil, don't display the menu at all, just precalculate
the cached information about equivalent key sequences.

If the user gets rid of the menu without making a valid choice, for
instance by clicking the mouse away from a valid choice or by typing
keyboard input, then this normally results in a quit and
`x-popup-menu' does not return.  But if POSITION is a mouse button or
touch screen event (indicating that the user invoked the menu with the
a pointing device) then no quit occurs and `x-popup-menu' returns
nil."
    (cond
     ((null position) nil)
     ((eq position t) nil)
     ((not (consp position))
      (signal 'wrong-type-argument (list 'listp position)))
     (t (emacs-cc-menu-1--tty-popup-menu position menu)))))

(defun emacs-cc-menu-1--eval-menu-property (value)
  "Evaluate menu property VALUE, treating errors like a false value."
  (condition-case nil
      (eval value)
    (error nil)))

(defun emacs-cc-menu-1--menu-item-parts (binding)
  "Return (LABEL DEFINITION PROPERTIES) for menu BINDING, or nil."
  (cond
   ((and (consp binding) (eq (car binding) 'menu-item))
    (list (nth 1 binding) (nth 2 binding) (nthcdr 3 binding)))
   ((and (consp binding) (stringp (car binding)))
    (let ((definition (cdr binding)))
      (when (and (consp definition) (stringp (car definition)))
        (setq definition (cdr definition)))
      (list (car binding) definition nil)))
   (t nil)))

(defun emacs-cc-menu-1--menu-item-definition (definition properties)
  "Apply menu item PROPERTIES to DEFINITION and return the result."
  (let ((filter (plist-get properties :filter)))
    (when filter
      (setq definition
            (condition-case nil
                (if (functionp filter)
                    (funcall filter definition)
                  (eval (list filter (list 'quote definition))))
              (error nil))))
    definition))

(defun emacs-cc-menu-1--definition-keymap (definition)
  "Return DEFINITION's keymap, resolving a named keymap if necessary."
  (cond
   ((keymapp definition) definition)
   ((and (symbolp definition) (fboundp definition))
    (condition-case nil
        (let ((function (indirect-function definition)))
          (and (keymapp function) function))
      (error nil)))
   ((and (symbolp definition) (boundp definition))
    (let ((value (symbol-value definition)))
      (and (keymapp value) value)))
   (t nil)))

(defun emacs-cc-menu-1--key-sequence-events (sequence)
  "Return SEQUENCE's events as a list."
  (cond
   ((vectorp sequence) (append sequence nil))
   ((consp sequence) sequence)
   ((stringp sequence) (string-to-list sequence))))

(defun emacs-cc-menu-1--menu-hint-sequence-p (sequence)
  "Return non-nil when SEQUENCE is not a menu or pointer traversal."
  (let ((events (emacs-cc-menu-1--key-sequence-events sequence)))
    (and events
         (not (cl-some
               (lambda (event)
                 (memq event '(menu-bar tab-bar tool-bar tab-line header-line
                               mode-line mouse-1 mouse-2 mouse-3 mouse-4
                               mouse-5)))
               events)))))

(defun emacs-cc-menu-1--menu-item-key-hint (definition properties)
  "Return the display key hint for DEFINITION and PROPERTIES, or nil."
  (let* ((keys (plist-get properties :keys))
         (sequence (plist-get properties :key-sequence))
         (keys (if (functionp keys)
                   (condition-case nil (funcall keys) (error nil))
                 keys))
         (sequence-present
          (and sequence
               (or (symbolp sequence) (stringp sequence)
                   (vectorp sequence) (consp sequence))))
         (sequence-binding
          (and sequence-present
               (condition-case nil (key-binding sequence) (error nil))))
         (sequence-valid
          (and sequence-binding
               (or (equal sequence-binding definition)
                   (and (symbolp definition) (fboundp definition)
                        (eq sequence-binding
                            (condition-case nil
                                (indirect-function definition)
                              (error nil)))))))
         (hint
          (cond
           ((and sequence-valid
                 sequence-present)
            (condition-case nil (key-description sequence) (error nil)))
           ((and (not sequence-present) (stringp keys))
            (condition-case nil
                (if (fboundp 'substitute-command-keys)
                    (substitute-command-keys keys)
                  keys)
              (error keys)))
           ((and (not sequence-present)
                 (or (vectorp keys) (consp keys)))
            (condition-case nil (key-description keys) (error nil)))
           (sequence-present nil))))
    (or (and hint (substring-no-properties hint))
        (when (and definition (fboundp 'where-is-internal)
                   ;; A submenu has no key hint (term.c draws an arrow).
                   (not (keymapp definition)))
          (let* ((sequences
                  (condition-case nil
                      (where-is-internal definition nil nil nil nil)
                    (error nil)))
                 (candidates
                  (cl-remove-if-not
                   #'emacs-cc-menu-1--menu-hint-sequence-p sequences))
                 (single-character-keys
                  (cl-remove-if-not
                   (lambda (sequence)
                     (let ((events
                            (emacs-cc-menu-1--key-sequence-events sequence)))
                       (and (= (length events) 1)
                            (integerp (car events)))))
                   candidates))
                 (keys
                  (or (cl-find-if
                       (lambda (sequence)
                         (let ((events
                                (emacs-cc-menu-1--key-sequence-events
                                 sequence)))
                           (and (> (length events) 1)
                                (cl-every #'integerp events))))
                       candidates)
                      (car
                       (sort (copy-sequence single-character-keys)
                             (lambda (left right)
                               (> (string-width (key-description left))
                                  (string-width (key-description right))))))
                      (car-safe candidates))))
            (and keys (condition-case nil (key-description keys)
                        (error nil))))))))

(defvar emacs-cc-menu-1--shallow nil
  "Non-nil while only top-level labels are needed (the menu-bar row).
Then submenus are not expanded and key hints are not computed.")

(defun emacs-cc-menu-1--menu-model (keymap &optional depth seen)
  "Return a pure menu model for KEYMAP, retaining item keys and state.
Each model entry is a plist with :key, :label, :enabled, :hint, and
:children fields.  Dynamic :visible, :enable, and :filter properties
are evaluated as GNU menu parsing evaluates them."
  (let* ((map (emacs-cc-menu-1--definition-keymap keymap))
         (depth (or depth 0))
         (seen (or seen nil))
         (items nil))
    (when (and map (< depth 20) (not (memq map seen)))
      (map-keymap
       (lambda (key binding)
         (let* ((parts (emacs-cc-menu-1--menu-item-parts binding))
                (label (car parts))
                (properties (nth 2 parts))
                (definition (and parts
                                 (emacs-cc-menu-1--menu-item-definition
                                  (nth 1 parts) properties)))
                (visible (if (plist-member properties :visible)
                             (emacs-cc-menu-1--eval-menu-property
                              (plist-get properties :visible))
                           t))
                (enable-present (plist-member properties :enable))
                (enable-form (if enable-present
                                 (plist-get properties :enable)
                               (and (symbolp definition)
                                    (get definition 'menu-enable))))
                (button-property (plist-get properties :button))
                (button-type
                 (pcase (car-safe button-property)
                   (:toggle 'toggle)
                   (:radio 'radio)))
                (button-selected
                 (and (memq button-type '(toggle radio))
                      (emacs-cc-menu-1--eval-menu-property
                       (cdr button-property))))
                (enabled (and definition
                              (if enable-present
                                  (emacs-cc-menu-1--eval-menu-property
                                   enable-form)
                                (if enable-form
                                    (emacs-cc-menu-1--eval-menu-property
                                     enable-form)
                                  t))))
                (submenu (and parts
                              (emacs-cc-menu-1--definition-keymap definition)))
                (children (and submenu (not emacs-cc-menu-1--shallow)
                               (emacs-cc-menu-1--menu-model
                                submenu (1+ depth) (cons map seen)))))
           (when (and parts visible (stringp label))
             (push (list :key key
                         :label (substring-no-properties label)
                         :definition definition
                         :enabled (and enabled t)
                         :hint (and (not submenu)
                                    (not emacs-cc-menu-1--shallow)
                                    (emacs-cc-menu-1--menu-item-key-hint
                                     definition properties))
                         :button (and (memq button-type '(toggle radio))
                                      (cons button-type button-selected))
                         :children children
                         :submenu (and submenu t)
                         :separator (string-match-p "\\`--+\\'" label))
                   items))))
       map))
    (nreverse items)))

(defun emacs-cc-menu-1--menu-bar-keymap (&optional keymap)
  "Return the active menu-bar keymap, or use explicit KEYMAP.
`menu-bar-keymap' supplies GNU's active-map merge and final-item order."
  (cond
   ((and keymap (fboundp 'menu-bar-keymap))
    (let ((bar (condition-case nil (lookup-key keymap [menu-bar])
                 (error nil))))
      (condition-case nil
          (menu-bar-keymap (if (keymapp bar) bar keymap))
        (error (if (keymapp bar) bar keymap)))))
   ((and keymap (keymapp keymap))
    (let ((bar (condition-case nil (lookup-key keymap [menu-bar])
                 (error nil))))
      (if (keymapp bar) bar keymap)))
   ((fboundp 'menu-bar-keymap)
    (condition-case nil (menu-bar-keymap) (error nil)))
   (t
    (let ((active (cond
                   ((fboundp 'menu-bar-current-active-maps)
                    (menu-bar-current-active-maps))
                   ((fboundp 'current-active-maps)
                    (current-active-maps)))))
      (and active (condition-case nil (lookup-key active [menu-bar])
                    (error nil)))))))

(defun emacs-cc-menu-1--menu-bar-items (&optional keymap)
  "Return visible, enabled top-level entries from active menu keymaps."
  (cl-remove-if-not
   (lambda (item) (and (plist-get item :enabled)
                       (not (plist-get item :separator))))
   (let ((emacs-cc-menu-1--shallow t))
     (emacs-cc-menu-1--menu-model
      (emacs-cc-menu-1--menu-bar-keymap keymap)))))

(defun emacs-cc-menu-1--menu-bar-text (&optional width keymap)
  "Return active menu-bar labels separated by spaces, padded to WIDTH.
When KEYMAP is non-nil, use it instead of current active maps."
  (let* ((labels (mapcar (lambda (item) (plist-get item :label))
                         (emacs-cc-menu-1--menu-bar-items keymap)))
         (text (mapconcat #'identity labels " ")))
    (if (and (integerp width) (> width 0))
        (let* ((fit (truncate-string-to-width text width))
               (padding (max 0 (- width (string-width fit)))))
          (concat fit (make-string padding ?\s)))
      text)))

(defun emacs-cc-menu-1--menu-bar-positioned-items (&optional keymap)
  "Return menu-bar items with their TTY start columns."
  (let ((label-column 0) (items nil))
    (dolist (item (emacs-cc-menu-1--menu-bar-items keymap))
      (let ((entry (copy-sequence item)))
        (setq entry (plist-put entry :column label-column))
        (setq entry (plist-put entry :pane-column (max 0 (1- label-column))))
        (push entry items)
        (setq label-column
              (+ label-column (string-width (plist-get item :label)) 1))))
    (nreverse items)))

(defun emacs-cc-menu-1--menu-bar-entry-at-x (x &optional keymap)
  "Return the menu-bar entry under TTY column X, or nil."
  (when (and (integerp x) (>= x 0))
    (catch 'found
      (dolist (item (emacs-cc-menu-1--menu-bar-positioned-items keymap))
        (let* ((start (plist-get item :column))
               (end (+ start (string-width (plist-get item :label)) 1)))
          (when (and (<= start x) (< x end))
            (throw 'found item)))))))

(defun emacs-cc-menu-1--menu-bar-menu-at-x-y (x y frame)
  "Return the active menu key under X,Y for TTY FRAME."
  (let ((lines (and (fboundp 'frame-parameter)
                    (frame-parameter frame 'menu-bar-lines))))
    (when (and (integerp x) (>= x 0)
               (integerp y) (>= y 0)
               (> (or lines 0) 0) (< y lines))
      (plist-get (emacs-cc-menu-1--menu-bar-entry-at-x x) :key))))

(defun emacs-cc-menu-1--menu-model-first-selectable (items)
  "Return the index of the first enabled item in ITEMS, or nil."
  (let ((index 0) (found nil))
    (while (and items (null found))
      (when (and (plist-get (car items) :enabled)
                 (not (plist-get (car items) :separator)))
        (setq found index))
      (setq items (cdr items) index (1+ index)))
    found))

(defun emacs-cc-menu-1--menu-model-move (items index delta)
  "Move INDEX by DELTA through selectable ITEMS, wrapping at either end."
  (let* ((length (length items))
         (step (if (< delta 0) -1 1))
         (candidate (or index (if (< delta 0) 0 (1- length))))
         (remaining length)
         found)
    (while (and (> remaining 0) (null found))
      (setq candidate (mod (+ candidate step) (max 1 length))
            remaining (1- remaining))
      (when (and (plist-get (nth candidate items) :enabled)
                 (not (plist-get (nth candidate items) :separator)))
        (setq found candidate)))
    found))

(defun emacs-cc-menu-1--menu-model-event (items index event &optional prefix depth)
  "Return a pure action plist for EVENT in menu ITEMS at INDEX.
PREFIX contains parent menu events and DEPTH is zero at the top pane."
  (let* ((item (and (integerp index) (nth index items)))
         (key (and item (plist-get item :key)))
         (path (and key (append prefix (list key))))
         (down (memq event '(down 14)))
         (up (memq event '(up 16)))
         (enter (or (memq event '(return linefeed))
                    (and (integerp event) (memq event '(10 13)))))
         (right (memq event '(right 6)))
         (left (memq event '(left 2))))
    (cond
     ((or (eq event 'escape) (and (integerp event) (memq event '(7 27))))
      (list :action 'cancel))
     (down (list :action 'move
                 :index (emacs-cc-menu-1--menu-model-move items index 1)))
     (up (list :action 'move
               :index (emacs-cc-menu-1--menu-model-move items index -1)))
     ((and item (plist-get item :enabled) (plist-get item :children)
           (or enter right))
      (list :action 'open :index index :events path))
     ((and item (plist-get item :enabled) enter)
      (list :action 'select :events path))
     ((and left (> (or depth 0) 0)) (list :action 'close))
     ((and (or right left) (zerop (or depth 0)))
      (list :action (if right 'next-menu 'previous-menu)))
     (t (list :action 'ignore :index index)))))

(defun emacs-cc-menu-1--tty-context-p (&optional frame)
  "Return non-nil when FRAME is the selected NeLisp TTY frame."
  (let ((frame (or frame (and (fboundp 'selected-frame)
                              (selected-frame)))))
    (and frame
         (fboundp 'framep)
         ;; GNU answers t for a text terminal frame; the reader's native
         ;; terminal frame record answers `stub'.
         (memq (framep frame) '(t stub))
         (boundp 'nemacs-main--frame)
         nemacs-main--frame
         (fboundp 'emacs-tui-backend-framep)
         (emacs-tui-backend-framep nemacs-main--frame))))

(defun emacs-cc-menu-1--face (name)
  "Return realized menu face NAME, with TTY defaults as a fallback."
  (or (and (fboundp 'emacs-redisplay-realize-face)
           (condition-case nil
               (emacs-redisplay-realize-face name)
             (error nil)))
      (pcase name
        ('menu '((:reverse . t)))
        ('tty-menu-enabled-face
         '((:foreground . bright-yellow) (:background . blue) (:bold . t)))
        ('tty-menu-disabled-face
         '((:foreground . white) (:background . blue)))
        ('tty-menu-selected-face
         '((:foreground . bright-yellow) (:background . red) (:bold . t)))
        (_ nil))))

(defun emacs-cc-menu-1--draw (row column text face)
  "Draw TEXT at ROW and COLUMN in FACE on the active TTY frame."
  (let ((backend (and (boundp 'nemacs-main--backend) nemacs-main--backend))
        (frame (and (boundp 'nemacs-main--frame) nemacs-main--frame)))
    (when (and backend frame (fboundp 'emacs-redisplay-core--paint-text))
      (emacs-redisplay-core--paint-text
       backend frame row column text (emacs-cc-menu-1--face face))
      t)))

(defun emacs-cc-menu-1--restore-menu-region (top row-count)
  "Restore TOP through ROW-COUNT menu rows from cached window matrices."
  (let ((handle nemacs-main--redisplay)
        (frame nemacs-main--frame)
        (restored nil))
    (if (and (consp handle)
             (eq (car handle) 'emacs-redisplay-handle)
             (fboundp 'emacs-redisplay-core--get-matrix)
             (fboundp 'emacs-redisplay-core-flush-frame))
        (progn
          ;; Refresh the cached rows before forcing the exposed region back
          ;; onto the terminal.  Direct menu painting does not update these
          ;; matrices, so an unchanged render would otherwise stay clean.
          (when (fboundp 'emacs-redisplay-redisplay)
            (condition-case nil
                (emacs-redisplay-redisplay handle)
              (error nil)))
          (dolist (window (emacs-window-window-list))
            (when (and (emacs-window-p window)
                       (emacs-window-leaf-p window))
              (let* ((matrix (emacs-redisplay-core--get-matrix handle window))
                     (edges (emacs-window-window-edges window))
                     (window-top (nth 1 edges))
                     (height (and matrix
                                  (emacs-redisplay-glyph-matrix-height matrix)))
                     (dirty (and matrix
                                 (emacs-redisplay-glyph-matrix-dirty-rows
                                  matrix))))
                (when (and height dirty)
                  (let ((first (max top window-top))
                        (last (min (+ top row-count)
                                   (+ window-top height))))
                    (while (< first last)
                      (aset dirty (- first window-top) t)
                      (setq first (1+ first))
                      (setq restored t)))))))
          (emacs-redisplay-core-flush-frame handle frame)
          (when (and (not restored) (> row-count 0)
                     (fboundp 'nemacs-main--repaint-tui))
            (when (boundp 'nemacs-main--repaint-hint)
              (setq nemacs-main--repaint-hint nil))
            (nemacs-main--repaint-tui))
          restored)
      (when (fboundp 'nemacs-main--repaint-tui)
        (when (boundp 'nemacs-main--repaint-hint)
          (setq nemacs-main--repaint-hint nil))
        ;; Panes are emitted straight to the terminal, so the canvas still
        ;; holds the text underneath.  Mark the covered canvas rows dirty;
        ;; the flush then rewrites them from the canvas.
        (when (and frame (fboundp 'emacs-tui-backend-frame-dirty-rows))
          (let ((dirty (ignore-errors (emacs-tui-backend-frame-dirty-rows frame)))
                (row top))
            (when (bool-vector-p dirty)
              (while (and (< row (+ top row-count)) (< row (length dirty)))
                (when (>= row 0) (aset dirty row t))
                (setq row (1+ row))))))
        (nemacs-main--repaint-tui)
        (when (and frame (fboundp 'emacs-tui-backend-canvas-flush)
                   (boundp 'nemacs-main--backend) nemacs-main--backend)
          (ignore-errors
            (emacs-tui-backend-canvas-flush nemacs-main--backend frame)))
        ;; The menu row is emitted directly as well; repaint it.
        (clrhash emacs-cc-menu-1--menu-bar-paint-cache)
        (ignore-errors (emacs-cc-menu-1--paint-menu-bar))))))

(defun emacs-cc-menu-1--paint-menu-bar (&optional frame)
  "Paint the TTY menu bar row if FRAME reserves one."
  (let* ((frame (or frame (and (fboundp 'selected-frame)
                               (selected-frame))))
         (lines (and frame (fboundp 'frame-parameter)
                     (frame-parameter frame 'menu-bar-lines)))
         (width (and (boundp 'nemacs-main--frame)
                     nemacs-main--frame
                     (fboundp 'emacs-tui-backend-frame-width)
                     (emacs-tui-backend-frame-width nemacs-main--frame))))
    (when (and width (integerp lines) (> lines 0)
               (emacs-cc-menu-1--tty-context-p frame))
      (let* ((items (emacs-cc-menu-1--menu-bar-positioned-items))
             (text (emacs-cc-menu-1--menu-bar-text width))
             (selected (and emacs-cc-menu-1--active-menu-bar-key
                            (cl-find emacs-cc-menu-1--active-menu-bar-key
                                     items
                                     :key (lambda (item)
                                            (plist-get item :key)))))
             (cache-key (list width text emacs-cc-menu-1--active-menu-bar-key))
             (old (gethash nemacs-main--frame
                           emacs-cc-menu-1--menu-bar-paint-cache)))
        (unless (equal cache-key old)
          (emacs-cc-menu-1--draw 0 0 text 'menu)
          (when selected
            (let* ((column (plist-get selected :pane-column))
                   (label (plist-get selected :label))
                   (active (truncate-string-to-width
                            (concat " " label " > ")
                            (max 0 (- width column)))))
              (emacs-cc-menu-1--draw 0 column active
                                     'tty-menu-selected-face)))
          (puthash nemacs-main--frame cache-key
                   emacs-cc-menu-1--menu-bar-paint-cache))
        t))))

(defun emacs-cc-menu-1--menu-row-text (item label-width &optional button-columns)
  "Build a display row for ITEM using LABEL-WIDTH and BUTTON-COLUMNS."
  (if (plist-get item :separator)
      (concat " " (make-string (max 1 label-width) ?-) " ")
    (let* ((label (plist-get item :label))
           (hint (or (plist-get item :hint) ""))
           (button (plist-get item :button))
           (prefix (cond
                    ((eq (car-safe button) 'toggle)
                     (if (cdr button) "[X] " "[ ] "))
                    ((eq (car-safe button) 'radio)
                     (if (cdr button) "(*) " "( ) "))
                    (button-columns "    ")
                    (t "")))
           (label (concat prefix label
                          (if (plist-get item :submenu) " >" ""))))
      (concat " " label
              (make-string (max 0 (- label-width (string-width label))) ?\s)
              (if (> (length hint) 0) (concat "  " hint) "")
              " "))))

(defun emacs-cc-menu-1--menu-pane-layout (items)
  "Return the GNU-style label, key, and total widths for menu ITEMS."
  (let* ((button-columns
          (cl-some (lambda (item) (plist-get item :button)) items))
         (label-width
          (if items
              (apply
               #'max
               (mapcar
                (lambda (item)
                  (if (plist-get item :separator)
                      (string-width (plist-get item :label))
                    (string-width
                     (concat (let ((button (plist-get item :button)))
                               (cond
                                ((eq (car-safe button) 'toggle) "[ ] ")
                                ((eq (car-safe button) 'radio) "( ) ")
                                (button-columns "    ")
                                (t "")))
                             (plist-get item :label)
                             (if (plist-get item :submenu) " >" "")))))
                items))
            1))
         (key-width
          (if items
              (apply
               #'max 0
               (mapcar
                (lambda (item)
                  (let ((hint (plist-get item :hint)))
                    (if (and (stringp hint) (> (length hint) 0))
                        (string-width (concat "  " hint))
                      0)))
                items))
            0)))
    (list :label-width label-width :key-width key-width
          :button-columns button-columns
          :width (+ label-width key-width 2))))

(defun emacs-cc-menu-1--draw-menu-pane (items selected column top width)
  "Draw ITEMS with SELECTED index at COLUMN and TOP within WIDTH."
  (let* ((layout (emacs-cc-menu-1--menu-pane-layout items))
         (label-width (plist-get layout :label-width))
         (pane-width (plist-get layout :width))
         (row top)
         (height (and (boundp 'nemacs-main--frame) nemacs-main--frame
                      (fboundp 'emacs-tui-backend-frame-height)
                      (emacs-tui-backend-frame-height nemacs-main--frame))))
    (let ((index 0))
      (dolist (item items)
        (when (or (null height) (< row height))
          (let* ((text (emacs-cc-menu-1--menu-row-text
                        item label-width
                        (plist-get layout :button-columns)))
                 (face (cond
                        ((= index selected) 'tty-menu-selected-face)
                        ((plist-get item :enabled) 'tty-menu-enabled-face)
                        (t 'tty-menu-disabled-face)))
                 (available (max 0 (min pane-width (- width column))))
                 (padded (if (fboundp 'emacs-redisplay-core--pad-row)
                             (emacs-redisplay-core--pad-row text available)
                           (concat text
                                   (make-string
                                    (max 0 (- available (string-width text)))
                                    ?\s)))))
            (emacs-cc-menu-1--draw row column padded face)))
        (setq row (1+ row) index (1+ index))))))

(defun emacs-cc-menu-1--clear-menu-pane (items column top width)
  "Clear the pane occupied by ITEMS at COLUMN and TOP."
  (let* ((pane-width (emacs-cc-menu-1--menu-pane-width items))
         (blank (make-string (max 0 (min pane-width (- width column))) ?\s))
         (row top))
    (dotimes (_ (length items))
      (emacs-cc-menu-1--draw row column blank 'tty-menu-enabled-face)
      (setq row (1+ row)))))

(defun emacs-cc-menu-1--menu-pane-width (items)
  "Return the rendered width of ITEMS."
  (plist-get (emacs-cc-menu-1--menu-pane-layout items) :width))

(defun emacs-cc-menu-1--normalise-menu-event (event)
  "Return the navigation name for EVENT, or EVENT itself."
  (let* ((key-event (and (consp event)
                         (eq (plist-get event :type) 'key)))
         (name (and key-event (plist-get event :name)))
         (modifiers (and key-event (plist-get event :modifiers)))
         (raw-control
          (cond
           ((and (integerp event)
                 (memq event '(2 6 7 10 13 14 16 27)))
            event)
           ((and (integerp name) (memq 'control modifiers)
                 (or (and (>= name ?a) (<= name ?z))
                     (and (>= name ?A) (<= name ?Z))))
            (1+ (- (downcase name) ?a)))
           ((and (symbolp event)
                 (fboundp 'event-modifiers)
                 (memq 'control (event-modifiers event))
                 (fboundp 'event-basic-type))
            (let* ((basic (condition-case nil (event-basic-type event)
                            (error nil)))
                   (basic-name (and (symbolp basic)
                                    (symbol-name basic)))
                   (character
                    (cond
                     ((integerp basic) basic)
                     ((and basic-name (= (length basic-name) 1))
                      (aref basic-name 0)))))
              (and character
                   (or (and (>= character ?a) (<= character ?z))
                       (and (>= character ?A) (<= character ?Z)))
                   (1+ (- (downcase character) ?a)))))))
         (basic (cond
                 (key-event (or raw-control name event))
                 (raw-control raw-control)
                 ((fboundp 'event-basic-type)
                  (condition-case nil (event-basic-type event)
                    (error event)))
                 (t event))))
    (cond
     ((memq basic '(up down left right return linefeed escape)) basic)
     ((and (integerp basic) (memq basic '(2 6 7 10 13 14 16 27))) basic)
     (t event))))

(defun emacs-cc-menu-1--top-menu-neighbour (key direction)
  "Return the top-level menu entry next to KEY in DIRECTION."
  (let* ((items (emacs-cc-menu-1--menu-bar-positioned-items))
         (index 0)
         (count (length items))
         (current (cl-position key items
                               :key (lambda (item) (plist-get item :key)))))
    (when (and current (> count 0))
      (setq index (mod (+ current direction) count))
      (nth index items))))

(defun emacs-cc-menu-1--menu-bar-key-for-menu (menu position)
  "Return MENU's active menu-bar key, using POSITION when it names one."
  (let* ((items (emacs-cc-menu-1--menu-bar-positioned-items))
         (position-key (car-safe position))
         (coordinates (car-safe position))
         (position-x (cond
                      ((integerp coordinates) coordinates)
                      ((consp coordinates) (car coordinates))))
         (direct (and (symbolp position-key)
                      (cl-find position-key items
                               :key (lambda (item) (plist-get item :key)))))
         (at-position (and (integerp position-x)
                           (emacs-cc-menu-1--menu-bar-entry-at-x
                            position-x)))
         (menu-map (emacs-cc-menu-1--definition-keymap menu))
         (match
          (and menu-map
               (cl-find-if
                (lambda (item)
                  (eq menu-map
                      (emacs-cc-menu-1--definition-keymap
                       (plist-get item :definition))))
                items))))
    (or (plist-get direct :key)
        (plist-get at-position :key)
        (and match (plist-get match :key)))))

(defun emacs-cc-menu-1--read-menu-pane
    (items index prefix depth column top width)
  "Read navigation in ITEMS and return an action plist.
PREFIX contains parent item keys.  DEPTH is zero for the top pane."
  (let ((done nil)
        (result nil))
    (while (not done)
      (when items
        (emacs-cc-menu-1--draw-menu-pane items (or index -1)
                                         column top width))
      (let* ((event (emacs-cc-menu-1--normalise-menu-event (read-event)))
             (action (emacs-cc-menu-1--menu-model-event
                      items index event prefix depth)))
        (pcase (plist-get action :action)
          ('cancel
           (setq done t result (list :action 'cancel)))
          ('move
           (setq index (plist-get action :index)))
          ('select
           (setq done t result action))
          ('open
           (let* ((item (nth (plist-get action :index) items))
                  (children (plist-get item :children))
                  (child-index
                   (emacs-cc-menu-1--menu-model-first-selectable children))
                  (right-column
                   (+ column (emacs-cc-menu-1--menu-pane-width items) 1))
                  (child-width
                   (emacs-cc-menu-1--menu-pane-width children))
                  (child-column
                   (if (<= (+ right-column child-width) width)
                       right-column
                     (max 0 (- column child-width 1))))
                  (child-action
                   (emacs-cc-menu-1--read-menu-pane
                    children child-index (plist-get action :events)
                    (1+ depth) child-column top width)))
             (pcase (plist-get child-action :action)
               ((or 'select 'cancel 'switch)
                (emacs-cc-menu-1--restore-menu-region
                 top (length children))
                (setq done t result child-action))
               (_
                (emacs-cc-menu-1--restore-menu-region
                 top (length children))))))
          ('close
           (setq done t result action))
          ((or 'next-menu 'previous-menu)
           (setq done t result
                 (list :action 'switch
                       :direction (if (eq (plist-get action :action)
                                          'next-menu)
                                      1 -1))))
          (_ nil))))
    result))

(defun emacs-cc-menu-1--tty-popup-menu (position menu)
  "Display MENU on the active TTY and return the selected event path."
  (if (not (emacs-cc-menu-1--tty-context-p))
      (when (functionp emacs-cc-menu-1--native-x-popup-menu)
        (funcall emacs-cc-menu-1--native-x-popup-menu position menu))
    (let* ((items (emacs-cc-menu-1--menu-model menu))
           (frame (selected-frame))
           (width (emacs-tui-backend-frame-width nemacs-main--frame))
           (lines (or (and (fboundp 'frame-parameter)
                           (frame-parameter frame 'menu-bar-lines))
                      0))
           (menu-key (emacs-cc-menu-1--menu-bar-key-for-menu
                      menu position))
           (bar-item (and menu-key
                          (cl-find menu-key
                                   (emacs-cc-menu-1--menu-bar-positioned-items)
                                   :key (lambda (item)
                                          (plist-get item :key)))))
           (column (or (and bar-item (plist-get bar-item :pane-column)) 0))
           (top (max 1 lines))
           (emacs-cc-menu-1--active-menu-bar-key menu-key)
           (action nil))
      (unwind-protect
          (progn
            (emacs-cc-menu-1--paint-menu-bar frame)
            (when items
              (setq action
                    (emacs-cc-menu-1--read-menu-pane
                     items
                     (emacs-cc-menu-1--menu-model-first-selectable items)
                     nil 0 column top width)))
            (if (eq (plist-get action :action) 'switch)
                (let ((next (emacs-cc-menu-1--top-menu-neighbour
                             menu-key (plist-get action :direction))))
                  (if next
                      (cons (plist-get next :column) 0)
                    (cons (if (> (plist-get action :direction) 0)
                              (1- width)
                            0)
                          0)))
              (and (eq (plist-get action :action) 'select)
                   (plist-get action :events))))
        (setq emacs-cc-menu-1--active-menu-bar-key nil)
        (emacs-cc-menu-1--restore-menu-region
         0 (+ top (length items)))))))

(defun emacs-cc-menu-1--dispatch-menu-bar-menu-at-x-y (x y &optional frame)
  "Dispatch TTY menu-bar coordinate lookup and preserve native frames."
  (if (emacs-cc-menu-1--tty-context-p frame)
      (emacs-cc-menu-1--menu-bar-menu-at-x-y x y frame)
    (when (functionp emacs-cc-menu-1--native-menu-bar-menu-at-x-y)
      (funcall emacs-cc-menu-1--native-menu-bar-menu-at-x-y x y frame))))

(defun emacs-cc-menu-1--dispatch-x-popup-menu (position menu)
  "Dispatch TTY popups to the menu model and preserve native frames."
  (if (and position (emacs-cc-menu-1--tty-context-p))
      (emacs-cc-menu-1--tty-popup-menu position menu)
    (when (functionp emacs-cc-menu-1--native-x-popup-menu)
      (funcall emacs-cc-menu-1--native-x-popup-menu position menu))))

(when (fboundp 'nelisp--write-stdout-bytes)
  (defalias 'menu-bar-menu-at-x-y
    #'emacs-cc-menu-1--dispatch-menu-bar-menu-at-x-y)
  (defalias 'x-popup-menu #'emacs-cc-menu-1--dispatch-x-popup-menu))

(provide 'emacs-cc-menu-1)

;;; emacs-cc-menu-1.el ends here
