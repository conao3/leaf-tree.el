;;; leaf-tree.el --- Sidebar for leaf configurations  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 1.0.0
;; Keywords: convenience
;; Package-Requires: ((emacs "25.1") (imenu-list "0.9"))
;; URL: https://github.com/conao3/leaf-tree.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Browse leaf forms in your Emacs initialization file.

;; To use this package, just invoke `M-x leaf-tree-mode'.


;;; Code:

(require 'cl-lib)
(require 'hideshow)
(require 'imenu)
(require 'imenu-list)

(defgroup leaf-tree nil
  "Browse leaf declarations in Emacs Lisp buffers."
  :prefix "leaf-tree-"
  :group 'tools
  :link '(url-link :tag "Github" "https://github.com/conao3/leaf-tree.el"))

(defcustom leaf-tree-flat nil
  "Whether to show all leaf forms at the same depth."
  :group 'leaf-tree
  :type 'boolean)

(defcustom leaf-tree-click-group-to-hide nil
  "Whether to toggle a group when activating its line.
When nil, activating a leaf group jumps to its definition.
Use \\[hs-toggle-hiding] to fold or unfold a group independently."
  :group 'leaf-tree
  :type 'boolean)

(defcustom leaf-tree-regexp
  "(\\(leaf\\)\\_>\\s-+\\(\\(?:\\sw\\|\\s_\\|\\\\.\\)+\\)"
  "Match a leaf form, capturing its operator and name in groups 1 and 2.
The match should start at the opening parenthesis or its indentation."
  :group 'leaf-tree
  :type 'regexp)

(defvar-local leaf-tree--imenu-settings nil
  "Imenu bindings to restore when `leaf-tree-mode' ends.")

(defvar-local leaf-tree--folds nil
  "Groups folded in the sidebar for this source buffer.")

(defvar-local leaf-tree--sidebar-render nil
  "Source buffer and character modification tick of the last sidebar render.")

(defvar leaf-tree--buffers nil
  "Buffers using `leaf-tree-mode'.")

(defvar leaf-tree--started-imenu-list nil
  "Whether leaf-tree started `imenu-list-minor-mode'.")

(defvar leaf-tree--opened-windows nil
  "Sidebar windows opened while enabling leaf-tree.")

(defvar leaf-tree--sidebar-mode)

(defun leaf-tree--scan (limit)
  "Collect leaf entries before LIMIT, starting at point."
  (let (entries)
    (while (and (< (point) limit) (re-search-forward leaf-tree-regexp limit t))
      (let* ((start (match-beginning 0))
             (name (match-string-no-properties 2))
             (open (save-excursion
                     (goto-char start)
                     (skip-chars-forward " \t" (match-end 0))
                     (point))))
        ;; After a real opening parenthesis, OPEN is the innermost list.
        ;; A bare dot is Lisp's dotted-pair delimiter, not a leaf name.
        (when (and name (not (equal name ".")) (eq (char-after open) ?\()
                   (eq open (nth 1 (save-excursion (syntax-ppss (1+ open))))))
          (let* ((marker (copy-marker open t))
                 (end (unless leaf-tree-flat
                        (condition-case nil
                            (scan-sexps open 1)
                          (scan-error nil))))
                 (children (when (and end (<= end limit))
                             (prog1 (leaf-tree--scan (1- end))
                               (goto-char end)))))
            (push (if children
                      (cons (propertize name 'leaf-tree-position marker) children)
                    (cons name marker))
                  entries)))
        ;; A user-supplied regexp may match without consuming input.
        (when (= start (point))
          (forward-char))))
    (nreverse entries)))

(defun leaf-tree--create-index ()
  "Return an Imenu index of the current buffer's leaf forms."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (let ((entries (leaf-tree--scan (point-max)))
            (title (propertize (if leaf-tree-flat "leaf-tree (flat)" "leaf-tree")
                               'leaf-tree-root t)))
        (list (cons title (or entries (copy-marker (point-min)))))))))

(defun leaf-tree--entry-marker (entry)
  "Return the source marker of ENTRY, or nil for a synthetic entry."
  (unless (get-text-property 0 'leaf-tree-root (car entry))
    (if (imenu--subalist-p entry)
        (get-text-property 0 'leaf-tree-position (car entry))
      (cdr entry))))

(defun leaf-tree--completion-entries (entries)
  "Collect (label . marker) pairs for ENTRIES in source order."
  (let ((start (point-min))
        (line 1)
        choices)
    ;; Parents precede their children, so count each line only once.
    (cl-labels
        ((collect (items parents)
           (dolist (entry items)
             (let ((path (cons (substring-no-properties (car entry)) parents))
                   (marker (leaf-tree--entry-marker entry)))
               (when marker
                 (goto-char marker)
                 (let ((bol (line-beginning-position)))
                   (unless (= start bol)
                     (cl-incf line (count-lines start bol))
                     (setq start bol)))
                 (push (cons (format "%s (line %d, column %d)"
                                     (mapconcat #'identity (reverse path) " / ")
                                     line (1+ (current-column)))
                             marker)
                       choices))
               (when (imenu--subalist-p entry)
                 (collect (cdr entry) path))))))
      (save-excursion (collect entries nil)))
    (nreverse choices)))

;;;###autoload
(defun leaf-tree-find ()
  "Find a leaf declaration by name in the current source buffer.
When invoked from the sidebar, search its associated source buffer.
Include enclosing leaf names and source locations in the candidates."
  (interactive)
  (let* ((source (if leaf-tree--sidebar-mode
                     imenu-list--displayed-buffer
                   (current-buffer)))
         (choices (and (buffer-live-p source)
                       (with-current-buffer source
                         ;; Show the paths even when the sidebar is flat.
                         (let* ((leaf-tree-flat nil)
                                (root (car (leaf-tree--create-index))))
                           (when (imenu--subalist-p root)
                             (leaf-tree--completion-entries (cdr root))))))))
    (unless choices
      (user-error "No leaf declarations in the source buffer"))
    (let* ((choice (completing-read "Leaf: " choices nil t))
           (marker (cdr (assoc choice choices))))
      (when (and marker (marker-buffer marker))
        (pop-to-buffer (marker-buffer marker))
        (goto-char marker)
        (run-hooks 'imenu-list-after-jump-hook)))))

(defun leaf-tree--sidebar-entry (&optional position)
  "Return the Imenu entry on the sidebar line at POSITION or point."
  (nth (1- (save-restriction
             (widen)
             (line-number-at-pos position)))
       imenu-list--line-entries))

(defun leaf-tree--group-key (entry)
  "Identify group ENTRY by its title and source marker."
  (cons (car entry) (get-text-property 0 'leaf-tree-position (car entry))))

(defun leaf-tree--remember-folds (begin end)
  "Record sidebar folds before its contents from BEGIN to END are replaced."
  (let ((source (car leaf-tree--sidebar-render)))
    (when (and (buffer-live-p source)
               (< begin end) (= begin (point-min)) (= end (point-max)))
      (let (folds)
        (dolist (overlay (overlays-in begin end))
          (when (eq (overlay-get overlay 'hs) 'code)
            (when (< (overlay-start overlay) (overlay-end overlay))
              (let ((entry (leaf-tree--sidebar-entry (overlay-start overlay))))
                (when (imenu--subalist-p entry)
                  (push (leaf-tree--group-key entry) folds))))
            ;; Older Hideshow versions leave empty overlays after erasure.
            (delete-overlay overlay)))
        (with-current-buffer source
          (setq leaf-tree--folds folds))))))

(defun leaf-tree--activate-entry ()
  "Jump to the leaf at point, or toggle a group."
  (interactive)
  (let* ((entry (leaf-tree--sidebar-entry))
         (source imenu-list--displayed-buffer)
         (group (imenu--subalist-p entry))
         (marker (and entry (leaf-tree--entry-marker entry))))
    (when (and entry (buffer-live-p source))
      (cond
       ((and group (or (not marker)
                       (buffer-local-value 'leaf-tree-click-group-to-hide source)))
        (hs-toggle-hiding))
       ((and group (eq (marker-buffer marker) source))
        (pop-to-buffer source)
        (imenu (cons (car entry) marker))
        (run-hooks 'imenu-list-after-jump-hook))
       ((and (markerp marker) (eq (marker-buffer marker) source))
        (imenu-list-goto-entry))))))

(defun leaf-tree--display-entry ()
  "Activate the entry at point and keep focus on the sidebar."
  (interactive)
  (save-selected-window
    (leaf-tree--activate-entry)))

(defun leaf-tree--click-entry (event)
  "Activate the sidebar entry from mouse EVENT or a button object."
  (if (or (markerp event) (overlayp event))
      (progn
        (goto-char (button-start event))
        (leaf-tree--activate-entry))
    (when (mouse-event-p event)
      (let* ((position (event-end event))
             (window (posn-window position))
             (point (posn-point position)))
        (when (and (window-live-p window) (integer-or-marker-p point))
          (with-selected-window window
            (goto-char point)
            (leaf-tree--activate-entry)))))))

(defun leaf-tree--quit-sidebar ()
  "Exit leaf-tree in the buffer displayed by the sidebar."
  (interactive)
  (let ((source imenu-list--displayed-buffer))
    (if (and (buffer-live-p source) (buffer-local-value 'leaf-tree-mode source))
        (with-current-buffer source
          (leaf-tree-mode -1))
      (imenu-list-quit-window))))

(define-minor-mode leaf-tree--sidebar-mode
  "Use leaf-tree commands in the Imenu List sidebar."
  :group 'leaf-tree
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "RET") #'leaf-tree--activate-entry)
            (define-key map (kbd "SPC") #'leaf-tree--display-entry)
            (define-key map (kbd "/") #'leaf-tree-find)
            (define-key map (kbd "q") #'leaf-tree--quit-sidebar)
            map)
  (if leaf-tree--sidebar-mode
      (add-hook 'before-change-functions #'leaf-tree--remember-folds nil t)
    (remove-hook 'before-change-functions #'leaf-tree--remember-folds t)
    (setq leaf-tree--sidebar-render nil)))

(defun leaf-tree--update-sidebar ()
  "Install leaf group actions and restore folds after a sidebar redraw."
  (let* ((source imenu-list--displayed-buffer)
         (active (and (buffer-live-p source)
                      (buffer-local-value 'leaf-tree-mode source))))
    (with-current-buffer (imenu-list-get-buffer-create)
      (leaf-tree--sidebar-mode (if active 1 -1))
      (when active
        (let* ((render (cons source (buffer-chars-modified-tick)))
               (folds (unless (equal render leaf-tree--sidebar-render)
                        (buffer-local-value 'leaf-tree--folds source)))
               folded-lines)
          (setq leaf-tree--sidebar-render render)
          (save-excursion
            (goto-char (point-min))
            (dolist (entry imenu-list--line-entries)
              (when (or (imenu--subalist-p entry)
                        (get-text-property 0 'leaf-tree-root (car entry)))
                (let ((key (leaf-tree--group-key entry))
                      (button (next-button (point) t)))
                  (when (member key folds)
                    (push (point) folded-lines))
                  (when button
                    (button-put button 'action #'leaf-tree--click-entry)
                    (button-put button 'help-echo
                                (cond
                                 ((not (imenu--subalist-p entry))
                                  "No leaf declarations")
                                 ((and (cdr key)
                                       (not (buffer-local-value
                                             'leaf-tree-click-group-to-hide source)))
                                  (format "Go to: %s" (car entry)))
                                 (t (format "Toggle: %s" (car entry))))))))
              (forward-line))
            (let ((hs-allow-nesting t)
                  (hs-hide-hook nil))
              (dolist (line folded-lines)
                (goto-char line)
                (hs-hide-block)))))))))

(defun leaf-tree--invalidate-sidebar-location ()
  "Reset the sidebar location when switching buffers."
  ;; Imenu List compares marker positions without comparing their buffers.
  (let ((previous (and (markerp imenu-list--last-location)
                       (marker-buffer imenu-list--last-location)))
        (source (window-buffer (selected-window))))
    (when (and previous (not (eq previous source))
               (or (memq source leaf-tree--buffers)
                   (memq previous leaf-tree--buffers)))
      (setq imenu-list--last-location nil))))

(defun leaf-tree--sidebar-windows ()
  "Return windows displaying the Imenu List sidebar."
  (let ((buffer (get-buffer imenu-list-buffer-name)))
    (when buffer
      (get-buffer-window-list buffer nil t))))

(defun leaf-tree--invalidate-index (&rest _change)
  "Discard the leaf and saved ordinary indexes after a source edit."
  (setq imenu--index-alist nil)
  (let ((saved (assq 'imenu--index-alist leaf-tree--imenu-settings)))
    (when (nth 1 saved)
      (setf (nth 2 saved) nil))))

(defun leaf-tree--enable ()
  "Install the leaf index and show the sidebar."
  (unless leaf-tree--imenu-settings
    (setq leaf-tree--imenu-settings
          (mapcar (lambda (symbol)
                    (list symbol (local-variable-p symbol) (symbol-value symbol)))
                  '(imenu-create-index-function imenu--index-alist)))
    (setq-local imenu-create-index-function #'leaf-tree--create-index)
    (setq-local imenu--index-alist nil)
    (add-hook 'after-change-functions #'leaf-tree--invalidate-index nil t)
    (add-hook 'change-major-mode-hook #'leaf-tree--disable nil t)
    (add-hook 'kill-buffer-hook #'leaf-tree--disable nil t)
    (cl-pushnew (current-buffer) leaf-tree--buffers)
    (add-hook 'imenu-list-update-hook #'leaf-tree--update-sidebar)
    (add-hook 'buffer-list-update-hook #'leaf-tree--invalidate-sidebar-location)
    (let ((windows (leaf-tree--sidebar-windows)))
      (unwind-protect
          (cond
           ((and (not windows) (not imenu-list-minor-mode))
            (setq leaf-tree--started-imenu-list t)
            (imenu-list-minor-mode 1))
           (t
            (unless (get-buffer-window imenu-list-buffer-name)
              (imenu-list-get-buffer-create)
              (imenu-list-show-noselect))
            (setq imenu-list--last-location nil)
            (imenu-list-update)))
        (dolist (window (leaf-tree--sidebar-windows))
          (unless (memq window windows)
            (cl-pushnew window leaf-tree--opened-windows)))))))

(defun leaf-tree--disable (&optional restore-index)
  "Restore Imenu settings and release the sidebar.
With RESTORE-INDEX, refresh the ordinary index of the current buffer."
  (when leaf-tree--imenu-settings
    (dolist (setting leaf-tree--imenu-settings)
      (let ((symbol (nth 0 setting)))
        (if (nth 1 setting)
            (set (make-local-variable symbol) (nth 2 setting))
          (kill-local-variable symbol))))
    (setq leaf-tree--imenu-settings nil
          leaf-tree--folds nil
          leaf-tree--buffers (delq (current-buffer) leaf-tree--buffers))
    (remove-hook 'after-change-functions #'leaf-tree--invalidate-index t)
    (remove-hook 'change-major-mode-hook #'leaf-tree--disable t)
    (remove-hook 'kill-buffer-hook #'leaf-tree--disable t)
    (when (eq imenu-list--displayed-buffer (current-buffer))
      (let ((sidebar (get-buffer imenu-list-buffer-name)))
        (setq imenu-list--displayed-buffer nil
              imenu-list--imenu-entries nil
              imenu-list--line-entries nil
              imenu-list--last-location nil)
        (when sidebar
          (with-current-buffer sidebar
            (leaf-tree--sidebar-mode -1)
            (let ((inhibit-read-only t))
              (remove-overlays (point-min) (point-max) 'hs 'code)
              (erase-buffer))))))
    (unless leaf-tree--buffers
      (remove-hook 'imenu-list-update-hook #'leaf-tree--update-sidebar)
      (remove-hook 'buffer-list-update-hook #'leaf-tree--invalidate-sidebar-location)
      (when (and leaf-tree--started-imenu-list imenu-list-minor-mode)
        (imenu-list-minor-mode -1))
      (dolist (window (leaf-tree--sidebar-windows))
        (when (memq window leaf-tree--opened-windows)
          (quit-window nil window)))
      (setq leaf-tree--started-imenu-list nil
            leaf-tree--opened-windows nil))
    (when (and (not imenu-list--displayed-buffer)
               (leaf-tree--sidebar-windows))
      (let ((source (or (car leaf-tree--buffers)
                        (and restore-index (current-buffer)))))
        (when source
          (with-current-buffer source
            (when (imenu--make-index-alist t)
              (imenu-list-update))))))))

;;;###autoload
(define-minor-mode leaf-tree-mode
  "Show a navigable tree of leaf forms in the Imenu List sidebar."
  :group 'leaf-tree
  :lighter " leaf-tree"
  (if leaf-tree-mode
      (condition-case err
          (leaf-tree--enable)
        ((error quit)
         (setq leaf-tree-mode nil)
         (leaf-tree--disable)
         (signal (car err) (cdr err))))
    (leaf-tree--disable t)))

(provide 'leaf-tree)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; leaf-tree.el ends here
