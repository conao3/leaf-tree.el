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
(require 'imenu)
(require 'imenu-list)

(defgroup leaf-tree nil
  "Interactive folding Elisp code using :tag leaf keyword."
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
  "Match a leaf form and capture its operator and name in groups 1 and 2."
  :group 'leaf-tree
  :type 'regexp)

(defvar-local leaf-tree--imenu-settings nil
  "Imenu bindings to restore when `leaf-tree-mode' ends.")

(defvar leaf-tree--buffers nil
  "Buffers using `leaf-tree-mode'.")

(defvar leaf-tree--started-imenu-list nil
  "Whether leaf-tree started `imenu-list-minor-mode'.")

(defvar leaf-tree--opened-windows nil
  "Sidebar windows opened while enabling leaf-tree.")

(defun leaf-tree--scan (limit)
  "Collect leaf entries before LIMIT, starting at point."
  (let (entries)
    (while (re-search-forward leaf-tree-regexp limit t)
      (let* ((start (match-beginning 0))
             (name (match-string-no-properties 2))
             (open (save-excursion
                     (goto-char start)
                     (skip-chars-forward " \t")
                     (point))))
        ;; After a real opening parenthesis, OPEN is the innermost list.
        (when (eq open (nth 1 (save-excursion (syntax-ppss (1+ open)))))
          (let* ((marker (copy-marker open))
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
                  entries)))))
    (nreverse entries)))

(defun leaf-tree--create-index ()
  "Return an Imenu index of the current buffer's leaf forms."
  (save-excursion
    (goto-char (point-min))
    (let ((entries (leaf-tree--scan (point-max)))
          (title (if leaf-tree-flat "leaf-tree (flat)" "leaf-tree")))
      (list (if entries
                (cons title entries)
              (cons title (copy-marker (point-min))))))))

(defun leaf-tree--sidebar-entry ()
  "Return the Imenu entry on the current sidebar line."
  (nth (1- (line-number-at-pos)) imenu-list--line-entries))

(defun leaf-tree--activate-entry ()
  "Jump to the leaf at point, or toggle a group."
  (interactive)
  (let* ((entry (leaf-tree--sidebar-entry))
         (group (imenu--subalist-p entry))
         (position (and group (get-text-property 0 'leaf-tree-position (car entry)))))
    (cond
     ((and group (or leaf-tree-click-group-to-hide (not position)))
      (hs-toggle-hiding))
     (position
      (pop-to-buffer imenu-list--displayed-buffer)
      (imenu (cons (car entry) position))
      (run-hooks 'imenu-list-after-jump-hook))
     (entry (imenu-list-goto-entry)))))

(defun leaf-tree--display-entry ()
  "Activate the entry at point and keep focus on the sidebar."
  (interactive)
  (save-selected-window
    (leaf-tree--activate-entry)))

(defun leaf-tree--click-entry (event)
  "Activate the sidebar entry clicked in mouse EVENT."
  (let* ((position (event-end event))
         (window (posn-window position))
         (point (posn-point position)))
    (when (and (windowp window) (integer-or-marker-p point))
      (with-selected-window window
        (goto-char point)
        (leaf-tree--activate-entry)))))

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
            (define-key map (kbd "q") #'leaf-tree--quit-sidebar)
            map))

(defun leaf-tree--update-sidebar ()
  "Install leaf group actions on buttons in the current sidebar."
  (let ((active (and (buffer-live-p imenu-list--displayed-buffer)
                     (buffer-local-value 'leaf-tree-mode imenu-list--displayed-buffer))))
    (with-current-buffer (imenu-list-get-buffer-create)
      (leaf-tree--sidebar-mode (if active 1 -1))
      (when active
        (save-excursion
          (goto-char (point-min))
          (dolist (entry imenu-list--line-entries)
            (when (imenu--subalist-p entry)
              (let ((button (next-button (point) t)))
                (when button
                  (button-put button 'action #'leaf-tree--click-entry)
                  (button-put button 'help-echo
                              (if (and (not leaf-tree-click-group-to-hide)
                                       (get-text-property 0 'leaf-tree-position (car entry)))
                                  (format "Go to: %s" (car entry))
                                (format "Toggle: %s" (car entry)))))))
            (forward-line)))))))

(defun leaf-tree--sidebar-windows ()
  "Return windows displaying the Imenu List sidebar."
  (let ((buffer (get-buffer imenu-list-buffer-name)))
    (when buffer
      (get-buffer-window-list buffer nil t))))

(defun leaf-tree--enable ()
  "Install the leaf index and show the sidebar."
  (unless leaf-tree--imenu-settings
    (setq leaf-tree--imenu-settings
          (mapcar (lambda (symbol)
                    (list symbol (local-variable-p symbol) (symbol-value symbol)))
                  '(imenu-create-index-function imenu--index-alist)))
    (setq-local imenu-create-index-function #'leaf-tree--create-index)
    (setq-local imenu--index-alist nil)
    (add-hook 'change-major-mode-hook #'leaf-tree--disable nil t)
    (add-hook 'kill-buffer-hook #'leaf-tree--disable nil t)
    (cl-pushnew (current-buffer) leaf-tree--buffers)
    (add-hook 'imenu-list-update-hook #'leaf-tree--update-sidebar)
    (let ((windows (leaf-tree--sidebar-windows)))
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
          (cl-pushnew window leaf-tree--opened-windows))))))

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
          leaf-tree--buffers (delq (current-buffer) leaf-tree--buffers))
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
              (erase-buffer))))))
    (unless leaf-tree--buffers
      (remove-hook 'imenu-list-update-hook #'leaf-tree--update-sidebar)
      (when (and leaf-tree--started-imenu-list imenu-list-minor-mode)
        (imenu-list-minor-mode -1))
      (dolist (window (leaf-tree--sidebar-windows))
        (when (memq window leaf-tree--opened-windows)
          (quit-window nil window)))
      (setq leaf-tree--started-imenu-list nil
            leaf-tree--opened-windows nil))
    (when (and (not imenu-list--displayed-buffer)
               (leaf-tree--sidebar-windows))
      (let ((source (or (and restore-index (current-buffer))
                        (car leaf-tree--buffers))))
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
      (leaf-tree--enable)
    (leaf-tree--disable t)))

(provide 'leaf-tree)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; leaf-tree.el ends here
