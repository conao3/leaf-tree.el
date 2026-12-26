;;; leaf-tree-tests.el --- Test definitions for leaf-tree  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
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

;; Test definitions for `leaf-tree'.


;;; Code:

(require 'cort)
(require 'leaf-tree)

(defmacro leaf-tree-test--with-source (contents &rest body)
  "Insert CONTENTS into an Elisp buffer and run BODY."
  (declare (indent 1))
  `(save-window-excursion
     (let ((source (generate-new-buffer " *leaf-tree-test*")))
       (unwind-protect
           (progn
             (switch-to-buffer source)
             (emacs-lisp-mode)
             (insert ,contents)
             (goto-char (point-min))
             ,@body)
         (kill-buffer source)))))

(defconst leaf-tree-test--sample
  "(leaf outer\n  :config\n  (leaf inner))\n(leaf last)\n")

(defconst leaf-tree-test--inline-sample
  "(leaf outer :config (leaf inner)) (leaf last)\n")

(defun leaf-tree-test--names (entries)
  "Return the names and nesting of Imenu ENTRIES without positions."
  (mapcar (lambda (entry)
            (if (imenu--subalist-p entry)
                (cons (car entry) (leaf-tree-test--names (cdr entry)))
              (car entry)))
          entries))

(cort-deftest leaf-tree/index
  '((:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (leaf-tree-test--names (leaf-tree--create-index)))
     '(("leaf-tree" ("outer" "inner") "last")))
    (:equal
     (let ((leaf-tree-flat t))
       (leaf-tree-test--with-source leaf-tree-test--sample
         (leaf-tree-test--names (leaf-tree--create-index))))
     '(("leaf-tree (flat)" "outer" "inner" "last")))
    (:equal
     (leaf-tree-test--with-source
         "\"multiline\n(leaf in-string)\n\"\n;; (leaf in-comment)\n(leaf unfinished\n\t(leaf complete)\n"
       (leaf-tree-test--names (leaf-tree--create-index)))
     '(("leaf-tree" "unfinished" "complete")))
    (:equal
     (leaf-tree-test--with-source leaf-tree-test--inline-sample
       (leaf-tree-test--names (leaf-tree--create-index)))
     '(("leaf-tree" ("outer" "inner") "last")))
    (:equal
     (let ((leaf-tree-flat t))
       (leaf-tree-test--with-source leaf-tree-test--inline-sample
         (leaf-tree-test--names (leaf-tree--create-index))))
     '(("leaf-tree (flat)" "outer" "inner" "last")))
    (:equal
     (leaf-tree-test--with-source
         "(list foo\\(leaf escaped \"(leaf string)\") ; (leaf comment)\n(leaf real)\n"
       (leaf-tree-test--names (leaf-tree--create-index)))
     '(("leaf-tree" "real")))
    (:equal
     (leaf-tree-test--with-source ""
       (leaf-tree-test--names (leaf-tree--create-index)))
     '("leaf-tree"))))

(cort-deftest leaf-tree/sidebar
  '((:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((imenu-list-focus-after-activation t)
             (imenu-list-after-jump-hook nil))
         (leaf-tree-mode 1)
         (list (eq major-mode 'imenu-list-major-mode)
               (mapcar #'car imenu-list--line-entries)
               (progn
                 (goto-char (point-min))
                 (leaf-tree--activate-entry)
                 (forward-line)
                 (not (null (invisible-p (point)))))
               (progn
                 (goto-char (point-min))
                 (leaf-tree--activate-entry)
                 (forward-line)
                 (leaf-tree--activate-entry)
                 (looking-at "(leaf outer"))
               (progn
                 (select-window (get-buffer-window imenu-list-buffer-name))
                 (goto-char (point-min))
                 (forward-line 2)
                 (leaf-tree--activate-entry)
                 (looking-at "(leaf inner")))))
     '(t ("leaf-tree" "outer" "inner" "last") t t t))
    (:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((imenu-list-focus-after-activation nil)
             (leaf-tree-click-group-to-hide t))
         (leaf-tree-mode 1)
         (with-selected-window (get-buffer-window imenu-list-buffer-name)
           (goto-char (point-min))
           (forward-line)
           (leaf-tree--activate-entry)
           (forward-line)
           (not (null (invisible-p (point)))))))
     t)
    (:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((imenu-list-focus-after-activation nil))
         (leaf-tree-mode 1)
         (with-selected-window (get-buffer-window imenu-list-buffer-name)
           (goto-char (point-min))
           (forward-line)
           (hs-toggle-hiding))
         ;; Change the position of the folded group and add a sibling.
         (goto-char (point-min))
         (insert "(leaf first)\n")
         (with-selected-window (get-buffer-window imenu-list-buffer-name)
           (imenu-list-refresh)
           (goto-char (point-min))
           (forward-line 3)
           (list (not (null (invisible-p (point))))
                 (progn
                   (forward-line -1)
                   (hs-toggle-hiding)
                   (imenu-list-refresh)
                   (goto-char (point-min))
                   (forward-line 3)
                   (invisible-p (point)))))))
     '(t nil))))

(cort-deftest leaf-tree/switch
  '((:equal
     (leaf-tree-test--with-source "(leaf outer :config (leaf inner))"
       (let ((imenu-list-focus-after-activation nil)
             (first (current-buffer)))
         (leaf-tree-mode 1)
         (with-selected-window (get-buffer-window imenu-list-buffer-name)
           (goto-char (point-min))
           (hs-toggle-hiding))
         (leaf-tree-test--with-source "(leaf second)"
           (leaf-tree-mode 1)
           (switch-to-buffer first)
           (imenu-list-update)
           (with-selected-window (get-buffer-window imenu-list-buffer-name)
             (goto-char (point-min))
             (forward-line)
             (list (eq imenu-list--displayed-buffer first)
                   (mapcar #'car imenu-list--line-entries)
                   (not (null (invisible-p (point)))))))))
     '(t ("leaf-tree" "outer" "inner") t))))

(cort-deftest leaf-tree/lifecycle
  '((:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((function imenu-create-index-function)
             (hooks (default-value 'imenu-list-update-hook))
             (buffer-hooks (default-value 'buffer-list-update-hook))
             (imenu-list-focus-after-activation nil))
         (leaf-tree-mode 1)
         (leaf-tree-mode 1)
         (leaf-tree-mode -1)
         (list (eq imenu-create-index-function function)
               (equal (default-value 'imenu-list-update-hook) hooks)
               (equal (default-value 'buffer-list-update-hook) buffer-hooks)
               (get-buffer-window imenu-list-buffer-name)
               imenu-list-minor-mode
               imenu-list--timer)))
     '(t t t nil nil nil))
    (:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((function imenu-create-index-function)
             (imenu-list-focus-after-activation nil))
         (leaf-tree-mode 1)
         (with-selected-window (get-buffer-window imenu-list-buffer-name)
           (call-interactively (key-binding (kbd "q"))))
         (list leaf-tree-mode
               (eq imenu-create-index-function function)
               (get-buffer-window imenu-list-buffer-name))))
     '(nil t nil))
    (:equal
     (leaf-tree-test--with-source
         (concat "(defun ordinary () nil)\n" leaf-tree-test--sample)
       (let ((imenu-list-focus-after-activation nil))
         (unwind-protect
             (progn
               (imenu-list-minor-mode 1)
               (let ((window (get-buffer-window imenu-list-buffer-name))
                     (timer imenu-list--timer))
                 (leaf-tree-mode 1)
                 (with-selected-window window
                   (call-interactively (key-binding (kbd "q"))))
                 (list imenu-list-minor-mode
                       (eq window (get-buffer-window imenu-list-buffer-name))
                       (eq timer imenu-list--timer)
                       (mapcar #'car imenu-list--line-entries))))
           (imenu-list-minor-mode -1))))
     '(t t t ("ordinary")))
    (:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((imenu-list-focus-after-activation nil)
             (first (current-buffer)))
         (leaf-tree-mode 1)
         (leaf-tree-test--with-source "(leaf second)"
           (leaf-tree-mode 1)
           (with-current-buffer first
             (fundamental-mode))
           (list imenu-list-minor-mode
                 (window-live-p (get-buffer-window imenu-list-buffer-name))
                 (mapcar #'car imenu-list--line-entries)))))
     '(t t ("leaf-tree" "second")))))

(cort-deftest leaf-tree/index-edge-cases
  '((:equal
     (leaf-tree-test--with-source
         ")\n(leaf . ignored)\n(leaf parent (pair . (leaf child.name)))\n(leaf final)\n"
       (leaf-tree-test--names (leaf-tree--create-index)))
     '(("leaf-tree" ("parent" "child.name") "final")))
    (:equal
     (leaf-tree-test--with-source
         "(leaf parent :config (leaf incomplete\n(leaf nested.name)\n"
       (leaf-tree-test--names (leaf-tree--create-index)))
     '(("leaf-tree" "parent" "incomplete" "nested.name")))
    (:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (re-search-forward "\\(outer\\)")
       (let ((position (point))
             (match (match-data)))
         (leaf-tree--create-index)
         (list (= position (point)) (equal match (match-data)))))
     '(t t))
    (:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((leaf-tree-regexp ""))
         (leaf-tree-test--names (leaf-tree--create-index))))
     '("leaf-tree"))))

(cort-deftest leaf-tree/find
  '((:equal
     (leaf-tree-test--with-source "(leaf outer (leaf duplicate)) (leaf duplicate)"
       (let ((leaf-tree-flat t)
             (imenu-list-after-jump-hook nil)
             labels)
         (cl-letf (((symbol-function 'completing-read)
                    (lambda (_prompt candidates &rest _)
                      (setq labels (mapcar #'car candidates))
                      (nth 1 labels))))
           (leaf-tree-find))
         (list labels (looking-at "(leaf duplicate))"))))
     '(("outer (line 1, column 1)"
        "outer / duplicate (line 1, column 13)"
        "duplicate (line 1, column 31)") t))
    (:equal
     (leaf-tree-test--with-source (concat "hidden\n" leaf-tree-test--sample)
       (forward-line 1)
       (narrow-to-region (point) (point-max))
       (goto-char (point-max))
       (let ((entries (cdar (leaf-tree--create-index))))
         (list (mapcar #'car (leaf-tree--completion-entries entries))
               (= (point) (point-max)))))
     '(("outer (line 1, column 1)"
        "outer / inner (line 3, column 3)"
        "last (line 4, column 1)") t))
    (:equal
     (leaf-tree-test--with-source ";; nothing to index"
       (condition-case err
           (leaf-tree-find)
         (user-error (cadr err))))
     "No leaf declarations in the source buffer")))

(cort-deftest leaf-tree/activation-unit
  '((:equal
     (leaf-tree-test--with-source ";; empty"
       (let ((source (current-buffer))
             (root (car (leaf-tree--create-index)))
             actions)
         (with-temp-buffer
           (let ((imenu-list--displayed-buffer source)
                 (imenu-list--line-entries (list root)))
             (cl-letf (((symbol-function 'imenu-list-goto-entry)
                        (lambda () (push 'jump actions)))
                       ((symbol-function 'hs-toggle-hiding)
                        (lambda (&rest _) (push 'fold actions))))
               (leaf-tree--activate-entry))))
         actions))
     nil)
    (:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((source (current-buffer))
             (root (car (leaf-tree--create-index)))
             (action nil))
         (setq-local leaf-tree-click-group-to-hide t)
         (with-temp-buffer
           (let ((imenu-list--displayed-buffer source)
                 (imenu-list--line-entries (list (cadr root))))
             (cl-letf (((symbol-function 'hs-toggle-hiding)
                        (lambda (&rest _) (setq action 'fold))))
               (leaf-tree--activate-entry))))
         action))
     'fold)))

(cort-deftest leaf-tree/sidebar-entry
  '((:equal
     ;; Emacs 25 accepts only the position argument of `line-number-at-pos'.
     (let ((line-number (symbol-function 'line-number-at-pos))
           (imenu-list--line-entries '(("one") ("two") ("three"))))
       (with-temp-buffer
         (insert "one\ntwo\nthree\n")
         (goto-char (point-min))
         (forward-line)
         (narrow-to-region (point) (point-max))
         (cl-letf (((symbol-function 'line-number-at-pos)
                    (lambda (&optional position)
                      (funcall line-number position))))
           (list (leaf-tree--sidebar-entry)
                 (leaf-tree--sidebar-entry (1- (point-max)))
                 (= (point-min) (point))))))
     '(("two") ("three") t))))

(cort-deftest leaf-tree/setup-rollback
  '((:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((imenu-list-buffer-name " *leaf-tree-rollback-test-sidebar*")
             (imenu-list-minor-mode nil)
             (index-function imenu-create-index-function)
             (update-hooks (default-value 'imenu-list-update-hook))
             (location-hooks (default-value 'buffer-list-update-hook))
             error-message)
         (cl-letf (((symbol-function 'imenu-list-minor-mode)
                    (lambda (&optional _) (error "Setup interrupted"))))
           (condition-case err
               (leaf-tree-mode 1)
             (error (setq error-message (cadr err)))))
         (list error-message
               (eq imenu-create-index-function index-function)
               (equal (default-value 'imenu-list-update-hook) update-hooks)
               (equal (default-value 'buffer-list-update-hook) location-hooks)
               (memq (current-buffer) leaf-tree--buffers)
               (memq #'leaf-tree--invalidate-index after-change-functions)
               leaf-tree-mode)))
     '("Setup interrupted" t t t nil nil nil))))

(cort-deftest leaf-tree/ordinary-cache
  '((:equal
     (leaf-tree-test--with-source "(defun old ())\n(leaf one)\n"
       (let ((imenu-list-focus-after-activation nil)
             (imenu-auto-rescan nil)
             (ordinary-function imenu-create-index-function))
         (imenu--make-index-alist t)
         (let ((cache imenu--index-alist))
           (leaf-tree-mode 1)
           (leaf-tree-mode -1)
           (let ((preserved (eq cache imenu--index-alist)))
             (leaf-tree-mode 1)
             (goto-char (point-max))
             (insert "(defun new ())\n")
             (when (fboundp 'imenu-flush-cache)
               (imenu-flush-cache))
             (leaf-tree-mode -1)
             (list preserved
                   (eq ordinary-function imenu-create-index-function)
                   (local-variable-p 'imenu--index-alist)
                   (null imenu--index-alist)
                   (car (assoc "new" (imenu--make-index-alist t))))))))
     '(t t t t "new"))))

(cort-deftest leaf-tree/rescan-unit
  '((:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((imenu-list-buffer-name " *leaf-tree-rescan-test-sidebar*")
             (imenu-list-minor-mode nil)
             (ordinary-function imenu-create-index-function))
         ;; Keep the unit test independent of sidebar windows and timers.
         (cl-letf (((symbol-function 'imenu-list-minor-mode) #'ignore))
           (leaf-tree-mode 1)
           (imenu--make-index-alist t)
           (goto-char (point-max))
           (insert "(leaf later)\n")
           (let* ((invalidated (null imenu--index-alist))
                  (root (assoc "leaf-tree" (imenu--make-index-alist t)))
                  (names (leaf-tree-test--names (list root))))
             (leaf-tree-mode -1)
             (list invalidated names
                   (eq imenu-create-index-function ordinary-function)
                   (memq #'leaf-tree--invalidate-index after-change-functions))))))
     '(t (("leaf-tree" ("outer" "inner") "last" "later")) t nil))))

(cort-deftest leaf-tree/rescan
  '((:equal
     (leaf-tree-test--with-source leaf-tree-test--sample
       (let ((imenu-list-focus-after-activation nil))
         (leaf-tree-mode 1)
         (imenu--make-index-alist t)
         (goto-char (point-max))
         (insert "(leaf another.name)\n")
         (let ((invalidated (null imenu--index-alist)))
           (with-selected-window (get-buffer-window imenu-list-buffer-name)
             (imenu-list-refresh)
             (list invalidated (mapcar #'car imenu-list--line-entries))))))
     '(t ("leaf-tree" "outer" "inner" "last" "another.name")))))

(cort-deftest leaf-tree/quit-to-other-source
  '((:equal
     (leaf-tree-test--with-source "(leaf first)"
       (let ((imenu-list-focus-after-activation nil)
             (first (current-buffer)))
         (leaf-tree-mode 1)
         (leaf-tree-test--with-source "(leaf second)"
           (leaf-tree-mode 1)
           (let ((second (current-buffer)))
             (with-selected-window (get-buffer-window imenu-list-buffer-name)
               (leaf-tree--quit-sidebar)
               (list (eq imenu-list--displayed-buffer first)
                     (buffer-local-value 'leaf-tree-mode first)
                     (buffer-local-value 'leaf-tree-mode second)
                     (mapcar #'car imenu-list--line-entries)))))))
     '(t t nil ("leaf-tree" "first")))))

;;; leaf-tree-tests.el ends here
