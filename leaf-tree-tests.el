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

;;; leaf-tree-tests.el ends here
