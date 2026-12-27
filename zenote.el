;;; zenote.el --- A minimalist note based on org  -*- lexical-binding: t -*-

;;; Copyright (C) 2023 GZJ

;; Author: GZJ <gzj00@outlook.com>
;; URL: https://github.com/GZJ/zenote
;; Keywords: note
;; Version: 1.0.1
;; Package-Requires: ((emacs "30.2"))

;; This program is free software; you can redistribute it and/or modify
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

;; zenote is a minimalist note based on org.

;;; Code:
;;;; ------------------ require ------------------------------
(require 'org)
(require 'cl-lib)

;;;; ------------------ customize ------------------------------
(defgroup zenote nil
  "zenote group"
  :group 'note)

(defcustom zenote-path ""
  "zenote path"
  :type 'string
  :group 'zenote)

(defcustom zenote-window-width 400
  "Width of the note tree."
  :type 'integer
  :group 'zenote)

;;;; ------------------ variables ------------------------------
(defvar-local zenote-visual-active nil "Whether visual line mode is active.")
(defvar-local zenote-visual-anchor nil "The anchor line number for visual selection.")
(defvar-local zenote-visual-overlays nil "Overlays for visual selection highlighting.")

(defface zenote-visual-selection-face
  '((t :background "#3a3a5a" :extend t))
  "Face for visual line selection in zenote tree."
  :group 'zenote)

;;;; ------------------  mode ------------------------------
;;;; mode keymap
(defvar zenote-tree-mode-map nil "Keymap for `zenote-tree-mode'")
(progn
  (setq zenote-tree-mode-map (make-sparse-keymap))
  (define-key zenote-tree-mode-map (kbd "<return>") 'zenote-item-open)
  (define-key zenote-tree-mode-map (kbd "j") 'zenote-item-next)
  (define-key zenote-tree-mode-map (kbd "k") 'zenote-item-prev)
  (define-key zenote-tree-mode-map (kbd "d") 'zenote-item-delete-confirm)
  (define-key zenote-tree-mode-map (kbd "D") 'zenote-item-delete)
  (define-key zenote-tree-mode-map (kbd "r") 'zenote-item-rename)
  (define-key zenote-tree-mode-map (kbd "i") 'zenote-item-insert-next)
  (define-key zenote-tree-mode-map (kbd "I") 'zenote-item-insert-prev)
  (define-key zenote-tree-mode-map (kbd "J") 'zenote-item-move-down)
  (define-key zenote-tree-mode-map (kbd "K") 'zenote-item-move-up)
  (define-key zenote-tree-mode-map (kbd "G") 'zenote-tree-update)
  (define-key zenote-tree-mode-map (kbd "V") 'zenote-visual-enter)
  (define-key zenote-tree-mode-map (kbd "y") 'zenote-yank-files)
  (define-key zenote-tree-mode-map (kbd "<escape>") 'zenote-visual-exit)
  )

;;;###autoload
(define-derived-mode zenote-mode org-mode
  "zenote"
  )

;;;###autoload
(define-derived-mode zenote-tree-mode org-mode
  "zenote-tree"
  (use-local-map zenote-tree-mode-map)
  )

;;;; ------------------ function ------------------------------
;;;###autoload
(defun zenote-tree-open (path)
  (interactive "DNotes directory: ")
  (let ((root (file-name-as-directory (file-truename (expand-file-name path)))))
    (unless (file-directory-p root) (user-error "Invalid directory"))
    (let ((tree (generate-new-buffer "zenote-tree")))
      (with-current-buffer tree
        (zenote-tree-mode)
        (setq-local zenote-path root default-directory root)
        (read-only-mode 1)
        (zenote-tree-update))
      (let ((window (display-buffer-in-side-window tree '((side . left)))))
        (set-window-parameter window 'no-delete-other-windows t)
        (set-window-parameter window 'window-width zenote-window-width)
        (set-window-dedicated-p window t))
      tree)))

(defun zenote-tree-insert (path)
  (dolist (file (directory-files path t "\\.org\\'"))
    (when (and (file-regular-p file) (not (file-symlink-p file))
               (not (string-match-p "[\r\n]" file))
               (not (equal (file-name-nondirectory file) ".org")))
      (insert (file-name-base file) "\n"))))

(defun zenote-tree-update ()
  (interactive)
  (unless (local-variable-p 'zenote-path) (user-error "No note tree"))
  (when zenote-visual-active (zenote-visual-exit))
  (let ((inhibit-read-only t))
    (erase-buffer)
    (zenote-tree-insert zenote-path)
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun zenote--visit (file)
  (let ((window (window-right (selected-window))))
    (if window (progn (select-window window) (find-file file))
      (find-file-other-window file)))
  (unless (derived-mode-p 'zenote-mode) (zenote-mode)))

(defun zenote-item-open ()
  (interactive)
  (let ((file (zenote-item-read-to-org-path)))
    (unless (file-regular-p file) (user-error "Note missing, refresh with G"))
    (zenote--visit file)))

(defun zenote--new (before)
  (let* ((name (read-string "Note name: "))
         (file (zenote-item-to-org-path name))
         (inhibit-read-only t))
    (when (or (file-exists-p file) (find-buffer-visiting file))
      (user-error "Note already exists"))
    (write-region "" nil file nil 'silent nil 'excl)
    (beginning-of-line)
    (unless before (forward-line 1))
    (insert name "\n")
    (forward-line -1)
    (zenote--visit file)))

(defun zenote-item-insert-prev () (interactive) (zenote--new t))
(defun zenote-item-insert-next () (interactive) (zenote--new nil))

(defun zenote-item-rename ()
  (interactive)
  (let* ((old (zenote-item-read-to-org-path))
         (name (read-string "New note name: "))
         (new (zenote-item-to-org-path name))
         (buf (find-buffer-visiting old))
         (inhibit-read-only t))
    (when (or (find-buffer-visiting new) (file-exists-p new))
      (user-error "Target exists"))
    (if buf
        (with-current-buffer buf (rename-visited-file new))
      (rename-file old new))
    (delete-region (line-beginning-position) (line-end-position))
    (insert name)))

(defun zenote-item-move-up()
  (interactive)
  (let ((inhibit-read-only t))
    (zenote-move-current-line-up)
    )
  )

(defun zenote-item-move-down()
  (interactive)
  (let ((inhibit-read-only t))
    (zenote-move-current-line-down)
    )
  )

(defun zenote-move-current-line-up ()
  (interactive)
  (let ((col (current-column)))
    (when (or (eobp) (= (line-beginning-position) (point-min)))
      (user-error "No previous note"))
    (transpose-lines 1)
    (forward-line -2)
    (move-to-column col)
    )
  )

(defun zenote-move-current-line-down ()
  (interactive)
  (let ((col (current-column)))
    (when (= (line-beginning-position 2) (point-max))
      (user-error "No next note"))
    (forward-line 1)
    (transpose-lines 1)
    (forward-line -1)
    (move-to-column col)
    )
  )

(defun zenote-item-read()
  (buffer-substring-no-properties (line-beginning-position) (line-end-position))
  )

(defun zenote-item-read-to-org-path()
  (zenote-item-to-org-path (zenote-item-read))
  )

(defun zenote-item-to-org-path (item)
  (unless (and (local-variable-p 'zenote-path)
               (not (string-blank-p item))
               (not (string-match-p "[/\\\\:\r\n]" item))
               (not (string-prefix-p "~" item)))
    (user-error "Select a valid note name"))
  (let ((file (expand-file-name (concat item ".org") zenote-path)))
    (when (file-symlink-p file) (user-error "Refusing linked note"))
    file))

(defun zenote-item-delete ()
  (interactive)
  (let* ((note (zenote-item-read-to-org-path))
         (buf (find-buffer-visiting note))
         (inhibit-read-only t)
         (delete-by-moving-to-trash t))
    (when (and buf (buffer-modified-p buf)) (user-error "Save edits first"))
    (unless (file-regular-p note) (user-error "Missing note"))
    (delete-file note t)
    (when buf (kill-buffer buf))
    (delete-region (line-beginning-position) (line-beginning-position 2))
    (message "Deleted %s" note)))

(defun zenote-item-delete-confirm()
  (interactive)
  (if (y-or-n-p "Are you sure you want to delete the note?")
      (zenote-item-delete)
    (message "Deletion canceled"))
  )

(defun zenote-item-next()
  (interactive)
  (forward-line 1)
  (when zenote-visual-active
    (zenote-visual-update))
  )

(defun zenote-item-prev()
  (interactive)
  (forward-line -1)
  (when zenote-visual-active
    (zenote-visual-update))
  )

;;;; ------------------ visual line mode ------------------------------
(defun zenote-visual-enter ()
  "Toggle visual line selection mode."
  (interactive)
  (if zenote-visual-active
      (zenote-visual-exit)
    (setq zenote-visual-active t)
    (setq zenote-visual-anchor (line-number-at-pos))
    (zenote-visual-update)
    (message "-- VISUAL LINE --")))

(defun zenote-visual-exit ()
  "Exit visual line selection mode."
  (interactive)
  (setq zenote-visual-active nil)
  (setq zenote-visual-anchor nil)
  (zenote-visual-clear-overlays)
  (message ""))

(defun zenote-visual-clear-overlays ()
  "Clear all visual selection overlays."
  (mapc #'delete-overlay zenote-visual-overlays)
  (setq zenote-visual-overlays nil))

(defun zenote-visual-update ()
  "Move one contiguous overlay for the whole visual selection."
  (when zenote-visual-active
    (let* ((current (line-number-at-pos))
           (start (min zenote-visual-anchor current))
           (end (max zenote-visual-anchor current)))
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- start))
        (let ((beg (point)))
          (forward-line (1+ (- end start)))
          (unless zenote-visual-overlays
            (setq zenote-visual-overlays (list (make-overlay beg (point))))
            (overlay-put (car zenote-visual-overlays) 'face 'zenote-visual-selection-face))
          (move-overlay (car zenote-visual-overlays) beg (point)))))))

(defun zenote-visual-get-selected-items ()
  "Get list of items in the visual selection, or current item if no selection."
  (let (items)
    (if zenote-visual-active
        (let* ((current (line-number-at-pos))
               (start (min zenote-visual-anchor current))
               (end (max zenote-visual-anchor current)))
          (save-excursion
            (goto-char (point-min))
            (forward-line (1- start))
            (dotimes (_ (1+ (- end start)))
              (let ((item (zenote-item-read)))
                (when (and item (not (string-empty-p item)))
                  (push item items)))
              (forward-line 1))))
      (let ((item (zenote-item-read)))
        (when (and item (not (string-empty-p item)))
          (push item items))))
    (nreverse items)))

(defun zenote-yank-files ()
  "Copy current edits when available, otherwise read from disk."
  (interactive)
  (let ((files (mapcar #'zenote-item-to-org-path (zenote-visual-get-selected-items)))
        (count 0))
    ;; Append directly to one buffer instead of retaining all note strings
    ;; alongside their concatenation.  Track the count separately for empty notes.
    (with-temp-buffer
      (let ((output (current-buffer)))
        (dolist (file files)
          (let ((buf (find-buffer-visiting file)))
            (when (or buf (file-regular-p file))
              (when (> count 0) (insert "\n"))
              (if buf
                  (with-current-buffer buf
                    (save-restriction
                      (widen)
                      (with-current-buffer output
                        (insert-buffer-substring-no-properties buf))))
                (insert-file-contents file)
                (goto-char (point-max)))
              (cl-incf count)))))
      (when (zerop count) (user-error "No notes to copy"))
      (kill-new (buffer-substring-no-properties (point-min) (point-max))))
    (when zenote-visual-active (zenote-visual-exit))
    (message "Copied %d note(s)" count)))

(provide 'zenote)
;;; zenote.el ends here
