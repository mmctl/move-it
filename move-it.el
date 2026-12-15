;;; move-it.el --- Text movement commands -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2025-2026 Matthias Meijers

;; Author: Matthias Meijers <kernel@mmeijers.com>
;; Maintainer: Matthias Meijers <kernel@mmeijers.com>
;; Created: 03 August 2025
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))

;; Keywords: convenience, text
;; URL: https://github.com/mmctl/move-it

;; This file is not part of GNU Emacs.

;; This file is free software: you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later
;; version. This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
;; details. You should have received a copy of the GNU General Public License
;; along with this program. If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; This package provides functionality for conveniently moving around text, akin
;; to the `move-text' (https://github.com/emacsfodder/move-text) and
;; `drag-stuff' (https://github.com/rejeep/drag-stuff.el) packages.
;; Mostly implemented just for fun, and does not necessarily provide
;; much novelty compared to the above-mentioned packages (besides perhaps
;; some customization concerning the default behavior).

;;; Code:

;; Customization
(defgroup move-it nil
  "Commands for conveniently moving text around."
  :group 'convenience
  :group 'text
  :prefix "move-it-")

(defcustom move-it-maintain-region-start-column t
  "Whether to keep a region's original column across consecutive vertical moves.
When non-nil, repeated calls to `move-it-up', `move-it-down',
`move-it-region-up' and `move-it-region-down' with a selected region
insert the region in the column it occupied before the first call in the
chain, so it returns to that column even after passing through lines
that are too short to hold it.  When nil, each call uses the column the
region currently sits in."
  :type 'boolean
  :package-version '(move-it . "0.1.0")
  :group 'move-it)

(defcustom move-it-multi-line-region-whole-lines t
  "Whether vertical movement acts on whole lines for a multi-line region.
When non-nil, a region spanning more than one line is moved up and down
as a block of whole lines.  When nil, it is moved as a plain run of
characters.  Left and right always indent a multi-line region as a
block of whole lines."
  :type 'boolean
  :package-version '(move-it . "0.1.0")
  :group 'move-it)


;; Internals
(defvar-local move-it--region-start-column 0
  "Column the region occupied at the start of a chain of vertical moves.
Only consulted when `move-it-maintain-region-start-column' is non-nil.")

(defun move-it--point-at-end-p ()
  "Return non-nil if point sits at the end of the region rather than its start."
  (let ((m (mark t)))
    (and m (< m (point)))))

(defun move-it--reselect (beg end point-at-end)
  "Select BEG to END, putting point at END when POINT-AT-END is non-nil.
Keeps the region active once the current command finishes."
  (goto-char (if point-at-end beg end))
  (set-mark (point))
  (goto-char (if point-at-end end beg))
  (setq deactivate-mark nil))

(defun move-it--region-vertically (start end &optional arg)
  "Move the region between START and END by ARG lines, 1 line down by default.
Move |ARG| lines down, or up when ARG is negative.  Keep the relative
position of point and mark."
  (let ((arg (or arg 1))
        (lnstart (line-number-at-pos start))
        (lnend (line-number-at-pos end)))
    (when (and (< arg 0) (<= lnstart 1))
      (user-error "Start of region on first line of buffer, cannot move up"))
    (when (and (< 0 arg) (<= (1- (line-number-at-pos (point-max))) lnend))
      (user-error "End of region on last line of buffer, cannot move down"))
    (unless (and move-it-maintain-region-start-column
                 (memq last-command '(move-it-region-up move-it-region-down)))
      (setq-local move-it--region-start-column (save-excursion
                                                 (goto-char start)
                                                 (current-column))))
    (let ((point-at-end (move-it--point-at-end-p))
          (content (delete-and-extract-region start end)))
      (forward-line arg)
      (move-to-column move-it--region-start-column)
      (let ((beg (point)))
        (save-excursion (insert content))
        (move-it--reselect beg (+ beg (length content)) point-at-end)))))

(defun move-it--region-horizontally (start end &optional arg)
  "Move the region between START and END by ARG characters, 1 right by default.
Move |ARG| characters right, or left when ARG is negative.  Keep the
relative position of point and mark."
  (let ((arg (or arg 1)))
    (when (and (< arg 0) (= start (point-min)))
      (user-error "Start of region at beginning of buffer, cannot move left"))
    (when (and (< 0 arg) (= end (point-max)))
      (user-error "End of region at end of buffer, cannot move right"))
    (let ((point-at-end (move-it--point-at-end-p))
          (content (delete-and-extract-region start end)))
      (forward-char arg)
      (let ((beg (point)))
        (save-excursion (insert content))
        (move-it--reselect beg (+ beg (length content)) point-at-end)))))

(defun move-it--wholeline-region-vertically (start end &optional arg)
  "Move the lines spanned by START and END by ARG lines, 1 line down by default.
Move |ARG| lines down, or up when ARG is negative.  Keep the relative
position of point and mark within the moved block."
  (let ((arg (or arg 1))
        (down (< 0 arg))
        (lnstart (line-number-at-pos start))
        (lnend (line-number-at-pos end)))
    (when (and (< arg 0) (<= lnstart 1))
      (user-error "Start of region on first line of buffer, cannot move up"))
    (when (and down (<= (1- (line-number-at-pos (point-max))) lnend))
      (user-error "End of region on last line of buffer, cannot move down"))
    (let* ((point-at-end (move-it--point-at-end-p))
           (block-start (save-excursion
                          (goto-char start)
                          (line-beginning-position)))
           (block-end (save-excursion
                        (goto-char end)
                        (end-of-line)
                        (if (eq (char-after) ?\n) (1+ (point)) (point))))
           (start-offset (- start block-start))
           (end-offset (- block-end end))
           (content (delete-and-extract-region block-start block-end)))
      (forward-line arg)
      (let ((beg (point)))
        (save-excursion (insert content))
        (move-it--reselect (+ beg start-offset)
                           (+ beg (length content) (- end-offset))
                           point-at-end)))))

(defun move-it--wholeline-region-horizontally (start end &optional arg)
  "Indent the lines spanned by START and END by ARG columns, 1 by default.
Indent by |ARG| columns, or outdent when ARG is negative.  This is mostly
equivalent to `indent-rigidly', which see, but includes all lines with
content in the region, not only those that start in it."
  (let ((start (save-excursion
                 (goto-char start)
                 (line-beginning-position))))
    (indent-rigidly start end (or arg 1))
    (setq deactivate-mark nil)))

(defun move-it--line-vertically (&optional arg)
  "Move the line at point by ARG lines, 1 line down by default.
Move |ARG| lines down, or up when ARG is negative."
  (let ((arg (or arg 1))
        (ln (line-number-at-pos)))
    (when (and (< arg 0) (<= ln 1))
      (user-error "On first line of buffer, cannot move up"))
    (when (and (< 0 arg) (<= (1- (line-number-at-pos (point-max))) ln))
      (user-error "On last line of buffer, cannot move down"))
    (let ((col (current-column))
          (line (delete-and-extract-region (line-beginning-position)
                                           (save-excursion
                                             (end-of-line)
                                             (if (eq (char-after) ?\n)
                                                 (1+ (point))
                                               (point))))))
      (forward-line arg)
      (save-excursion (insert line))
      (move-to-column col))))

(defun move-it--line-horizontally (&optional arg)
  "Indent the line at point by ARG characters.
Insert ARG spaces at the start of the line, or delete up to |ARG|
characters of indentation when ARG is negative.  Point stays on the
same character of text; at the beginning of the line it stays put."
  (save-excursion
    (unless (bolp)
      (beginning-of-line))
    (if (<= 0 arg)
        (insert-char ?\s arg)
      (delete-region (point) (+ (point) (min (abs arg) (current-indentation)))))))


;; Region-based commands
;;;###autoload
(defun move-it-region-up (start end &optional arg)
  "Move the region between START and END ARG lines up, 1 line by default.
Move |ARG| lines up, or down when ARG is negative.  When
`move-it-multi-line-region-whole-lines' is non-nil, a region spanning
multiple lines moves as a block of whole lines."
  (interactive "r\np")
  (let ((arg (- (or arg 1))))
    (if (or (not move-it-multi-line-region-whole-lines)
            (= (line-number-at-pos start) (line-number-at-pos end)))
        (move-it--region-vertically start end arg)
      (move-it--wholeline-region-vertically start end arg))))

;;;###autoload
(defun move-it-region-down (start end &optional arg)
  "Move the region between START and END ARG lines down, 1 line by default.
Move |ARG| lines down, or up when ARG is negative.  When
`move-it-multi-line-region-whole-lines' is non-nil, a region spanning
multiple lines moves as a block of whole lines."
  (interactive "r\np")
  (let ((arg (or arg 1)))
    (if (or (not move-it-multi-line-region-whole-lines)
            (= (line-number-at-pos start) (line-number-at-pos end)))
        (move-it--region-vertically start end arg)
      (move-it--wholeline-region-vertically start end arg))))

;;;###autoload
(defun move-it-region-left (start end &optional arg)
  "Move the region between START and END ARG characters left, 1 by default.
Move |ARG| characters left, or right when ARG is negative.  A region
spanning multiple lines is outdented by ARG columns as a block of whole
lines instead."
  (interactive "r\np")
  (let ((arg (- (or arg 1))))
    (if (= (line-number-at-pos start) (line-number-at-pos end))
        (move-it--region-horizontally start end arg)
      (move-it--wholeline-region-horizontally start end arg))))

;;;###autoload
(defun move-it-region-right (start end &optional arg)
  "Move the region between START and END ARG characters right, 1 by default.
Move |ARG| characters right, or left when ARG is negative.  A region
spanning multiple lines is indented by ARG columns as a block of whole
lines instead."
  (interactive "r\np")
  (let ((arg (or arg 1)))
    (if (= (line-number-at-pos start) (line-number-at-pos end))
        (move-it--region-horizontally start end arg)
      (move-it--wholeline-region-horizontally start end arg))))

;; Line-based commands
;;;###autoload
(defun move-it-line-up (&optional arg)
  "Move the line at point ARG lines up, 1 line by default.
Move |ARG| lines up, or down when ARG is negative."
  (interactive "p")
  (move-it--line-vertically (- (or arg 1))))

;;;###autoload
(defun move-it-line-down (&optional arg)
  "Move the line at point ARG lines down, 1 line by default.
Move |ARG| lines down, or up when ARG is negative."
  (interactive "p")
  (move-it--line-vertically (or arg 1)))

;;;###autoload
(defun move-it-line-left (&optional arg)
  "Outdent the line at point by ARG characters, 1 character by default.
Outdent by |ARG| characters, or indent when ARG is negative."
  (interactive "p")
  (move-it--line-horizontally (- (or arg 1))))

;;;###autoload
(defun move-it-line-right (&optional arg)
  "Indent the line at point by ARG characters, 1 character by default.
Indent by |ARG| characters, or outdent when ARG is negative."
  (interactive "p")
  (move-it--line-horizontally (or arg 1)))


;; Main commands (region + line combined)
;;;###autoload
(defun move-it-up (&optional arg)
  "Move the active region, or else the line at point, ARG lines up.
Move |ARG| lines up, or down when ARG is negative.  Defaults to 1 line."
  (interactive "p")
  (if (use-region-p)
      (progn
        (setq this-command #'move-it-region-up)
        (move-it-region-up (region-beginning) (region-end) arg))
    (setq this-command #'move-it-line-up)
    (move-it-line-up arg)))

;;;###autoload
(defun move-it-down (&optional arg)
  "Move the active region, or else the line at point, ARG lines down.
Move |ARG| lines down, or up when ARG is negative.  Defaults to 1 line."
  (interactive "p")
  (if (use-region-p)
      (progn
        (setq this-command #'move-it-region-down)
        (move-it-region-down (region-beginning) (region-end) arg))
    (setq this-command #'move-it-line-down)
    (move-it-line-down arg)))

;;;###autoload
(defun move-it-left (&optional arg)
  "Move the active region, or else the line at point, ARG characters left.
A region spanning multiple lines is outdented by ARG columns instead.
Move |ARG| characters left, or right when ARG is negative.  Defaults
to 1 character."
  (interactive "p")
  (if (use-region-p)
      (progn
        (setq this-command #'move-it-region-left)
        (move-it-region-left (region-beginning) (region-end) arg))
    (setq this-command #'move-it-line-left)
    (move-it-line-left arg)))

;;;###autoload
(defun move-it-right (&optional arg)
  "Move the active region, or else the line at point, ARG characters right.
A region spanning multiple lines is indented by ARG columns instead.
Move |ARG| characters right, or left when ARG is negative.  Defaults
to 1 character."
  (interactive "p")
  (if (use-region-p)
      (progn
        (setq this-command #'move-it-region-right)
        (move-it-region-right (region-beginning) (region-end) arg))
    (setq this-command #'move-it-line-right)
    (move-it-line-right arg)))


(provide 'move-it)

;;; move-it.el ends here
