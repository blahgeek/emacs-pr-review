;;; pr-review-html.el --- HTML rendering for PR bodies and comments  -*- lexical-binding: t; -*-

;; Copyright (C) 2021  Yikai Zhao

;; Author: Yikai Zhao <yikai@z1k.dev>
;; Keywords: tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Render forge HTML locally with SHR, including deferred disclosure bodies.

;;; Code:

(require 'pr-review-common)
(require 'button)
(require 'subr-x)
(require 'shr)
(require 'url-queue)

(defvar-local pr-review--char-pixel-width 0)

(defvar pr-review--html-extra-face nil
  "Additional face to carry into deferred disclosure bodies.")

(defconst pr-review--html-renderers
  '((div . pr-review--shr-tag-div)
    (details . pr-review--shr-tag-details)
    (table . pr-review--shr-tag-table)
    (pre . pr-review--shr-tag-pre)))

(defvar pr-review--summary-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map button-map)
    (define-key map (kbd "TAB") #'push-button)
    map))

(defun pr-review--dom-string (dom)
  "Return string of DOM."
  (mapconcat (lambda (sub)
               (if (stringp sub)
                   sub
                 (pr-review--dom-string sub)))
             (dom-children dom) ""))

(defun pr-review--shr-tag-div (dom)
  "Rendering div tag as DOM in shr, with special handle for suggested-changes."
  (if (not (string-match-p ".*suggested-changes.*" (or (dom-attr dom 'class) "")))
      (shr-tag-div dom)
    (let ((tbody (dom-by-tag dom 'tbody)))
      (let ((shr-current-font 'pr-review-info-state-face))
        (shr-insert "* Suggested change:")
        (insert "\n"))
      (dolist (tr (dom-non-text-children tbody))
        (dolist (td (dom-non-text-children tr))
          (let ((classes (split-string (or (dom-attr td 'class) ""))))
            (cond
             ((member "blob-num" classes) t)
             ((member "blob-code-deletion" classes)
              (let ((shr-current-font 'diff-indicator-removed))
                (shr-insert "-"))
              (insert (propertize (concat (pr-review--dom-string td)
                                          "\n")
                                  'face 'diff-removed)))
             ((member "blob-code-addition" classes)
              (let ((shr-current-font 'diff-indicator-added))
                (shr-insert "+"))
              (insert (propertize (concat (pr-review--dom-string td)
                                          "\n")
                                  'face 'diff-added)))
             (t
              (shr-generic td)))))))))

(defun pr-review--fold-details (start end tag hide)
  "Hide or reveal only the text belonging to disclosure TAG."
  ;; SHR removes overlays when replacing an asynchronous image, but
  ;; preserves text properties.  Leave nested folds and other tags alone.
  (while (< start end)
    (let ((next (next-single-property-change start 'invisible nil end)))
      (when (eq (get-text-property start 'invisible) (unless hide tag))
        (put-text-property start next 'invisible (when hide tag)))
      (setq start next))))

(defun pr-review--shr-tag-details (dom)
  "Render only the summary until first activation, then fold in place."
  (shr-ensure-newline)
  (let* ((summary (dom-child-by-tag dom 'summary))
         (body (or (dom-attr dom :deferred-body)
                   `(div nil ,@(remq summary (dom-children dom)))))
         (indent shr-indentation)
         (face pr-review--html-extra-face)
         (start (point))
         (tag (make-symbol "pr-review-details"))
         end)
    (insert-text-button
     (concat "▶ " (if summary
                     (string-trim (replace-regexp-in-string
                                   "[[:space:]]+" " " (pr-review--dom-string summary)))
                   "Details"))
     'keymap pr-review--summary-map
     'help-echo "Toggle details (RET, TAB or click)"
     'action
     (lambda (button)
       (let ((inhibit-read-only t)
             (beg (button-start button))
             (from (button-end button)))
         (save-excursion
           (if end
               (let ((was-hidden (eq (get-text-property from 'invisible) tag)))
                 (pr-review--fold-details from end tag (not was-hidden))
                 (put-text-property beg (1+ beg) 'display (if was-hidden "▼" "▶")))
             (let ((section (get-text-property beg 'magit-section)))
               (goto-char from)
               (insert "\n")
               (pr-review--insert-dom body indent face)
               (when (and (> (point) (1+ from)) (bolp)) (delete-char -1))
               (when section (put-text-property from (point) 'magit-section section))
               ;; A nested disclosure can expand at the very end.
               (setq end (copy-marker (point) t))
               (put-text-property beg (1+ beg) 'display "▼")))))))
    (insert "\n")
    (when (dom-attr dom 'open) (button-activate (button-at start)))))

(defun pr-review--columns ()
  (max 10 (- (window-body-width) 3 (/ shr-indentation (frame-char-width)))))

(defun pr-review--shr-tag-pre (dom)
  "Wrap long commands visually without changing copied text or diff display."
  (shr-ensure-newline)
  (let ((start (point)) (width (pr-review--columns)))
    (shr-tag-pre dom)
    (save-restriction
      (narrow-to-region start (point))
      (goto-char start)
      (while (not (eobp))
        (move-to-column width)
        (while (not (eolp))
          (let ((column (current-column)))
            (put-text-property (point) (1+ (point)) 'display
                               (string ?\n (char-after)))
            (move-to-column (+ width column))))
        (forward-line)))))

(defun pr-review--preview (marker url width data)
  "Replace just the linked label's display, even after an asynchronous fetch."
  (when (and data (marker-buffer marker))
    (with-current-buffer (marker-buffer marker)
      (save-restriction
        (widen)
        ;; A refresh may have deleted the original row while loading.
        (when (eq url (get-text-property marker 'image-url))
          (when-let* ((image (ignore-errors
                               (create-image (car data) nil t :scale 1
                                             :max-width width :ascent 'center))))
            (with-silent-modifications
              (let ((end (next-single-property-change marker 'image-url nil (point-max))))
                ;; SHR's link underline would cross the middle of the image.
                (add-face-text-property marker end '(:underline nil))
                (put-text-property marker end 'display image)))))))))

(defun pr-review--image-cell (link columns)
  (let* ((image (dom-child-by-tag link 'img))
         (url (dom-attr image 'src))
         (alt (or (dom-attr image 'alt) ""))
         (start (point-marker))
         (width (* columns (frame-char-width))))
    (insert (truncate-string-to-width (if (string-blank-p alt) "Screenshot" alt)
                                      columns nil nil "…"))
    (shr-urlify start (dom-attr link 'href) alt)
    (put-text-property start (point) 'image-url url)
    ;; pr-review may prepend indentation after rendering the document.
    (set-marker-insertion-type start t)
    (when (and (display-images-p) (not shr-inhibit-images)
               (not (member (dom-attr image 'width) '("0" "1")))
               (not (member (dom-attr image 'height) '("0" "1")))
               (string-prefix-p "https://" url)
               (not (if (fboundp 'shr-image-blocked-p)
                        (shr-image-blocked-p url)
                      ;; Emacs 27 only has the blocklist.
                      (and shr-blocked-images (string-match-p shr-blocked-images url)))))
      (if (and (not shr-ignore-cache) (url-is-cached url))
          (pr-review--preview start url width (shr-get-image-data url))
        (url-queue-retrieve
         url (lambda (status)
               (unwind-protect
                   (unless (plist-get status :error)
                     (goto-char (point-min))
                     (when (re-search-forward "\r?\n\r?\n" nil t)
                       (pr-review--preview start url width (shr-parse-image-data))))
                 (kill-buffer (current-buffer))))
         nil t t)))))

(defun pr-review--comparison-cell-p (cell)
  ;; Never drop captions, extra images, or mixed markup to force a layout.
  (and (memq (dom-tag cell) '(td th))
       (not (or (dom-attr cell 'colspan) (dom-attr cell 'rowspan)))
       (or (not (dom-by-tag cell 'img))
           (when-let* ((link (dom-child-by-tag cell 'a))
                       (image (dom-child-by-tag link 'img)))
             (and (dom-attr link 'href) (dom-attr image 'src)
                  (equal (dom-non-text-children cell) (list link))
                  (equal (dom-non-text-children link) (list image))
                  (string-blank-p (pr-review--dom-string cell)))))))

(defun pr-review--cell-lines (cell width)
  "Return wrapped text lines or a single linked image for CELL."
  (if (dom-by-tag cell 'img)
      (list (dom-child-by-tag cell 'a))
    (with-temp-buffer
      (let ((fill-column width) (shr-use-fonts nil))
        (shr-generic cell)
        (fill-region (point-min) (point-max))
        ;; This row is already laid out; do not let SHR fill it again.
        (remove-text-properties (point-min) (point-max) '(shr-indentation nil))
        (when (or (eq (dom-tag cell) 'th) (dom-by-tag cell 'strong))
          (add-face-text-property (point-min) (point-max) 'bold))
        (split-string (buffer-string) "\n")))))

(defun pr-review--cell-line (line width)
  (cond ((stringp line) (insert line))
        (line (pr-review--image-cell line width))))

(defface pr-review-table-border
  '((t :inherit shadow))
  "Rules between cells in pull request tables."
  :group 'pr-review)

(defun pr-review--border (char)
  ;; A glyph would only cover one text line in the middle of a tall image.
  ;; A stretch space's background fills the entire row, even after loading.
  (if (display-graphic-p)
      (propertize char 'display '(space :width (1))
                  'face '(:inherit pr-review-table-border :inverse-video t))
    (propertize char 'face 'pr-review-table-border)))

(defface pr-review-table-rule
  '((((type tty)) :inherit pr-review-table-border)
    (t :inherit pr-review-table-border :strike-through t))
  "Horizontal rules in pull request tables."
  :group 'pr-review)

(defun pr-review--shr-table (dom)
  "Leave column spans, wrapping and links to SHR."
  (let ((head (dom-child-by-tag dom 'thead))
        (body (dom-child-by-tag dom 'tbody))
        (start (point)))
    ;; SHR otherwise puts even a simple GitHub table inside a second grid.
    (when (and head body (equal (dom-non-text-children dom) (list head body))
               (= (shr-max-columns head) (shr-max-columns body)))
      (setq dom `(table ,(dom-attributes dom)
                        (tbody nil ,@(dom-children head) ,@(dom-children body)))))
    ;; SHR also walks the table DOM to display images after the grid.
    ;; Keep deferred bodies out of that walk, not just out of cell rendering.
    (dolist (details (dom-by-tag dom 'details))
      (unless (or (dom-attr details 'open) (dom-attr details :deferred-body))
        (let ((summary (dom-child-by-tag details 'summary)))
          (dom-set-attribute details :deferred-body
                             `(div nil ,@(remq summary (dom-children details))))
          (setcdr (cdr details) (and summary (list summary))))))
    (shr-tag-table dom)
    ;; SHR requires a character for its repeated rule.  With proportional
    ;; fonts use the cell's exact alignment stop instead of counting glyphs.
    (save-excursion
      (while (re-search-backward "┼\\(─+ \\)" start t)
        (let ((from (match-beginning 1)) (to (match-end 1)))
          (when (get-text-property (1- to) 'shr-table-indent)
            (put-text-property from to 'face 'pr-review-table-rule)
            (when (and shr-use-fonts (display-graphic-p))
              (put-text-property from to 'display (get-text-property (1- to) 'display)))))))))

(defun pr-review--comparison-line (width &optional cells)
  "Insert a pair of CELLS or a rule at the same column boundaries."
  (let ((border (if cells shr-table-vertical-line shr-table-corner)))
    (insert border)
    (dotimes (i 2)
      (let ((stop (* (1+ i) (+ width 2))))
        (when cells (pr-review--cell-line (nth i cells) width))
        (insert (if (or cells (display-graphic-p))
                    (propertize " " 'display `(space :align-to (+ (,shr-indentation) ,stop))
                                'face (unless cells 'pr-review-table-rule))
                  (propertize (make-string (1+ width) ?─) 'face 'pr-review-table-rule))
                border)))
    (insert "\n")))

(defun pr-review--shr-tag-table (dom)
  "Keep two-column screenshot comparisons together; defer other tables to SHR."
  (let ((rows (mapcar #'dom-non-text-children (dom-by-tag dom 'tr)))
        (shr-table-vertical-line (concat (pr-review--border "│")
                                         (when (display-graphic-p) " ")))
        (shr-table-corner (pr-review--border "┼"))
        (shr-table-horizontal-line ?─))
    (if (not (and rows (dom-by-tag dom 'img)
                  (not (dom-child-by-tag dom 'caption))
                  (not (cdr (dom-by-tag dom 'table)))
                  (seq-every-p (lambda (row)
                                 (and (= (length row) 2)
                                      (seq-every-p #'pr-review--comparison-cell-p row)))
                               rows)))
        (pr-review--shr-table dom)
      (shr-ensure-paragraph)
      (let ((width (/ (- (pr-review--columns) 5) 2)))
        (pr-review--comparison-line width)
        (dolist (row rows)
          (let ((left (pr-review--cell-lines (car row) width))
                (right (pr-review--cell-lines (cadr row) width)))
            (while (or left right)
              (pr-review--comparison-line width (list (pop left) (pop right)))))
          (pr-review--comparison-line width))
        (insert "\n")))))

(defun pr-review--insert-dom (dom indent extra-face)
  "Render DOM with INDENT pixels of indentation and EXTRA-FACE."
  (let ((shr-indentation indent)
        (shr-external-rendering-functions pr-review--html-renderers)
        (pr-review--html-extra-face extra-face)
        (start (point)))
    ;; Isolate SHR's newline handling and limit indentation to this body.
    (save-restriction
      (narrow-to-region start start)
      (shr-insert-document dom)
      (when (> indent 0)
        ;; SHR accounts for indentation when wrapping, but doesn't insert
        ;; the leading space itself for images and code blocks.
        (save-excursion
          (goto-char start)
          (while (not (eobp))
            (unless (or (eolp) (eq 'space (car-safe (get-text-property (point) 'display))))
              (insert (propertize " " 'display `(space :width (,indent)))))
            (forward-line))))
      (when extra-face
        (add-face-text-property start (point) extra-face)))))

(defun pr-review--parse-html (body)
  "Parse BODY, preserving boolean open attributes on details tags."
  (with-temp-buffer
    (insert body)
    ;; Libxml drops valueless attributes on non-HTML4 tags.
    (goto-char (point-min))
    (let ((case-fold-search t))
      (while (re-search-forward
              (rx "<details" (minimal-match (* (or (not (any "\"'>"))
                                                   (seq "\"" (* (not (any "\""))) "\"")
                                                   (seq "'" (* (not (any "'"))) "'"))))
                  (+ space) "open" (group (or (seq (* space) ">") (seq (+ space) alpha))))
              nil t)
        (goto-char (match-beginning 1))
        (insert "=open")))
    (libxml-parse-html-region (point-min) (point-max))))

(defun pr-review--insert-html (body &optional indent extra-face)
  "Insert html content BODY.
INDENT is an optional number, if provided,
INDENT count of spaces are added at the start of every line.
If EXTRA-FACE is given, it is added to the inserted text
in addition to other faces."
  (pr-review--insert-dom (pr-review--parse-html body)
                         (* (or indent 0) pr-review--char-pixel-width)
                         extra-face))

(provide 'pr-review-html)
;;; pr-review-html.el ends here
