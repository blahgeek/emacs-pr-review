;;; pr-review-html-tests.el --- ERT checks for PR rendering -*- lexical-binding: t; -*-

(require 'ert)
(require 'pr-review)

(defun pr-review-test--at (text)
  (goto-char (point-min))
  (search-forward text)
  (backward-char))

(defun pr-review-test--toggle (text)
  (pr-review-test--at text)
  (should (eq (key-binding (kbd "RET")) 'push-button))
  (push-button))

(ert-deftest pr-review-details-and-editing ()
  (with-temp-buffer
    (pr-review-mode)
    (let ((inhibit-read-only t) (shr-use-fonts nil))
      (magit-insert-section section (pr-review--description-section "id")
        (oset section body "original Markdown")
        (oset section updatable t)
        (magit-insert-heading "Description")
        (pr-review--insert-html
         (concat "<details open><summary>First</summary>Shown"
                 "<details><summary>Nested</summary>Inner</details></details>"
                 "<details><summary>Second</summary>Hidden</details>"))))
    (should (string-match-p "Shown" (buffer-string)))
    (should-not (string-match-p "Hidden\\|Inner" (buffer-string)))
    (pr-review-test--toggle "Nested")
    (pr-review-test--toggle "First")
    (pr-review-test--toggle "Second")
    (pr-review-test--at "Inner")
    (should (invisible-p (point)))
    (pr-review-test--at "Hidden")
    (should-not (invisible-p (point)))
    (let (edited)
      (cl-letf (((symbol-function 'pr-review--open-input-buffer)
                 (lambda (_title init &rest _)
                   (setq edited (with-temp-buffer (funcall init) (buffer-string))))))
        (pr-review-context-edit))
      (should (equal edited "original Markdown")))))

(ert-deftest pr-review-comparison-is-lazy-and-linked ()
  (with-temp-buffer
    (let ((shr-use-fonts nil) (shr-ignore-cache t) (shr-inhibit-images nil) requests)
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'display-images-p) (lambda (&rest _) t))
                ((symbol-function 'create-image) (lambda (&rest _) '(image :type png)))
                ((symbol-function 'url-queue-retrieve)
                 (lambda (_url callback &rest _) (push callback requests))))
        (pr-review--insert-html
         (concat "<details><summary>Compare</summary><table><tr>"
                 "<td><a href='https://example.org/a'><img src='https://example.org/1' alt='Left'></a></td>"
                 "<td><a href='https://example.org/b'><img src='https://example.org/2' alt='Right'></a></td>"
                 "</tr></table></details>"))
        (should-not requests)
        (pr-review-test--toggle "Compare")
        (dolist (callback requests)
          (with-temp-buffer
            (insert "Content-Type: image/png\r\n\r\nexample")
            (funcall callback nil)))
        ;; The rule and image row share both alignment stops.  The vertical
        ;; borders must fill the row even after the async images arrive.
        (goto-char (point-min))
        (should (= (how-many "^┼") 2))
        (should (= (how-many "│") 3))
        (let (stops)
          (search-forward "┼")
          (dotimes (_ 2)
            (should (eq (get-text-property (point) 'face) 'pr-review-table-rule))
            (push (get-text-property (point) 'display) stops)
            (search-forward "┼"))
          (search-forward "│")
          (dolist (stop (nreverse stops))
            (search-forward "│")
            (should (equal (get-text-property (- (point) 2) 'display) stop))
            (should (equal (get-text-property (1- (point)) 'display) '(space :width (1))))
            (should (plist-get (get-text-property (1- (point)) 'face) :inverse-video))))
        (pr-review-test--at "Left")
        (should (eq (car-safe (get-text-property (point) 'display)) 'image))
        (should (equal (shr-url-at-point nil) "https://example.org/a"))
        (should (search-forward "Right" (line-end-position)))
        (pr-review-test--toggle "Compare")
        (pr-review-test--toggle "Compare")
        (should (= (length requests) 2))))))

(ert-deftest pr-review-shr-table-borders ()
  (with-temp-buffer
    (let ((shr-use-fonts nil) (shr-width 40)
          (shr-table-vertical-line ?!) (shr-table-horizontal-line nil)
          (html (concat "<table><thead><tr><th>One</th><th>Two</th></tr></thead>"
                        "<tbody><tr><td>First</td><td><a href='https://example.org'>Link</a> "
                        "with enough text to wrap across several lines</td></tr></tbody></table>")))
      (pr-review--insert-html (concat "<details><summary>Checks</summary>" html "</details>"))
      (should-not (string-match-p "┼" (buffer-string)))
      (pr-review-test--toggle "Checks")
      (goto-char (point-min))
      ;; One grid, not SHR's usual header/body table inside a wrapper table.
      (should (= (how-many "^┼") 3))
      (should (> (how-many "^│") 2))
      (while (re-search-forward "^[│┼]" nil t)
        (let ((border (string (char-before))))
          (should (= (how-many border (point) (line-end-position)) 2))
          (when (equal border "┼")
            (should (eq (get-text-property (point) 'face) 'pr-review-table-rule)))))
      (pr-review-test--at "Link")
      (should (equal (shr-url-at-point nil) "https://example.org"))
      (erase-buffer)
      (shr-insert-document '(table nil (tr nil (td nil "Other"))))
      (should (string-match-p "!Other" (buffer-string)))
      (should-not (string-match-p "[│┼─]" (buffer-string))))))

(ert-deftest pr-review-wrap-and-suggestions ()
  (with-temp-buffer
    (let ((shr-use-fonts nil) (command (make-string (* 2 (window-body-width)) ?x)))
      (pr-review--insert-html
       (concat "<pre>" command "</pre>"
               "<div class='suggested-changes'><table><tbody><tr>"
               "<td class='blob-code-addition'>suggestion</td></tr></tbody></table></div>"))
      (goto-char (point-min))
      (should (search-forward command))
      (should (previous-single-property-change (point) 'display))
      (should (search-forward "+suggestion"))
      (erase-buffer)
      (shr-insert-document '(details nil (summary nil "Summary") "Ordinary SHR"))
      (should (string-match-p "Ordinary SHR" (buffer-string))))))

(ert-deftest pr-review-details-attributes-and-indentation ()
  (with-temp-buffer
    (let ((pr-review--char-pixel-width 1) (shr-use-fonts nil))
      (insert "Unrelated")
      (goto-char (point-min))
      (pr-review--insert-html
       (concat "<DETAILS class='sample' OPEN id='test'>Default</DETAILS>"
               "<details title='not open here'><summary> A <b>label</b> </summary>"
               "<pre>Deferred</pre></details>")
       2 'italic)
      (should (string-match-p "Details\n.*Default" (buffer-string)))
      (should-not (string-match-p "Deferred" (buffer-string)))
      (pr-review-test--at "A label")
      (should (eq (key-binding (kbd "TAB")) 'push-button))
      (push-button)
      (pr-review-test--at "Deferred")
      (should (memq 'italic (ensure-list (get-text-property (point) 'face))))
      (should (equal (get-text-property (line-beginning-position) 'display)
                     '(space :width (2))))
      (should (search-forward "Unrelated"))
      (should-not (text-properties-at (1- (point)))))))

(defconst pr-review-test--images
  (concat "<table><tr><td><a href='https://example.org/a'>"
          "<img src='https://example.org/1' alt='Left'></a></td>"
          "<td><a href='https://example.org/b'>"
          "<img src='http://example.org/2' alt=''></a></td></tr></table>"))

(ert-deftest pr-review-details-async-image-folding ()
  (dolist (collapse-first '(nil t))
    (with-temp-buffer
      (let ((shr-use-fonts nil) (shr-inhibit-images nil) (shr-ignore-cache t)
            (shr-put-image-function (lambda (&rest _) (insert "Loaded"))) request)
        (cl-letf (((symbol-function 'url-is-cached) #'ignore)
                  ((symbol-function 'url-store-in-cache) #'ignore)
                  ((symbol-function 'url-queue-retrieve)
                   (lambda (_url callback args &rest _) (setq request (cons callback args)))))
          (pr-review--insert-html
           (concat "<details><summary>More</summary><p>Before</p>"
                   "<img src='https://example.org/photo' alt='Photo'><p>After</p></details>"))
          (pr-review-test--toggle "More")
          (should request)
          (when collapse-first (pr-review-test--toggle "More"))
          (with-temp-buffer
            (insert "Content-Type: image/png\r\n\r\ndata")
            (apply (car request) nil (cdr request)))
          (unless collapse-first (pr-review-test--toggle "More"))
          (dolist (text '("Before" "Loaded" "After"))
            (pr-review-test--at text)
            (should (invisible-p (point))))
          (pr-review-test--toggle "More")
          (dolist (text '("Before" "Loaded" "After"))
            (pr-review-test--at text)
            (should-not (invisible-p (point)))))))))

(ert-deftest pr-review-table-details-delay-images ()
  (with-temp-buffer
    (let ((shr-use-fonts nil) (shr-inhibit-images nil) (shr-ignore-cache t) requests)
      (cl-letf (((symbol-function 'url-is-cached) #'ignore)
                ((symbol-function 'url-queue-retrieve)
                 (lambda (url &rest _) (push url requests))))
        (pr-review--insert-html
         (concat "<table><tr><td><details><summary>More</summary>"
                 "<img src='https://example.org/photo' alt='Photo'>"
                 "</details></td><td>Other</td></tr></table>"))
        (should-not requests)
        (should-not (text-property-not-all (point-min) (point-max) 'image-url nil))
        (pr-review-test--toggle "More")
        (should (equal requests '("https://example.org/photo")))))))

(ert-deftest pr-review-comparison-skips-tiny-images ()
  (dolist (size '("width='0'" "height='0'" "width='1'" "height='1'"))
    (with-temp-buffer
      (let ((shr-use-fonts nil) (shr-inhibit-images nil) (shr-ignore-cache nil))
        (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                  ((symbol-function 'url-is-cached) (lambda (&rest _) (ert-fail "Cache")))
                  ((symbol-function 'url-queue-retrieve) (lambda (&rest _) (ert-fail "Network"))))
          (pr-review--insert-html
           (replace-regexp-in-string "<img " (concat "<img " size " ") pr-review-test--images)))))))

(ert-deftest pr-review-layout-uses-destination-window ()
  (save-window-excursion
    (delete-other-windows)
    (let* ((other (split-window nil -26 'right))
           (command (make-string 40 ?x))
           (shr-use-fonts nil) (shr-inhibit-images nil) (shr-ignore-cache nil)
           (name "*pr-review test/layout/1*") image-width)
      (unwind-protect
          (cl-letf (((symbol-function 'pr-review-refresh)
                     (lambda ()
                       (let ((inhibit-read-only t))
                         (pr-review--insert-html
                          (concat "<pre>" command "</pre>" pr-review-test--images))
                         (goto-char (point-min)))))
                    ((symbol-function 'display-images-p) (lambda (&rest _) t))
                    ((symbol-function 'url-is-cached) (lambda (_) t))
                    ((symbol-function 'shr-get-image-data) (lambda (_) '("data" image/png)))
                    ((symbol-function 'create-image)
                     (lambda (_data _type _raw &rest props)
                       (setq image-width (plist-get props :max-width)) nil)))
            (pr-review-open "example.org" "test" "layout" 1 t)
            (should (eq other (selected-window)))
            (with-current-buffer (window-buffer other)
              (goto-char (point-min))
              (search-forward command)
              (should (text-property-not-all (- (point) (length command)) (point) 'display nil))
              (should (<= (* 2 image-width) (window-body-width other t)))))
        (when (get-buffer name) (kill-buffer name))))))

(ert-deftest pr-review-comparison-respects-image-policy ()
  (with-temp-buffer
    (let ((shr-inhibit-images nil) (shr-use-fonts nil) (shr-ignore-cache nil)
          (shr-blocked-images "example.org") cached)
      (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
                ((symbol-function 'url-queue-retrieve) (lambda (&rest _) (ert-fail "Network")))
                ((symbol-function 'url-is-cached) (lambda (url) (push url cached)))
                ((symbol-function 'shr-get-image-data) (lambda (_) '("data" image/png)))
                ((symbol-function 'create-image) (lambda (&rest _) '(image :type png))))
        (pr-review--insert-html pr-review-test--images)
        (should-not cached)
        (pr-review-test--at "Screenshot")
        (should (equal (shr-url-at-point nil) "https://example.org/b"))
        (setq shr-blocked-images nil)
        (let ((shr-inhibit-images t)) (pr-review--insert-html pr-review-test--images))
        (should-not cached)
        (erase-buffer)
        (pr-review--insert-html pr-review-test--images)
        (should (equal cached '("https://example.org/1")))
        (pr-review-test--at "Left")
        (should (eq (car-safe (get-text-property (point) 'display)) 'image))
        (should (equal (shr-url-at-point nil) "https://example.org/a"))))))

(ert-deftest pr-review-comparison-ignores-stale-responses ()
  (let ((shr-inhibit-images nil) (shr-ignore-cache t) (shr-use-fonts nil) callback)
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'create-image) (lambda (&rest _) '(image :type png)))
              ((symbol-function 'url-queue-retrieve)
               (lambda (_url fn &rest _) (setq callback fn))))
      (with-temp-buffer
        (pr-review--insert-html pr-review-test--images)
        (should callback)
        (erase-buffer)
        (insert "Refreshed")
        (with-temp-buffer
          (insert "Content-Type: image/png\r\n\r\ndata")
          (funcall callback nil))
        (should-not (text-property-not-all (point-min) (point-max) 'display nil)))
      (with-temp-buffer
        (insert "Content-Type: image/png\r\n\r\ndata")
        (funcall callback nil)))))

(ert-deftest pr-review-complex-tables-use-shr ()
  (dolist (html '("<caption>Notes</caption><tr><td>X</td><td>Y</td></tr>"
                  "<tr><td colspan='2'>X</td><td>Y</td></tr>"
                  "<tr><td>X</td><td>Y</td><td>Z</td></tr>"))
    (with-temp-buffer
      (let (delegated)
        (cl-letf (((symbol-function 'shr-tag-table) (lambda (_) (setq delegated t))))
          (pr-review--insert-html
           (replace-regexp-in-string "<table>" (concat "<table>" html) pr-review-test--images))
          (should delegated))))))

;;; pr-review-html-tests.el ends here
