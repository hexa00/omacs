;;; omacs-transcript-test.el --- Transcript engine tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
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

;; Exercise the element engine in isolation and the conversation through
;; recorded omp processes.

;;; Code:

(require 'ert)
(require 'omacs)
(require 'omacs-transcript)
(require 'omacs-test)

(defun omacs-transcript-test--text ()
  (buffer-substring-no-properties (point-min) (point-max)))

(defun omacs-transcript-test--position (string)
  (save-excursion
    (goto-char (point-min))
    (- (search-forward string) (length string))))

(defun omacs-transcript-test--key (key &optional prefix)
  (let ((current-prefix-arg prefix))
    (call-interactively (key-binding (kbd key)))))

(defun omacs-transcript-test--card (id &rest properties)
  (apply #'make-omacs-element :id id
         (append properties
                 (list :kind 'tool :summary (lambda (element) (omacs-element-id element))))))

(ert-deftest omacs-transcript-test-queue-order-and-closed-extents ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (older (make-omacs-element :id "older" :kind 'user))
           (open (make-omacs-element :id "tail" :kind 'assistant))
           (before (make-omacs-element :id "before" :kind 'notice)))
      (omacs-transcript-add buffer older)
      (omacs-transcript-append buffer "older" "original")
      (omacs-transcript-close buffer "older")
      (omacs-transcript-add buffer open)
      (omacs-transcript-append buffer "tail" "began")
      (omacs-transcript-add buffer before "older")
      (omacs-transcript-append buffer "before" "first\n")
      (should (equal (omacs-transcript-test--text) ""))
      (should-not (omacs-transcript-element buffer "tail"))
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "first\noriginal\nbegan\n"))
      (should (eq (omacs-transcript-element-at (point-min)) before))
      (should (eq (omacs-transcript-element-at (omacs-transcript-test--position "began")) open))
      (should (equal (get-text-property (1- (point-max)) 'omacs-element) "tail"))
      (should-error (insert "don't edit") :type 'buffer-read-only)
      (should (eq buffer-undo-list t))
      (omacs-transcript-append buffer "older" " ignored")
      (omacs-transcript-remove buffer "older")
      (omacs-transcript-append buffer "tail" " and ended")
      (omacs-transcript-close buffer "tail")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "first\nbegan and ended\n"))
      (should-not (omacs-transcript-element buffer "older"))
      (omacs-transcript-clear buffer)
      (omacs-transcript-add buffer older)
      (omacs-transcript-append buffer "older" "resynced")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "resynced\n")))))

(ert-deftest omacs-transcript-test-streaming-decorates-complete-lines-once ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (calls nil)
           (element (make-omacs-element
                     :id "stream" :kind 'assistant :prefix "│ "
                     :decorate (lambda (beg end)
                                 (push (buffer-substring-no-properties beg end) calls)
                                 (put-text-property beg end 'face 'bold)))))
      (omacs-transcript-add buffer element)
      (omacs-transcript-append buffer "stream" "first\npar")
      (omacs-transcript-flush)
      (should (equal calls '("first\n")))
      (let ((partial (omacs-transcript-test--position "par")))
        (should-not (get-text-property partial 'face))
        (should (equal (get-text-property partial 'line-prefix) "│ ")))
      (omacs-transcript-append buffer "stream" "tial\nsecond")
      (omacs-transcript-append buffer "stream" " line\nlast")
      (omacs-transcript-flush)
      (should (equal calls '("partial\nsecond line\n" "first\n")))
      (should-not (get-text-property (omacs-transcript-test--position "last") 'face))
      (omacs-transcript-close buffer "stream")
      (omacs-transcript-close buffer "stream")
      (omacs-transcript-flush)
      (should (equal calls '("last\n" "partial\nsecond line\n" "first\n")))
      (should (eq (get-text-property (omacs-transcript-test--position "last") 'face) 'bold))
      (should (equal (omacs-transcript-test--text) "first\npartial\nsecond line\nlast\n")))))

(ert-deftest omacs-transcript-test-lazy-card-preview-refresh-and-copy ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (summary "Initial card")
           (preview "Preview A")
           (body "One secret result")
           (calls 0)
           (kill-ring nil)
           (element (make-omacs-element
                     :id "card" :kind 'tool :folded t
                     :summary (lambda (_) summary)
                     :body (lambda (_) (cl-incf calls) (insert body))
                     :preview (lambda (_) (insert preview)))))
      (omacs-transcript-add buffer element)
      (omacs-transcript-add buffer (omacs-transcript-test--card "Neighbor" :folded t))
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "▸ Initial card\nPreview A\n▸ Neighbor\n"))
      (should (zerop calls))
      (setq summary "Changed card" preview "Preview B")
      (omacs-transcript-refresh buffer "card")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "▸ Changed card\nPreview B\n▸ Neighbor\n"))
      (should (zerop calls))
      (goto-char (point-min))
      (omacs-transcript-test--key "TAB")
      (should (equal (omacs-transcript-test--text) "▾ Changed card\nOne secret result\n▸ Neighbor\n"))
      (should (= calls 1))
      (should-not (invisible-p (omacs-transcript-test--position "secret")))
      (omacs-transcript-test--key "TAB")
      (should (invisible-p (omacs-transcript-test--position "secret")))
      (should-not (invisible-p (omacs-transcript-test--position "Preview B")))
      (should-not (invisible-p (omacs-transcript-test--position "Neighbor")))
      (copy-region-as-kill (point-min) (point-max))
      (should (string-match-p "One secret result" (substring-no-properties (car kill-ring))))
      (omacs-transcript-test--key "TAB")
      (should (= calls 1))
      (setq body "Replacement with no old result")
      (omacs-transcript-refresh buffer "card" 'body)
      (omacs-transcript-close buffer "card")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text)
                     "▾ Changed card\nReplacement with no old result\n▸ Neighbor\n"))
      (should (= calls 2))
      (goto-char (point-min))
      (omacs-transcript-test--key "RET")
      (should (invisible-p (omacs-transcript-test--position "Replacement")))
      (omacs-transcript-test--key "RET")
      (should (= calls 2))
      (omacs-transcript-remove buffer "card")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "▸ Neighbor\n")))))

(ert-deftest omacs-transcript-test-refresh-can-open-a-waiting-card ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (card (omacs-transcript-test--card
                  "Tool" :folded t
                  :preview (lambda (_) (insert "Proposed command"))
                  :body (lambda (_) (insert "Approval required")))))
      (omacs-transcript-add buffer card)
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "▸ Tool\nProposed command\n"))
      (setf (omacs-element-folded card) nil)
      (omacs-transcript-refresh buffer "Tool" 'summary)
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "▾ Tool\nApproval required\n"))
      (should-not (invisible-p (omacs-transcript-test--position "Approval")))
      (setf (omacs-element-folded card) t)
      (omacs-transcript-refresh buffer "Tool" 'body)
      (omacs-transcript-flush)
      (should-not (invisible-p (omacs-transcript-test--position "Proposed")))
      (should (invisible-p (omacs-transcript-test--position "Approval"))))))

(ert-deftest omacs-transcript-test-closed-streaming-card-materializes-latest-text ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (calls nil)
           (card (omacs-transcript-test--card
                  "Thinking" :kind 'thinking :folded t
                  :decorate (lambda (beg end)
                              (push (buffer-substring-no-properties beg end) calls)))))
      (omacs-transcript-add buffer card)
      (omacs-transcript-append buffer "Thinking" "Alpha\n")
      (omacs-transcript-append buffer "Thinking" "Beta")
      (omacs-transcript-close buffer "Thinking")
      (omacs-transcript-add buffer (omacs-transcript-test--card "Next"))
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "▸ Thinking\n▾ Next\n"))
      (should-not calls)
      (goto-char (point-min))
      (omacs-transcript-test--key "RET")
      (should (equal calls '("Beta\n" "Alpha\n")))
      (should (equal (omacs-transcript-test--text) "▾ Thinking\nAlpha\nBeta\n▾ Next\n")))))

(ert-deftest omacs-transcript-test-large-body-keeps-head-and-tail-until-requested ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (omacs-tool-body-max-lines 4)
           (calls 0)
           (card (omacs-transcript-test--card
                  "Numbered output" :folded t
                  :body (lambda (_)
                          (cl-incf calls)
                          (insert "1\n2\n3\n4\n5\n6\n7\n8\n")))))
      (omacs-transcript-add buffer card)
      (omacs-transcript-add buffer (omacs-transcript-test--card "After"))
      (omacs-transcript-flush)
      (goto-char (point-min))
      (omacs-transcript-test--key "RET")
      (should (= calls 1))
      (should (equal (omacs-transcript-test--text)
                     "▾ Numbered output\n1\n2\n[Show remaining lines]\n7\n8\n▾ After\n"))
      (omacs-transcript-append buffer "Numbered output" "9\n10\n11")
      (omacs-transcript-close buffer "Numbered output")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text)
                     "▾ Numbered output\n1\n2\n[Show remaining lines]\n10\n11\n▾ After\n"))
      (goto-char (omacs-transcript-test--position "[Show"))
      (omacs-transcript-test--key "RET")
      (should (= calls 1))
      (should (equal (omacs-transcript-test--text)
                     "▾ Numbered output\n1\n2\n3\n4\n5\n6\n7\n8\n9\n10\n11\n▾ After\n"))
      (should (equal (get-text-property (omacs-transcript-test--position "3") 'omacs-element)
                     "Numbered output"))
      (goto-char (point-min))
      (omacs-transcript-test--key "TAB")
      (should (invisible-p (omacs-transcript-test--position "11")))
      (should-not (invisible-p (omacs-transcript-test--position "After"))))))

(ert-deftest omacs-transcript-test-footer-order-and-local-updates ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (redraws 0)
           (first (lambda () (cl-incf redraws) (insert "First"))))
      (omacs-transcript-set-footer buffer 'later (lambda () (insert "Later")) 5)
      (omacs-transcript-set-footer buffer 'first first -5)
      (omacs-transcript-set-footer buffer 'last (lambda () (insert "Last")) 5)
      (omacs-transcript-add buffer (make-omacs-element :id "reply" :kind 'assistant))
      (omacs-transcript-append buffer "reply" "Hello")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "Hello\nFirst\nLater\nLast\n"))
      (should (= redraws 1))
      (omacs-transcript-set-footer buffer 'later (lambda () (insert "Moved while keeping priority ties")) -5)
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "Hello\nMoved while keeping priority ties\nFirst\nLast\n"))
      (omacs-transcript-set-footer buffer 'later (lambda () (insert "Updated")))
      (omacs-transcript-set-footer buffer 'last nil)
      (omacs-transcript-append buffer "reply" " again")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "Hello again\nUpdated\nFirst\n"))
      (omacs-transcript-set-footer buffer 'later (lambda () (insert "Updated")) 5)
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "Hello again\nFirst\nUpdated\n"))
      (should-not (omacs-transcript-element-at (omacs-transcript-test--position "First")))
      (should (= redraws 1))
      (omacs-transcript-clear buffer)
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "")))))

(ert-deftest omacs-transcript-test-independent-windows-follow-without-focus-change ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (omacs-transcript-mode)
      (let* ((buffer (current-buffer))
             (selected (selected-window))
             (other (split-window-right)))
        (set-window-buffer selected buffer)
        (set-window-buffer other buffer)
        (omacs-transcript-add buffer (make-omacs-element :id "reply" :kind 'assistant))
        (omacs-transcript-append buffer "reply" (apply #'concat (make-list 120 "Earlier\n")))
        (omacs-transcript-flush)
        (set-window-point selected 22)
        (set-window-start selected 17)
        (set-window-point other (point-max))
        (let ((old-end (point-max)))
          (omacs-transcript-append buffer "reply" "New output\n")
          (omacs-transcript-flush)
          (should (< old-end (point-max))))
        (should (eq selected (selected-window)))
        (should (= (window-point selected) 22))
        (should (= (window-start selected) 17))
        (should (= (window-point other) (point-max)))
        (should (omacs-transcript-new-output-p selected))
        (should-not (omacs-transcript-new-output-p other))
        (with-selected-window other
          (execute-kbd-macro (kbd "M->")))
        (should (omacs-transcript-new-output-p selected))
        (execute-kbd-macro (kbd "M->"))
        (should (= (window-point selected) (point-max)))
        (should-not (omacs-transcript-new-output-p selected))
        (let ((code (get-buffer-create " *omacs-test-code*")))
          (unwind-protect
              (progn
                (set-window-buffer selected code)
                (omacs-transcript-append buffer "reply" "Background output")
                (with-current-buffer code (omacs-transcript-flush buffer))
                (should (eq selected (selected-window)))
                (should (eq code (window-buffer selected)))
                (with-current-buffer buffer
                  (should (= (window-point other) (point-max)))))
            (kill-buffer code)))))))

(ert-deftest omacs-transcript-test-refit-waits-for-window-edge-to-rest ()
  (save-window-excursion
    (with-temp-buffer
      (omacs-transcript-mode)
      (set-window-buffer (selected-window) (current-buffer))
      (let* ((width (omacs-transcript--text-width))
             (left (make-string (1+ width) ?x))
             (inhibit-read-only t))
        (dolist (track-mouse '(dragging nil))
          (erase-buffer)
          (setq omacs-transcript--row-width (+ (length left) omacs-transcript--right-gutter))
          (insert (omacs-transcript-align-row left ""))
          (let ((end (1- (point-max))))
            (should-not (get-text-property end 'display))
            (omacs-transcript--visibility (selected-frame))
            (when (eq track-mouse 'dragging)
              (should-not (get-text-property end 'display))
              (should (omacs-test-wait-until
                       (lambda () (equal (get-text-property end 'display) "…")))))
            (should (equal (get-text-property end 'display) "…"))
            (should (= omacs-transcript--row-width (omacs-transcript--text-width)))))))))

(ert-deftest omacs-transcript-test-prepending-history-keeps-the-viewed-text ()
  (save-window-excursion
    (with-temp-buffer
      (omacs-transcript-mode)
      (let ((buffer (current-buffer))
            (window (selected-window)))
        (set-window-buffer window buffer)
        (omacs-transcript-add
         buffer (make-omacs-element :id "recent" :body (lambda (_) (insert "Recent\nSecond line\n"))))
        (omacs-transcript-close buffer "recent")
        (omacs-transcript-flush)
        (set-window-point window (point-min))
        (set-window-start window (point-min))
        (omacs-transcript-add
         buffer (make-omacs-element :id "older" :body (lambda (_) (insert "Older\n"))) "recent")
        (omacs-transcript-flush)
        (should (= (window-point window) (omacs-transcript-test--position "Recent")))
        (should (= (window-start window) (omacs-transcript-test--position "Recent")))
        (should-not (omacs-transcript-new-output-p))))))

(ert-deftest omacs-transcript-test-hidden-buffer-timer-drains-and-stops ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let ((buffer (current-buffer)))
      (omacs-transcript-add buffer (make-omacs-element :id "live" :kind 'assistant))
      (omacs-transcript-append buffer "live" "Updates even with no window")
      (should (equal (omacs-transcript-test--text) ""))
      (let ((deadline (+ (float-time) 2)))
        (while (and (zerop (buffer-size)) (< (float-time) deadline))
          (sleep-for 0.01)))
      (should (equal (omacs-transcript-test--text) "Updates even with no window\n"))
      (should-not omacs-transcript--timer)
      (should-not (omacs-transcript-new-output-p)))))

(ert-deftest omacs-transcript-test-buffers-with-the-same-element-id-draw-independently ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let ((main (current-buffer)))
      (omacs-transcript-add main (make-omacs-element :id "first" :kind 'assistant))
      (omacs-transcript-append main "first" "Main answer")
      (with-temp-buffer
        (omacs-transcript-mode)
        (setq omacs-buffer-kind 'agent)
        (omacs-transcript-add (current-buffer) (make-omacs-element :id "first" :kind 'assistant))
        (omacs-transcript-append (current-buffer) "first" "Child answer")
        (omacs-transcript-flush)
        (should (equal (omacs-transcript-test--text) "Child answer\n"))
        (with-current-buffer main
          (should (equal (omacs-transcript-test--text) ""))
          (omacs-transcript-flush)
          (should (equal (omacs-transcript-test--text) "Main answer\n")))))))

(ert-deftest omacs-transcript-test-flush-leaves-the-due-timer-of-another-view-to-draw ()
  (save-window-excursion
    (let ((omacs-stream-flush-interval 0))
      (with-temp-buffer
        (omacs-transcript-mode)
        (let ((main (current-buffer)))
          (set-window-buffer (selected-window) main)
          (with-temp-buffer
            (omacs-transcript-mode)
            (setq omacs-buffer-kind 'agent)
            (let ((child (current-buffer)))
              (set-window-buffer (split-window) child)
              (omacs-transcript-add child (make-omacs-element :id "first" :kind 'assistant))
              (omacs-transcript-append child "first" "Child answer")
              (with-current-buffer main
                (omacs-transcript-add main (make-omacs-element :id "first" :kind 'assistant))
                (omacs-transcript-append main "first" "Main answer")
                ;; The redisplay that ends this flush runs the child's due timer.
                (omacs-transcript-flush))
              (should (omacs-test-wait-until (lambda () (not (zerop (buffer-size)))) 2))
              (should (equal (omacs-transcript-test--text) "Child answer\n"))
              (should-not omacs-transcript--timer))))))))

(ert-deftest omacs-transcript-test-operation-queued-while-drawing-is-drawn-next ()
  (save-window-excursion
    (let ((omacs-stream-flush-interval 0))
      (with-temp-buffer
        (omacs-transcript-mode)
        (let* ((buffer (current-buffer))
               (second (make-omacs-element :id "second" :body (lambda (_) (insert "Second\n"))))
               (first (make-omacs-element
                       :id "first"
                       :body (lambda (_)
                               (insert "First\n")
                               (omacs-transcript-add buffer second)))))
          (set-window-buffer (selected-window) buffer)
          (omacs-transcript-add buffer first)
          ;; The timer of the second element falls due in this flush's redisplay.
          (omacs-transcript-flush)
          (should (omacs-test-wait-until (lambda () (omacs-transcript-element buffer "second")) 2))
          (should (equal (omacs-transcript-test--text) "First\nSecond\n"))
          (should-not omacs-transcript--timer))))))

(ert-deftest omacs-transcript-test-turn-card-and-scoped-button-motion ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let ((buffer (current-buffer)))
      (dolist (pair '(("First turn" . user) ("Notes" . assistant)))
        (omacs-transcript-add buffer (make-omacs-element :id (car pair) :kind (cdr pair)))
        (omacs-transcript-append buffer (car pair) (car pair)))
      (omacs-transcript-add buffer (omacs-transcript-test--card "Tool A" :folded t))
      (omacs-transcript-add buffer (omacs-transcript-test--card "Think" :kind 'thinking :folded t))
      (omacs-transcript-add buffer (make-omacs-element :id "Second" :kind 'user))
      (omacs-transcript-append buffer "Second" "Second turn")
      (omacs-transcript-add
       buffer (omacs-transcript-test--card
               "Request" :kind 'request
               :body (lambda (_)
                       (insert "  " (omacs-transcript-button "[Yes]" #'ignore) " ")
                       (insert-text-button "[No]" 'action #'ignore))))
      (omacs-transcript-set-footer buffer 'end (lambda () (insert (omacs-transcript-button "end" #'ignore))))
      (omacs-transcript-flush)
      (goto-char (point-min))
      (omacs-transcript-test--key "n")
      (should (= (point) (omacs-transcript-test--position "Second turn")))
      (omacs-transcript-test--key "p")
      (should (= (point) (point-min)))
      (omacs-transcript-test--key "M-n")
      (should (= (point) (omacs-transcript-test--position "▸ Tool A")))
      (omacs-transcript-test--key "M-n")
      (should (= (point) (omacs-transcript-test--position "▾ Request")))
      (goto-char (1+ (line-end-position)))
      (omacs-transcript-test--key "TAB")
      (should (= (point) (omacs-transcript-test--position "[Yes]")))
      (omacs-transcript-test--key "TAB")
      (should (= (point) (omacs-transcript-test--position "[No]")))
      (omacs-transcript-test--key "TAB")
      (should (= (point) (omacs-transcript-test--position "[Yes]")))
      (omacs-transcript-test--key "<backtab>")
      (should (= (point) (omacs-transcript-test--position "[No]")))
      (omacs-transcript-test--key "M-p")
      (should (= (point) (omacs-transcript-test--position "▸ Tool A")))
      (omacs-transcript-test--key "<backtab>")
      (should (invisible-p (omacs-transcript-test--position "[No]")))
      (omacs-transcript-test--key "<backtab>")
      (should-not (invisible-p (omacs-transcript-test--position "[No]")))
      (should-not (omacs-element-folded (omacs-transcript-element buffer "Think"))))))

(ert-deftest omacs-transcript-test-actions-and-button-precedence ()
  (save-window-excursion
    (with-temp-buffer
      (omacs-transcript-mode)
      (let* ((buffer (current-buffer))
             (calls nil)
             (element (omacs-transcript-test--card
                       "Actions"
                       :body (lambda (_)
                               (insert (omacs-transcript-button
                                        "[Button]" (lambda (_) (push 'button calls))) " ")
                               (insert-text-button "[Native]" 'action (lambda (_) (push 'native calls))
                                                   'omacs-file "/test/selected.el" 'omacs-line 5))
                       :actions (list :activate (lambda (e) (push (cons :activate e) calls))
                                      :review (lambda (e) (push (cons :review e) calls))
                                      :copy (lambda (e) (push (cons :copy e) calls))))))
        (omacs-transcript-add buffer element)
        (omacs-transcript-add buffer (omacs-transcript-test--card
                                      "Question" :kind 'request
                                      :actions (list :respond (lambda (e) (push (cons :respond e) calls)))))
        (omacs-transcript-flush)
        (goto-char (point-min))
        (omacs-transcript-test--key "RET")
        (should-error (omacs-transcript-test--key "o") :type 'user-error)
        (should-error (omacs-transcript-test--key "RET" '(4)) :type 'user-error)
        (omacs-transcript-test--key "=")
        (omacs-transcript-test--key "w")
        (should (equal (reverse calls)
                       (mapcar (lambda (action) (cons action element))
                               '(:activate :review :copy))))
        (goto-char (omacs-transcript-test--position "[Button]"))
        (omacs-transcript-test--key "RET")
        (should (eq (car calls) 'button))
        (set-window-buffer (selected-window) buffer)
        (let* ((position (point))
               (event (list 'mouse-1 (list (selected-window) position '(0 . 0) 0)))
               (command (key-binding (vector event) nil nil position)))
          (funcall command event))
        (should (equal (cl-subseq calls 0 2) '(button button)))
        (goto-char (omacs-transcript-test--position "[Native]"))
        (omacs-transcript-test--key "RET")
        (should (eq (car calls) 'native))
        (cl-letf (((symbol-function 'omacs-files-peek)
                   (lambda (file line) (push (list :peek file line) calls)))
                  ((symbol-function 'omacs-files-visit-here)
                   (lambda (file line) (push (list :visit-here file line) calls))))
          (omacs-transcript-test--key "o")
          (should (equal (car calls) '(:peek "/test/selected.el" 5)))
          (omacs-transcript-test--key "RET" '(4))
          (should (equal (car calls) '(:visit-here "/test/selected.el" 5)))
          (goto-char (point-min))
          (let ((omacs-file-at-point-functions (list (lambda () '("/test/custom.el" . 11)))))
            (omacs-transcript-test--key "o")
            (should (equal (car calls) '(:peek "/test/custom.el" 11)))
            (omacs-transcript-test--key "RET" '(4))
            (should (equal (car calls) '(:visit-here "/test/custom.el" 11)))))
        (goto-char (omacs-transcript-test--position "Question"))
        (omacs-transcript-test--key "RET")
        (should (equal (car calls) (cons :respond (omacs-transcript-element buffer "Question"))))))))

(cl-defmacro omacs-transcript-test--with-view ((buffer session fixture &rest args) &rest body)
  (declare (indent 1) (debug ((symbolp symbolp form &rest form) body)))
  `(omacs-test-with-session (,session ,fixture ,@args)
     (let ((,buffer (omacs-transcript-buffer ,session t)))
       (unwind-protect
           (progn
             (should (omacs-test-wait-until (lambda () (omacs-test-ready-p ,session))))
             (with-current-buffer ,buffer ,@body))
         (when (buffer-live-p ,buffer) (kill-buffer ,buffer))))))

(defun omacs-transcript-test--contains (pattern &optional buffer)
  (with-current-buffer (or buffer (current-buffer))
    (omacs-transcript-flush)
    (string-match-p pattern (omacs-transcript-test--text))))

(defun omacs-transcript-test--request (session command &optional params)
  (let (done data failure)
    (omacs-session-request session command params
                           :then (lambda (value _) (setq data value done t))
                           :else (lambda (message _) (setq failure message done t)))
    (should (omacs-test-wait-until (lambda () done)))
    (should-not failure)
    data))

(defun omacs-transcript-test--await (ticket state)
  (should (omacs-test-wait-until (lambda () (eq state (omacs-ticket-state ticket))))))

(defun omacs-transcript-test--header ()
  ;; format-mode-line does not format headers in batch Emacs.
  (omacs-transcript--header))

(ert-deftest omacs-transcript-test-replay-draws-deltas-before-final-message ()
  (let ((omacs-session--frame-handlers (copy-hash-table omacs-session--frame-handlers))
        streamed)
    (omacs-session-add-frame-handler
     "message_update"
     (lambda (session frame)
       (when (and (not streamed)
                  (equal "text_delta" (omacs-get frame "assistantMessageEvent" "type")))
         (with-current-buffer (omacs-transcript-buffer session)
           (setq streamed (list (omacs-transcript-test--contains "^1$")
                                (omacs-transcript-test--contains "199 200$")
                                (omacs-transcript-test--header))))))
     90)
    (omacs-transcript-test--with-view (buffer session "turn-stream-delta.jsonl")
      (let ((ticket (omacs-session-prompt
                     session "No tools. Reply with exactly the integers 1 through 200 separated by single spaces, no other text."))
            (answer (mapconcat #'number-to-string (number-sequence 1 200) " ")))
        (omacs-transcript-test--await ticket 'completed)
        (should (car streamed))
        (should-not (cadr streamed))
        (should (string-match-p "working [0-9]+:[0-9][0-9]" (nth 2 streamed)))
        (should (omacs-transcript-test--contains (concat "^" answer "$")))
        (should (string-match-p "idle" (omacs-transcript-test--header)))
        (goto-char (omacs-transcript-test--position answer))
        (let (kill-ring)
          (omacs-copy)
          (should (equal (car kill-ring) answer)))))))

(ert-deftest omacs-transcript-test-replay-draws-start-snapshot-text-once ()
  "A block shows its text once while it streams, in both recorded turns.
omp takes the snapshot for `message_start' late: the first block, thinking
in one capture and text in the other, already holds the text of its first
deltas there, and those deltas still follow."
  (let ((omacs-session--frame-handlers (copy-hash-table omacs-session--frame-handlers))
        drawn)
    ;; A block's end event carries its whole text.  Before the transcript
    ;; applies the event, the buffer holds only what the deltas drew.
    (omacs-session-add-frame-handler
     "message_update"
     (lambda (session frame)
       (let ((event (omacs-get frame "assistantMessageEvent")))
         (when (member (omacs-get event "type") '("thinking_end" "text_end"))
           (with-current-buffer (omacs-transcript-buffer session)
             (push (and (omacs-transcript-test--contains
                         (concat "^" (regexp-quote (omacs-get event "content"))))
                        t)
                   drawn)))))
     -90)
    (dolist (fixture '("turn-stream-snapshot-thinking.jsonl" "turn-stream-snapshot-text.jsonl"))
      (omacs-transcript-test--with-view (buffer session fixture)
        (let ((prompt (seq-find (lambda (frame) (equal (omacs-get frame "type") "prompt"))
                                (omacs-test-fixture-frames fixture "out"))))
          (omacs-transcript-test--await
           (omacs-session-prompt session (omacs-get prompt "message")) 'completed))))
    ;; The thinking and the text block of the first turn, the text of the second.
    (should (equal drawn '(t t t)))))

(ert-deftest omacs-transcript-test-replay-keeps-mutation-cards-in-conversation-order ()
  (omacs-transcript-test--with-view (buffer session "turn-stream-mutations.jsonl")
    (omacs-transcript-test--await
     (omacs-session-prompt session "Perform the recorded mutation turn.") 'completed)
    (omacs-transcript-flush)
    (goto-char (point-min))
    (should (search-forward "Do exactly these steps sequentially" nil t))
    (dotimes (_ 11)
      (omacs-transcript-next-card 1)
      (should (eq 'tool (omacs-element-kind (omacs-transcript-element-at)))))
    (should (looking-at-p ".*\\bbash\\b"))
    (should (search-forward "\nDONE\n" nil t))
    (goto-char (point-min))
    (let (names)
      (while (re-search-forward "^.*\\b\\(write\\|read\\|edit\\|bash\\)\\b" nil t)
        (when-let* ((element (omacs-transcript-element-at (line-beginning-position)))
                    ((eq 'tool (omacs-element-kind element)))
                    (call (omacs-element-data element)))
          (push (omacs-tool-call-name call) names)))
      (should (equal (nreverse names)
                     '("write" "read" "edit" "write" "read" "read" "edit" "read" "read" "edit" "bash"))))
    (should-not (omacs-transcript-test--contains "eager-task-prelude"))))

(ert-deftest omacs-transcript-test-replay-displays-provider-failure-and-retry ()
  (omacs-transcript-test--with-view (buffer session "prompt-lifecycle-failure.jsonl")
    (omacs-transcript-test--request session "set_auto_retry" '(:enabled :false))
    (omacs-transcript-test--await (omacs-session-prompt session "Reply OK.") 'errored)
    (should (omacs-transcript-test--contains "503 OMACS controlled upstream unavailable"))
    (should (omacs-transcript-test--contains "omacs-probe/error-model · HTTP 503 · retryable"))
    (omacs-transcript-test--request session "set_auto_retry" '(:enabled t))
    (let ((ticket (omacs-session-prompt session "Reply OK.")))
      (should (omacs-test-wait-until
               (lambda () (string-match-p "retrying [0-9]+:" (omacs-transcript-test--header)))))
      (should (omacs-transcript-test--contains "Retry 1/10:"))
      (omacs-transcript-test--request session "abort_retry")
      (omacs-transcript-test--await ticket 'errored)
      (should (omacs-transcript-test--contains "Retry cancelled")))))

(ert-deftest omacs-transcript-test-replay-hidden-prelude-and-resynchronized-history ()
  (let ((omacs-transcript-header-functions
         (list (lambda (_) "first status") (lambda (_) "second status"))))
    (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
      (omacs-transcript-test--await
       (omacs-session-prompt session "Reply with the single word pong. Do not call any tools.") 'completed)
      (should (omacs-transcript-test--contains "^pong$"))
      (should-not (omacs-transcript-test--contains "Task delegation enabled"))
      (omacs-session-notify session 'notice '(:text "Old drawing only"))
      (should (omacs-transcript-test--contains "Old drawing only"))
      (omacs-transcript-test--key "g")
      (should (omacs-test-wait-until
               (lambda () (and (not (omacs-transcript-test--contains "Old drawing only"))
                               (omacs-transcript-test--contains "\\`You .*\\(?:\n\\|.\\)*\npong\n")))))
      (goto-char (point-min))
      (should (looking-at-p "You "))
      (should-not (omacs-transcript-test--contains "Task delegation enabled"))
      (should (string-match-p "first status · second status\\'" (omacs-transcript-test--header))))))

(ert-deftest omacs-transcript-test-replay-background-notice-stays-in-last-turn ()
  (let ((omacs-session--frame-handlers (copy-hash-table omacs-session--frame-handlers))
        waiting)
    (omacs-session-add-frame-handler
     "agent_end"
     (lambda (session frame)
       (when (omacs-get frame "awaitingAsyncWork")
         (with-current-buffer (omacs-transcript-buffer session)
           (setq waiting (omacs-transcript-test--header)))))
     90)
    (omacs-transcript-test--with-view (buffer session "turn-stream-async.jsonl")
      (omacs-session-prompt session "Run the recorded background job.")
      (should (omacs-test-wait-until (lambda () (omacs-transcript-test--contains "^DONE$"))))
      (should (string-match-p "waiting for background work" waiting))
      (goto-char (omacs-transcript-test--position "async-result"))
      (let ((element (omacs-transcript-element-at)))
        (should (omacs-element-folded element))
        (should (= (omacs-element-turn element) 1)))
      (omacs-transcript-test--key "RET")
      (should (search-forward "Background job bg_1" nil t))
      (should (search-forward "DONE" nil t)))))

(defun omacs-transcript-test--main-setup (session fixture)
  (dolist (entry '(("set_model" :provider "openai-codex" :modelId "gpt-6.1-sol")
                   ("set_thinking_level" :level "low")
                   ("cycle_thinking_level")
                   ("set_thinking_level" :level "low")
                   ("cycle_model")
                   ("set_model" :provider "openai-codex" :modelId "gpt-6.1-sol")
                   ("set_steering_mode" :mode "one-at-a-time")
                   ("set_follow_up_mode" :mode "one-at-a-time")
                   ("set_interrupt_mode" :mode "wait")))
    (omacs-transcript-test--request session (car entry) (cdr entry)))
  (let ((actions (omacs-test-fixture-frames fixture "out")))
    (dolist (frame (seq-take (seq-filter (lambda (frame) (equal (omacs-get frame "type") "prompt"))
                                         actions) 10))
      (let ((text (omacs-get frame "message")))
        (omacs-transcript-note-command session text)
        (omacs-transcript-test--await (omacs-session-prompt session text) 'local))))
  (omacs-transcript-flush)
  (goto-char (omacs-transcript-test--position "/context"))
  (should (search-forward "Context window:" nil t))
  (should (search-forward "░" nil t))
  (should (get-text-property (1- (point)) 'font-lock-face))
  (should-not (omacs-transcript-test--contains (regexp-quote "\e[")))
  (let ((text "printf shell-probe"))
    (omacs-transcript-shell-begin session "first" text)
    (should (omacs-transcript-test--contains (concat (regexp-quote text) " running")))
    (omacs-transcript-shell-end
     session "first" (omacs-transcript-test--request session "bash" (list :command text)))
    (should (omacs-transcript-test--contains (concat (regexp-quote text) " exit 0")))
    (goto-char (omacs-transcript-test--position "printf shell-probe"))
    (omacs-transcript-test--key "RET")
    (should (search-forward "\nshell-probe\n" nil t)))
  (let ((text "sleep 8; printf should-not-print"))
    (omacs-transcript-shell-begin session "second" text)
    (omacs-session-request session "bash" (list :command text)
                           :then (lambda (data _) (omacs-transcript-shell-end session "second" data)))
    (omacs-transcript-test--request session "abort_bash")
    (should (omacs-test-wait-until (lambda () (omacs-transcript-test--contains "should-not-print aborted"))))))

(defun omacs-transcript-test--main-interrupt (session)
  (let ((turn (omacs-session-prompt session "Call bash exactly once.")))
    (should (omacs-test-wait-until (lambda () (omacs-transcript-test--contains "tool-finished.*running"))))
    (omacs-transcript-test--await (omacs-session-prompt session "This should not be admitted.") 'failed)
    (omacs-transcript-test--await (omacs-session-prompt session "Steer now.") 'admitted)
    (omacs-transcript-test--await (omacs-session-prompt session "Then reply FOLLOWUP." :behavior "followUp") 'admitted)
    (should (omacs-test-wait-until (lambda () (string-match-p "2 queued" (omacs-transcript-test--header)))))
    (omacs-transcript-test--request session "remove_queued_message"
                                    '(:queue "followUp" :message "Then reply FOLLOWUP."))
    (omacs-transcript-test--await (omacs-session-prompt session "Reply PROMOTED next." :behavior "followUp")
                                  'admitted)
    (omacs-transcript-test--request session "promote_queued_message" '(:message "Reply PROMOTED next."))
    (omacs-transcript-test--await (omacs-session-prompt session "RESTORE THIS draft." :behavior "followUp")
                                  'admitted)
    (omacs-transcript-test--request session "abort_and_restore_queue")
    (omacs-transcript-test--await turn 'aborted)
    (should (omacs-transcript-test--contains "tool-finished.*aborted")))
  (let ((turn (omacs-session-prompt session "Write a 200 word explanation of recursion.")))
    ;; The capture delivered one fragment before the user sent abort.
    (should (omacs-test-wait-until (lambda () (omacs-transcript-test--contains "^Rec$"))))
    (omacs-transcript-test--request session "abort")
    (omacs-transcript-test--await turn 'aborted)
    (should (omacs-transcript-test--contains "^Recursion is a technique"))))

(ert-deftest omacs-transcript-test-replay-interrupt-header-and-earlier-turns ()
  (let ((fixture "prompt-lifecycle-main.jsonl")
        (omacs-initial-turns 1))
    (omacs-transcript-test--with-view (buffer session fixture)
      (omacs-transcript-test--main-setup session fixture)
      (omacs-transcript-test--main-interrupt session)
      (should (omacs-test-wait-until (lambda () (string-match-p "idle" (omacs-transcript-test--header)))))
      (let ((header (omacs-transcript-test--header)))
        (should (string-match-p "gpt-6.1-sol · think low" header))
        (should (string-match-p "ctx [0-9]+% · ● idle" header))
        (should-not (string-match-p "\\$[0-9]\\| tok\\b" header))
        (should (string-search (directory-file-name
                                (abbreviate-file-name (omacs-session-cwd session)))
                               header)))
      (omacs-transcript-test--key "g")
      (should (omacs-test-wait-until (lambda () (omacs-transcript-test--contains "^\\[Load earlier turns\\]"))))
      (should (omacs-transcript-test--contains "Write a 200 word explanation"))
      (should-not (omacs-transcript-test--contains "Call bash exactly once"))
      (goto-char (point-min))
      (omacs-transcript-test--key "RET")
      (should (omacs-transcript-test--contains "Call bash exactly once"))
      (should-not (omacs-transcript-test--contains "Load earlier turns"))
      (goto-char (omacs-transcript-test--position "Call bash exactly once"))
      (omacs-transcript-test--key "n")
      (should (looking-at-p "You "))
      (should (looking-at-p ".*\nWrite a 200 word explanation"))
      (omacs-transcript-test--key "p")
      (should (looking-at-p ".*\nCall bash exactly once")))))

(ert-deftest omacs-transcript-test-replay-death-leaves-restart-and-unknown-outcome ()
  (let ((process-environment (copy-sequence process-environment))
        (file (make-temp-file "omacs-resume-before-death-" nil ".jsonl")))
    (unwind-protect
        (progn
          (setenv "OMACS_FAKE_EXIT" "tool_execution_update:37")
          (omacs-transcript-test--with-view (buffer session "turn-stream-mutations.jsonl" :resume file)
            (omacs-session-prompt session "Start the recorded mutation.")
            (should (omacs-test-wait-until
                     (lambda () (eq (omacs-session-activity session) 'stopped))))
            (should (string-match-p "stopped" (omacs-transcript-test--header)))
            (should (omacs-transcript-test--contains "outcome unknown"))
            (goto-char (omacs-transcript-test--position "[Restart omp]"))
            (let (restarted)
              (cl-letf (((symbol-function 'omacs-restart-session)
                         (lambda (target) (setq restarted target))))
                (omacs-transcript-test--key "RET"))
              (should (eq restarted session)))))
      (delete-file file))))

(ert-deftest omacs-transcript-test-fileless-exit-shows-stderr-and-a-guarded-start-button ()
  (let ((fixture "selftest-run.jsonl")
        (process-environment (copy-sequence process-environment)))
    (setenv "OMACS_FAKE_EXIT" "ready:37")
    (omacs-test-with-session (session fixture)
      (let ((buffer (omacs-transcript-buffer session t))
            starts)
        (unwind-protect
            (with-current-buffer buffer
              (should (omacs-test-wait-until
                       (lambda () (eq (omacs-session-activity session) 'stopped))))
              (omacs-transcript-flush)
              (should (omacs-transcript-test--contains
                       (regexp-quote "fake-omp: simulated process death at ready (exit 37)")))
              (should-not (omacs-transcript-test--contains "\\[Restart omp\\]"))
              (goto-char (omacs-transcript-test--position "[Start omp]"))
              (cl-letf (((symbol-function 'omacs-restart-session)
                         (lambda (target) (push target starts))))
                (button-activate (button-at (point)))
                (setf (omacs-session-activity session) 'starting)
                (button-activate (button-at (point))))
              (should (equal starts (list session))))
          (kill-buffer buffer))))))

(ert-deftest omacs-transcript-test-reconciles-orphaned-deltas-and-copies-source ()
  (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
    (dolist (json '("{\"type\":\"message_update\",\"messageId\":\"late\",\"message\":{\"role\":\"assistant\"},\"assistantMessageEvent\":{\"type\":\"thinking_delta\",\"contentIndex\":0,\"delta\":\"old reasoning\"}}"
                    "{\"type\":\"message_update\",\"messageId\":\"late\",\"message\":{\"role\":\"assistant\"},\"assistantMessageEvent\":{\"type\":\"text_delta\",\"contentIndex\":1,\"delta\":\"interim answer\"}}"))
      (omacs-session--receive session (json-parse-string json)))
    (should (omacs-transcript-test--contains "Thinking · 1 line"))
    (should (omacs-transcript-test--contains "^interim answer$"))
    (omacs-session--receive
     session (json-parse-string
              "{\"type\":\"message_end\",\"messageId\":\"late\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"first line\\nsecond line\"},{\"type\":\"text\",\"text\":\"# Final answer\\n\\n```sh\\nprintf hi\\n```\"}]}}"))
    (should (omacs-transcript-test--contains "Thinking · 2 lines"))
    (should-not (omacs-transcript-test--contains "interim answer\\|old reasoning"))
    (let ((omacs-show-thinking nil))
      (omacs-toggle-thinking)
      (should (omacs-transcript-test--contains "first line\nsecond line"))
      (should-not (invisible-p (omacs-transcript-test--position "first line"))))
    (let (kill-ring)
      (goto-char (omacs-transcript-test--position "# Final answer"))
      (omacs-copy)
      (should (equal (car kill-ring) "# Final answer\n\n```sh\nprintf hi\n```"))
      (goto-char (omacs-transcript-test--position "printf hi"))
      (omacs-copy)
      (should (equal (car kill-ring) "printf hi\n")))))

(ert-deftest omacs-transcript-test-second-start-drops-the-first-attempt ()
  "A `start' update inside a message voids what the first attempt streamed.
omp sends one when a provider replays a message from its first block, as
openai-codex does after a recovered stream error.  No capture holds one:
the frames follow the agent loop and the delta projection of omp 19.1.1."
  (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
    (let ((retried '(:type "toolCall" :id "retried" :name "write"
                     :arguments (:path "kept.txt" :content "x"))))
      (cl-flet* ((receive (frame)
                   (omacs-session--receive session (json-parse-string (json-serialize frame))))
                 (update (&rest event)
                   (receive `(:type "message_update" :messageId "replayed"
                              :message (:role "assistant") :assistantMessageEvent ,event))))
        (receive '(:type "message_start" :messageId "replayed"
                   :message (:role "assistant" :content [])))
        (update :type "thinking_delta" :contentIndex 0 :delta "first thought")
        (update :type "toolcall_start" :contentIndex 1
                :block '(:type "toolCall" :id "abandoned" :name "write" :arguments ()))
        (should (omacs-transcript-test--contains "^first thought\n▸ write"))
        (update :type "start" :message '(:role "assistant" :content []))
        (update :type "thinking_delta" :contentIndex 0 :delta "second thought")
        (update :type "text_delta" :contentIndex 1 :delta "second answer")
        (should (omacs-transcript-test--contains "^second thought\nsecond answer$"))
        (should-not (omacs-transcript-test--contains "first thought\\|▸ write"))
        (update :type "toolcall_end" :contentIndex 2 :toolCall retried)
        (receive `(:type "message_end" :messageId "replayed"
                   :message (:role "assistant"
                             :content [(:type "thinking" :thinking "second thought")
                                       (:type "text" :text "second answer")
                                       ,retried])))
        (should (omacs-transcript-test--contains
                 "^second thought\nsecond answer\n+▸ write +kept\\.txt"))
        (should-not (omacs-transcript-test--contains "first thought"))
        ;; The session knows only the call that the second attempt made.
        (should (equal (mapcar #'omacs-tool-call-id (omacs-session-tool-calls session))
                       '("retried")))))))

(defun omacs-transcript-test--shown-p (text &optional buffer)
  "Return non-nil if TEXT is visible in BUFFER, the current one by default."
  (with-current-buffer (or buffer (current-buffer))
    (omacs-transcript-flush)
    (save-excursion
      (goto-char (point-min))
      (and (search-forward text nil t)
           (not (invisible-p (match-beginning 0)))))))

(defun omacs-transcript-test--think (session id line)
  "Stream LINE into the thinking block of the assistant message ID of SESSION."
  (omacs-session--receive
   session
   (json-parse-string
    (json-serialize
     `(:type "message_update" :messageId ,id :message (:role "assistant")
       :assistantMessageEvent
       (:type "thinking_delta" :contentIndex 0 :delta ,(concat line "\n")))))))

(defun omacs-transcript-test--end-thinking (session id thinking)
  "End the assistant message ID of SESSION, whose thinking block is THINKING."
  (omacs-session--receive
   session
   (json-parse-string
    (json-serialize
     `(:type "message_end" :messageId ,id
       :message (:role "assistant"
                 :content [(:type "thinking" :thinking ,thinking)
                           (:type "text" :text ,(concat "Answer of " id))]))))))

(defun omacs-transcript-test--fold-open-thinking-by-hand ()
  "Fold each open thinking block of the current buffer with the fold command."
  (goto-char (point-min))
  (while (search-forward "▾ Thinking" nil t)
    (omacs-transcript-toggle-fold)))

(define-derived-mode omacs-transcript-test-child-mode omacs-transcript-mode "Child"
  "Stand in for the transcript of a sub-agent.")

(ert-deftest omacs-transcript-test-thinking-switch-covers-drawn-streaming-and-later-blocks ()
  (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
    (let ((omacs-show-thinking nil)
          (elsewhere (generate-new-buffer " *omacs-test-elsewhere*"))
          (child (generate-new-buffer " *omacs-test-child*")))
      (unwind-protect
          (cl-flet ((switch ()
                      ;; From a buffer that belongs to no project and no session.
                      (with-current-buffer elsewhere
                        (setq default-directory temporary-file-directory)
                        (omacs-toggle-thinking))))
            (with-current-buffer child
              (omacs-transcript-test-child-mode)
              (omacs-transcript-draw-messages
               child
               (list (make-omacs-message
                      :role "assistant" :turn 1
                      :data (json-parse-string
                             "{\"role\":\"assistant\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"child reasoning\"}]}")))))
            (omacs-transcript-test--think session "drawn" "drawn reasoning")
            (omacs-transcript-test--end-thinking session "drawn" "drawn reasoning")
            (omacs-transcript-test--think session "streaming" "streaming one")
            (should-not (omacs-transcript-test--shown-p "drawn reasoning"))
            (should-not (omacs-transcript-test--shown-p "streaming one"))
            (switch)
            (should (omacs-transcript-test--shown-p "drawn reasoning"))
            (should (omacs-transcript-test--shown-p "streaming one"))
            (should (omacs-transcript-test--shown-p "child reasoning" child))
            (omacs-transcript-test--think session "streaming" "streaming two")
            (should (omacs-transcript-test--shown-p "streaming two"))
            (omacs-transcript-test--end-thinking session "streaming" "streaming one\nstreaming two")
            (should (omacs-transcript-test--shown-p "streaming two"))
            (omacs-transcript-test--think session "later" "later one")
            (should (omacs-transcript-test--shown-p "later one"))
            (switch)
            (dolist (text '("drawn reasoning" "streaming two" "later one"))
              (should-not (omacs-transcript-test--shown-p text)))
            (should-not (omacs-transcript-test--shown-p "child reasoning" child))
            (omacs-transcript-test--think session "later" "later two")
            (should-not (omacs-transcript-test--shown-p "later two"))
            ;; A block opened by hand does not make the switch fold it back.
            (goto-char (omacs-transcript-test--position "Thinking · 1 line"))
            (omacs-transcript-toggle-fold)
            (should (omacs-transcript-test--shown-p "drawn reasoning"))
            (should-not (omacs-transcript-test--shown-p "streaming two"))
            (switch)
            (dolist (text '("drawn reasoning" "streaming two" "later two"))
              (should (omacs-transcript-test--shown-p text)))
            ;; Nor do blocks folded by hand make it open them again.
            (omacs-transcript-test--fold-open-thinking-by-hand)
            (should-not (omacs-transcript-test--shown-p "later two"))
            (switch)
            (omacs-transcript-test--think session "last" "last one")
            (should-not (omacs-transcript-test--shown-p "last one"))
            (should-not (omacs-transcript-test--shown-p "drawn reasoning")))
        (kill-buffer elsewhere)
        (kill-buffer child)))))

(ert-deftest omacs-transcript-test-replay-resumes-with-branch-summary ()
  (omacs-transcript-test--with-view (buffer session "sessions-summary-navigation.jsonl")
    (omacs-transcript-test--request session "fork")
    (should (omacs-test-wait-until (lambda () (not (omacs-session-sync session)))))
    (omacs-transcript-test--request session "navigate_tree"
                                    '(:entryId "3c960b73" :summarize t
                                      :customInstructions "One sentence only."))
    (should (omacs-test-wait-until (lambda () (omacs-transcript-test--contains "Branch summary"))))
    (goto-char (point-min))
    (should (looking-at-p "▸ Branch summary"))
    (should-not (omacs-transcript-test--contains "Task delegation enabled"))
    (omacs-transcript-test--key "RET")
    (should (search-forward "User explored another conversation branch" nil t))))

(ert-deftest omacs-transcript-test-draws-detached-message-list-with-chips ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let ((messages
           (mapcar (lambda (json)
                     (let ((data (json-parse-string json)))
                       (make-omacs-message :role (omacs-get data "role") :turn 1 :data data)))
                   '("{\"role\":\"compactionSummary\",\"summary\":\"Earlier context.\"}"
                     "{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"See @source.el.\"},{\"type\":\"image\",\"mimeType\":\"image/png\",\"data\":\"unused\"}]}"
                     "{\"role\":\"fileMention\",\"files\":[{\"path\":\"source.el\",\"content\":\"Do not render the file body\"}]}"
                     "{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"# Detached reply\"}]}"))))
      (omacs-transcript-draw-messages (current-buffer) messages)
      (omacs-transcript-flush)
      (goto-char (point-min))
      (should (looking-at-p "▸ Compaction summary"))
      (should (search-forward "See @source.el.\n[Image · image/png · size unknown]"))
      (should (get-text-property (omacs-transcript-test--position "@source.el") 'face))
      (should (search-forward "[@source.el]"))
      (should (search-forward "# Detached reply"))
      (should-not (omacs-transcript-test--contains "Do not render the file body"))
      (goto-char (point-min))
      (omacs-transcript-test--key "RET")
      (should (search-forward "Earlier context.")))))

(ert-deftest omacs-transcript-test-opens-last-link-from-slash-output ()
  (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
    (let ((file (expand-file-name "report.txt" omacs-test-project-directory))
          opened)
      (with-temp-file file (insert "Recorded report."))
      (omacs-transcript-note-command session "/stats")
      (omacs-session--receive session
                             (json-parse-string
                              (json-serialize
                               (list :type "command_output"
                                     :text (format "https://example.invalid/previous\nSaved to %s." file)))))
      (omacs-transcript-flush)
      (should (button-at (omacs-transcript-test--position file)))
      (cl-letf (((symbol-function 'omacs-files-visit) (lambda (path &optional _) (setq opened path))))
        (omacs-transcript-open-last-link session))
      (should (equal opened file)))))

(ert-deftest omacs-transcript-test-running-card-clock-stops-when-hidden ()
  (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
    (save-window-excursion
      (let* ((window (selected-window))
             (other (window-buffer window)))
        (set-window-buffer window buffer)
        (omacs-transcript-shell-begin session "elapsed" "Measure time")
        (should (omacs-test-wait-until
                 (lambda () (omacs-transcript-test--contains "Measure time running 0:0[1-9]"))))
        (set-window-buffer window other)
        (should (omacs-test-wait-until (lambda () (not omacs-transcript--clock))))))))

(ert-deftest omacs-transcript-test-running-clock-does-not-retry-a-failed-card ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (attempts 0)
           (card (make-omacs-element
                  :id "running" :summary (lambda (_)
                                           (cl-incf attempts)
                                           (error "Broken running summary")))))
      (omacs-transcript-add buffer card)
      (omacs-transcript-flush)
      (puthash "running" t omacs-transcript--running)
      (cl-letf (((symbol-function 'omacs-transcript--clock-needed-p) (lambda () t)))
        (dotimes (_ 3)
          (omacs-transcript--tick buffer)
          (omacs-transcript-flush)))
      (should (= attempts 1))
      (should (equal (omacs-transcript-test--text) "[Could not draw this element]\n"))
      (setf (omacs-element-summary card) (lambda (_) "Recovered running summary"))
      (omacs-transcript-refresh buffer "running" 'summary)
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text) "▾ Recovered running summary\n")))))

(ert-deftest omacs-transcript-test-draws-result-on-an-earlier-history-page ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((frames (omacs-test-fixture-frames "recorded-tools.jsonl" "in"))
           (messages (seq-keep (lambda (frame)
                                 (when (equal (omacs-get frame "type") "message_end")
                                   (let ((data (omacs-get frame "message")))
                                     (make-omacs-message :id (omacs-get frame "messageId")
                                                         :role (omacs-get data "role")
                                                         :turn 1 :data data))))
                               frames))
           (result (seq-find (lambda (message) (equal (omacs-message-role message) "toolResult")) messages))
           (id (omacs-get (omacs-message-data result) "toolCallId"))
           (assistant (seq-find (lambda (message)
                                  (seq-some (lambda (item) (equal (omacs-get item "id") id))
                                            (omacs-get (omacs-message-data message) "content")))
                                (seq-filter (lambda (message) (equal (omacs-message-role message) "assistant"))
                                            messages))))
      (omacs-transcript-draw-messages (current-buffer) (list assistant))
      (omacs-transcript-flush)
      (should (omacs-transcript-test--contains "src/main.rs lines 5–8 · outcome unknown"))
      (omacs-transcript-draw-messages (current-buffer) (list result))
      (omacs-transcript-flush)
      (goto-char (omacs-transcript-test--position "▸ read"))
      (should (looking-at-p "▸ read +.*/src/main\\.rs lines 5–8 · 8 lines ✓"))
      (omacs-transcript-toggle-fold)
      (should (search-forward "fn main()"))
      (should-not (search-forward "▸ read" nil t)))))

(defun omacs-transcript-test--play-image-turn (session)
  "Walk the recorded queue gates and play the vision turn of SESSION."
  (omacs-transcript-test--request session "follow_up" '(:message "Attachment draft"))
  (omacs-transcript-test--request session "abort_and_restore_queue")
  (omacs-transcript-test--await (omacs-session-prompt session "Play the vision turn") 'completed))

(ert-deftest omacs-transcript-test-recorded-image-tool-result-has-sized-chip ()
  (omacs-transcript-test--with-view (buffer session "sessions-image.jsonl")
    (omacs-transcript-test--play-image-turn session)
    (omacs-transcript-flush)
    (goto-char (omacs-transcript-test--position "▸ read"))
    (omacs-transcript-toggle-fold)
    (goto-char (omacs-transcript-test--position "[Image · image/webp · 138 bytes]"))
    (should-not (button-at (point)))
    (should-not (get-text-property (point) 'display))))

(ert-deftest omacs-transcript-test-image-frames-show-user-and-assistant-attachments ()
  ;; image_end and user image content follow rpc/wire/content.ts.  The
  ;; inline bytes are the attachment actually returned by sessions-image.
  (let* ((restore (seq-find (lambda (frame)
                              (equal (omacs-get frame "command") "abort_and_restore_queue"))
                            (omacs-test-fixture-frames "sessions-image.jsonl" "in")))
         (image (omacs-get restore "data" "followUp" 0 "images" 0))
         (blob (json-parse-string
                "{\"type\":\"image\",\"mimeType\":\"image/png\",\"data\":\"blob:sha256:42\",\"url\":\"https://invalid.example/inline.png\"}"))
         (user `(:role "user" :content [(:type "text" :text "Check the attachment") ,image ,blob]))
         (assistant `(:role "assistant" :content [,image]))
         (fixture (omacs-test-synthetic-fixture
                   '("out" "{\"type\":\"prompt\",\"id\":\"p\"}")
                   '("in" "{\"type\":\"response\",\"command\":\"prompt\",\"id\":\"p\",\"success\":true,\"data\":{\"agentInvoked\":true}}")
                   (list "in" `(:type "message_start" :messageId "msg-u" :message ,user))
                   (list "in" `(:type "message_end" :messageId "msg-u" :message ,user))
                   (list "in" `(:type "message_update" :messageId "msg-a" :message (:role "assistant")
                                      :assistantMessageEvent (:type "image_end" :contentIndex 0 :content ,image)))
                   (list "in" `(:type "message_end" :messageId "msg-a" :message ,assistant))
                   '("in" "{\"type\":\"prompt_result\",\"id\":\"p\",\"agentInvoked\":true,\"status\":\"completed\",\"sessionSettled\":true}"))))
    (unwind-protect
        (omacs-transcript-test--with-view (buffer session fixture)
          (omacs-transcript-test--await (omacs-session-prompt session "Show image attachments") 'completed)
          (omacs-transcript-flush)
          (goto-char (point-min))
          (should (search-forward "Check the attachment"))
          (should (search-forward "[Image · image/webp · 138 bytes]"))
          (should (search-forward "[Image · image/png · size unknown]"))
          (should-not (button-at (1- (point))))
          (should (search-forward "[Image · image/webp · 138 bytes]"))
          (should-not (search-forward "[Image" nil t)))
      (delete-file fixture))))

(ert-deftest omacs-transcript-test-compaction-button-prepends-active-history-in-batches ()
  ;; A successful compaction was not captured.  These use the get_entries
  ;; branch shape from sessions-summary-navigation and CompactionEntry from omp.
  (let ((omacs-initial-turns 1)
        (fixture (omacs-test-synthetic-fixture
                  '("in" (:type "response" :command "get_entries" :success t
                                :data (:leafId "compact"
                                       :entries
                                       [(:type "message" :id "a" :parentId :null
                                         :message (:role "user" :content "Oldest question"))
                                        (:type "message" :id "b" :parentId "a"
                                         :message (:role "user" :content "Archived question"))
                                        (:type "custom_message" :id "c" :parentId "b"
                                         :customType "private" :display :false :content "Hidden context")
                                        (:type "message" :id "d" :parentId "c"
                                         :message (:role "user" :content "Kept question"))
                                        (:type "compaction" :id "compact" :parentId "d"
                                         :timestamp "2026-11-26T19:21:40.000Z"
                                         :summary "Compact context" :firstKeptEntryId "d" :tokensBefore 5000)
                                        (:type "message" :id "other" :parentId "a"
                                         :message (:role "user" :content "Abandoned branch"))])))
                  '("in" (:type "response" :command "get_messages" :success t
                                :data (:messages
                                       [(:role "compactionSummary" :summary "Compact context"
                                         :tokensBefore 5000 :timestamp 1795720900000)
                                        (:role "user" :content "Kept question")]))))))
    (unwind-protect
        (omacs-transcript-test--with-view (buffer session fixture :continue t)
          (should (omacs-test-wait-until
                   (lambda () (omacs-transcript-test--contains "▸ Compaction summary"))))
          (should-not (omacs-transcript-test--contains "Archived question"))
          (should-not (omacs-test-received "get_entries"))
          (goto-char (omacs-transcript-test--position "▸ Compaction summary"))
          (omacs-transcript-test--key "RET")
          (goto-char (omacs-transcript-test--position "[Load full history]"))
          (omacs-transcript-test--key "RET")
          (should (omacs-test-wait-until (lambda () (omacs-transcript-test--contains "Archived question"))))
          (should-not (omacs-transcript-test--contains "Oldest question"))
          (goto-char (omacs-transcript-test--position "[Load earlier archived turns]"))
          (omacs-transcript-test--key "RET")
          (goto-char (point-min))
          (dolist (text '("Oldest question" "Archived question" "Compaction summary"
                          "Full history shown above" "Compact context" "Kept question"))
            (should (search-forward text nil t)))
          (should-not (search-forward "Kept question" nil t))
          (should-not (omacs-transcript-test--contains "Hidden context\\|Abandoned branch"))
          (should (= 1 (length (omacs-test-received "get_entries")))))
      (delete-file fixture))))

(ert-deftest omacs-transcript-test-irc-card-uses-peer-text-without-journal-duplicate ()
  ;; irc:relay's body and irc:incoming's message/id reflect irc/bus.ts
  ;; and session/irc-bridge.ts respectively; neither was recorded.
  (let* ((incoming '(:role "custom" :customType "irc:incoming" :display t :timestamp 1795720900000
                           :content "<envelope>" :details (:id "note" :from "Helper" :message "The tests passed")))
         (fixture (omacs-test-synthetic-fixture
                   '("out" "{\"type\":\"prompt\",\"id\":\"p\"}")
                   '("in" "{\"type\":\"response\",\"command\":\"prompt\",\"id\":\"p\",\"success\":true,\"data\":{\"agentInvoked\":true}}")
                   '("in" "{\"type\":\"irc_message\",\"message\":{\"role\":\"custom\",\"customType\":\"irc:relay\",\"display\":true,\"details\":{\"from\":\"Scout\",\"to\":\"Fixer\",\"body\":\"Found the file\"}}}")
                   (list "in" `(:type "irc_message" :message ,incoming))
                   (list "in" `(:type "message_end" :messageId "msg-irc" :message ,incoming))
                   '("in" "{\"type\":\"irc_message\",\"message\":{\"role\":\"custom\",\"customType\":\"irc:incoming\",\"display\":false,\"details\":{\"id\":\"hidden\",\"from\":\"Parent\",\"message\":\"private instructions\"}}}")
                   '("in" "{\"type\":\"prompt_result\",\"id\":\"p\",\"agentInvoked\":true,\"status\":\"completed\",\"sessionSettled\":true}"))))
    (unwind-protect
        (omacs-transcript-test--with-view (buffer session fixture)
          (omacs-transcript-test--await (omacs-session-prompt session "Replay peer messages") 'completed)
          (omacs-transcript-flush)
          (dolist (row '(("▸ IRC · Scout → Fixer" . "Found the file")
                         ("▸ IRC · Helper → main" . "The tests passed")))
            (goto-char (omacs-transcript-test--position (car row)))
            (omacs-transcript-test--key "RET")
            (should (search-forward (cdr row)))
            (should (= 1 (how-many (regexp-quote (cdr row)) (point-min) (point-max)))))
          (should-not (omacs-transcript-test--contains "<envelope>\\|private instructions\\|irc:incoming")))
      (delete-file fixture))))

(ert-deftest omacs-transcript-test-updates-provider-usage-limit-after-runs ()
  ;; UsageLimitState's wrap-up stage is from session/usage-limit.ts;
  ;; the recorded provider used for the fixture has no limit lane.
  (let* ((state (omacs-get (seq-find (lambda (frame) (equal (omacs-get frame "command") "get_state"))
                                    (omacs-test-fixture-frames "host-ui-startup.jsonl" "in"))
                           "data"))
         (limited (copy-hash-table state))
         fixture)
    (puthash "usageLimit" (json-parse-string "{\"stage\":\"wrap_up\",\"extraUsage\":false}") limited)
    (setq fixture (omacs-test-synthetic-fixture
                   '("out" "{\"type\":\"prompt\",\"id\":\"p1\"}")
                   '("in" "{\"type\":\"response\",\"command\":\"prompt\",\"id\":\"p1\",\"success\":true,\"data\":{\"agentInvoked\":true}}")
                   (list "in" `(:type "response" :command "get_state" :success t :data ,limited))
                   '("in" "{\"type\":\"agent_end\",\"messages\":[]}")
                   '("in" "{\"type\":\"prompt_result\",\"id\":\"p1\",\"agentInvoked\":true,\"status\":\"completed\",\"sessionSettled\":true}")
                   '("out" "{\"type\":\"prompt\",\"id\":\"p2\"}")
                   '("in" "{\"type\":\"response\",\"command\":\"prompt\",\"id\":\"p2\",\"success\":true,\"data\":{\"agentInvoked\":true}}")
                   (list "in" `(:type "response" :command "get_state" :success t :data ,state))
                   '("in" "{\"type\":\"agent_end\",\"messages\":[]}")
                   '("in" "{\"type\":\"prompt_result\",\"id\":\"p2\",\"agentInvoked\":true,\"status\":\"completed\",\"sessionSettled\":true}")))
    (unwind-protect
        (omacs-transcript-test--with-view (buffer session fixture)
          (should-not (string-search "Limit:" (omacs-transcript-test--header)))
          (omacs-transcript-test--await (omacs-session-prompt session "Reach the wrap-up limit") 'completed)
          (should (omacs-test-wait-until (lambda () (string-search "Limit: wrap-up" (omacs-transcript-test--header)))))
          (omacs-transcript-test--await (omacs-session-prompt session "Reset the usage limit") 'completed)
          (should (omacs-test-wait-until (lambda () (not (string-search "Limit:" (omacs-transcript-test--header)))))))
      (delete-file fixture))))

(ert-deftest omacs-transcript-test-render-error-isolates-the-card-from-the-rest-of-the-flush ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (bad-body (lambda (_) (insert "orphaned text\n") (error "Broken card")))
           (first (omacs-transcript-test--card "bad add" :body bad-body))
           (second (omacs-transcript-test--card "bad refresh" :body (lambda (_) (insert "Old body\n"))))
           (reply (make-omacs-element :id "reply" :kind 'assistant)))
      (omacs-transcript-add buffer second)
      (omacs-transcript-add buffer reply)
      (omacs-transcript-append buffer "reply" "First")
      (omacs-transcript-flush)
      (setf (omacs-element-body second) bad-body)
      (omacs-transcript-add buffer first "reply")
      (omacs-transcript-refresh buffer "bad refresh" 'body)
      (omacs-transcript-set-footer buffer 'bad (lambda () (funcall bad-body nil)))
      (omacs-transcript-append buffer "reply" " and ")
      (omacs-transcript-append buffer "reply" "authoritative end")
      (omacs-transcript-close buffer "reply")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text)
                     (concat "[Could not draw this element]\n"
                             "[Could not draw this element]\n"
                             "First and authoritative end\n")))
      (should (eq second (omacs-transcript-element-at (point-min))))
      (should (eq first (omacs-transcript-element-at
                         (save-excursion (goto-char (point-min)) (forward-line) (point)))))
      (should (eq (get-text-property (point-min) 'face) 'omacs-transcript-muted))
      (should (with-current-buffer "*omacs-log*"
                (save-excursion (goto-char (point-max)) (search-backward "Broken card" nil t))))
      (setf (omacs-element-body second) (lambda (_) (insert "Recovered body\n"))
            (omacs-element-body first) (lambda (_) (insert "Recovered add\n")))
      (omacs-transcript-refresh buffer "bad refresh" 'body)
      (omacs-transcript-refresh buffer "bad add")
      (omacs-transcript-append buffer "reply" " extra")
      (omacs-transcript-flush)
      (should (equal (omacs-transcript-test--text)
                     "▾ bad refresh\nRecovered body\n▾ bad add\nRecovered add\nFirst and authoritative end\n")))))

(ert-deftest omacs-transcript-test-unfold-retries-a-failed-closed-card ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (fail t)
           (card (omacs-transcript-test--card
                  "folded" :folded t
                  :body (lambda (_)
                          (insert "Card body\n")
                          (when fail (error "Unfold failed"))))))
      (omacs-transcript-add buffer card)
      (omacs-transcript-close buffer "folded")
      (omacs-transcript-add buffer (make-omacs-element
                                    :id "later" :body (lambda (_) (insert "Later\n"))))
      (omacs-transcript-flush)
      (goto-char (point-min))
      (omacs-transcript-toggle-fold)
      (should (equal (omacs-transcript-test--text) "[Could not draw this element]\nLater\n"))
      (should (eq card (omacs-transcript-element-at (point-min))))
      (setq fail nil)
      (goto-char (point-min))
      (omacs-transcript-toggle-fold)
      (should (equal (omacs-transcript-test--text) "▾ folded\nCard body\nLater\n")))))

(ert-deftest omacs-transcript-test-decoration-error-keeps-text-and-final-message-repairs-it ()
  (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
    (let* ((opener "```elisp\n")
           (tail "(+ 1 2)\n```\n# First line\n# Broken line\n# Last line\n")
           (text (concat opener tail))
           (scheduled 0)
           (schedule (symbol-function 'omacs-markdown--fontify-closed-fence))
           (decorate (symbol-function 'omacs-markdown--line))
           (delta `(:type "message_update" :messageId "reply" :message (:role "assistant")
                    :assistantMessageEvent (:type "text_delta" :contentIndex 0 :delta ,opener)))
           (final `(:type "message_end" :messageId "reply"
                    :message (:role "assistant" :content [(:type "text" :text ,text)]))))
      (omacs-session--receive session (json-parse-string (json-serialize delta)))
      (omacs-transcript-flush)
      (setf (plist-get (plist-get delta :assistantMessageEvent) :delta) tail)
      (cl-letf (((symbol-function 'omacs-markdown--line)
                 (lambda (beg end next state)
                   (funcall decorate beg end next state)
                   (when (string-prefix-p "# Broken" (buffer-substring-no-properties beg end))
                     (error "Invalid line decoration"))))
                ((symbol-function 'omacs-markdown--fontify-closed-fence)
                 (lambda (fence beg)
                   (cl-incf scheduled)
                   (funcall schedule fence beg))))
        (omacs-session--receive session (json-parse-string (json-serialize delta)))
        (omacs-transcript-flush))
      (should (string-suffix-p text (omacs-transcript-test--text)))
      (should (= scheduled 1))
      (let* ((first (omacs-transcript-test--position "(+ 1 2)"))
             (fence (omacs-markdown-code-block-at first)))
        (should (equal fence (list first (+ first 8) "elisp"))))
      (dolist (line '("# First" "# Last"))
        (should (get-text-property (omacs-transcript-test--position line) 'face)))
      (should-not (get-text-property (omacs-transcript-test--position "# Broken") 'face))
      (omacs-session--receive session (json-parse-string (json-serialize final)))
      (omacs-transcript-flush)
      (should (get-text-property (omacs-transcript-test--position "# Broken") 'face))
      (should (= 1 (how-many "# Broken line" (point-min) (point-max)))))))

(ert-deftest omacs-transcript-test-authoritative-message-recovers-failed-stream-start ()
  (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
    (let* ((text "Recovered from the final reply")
           (delta `(:type "message_update" :messageId "repair" :message (:role "assistant")
                    :assistantMessageEvent (:type "text_delta" :contentIndex 0 :delta ,text)))
           (final `(:type "message_end" :messageId "repair"
                    :message (:role "assistant" :content [(:type "text" :text ,text)]))))
      (cl-letf (((symbol-function 'omacs-markdown-make-state)
                 (lambda (&optional _directory) (error "Could not start Markdown"))))
        (omacs-session--receive session (json-parse-string (json-serialize delta)))
        (omacs-transcript-flush))
      (let ((position (omacs-transcript-test--position "[Could not draw this element]")))
        (should (equal (omacs-element-id (omacs-transcript-element-at position)) "repair/0")))
      (omacs-session--receive session (json-parse-string (json-serialize final)))
      (omacs-transcript-flush)
      (should (string-search text (omacs-transcript-test--text)))
      (should-not (string-search "[Could not draw this element]" (omacs-transcript-test--text)))
      (should (= 1 (how-many text (point-min) (point-max)))))))

(ert-deftest omacs-transcript-test-can-recreate-a-view-before-ready ()
  (omacs-test-with-session (session "selftest-run.jsonl")
    (let ((first (omacs-transcript-buffer session t))
          second)
      (unwind-protect
          (progn
            (should-not (omacs-test-ready-p session))
            (kill-buffer first)
            (setq second (omacs-transcript-buffer session t))
            (should (buffer-live-p second))
            (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
            (omacs-transcript-test--await (omacs-session-prompt session "Reply pong") 'completed)
            (with-current-buffer second
              (omacs-transcript-flush)
              (should (string-search "pong" (omacs-transcript-test--text)))))
        (when (buffer-live-p second) (kill-buffer second))
        (when (buffer-live-p first) (kill-buffer first))))))

(ert-deftest omacs-transcript-test-review-falls-back-to-main-turn-only ()
  (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
    (omacs-transcript-test--await (omacs-session-prompt session "Reply pong") 'completed)
    (omacs-transcript-flush)
    (goto-char (point-max))
    (search-backward "pong")
    (let (review)
      (cl-letf (((symbol-function 'omacs-review-turn)
                 (lambda (owner turn) (setq review (cons owner turn)))))
        (omacs-transcript-test--key "=")
        (should (equal review (cons session (omacs-session-turn session))))
        (setq omacs-buffer-kind 'agent
              review nil)
        (should-error (omacs-transcript-test--key "=") :type 'user-error)
        (should-not review)))))

(ert-deftest omacs-transcript-test-a-single-long-tool-output-line-is-elided ()
  (with-temp-buffer
    (omacs-transcript-mode)
    (let* ((buffer (current-buffer))
           (line (concat "start:" (make-string 45000 ?a) ":kept end"))
           (card (omacs-transcript-test--card "Long output" :body (lambda (_) (insert line)))))
      (omacs-transcript-add buffer card)
      (omacs-transcript-flush)
      (should (< (buffer-size) 33000))
      (should (omacs-transcript-test--position "start:"))
      (should (omacs-transcript-test--position ":kept end"))
      (goto-char (omacs-transcript-test--position "[Show omitted output]"))
      (omacs-transcript-test--key "RET")
      (should (string-search line (omacs-transcript-test--text))))))

(ert-deftest omacs-transcript-test-slash-output-only-links-existing-project-paths ()
  (let* ((root (make-temp-file "omacs-slash-" t))
         (project (file-name-as-directory (expand-file-name "project" root)))
         (inside (expand-file-name "inside" project))
         (outside (expand-file-name "outside" root))
         (escape (expand-file-name "escape" project))
         (remote "/ssh:host:/not-a-file")
         (nul (concat project "nul\0name")))
    (unwind-protect
        (progn
          (make-directory project)
          (dolist (file (list inside outside)) (write-region "" nil file))
          (make-symbolic-link outside escape)
          (with-temp-buffer
            (omacs-transcript-mode)
            (setq default-directory project)
            (let* ((exists (symbol-function 'file-exists-p))
                   (output (string-join (list inside outside escape remote nul) "\n"))
                   (card (omacs-transcript--command-element "/dump" 1)))
              (setf (cdr (omacs-element-data card)) (list output)
                    (omacs-element-folded card) nil)
              (cl-letf (((symbol-function 'file-exists-p)
                         (lambda (file)
                           (should-not (member file (list outside remote nul)))
                           (funcall exists file))))
                (omacs-transcript-add (current-buffer) card)
                (omacs-transcript-flush))
              (should (button-at (omacs-transcript-test--position inside)))
              (dolist (file (list outside escape remote nul))
                (should-not (button-at (omacs-transcript-test--position file)))))))
      (delete-directory root t))))

(ert-deftest omacs-transcript-test-opening-mid-message-keeps-early-text-before-existing-tools ()
  (omacs-test-with-session (session "selftest-run.jsonl")
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (let* ((call '(:type "toolCall" :id "call" :name "read" :arguments (:path "ordered.txt")))
           (open `(:type "message_update" :messageId "a" :message (:role "assistant")
                   :assistantMessageEvent (:type "toolcall_end" :contentIndex 1 :toolCall ,call)))
           (text '(:type "message_update" :messageId "a" :message (:role "assistant")
                   :assistantMessageEvent (:type "text_delta" :contentIndex 0 :delta "Before the call")))
           (end `(:type "message_end" :messageId "a"
                  :message (:role "assistant" :content [(:type "text" :text "Before the call") ,call])))
           buffer)
      (unwind-protect
          (progn
            (omacs-session--handle-frame session (json-parse-string (json-serialize open)))
            (setq buffer (omacs-transcript-buffer session t))
            (with-current-buffer buffer
              (omacs-transcript-flush)
              (should (omacs-transcript-test--position "ordered.txt"))
              (omacs-session--handle-frame session (json-parse-string (json-serialize text)))
              (omacs-transcript-flush)
              (should (< (omacs-transcript-test--position "Before the call")
                         (omacs-transcript-test--position "ordered.txt")))
              (omacs-session--handle-frame session (json-parse-string (json-serialize end)))
              (omacs-transcript-flush)
              (should (< (omacs-transcript-test--position "Before the call")
                         (omacs-transcript-test--position "ordered.txt")))
              (should (= (how-many "Before the call" (point-min) (point-max)) 1))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest omacs-transcript-test-equal-final-user-and-image-data-do-not-redraw ()
  (omacs-transcript-test--with-view (buffer session "selftest-run.jsonl")
    (let* ((message '(:role "user" :content "Same user message\n\n"))
           (image '(:type "image" :mimeType "image/png" :data "blob:sha256:123"))
           (frames (list (cons `(:type "message_start" :messageId "u" :message ,message)
                               `(:type "message_end" :messageId "u" :message ,message))
                         (cons `(:type "message_update" :messageId "a" :message (:role "assistant")
                                 :assistantMessageEvent (:type "image_end" :contentIndex 0 :content ,image))
                               `(:type "message_end" :messageId "a"
                                 :message (:role "assistant" :content [,image]))))))
      (dolist (pair frames)
        (omacs-session--handle-frame session (json-parse-string (json-serialize (car pair))))
        (omacs-transcript-flush)
        (let ((tick (buffer-chars-modified-tick)))
          (omacs-session--handle-frame session (json-parse-string (json-serialize (cdr pair))))
          (omacs-transcript-flush)
          (should (= tick (buffer-chars-modified-tick))))))))

(provide 'omacs-transcript-test)

;;; omacs-transcript-test.el ends here
