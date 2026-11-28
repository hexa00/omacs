;;; omacs-layout-windows-test.el --- Conversation layout on a real frame  -*- lexical-binding: t; -*-
;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;;
;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Exercise omacs commands and the actual windows they leave behind.

;;; Code:

(require 'ert)
(require 'omacs-test)
(require 'omacs-windows-test)

(defmacro omacs-layout-test--with-fixture (fixture &rest body)
  (declare (indent 1))
  `(let ((display-buffer-alist nil)
         (display-buffer-overriding-action nil)
         (window-sides-slots '(nil nil nil nil))
         (source (generate-new-buffer "omacs-layout-test source")))
     (unwind-protect
         (save-window-excursion
           (omacs-test-with-session (session ,fixture)
             (let ((code (selected-window)))
               (switch-to-buffer source)
               (setq-local default-directory omacs-test-project-directory)
               (insert "First line\nSecond line\nThird line\n")
               (set-buffer-modified-p nil)
               (unwind-protect
                   (progn ,@body)
                 (omacs-test--cleanup-session session)
                 (dolist (buffer (list (omacs-transcript-buffer session)
                                      (omacs-composer-buffer session)))
                   (when (buffer-live-p buffer)
                     (kill-buffer buffer)))))))
       (kill-buffer source))))

(defmacro omacs-layout-test--with-session (&rest body)
  (declare (indent 0))
  `(omacs-layout-test--with-fixture "selftest-run.jsonl" ,@body))

(defun omacs-layout-test--frame-pixel-width ()
  (window-pixel-width (frame-root-window)))

(defun omacs-layout-test--check-pair (session layout)
  (pcase-let* ((`(,transcript . ,composer) (omacs-conversation-windows session))
               (output-edges (window-pixel-edges transcript))
               (input-edges (window-pixel-edges composer)))
    (should (eq (window-buffer transcript) (omacs-transcript-buffer session)))
    (should (eq (window-buffer composer) (omacs-composer-buffer session)))
    (should (= (nth 0 output-edges) (nth 0 input-edges)))
    (should (= (nth 2 output-edges) (nth 2 input-edges)))
    (should (= (nth 3 output-edges) (nth 1 input-edges)))
    (should (= (window-total-height composer) (if (eq layout 'bottom) 6 8)))
    (if (eq layout 'here)
        (dolist (window (list transcript composer))
          (should-not (window-parameter window 'window-side))
          (should-not (window-dedicated-p window)))
      (dolist (window (list transcript composer))
        (should (eq (window-parameter window 'window-side) layout)))
      (pcase layout
        ((or 'left 'right)
         (should (<= (abs (- (window-pixel-width transcript)
                             (* (omacs-layout-test--frame-pixel-width)
                                omacs-conversation-width)))
                     (frame-char-width))))
        ('bottom
         (should (= (window-pixel-width composer) (omacs-layout-test--frame-pixel-width)))
         (should (<= (abs (- (window-total-height transcript) 18)) 2)))))
    (cons transcript composer)))

(defun omacs-layout-test--toggle-layout (layout)
  (omacs-layout-test--with-session
    (let* ((omacs-layout layout)
           (other-buffer (omacs-window-test--buffer "layout-other"))
           (other (split-window code nil 'right)))
      (unwind-protect
          (progn
            (set-window-buffer other other-buffer)
            (select-window code)
            (goto-char 4)
            (should (equal (omacs-show-conversation session)
                           (omacs-layout-test--check-pair session layout)))
            (should (eq (selected-window) code))
            (should (eq (window-buffer other) other-buffer))
            (unless (eq layout 'here)
              (should (eq (window-buffer code) source)))
            (omacs-composer-set-text session "an unsent draft")
            (omacs-hide-conversation session)
            (should (equal (omacs-conversation-windows session) '(nil)))
            (should (eq (window-buffer code) source))
            (should (= (window-point code) 4))
            (should (eq (window-buffer other) other-buffer))
            (omacs-toggle)
            (let ((pair (omacs-layout-test--check-pair session layout)))
              (should (eq (selected-window) (cdr pair)))
              (should (equal (omacs-composer-text session) "an unsent draft"))
              (select-window other)
              (with-current-buffer source (omacs-toggle))
              (should (eq (selected-window) (cdr pair)))
              (omacs-toggle)
              (should (eq (selected-window) other)))
            (should (eq (window-buffer code) source))
            (should (eq (window-buffer other) other-buffer))
            (should (omacs-session-live-p session)))
        (kill-buffer other-buffer)))))

(dolist (layout '(left right bottom here))
  (ert-set-test
   (intern (format "omacs-window-pair-%s-toggle-lifecycle" layout))
   (make-ert-test :name (intern (format "omacs-window-pair-%s-toggle-lifecycle" layout))
                  :body (lambda () (omacs-layout-test--toggle-layout layout)))))

(ert-deftest omacs-window-pair-here-first-file-visit ()
  (omacs-layout-test--with-session
    (let* ((omacs-layout 'left)
           (display-buffer-alist '(("\\`\\*omacs-\\(?:transcript\\|composer\\):"
                                    display-buffer-no-window (allow-no-window . t))))
           (file (expand-file-name "first.txt" omacs-test-project-directory)))
      (with-temp-file file (insert "first\nsecond\n"))
      (unwind-protect
          (progn
            (omacs-here)
            (pcase-let ((`(,transcript . ,composer) (omacs-layout-test--check-pair session 'here)))
              (should (eq (selected-window) composer))
              (should (eq transcript code))
              (let* ((composer-edges (window-pixel-edges composer))
                     (receiver (omacs-files-visit file 2)))
                (omacs-window-test--at-file receiver file 2)
                (should (= (nth 0 (window-pixel-edges receiver))
                           (nth 2 (window-pixel-edges transcript))))
                (should (= (nth 3 (window-pixel-edges receiver)) (nth 1 composer-edges)))
                (should (equal (window-pixel-edges composer) composer-edges))
                (select-window transcript)
                (omacs-toggle)
                (should (eq (selected-window) code))
                (should (eq (window-buffer code) source))
                (omacs-window-test--at-file receiver file 2))))
        (when-let* ((buffer (get-file-buffer file)))
          (kill-buffer buffer))))))

(ert-deftest omacs-window-pair-repair-from-either-full-frame-view ()
  (dolist (layout '(left right bottom here))
    (dolist (kind '(transcript composer))
      (omacs-layout-test--with-session
        (let* ((omacs-layout layout)
               (pair (omacs-show-conversation session))
               (buffer (window-buffer (if (eq kind 'transcript) (car pair) (cdr pair)))))
          ;; Reproduce the state left by a third-party single-window command.
          (select-window code)
          (let ((ignore-window-parameters t))
            (delete-other-windows))
          (switch-to-buffer buffer)
          (should (= (omacs-window-test--count) 1))
          (omacs-toggle)
          (let ((repaired (omacs-layout-test--check-pair session layout)))
            (should (eq (selected-window) (cdr repaired)))
            (unless (eq layout 'here)
              (should (eq (window-buffer code) source))))
          (omacs-toggle)
          (should (eq (window-buffer code) source)))))))

(ert-deftest omacs-window-pair-repair-from-raised-or-deleted-view ()
  (omacs-layout-test--with-session
    (let* ((omacs-layout 'right)
           (pair (omacs-show-conversation session))
           (output (window-buffer (car pair))))
      (delete-window (car pair))
      (switch-to-buffer output)
      (omacs-toggle)
      (should (eq (window-buffer code) source))
      (should (eq (selected-window) (cdr (omacs-layout-test--check-pair session 'right))))
      (delete-window (selected-window))
      (omacs-toggle)
      (should (eq (selected-window) (cdr (omacs-layout-test--check-pair session 'right))))
      (omacs-composer-set-text session "remember my draft")
      (kill-buffer (omacs-composer-buffer session))
      (omacs-toggle)
      (should (eq (selected-window) (cdr (omacs-layout-test--check-pair session 'right))))
      (should (equal (omacs-composer-text session) "remember my draft")))))

(ert-deftest omacs-window-pair-c-x-1-from-code-keeps-popup-pair ()
  (dolist (layout '(left right bottom))
    (omacs-layout-test--with-session
      (let* ((other (split-window code nil 'right))
             (pair (omacs-show-conversation session layout)))
        ;; Doom resets its parameters when reopening popups.
        (dolist (window (list (car pair) (cdr pair)))
          (with-selected-window window
            (set-window-parameter window 'no-delete-other-windows nil)
            (set-window-parameter window 'delete-other-windows #'ignore)
            (omacs-popup-window-parameters-h)))
        (select-window code)
        (call-interactively (key-binding (kbd "C-x 1")))
        (should-not (window-live-p other))
        (should (eq (selected-window) code))
        (should (eq (window-buffer code) source))
        (should (equal (omacs-layout-test--check-pair session layout) pair))
        (call-interactively (key-binding (kbd "C-x o")))
        (should (eq (selected-window) code))
        (select-window (car pair))
        (call-interactively (key-binding (kbd "C-x o")))
        (should (eq (selected-window) code))))))

(ert-deftest omacs-window-pair-c-x-1-from-either-view-keeps-only-the-pair ()
  (dolist (layout '(left right bottom here))
    (dolist (kind '(transcript composer))
      (omacs-layout-test--with-session
        (let* ((omacs-layout layout)
               (other (split-window code nil 'right))
               (alt (omacs-window-test--buffer "layout-last-code"))
               (pair (omacs-show-conversation session)))
          (unwind-protect
              (progn
                (set-window-buffer other alt)
                (select-window other)
                (goto-char 5)
                (select-window (if (eq kind 'transcript) (car pair) (cdr pair)))
                (call-interactively (key-binding (kbd "C-x 1")))
                (should (= (omacs-window-test--count) 2))
                (let ((maximized (omacs-layout-test--check-pair session 'here)))
                  (should (= (window-pixel-width (cdr maximized))
                             (omacs-layout-test--frame-pixel-width)))
                  (should (eq (selected-window)
                              (if (eq kind 'transcript) (car maximized) (cdr maximized)))))
                (omacs-toggle)
                (should (= (omacs-window-test--count) 1))
                (should (eq (window-buffer (selected-window)) alt))
                (should (= (window-point (selected-window)) 5)))
            (kill-buffer alt)))))))

(ert-deftest omacs-window-pair-display-rules-can-place-both-views ()
  (omacs-layout-test--with-session
    (let* ((display-buffer-alist
            '(("\\`\\*omacs-transcript:" display-buffer-in-side-window
               (side . right) (slot . 0) (window-width . 0.28))
              ("\\`\\*omacs-composer:" display-buffer-in-side-window
               (side . right) (slot . 1))))
           (pair (omacs-show-conversation session 'left)))
      (dolist (window (list (car pair) (cdr pair)))
        (should (eq (window-parameter window 'window-side) 'right)))
      (should (<= (abs (- (window-pixel-width (car pair))
                          (* (omacs-layout-test--frame-pixel-width) 0.28)))
                  (frame-char-width)))
      (should (= (window-total-height (cdr pair)) 8))
      (should (eq (selected-window) code))
      (should (eq (window-buffer code) source)))))

(ert-deftest omacs-window-pair-two-live-sessions-the-last-shown-is-current ()
  (dolist (omacs-layout '(left right bottom))
    (omacs-layout-test--with-session
      (let* ((process-environment (copy-sequence process-environment))
             (display-buffer-alist
              (when (eq omacs-layout 'left)
                '(("\\`\\*omacs-transcript:" display-buffer-in-side-window
                   (side . left) (slot . 0) (window-width . 0.42))
                  ("\\`\\*omacs-composer:" display-buffer-in-side-window
                   (side . left) (slot . 1)))))
             (second (progn
                       (setenv "OMACS_FAKE_LOG"
                               (expand-file-name "second-received.jsonl"
                                                 omacs-test-project-directory))
                       (omacs-session-start omacs-test-project-directory))))
        (unwind-protect
            (progn
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
              (should (omacs-test-wait-until (lambda () (omacs-test-ready-p second))))
              (let ((first-pair (omacs-show-conversation session))
                    (second-pair (omacs-show-conversation second)))
                (should (= (omacs-window-test--count) 5))
                (should (eq (omacs-session-current) second))
                (omacs-toggle)
                (should (eq (selected-window) (cdr second-pair)))
                (omacs-toggle)
                (should (eq (selected-window) code))
                (should (equal (omacs-conversation-windows session) first-pair))
                (should (equal (omacs-conversation-windows second) '(nil)))
                (omacs-show-conversation session)
                (should (omacs-session-live-p session))
                (should (eq (omacs-session-current) session))
                (omacs-toggle)
                (should (eq (selected-window) (cdr first-pair)))
                (should (omacs-session-live-p second))))
          (omacs-test--cleanup-session second)
          (dolist (buffer (list (omacs-transcript-buffer second) (omacs-composer-buffer second)))
            (when (buffer-live-p buffer)
              (kill-buffer buffer))))))))

(ert-deftest omacs-window-pair-auxiliary-stacks-below-the-code ()
  (dolist (layout '(left bottom))
    (omacs-layout-test--with-session
      (let* ((pair (omacs-show-conversation session layout))
             (transcript-top (nth 1 (window-pixel-edges (car pair))))
             (composer-bottom (nth 3 (window-pixel-edges (cdr pair))))
             (buffer (omacs-window-test--buffer "layout-auxiliary" 'files)))
        (unwind-protect
            (let* ((window (omacs-display-auxiliary buffer))
                   (edges (window-pixel-edges window))
                   (code-edges (window-pixel-edges code)))
              (should (eq (selected-window) window))
              (should (eq (window-buffer window) buffer))
              (should (eq (window-parameter window 'window-side) 'omacs-auxiliary))
              (should (< (window-total-height window) (/ (frame-height) 2)))
              (should (= (nth 0 edges) (nth 0 code-edges)))
              (should (= (nth 2 edges) (nth 2 code-edges)))
              (should (= (nth 1 edges) (nth 3 code-edges)))
              (when (eq layout 'left)
                (should (= (nth 1 (window-pixel-edges (car pair))) transcript-top))
                (should (= (nth 3 (window-pixel-edges (cdr pair))) composer-bottom)))
              (should (eq (window-buffer code) source))
              (should (equal (omacs-conversation-windows session) pair))
              (should (eq (omacs-display-auxiliary buffer) window)))
          (kill-buffer buffer))))))

(ert-deftest omacs-window-pair-auxiliary-stacking-preserves-window-heights ()
  (omacs-layout-test--with-session
    (omacs-show-conversation session 'left)
    (let ((files (omacs-window-test--buffer "layout-auxiliary-files" 'files))
          (agents (omacs-window-test--buffer "layout-auxiliary-agents" 'agents))
          (height (round (* 0.3 (window-total-height (frame-root-window))))))
      (unwind-protect
          (let* ((lower (omacs-display-auxiliary files))
                 (lower-height (window-total-height lower))
                 (upper (omacs-display-auxiliary agents))
                 (upper-height (window-total-height upper))
                 (lower-edges (window-pixel-edges lower))
                 (upper-edges (window-pixel-edges upper))
                 (code-edges (window-pixel-edges code))
                 (code-height (window-total-height code)))
            (should (= lower-height height))
            (should (= upper-height height))
            (should (= (window-total-height lower) lower-height))
            (should (= (nth 0 upper-edges) (nth 0 lower-edges) (nth 0 code-edges)))
            (should (= (nth 2 upper-edges) (nth 2 lower-edges) (nth 2 code-edges)))
            (should (= (nth 3 upper-edges) (nth 1 lower-edges)))
            (should (= (nth 1 upper-edges) (nth 3 code-edges)))
            (omacs-close-auxiliary files)
            (should-not (window-live-p lower))
            (should (= (window-total-height upper) upper-height))
            (should (= (nth 3 (window-pixel-edges upper))
                       (nth 3 (window-pixel-edges (frame-root-window)))))
            (should (= (window-total-height code) (+ code-height lower-height))))
        (when (buffer-live-p files)
          (kill-buffer files))
        (kill-buffer agents)))))

(ert-deftest omacs-window-pair-full-auxiliary-stack-replaces-its-top ()
  (omacs-layout-test--with-session
    (omacs-show-conversation session 'left)
    (let (buffers)
      (unwind-protect
          (progn
            (dotimes (index 8)
              (let* ((buffer (omacs-window-test--buffer (format "layout-full-%d" index) 'files))
                     (window (progn
                               (push buffer buffers)
                               (omacs-display-auxiliary buffer))))
                (should (eq (window-buffer window) buffer))
                (should (eq (selected-window) window))
                (should (= (nth 1 (window-pixel-edges window))
                           (nth 3 (window-pixel-edges code))))
                (should (>= (window-total-height code) window-min-height))
                (should (>= (window-total-height window) window-min-height))))
            (should (eq (window-buffer code) source))
            ;; The last ones had no room and took the top window in turn.
            (should (< (length (seq-filter #'get-buffer-window buffers)) 8))
            ;; Closing one of those brings back the buffer it replaced.
            (let ((top (get-buffer-window (car buffers))))
              (omacs-close-auxiliary (car buffers))
              (should (eq (window-buffer top) (cadr buffers)))
              (should (window-dedicated-p top))
              (should (eq (window-parameter top 'window-side) 'omacs-auxiliary))))
        (dolist (buffer buffers)
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))))))

(ert-deftest omacs-window-pair-closing-auxiliary-returns-to-its-origin ()
  (dolist (layout '(left bottom))
    (omacs-layout-test--with-session
      (let* ((pair (omacs-show-conversation session layout))
             (composer (cdr pair))
             (buffer (omacs-window-test--buffer "layout-auxiliary-close" 'form)))
        (unwind-protect
            (progn
              ;; Doom marks the conversation windows this way, and Emacs then
              ;; passes them over when it picks a window after deleting one.
              (set-window-parameter composer 'no-other-window t)
              (select-window composer)
              (let ((window (omacs-display-auxiliary buffer)))
                (should (eq (selected-window) window))
                (omacs-close-auxiliary buffer)
                (should-not (buffer-live-p buffer))
                (should-not (window-live-p window))
                (should (eq (selected-window) composer))
                (should (eq (window-buffer code) source))
                (should (equal (omacs-conversation-windows session) pair))))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))))))

(defun omacs-layout-test--question (session id)
  "Make SESSION receive a form question with ID.
The frame has the four fields of the recorded ones in host-ui-forms.jsonl."
  (omacs-session--receive
   session
   (json-parse-string
    (json-serialize
     `(:type "extension_ui_request" :id ,id :method "form"
       :html ,(concat "<form><p>Which one?</p><label>"
                      "<input type=\"radio\" name=\"pick\" value=\"a\">A</label></form>"))))))

(defun omacs-layout-test--form (session)
  "Return the live form buffer of SESSION's oldest open request, or nil."
  (when-let* ((request (car (omacs-dialog-requests session)))
              (form (omacs-dialog-request-buffer request))
              ((buffer-live-p form)))
    form))

(defmacro omacs-layout-test--with-question (messages &rest body)
  "Run BODY, collecting echo-area messages in MESSAGES, then kill every form."
  (declare (indent 1))
  `(let (,messages)
     (unwind-protect
         (cl-letf (((symbol-function 'message)
                    (lambda (format-string &rest arguments)
                      (when format-string
                        (push (apply #'format-message format-string arguments) ,messages)))))
           ,@body)
       (dolist (buffer (buffer-list))
         (when (eq (buffer-local-value 'omacs-buffer-kind buffer) 'form)
           (kill-buffer buffer))))))

(defun omacs-layout-test--told-how-to-answer-p (messages)
  (seq-some (lambda (text) (string-search "to answer)" text)) messages))

(ert-deftest omacs-window-question-opens-its-form-for-a-reader-in-the-conversation ()
  (omacs-layout-test--with-session
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (let ((composer (cdr (omacs-show-conversation session 'left))))
      (select-window composer)
      (omacs-layout-test--with-question messages
        (omacs-layout-test--question session "question-in-conversation")
        ;; The form takes the cursor without a key being pressed.
        (should (omacs-test-wait-until
                 (lambda ()
                   (when-let* ((form (omacs-layout-test--form session)))
                     (eq (window-buffer (selected-window)) form)))))
        (let ((form (window-buffer (selected-window)))
              (transcript (omacs-transcript-buffer session)))
          (should-not (omacs-layout-test--told-how-to-answer-p messages))
          (omacs-transcript-flush transcript)
          (with-current-buffer transcript
            (should (string-search "Which one?" (buffer-string)))
            (should-not (string-search "[Answer" (buffer-string)))
            (should-not (string-search "[Cancel]" (buffer-string))))
          (with-current-buffer form
            (cl-letf (((symbol-function 'yes-or-no-p) #'always))
              (call-interactively #'omacs-form-cancel)))
          ;; Closed, the cursor is back where the question found it.
          (should-not (buffer-live-p form))
          (should (eq (selected-window) composer))
          (should (eq (window-buffer code) source)))))))

(ert-deftest omacs-window-question-leaves-the-cursor-in-a-code-window ()
  (omacs-layout-test--with-session
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (omacs-show-conversation session 'left)
    (select-window code)
    (omacs-layout-test--with-question messages
      (omacs-layout-test--question session "question-in-code")
      (should (omacs-test-wait-until
               (lambda ()
                 (when-let* ((form (omacs-layout-test--form session)))
                   (get-buffer-window form)))))
      ;; The form is on screen; the cursor and the code buffer are untouched,
      ;; and the echo area names the way in.
      (should (eq (selected-window) code))
      (should (eq (window-buffer code) source))
      (should (omacs-layout-test--told-how-to-answer-p messages))
      (let ((form (omacs-layout-test--form session)))
        (call-interactively #'omacs-respond)
        (should (eq (window-buffer (selected-window)) form))))))

(ert-deftest omacs-window-question-waits-while-the-reader-is-in-another-popup ()
  (omacs-layout-test--with-session
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (omacs-show-conversation session 'left)
    (let ((files (omacs-window-test--buffer "question-popup" 'files)))
      (unwind-protect
          (let ((popup (omacs-display-auxiliary files)))
            (with-current-buffer files
              (setq-local omacs-buffer-session session))
            (omacs-layout-test--with-question messages
              (omacs-layout-test--question session "question-in-popup")
              (should (omacs-test-wait-until
                       (lambda () (omacs-layout-test--told-how-to-answer-p messages))))
              ;; The popup keeps its buffer and the cursor; the question waits
              ;; on its card until it is asked for.
              (should (eq (selected-window) popup))
              (should (eq (window-buffer popup) files))
              (should-not (omacs-layout-test--form session))
              (call-interactively #'omacs-respond)
              (should (omacs-layout-test--form session))
              (should (eq (window-buffer (selected-window))
                          (omacs-layout-test--form session)))))
        (kill-buffer files)))))

(ert-deftest omacs-window-questions-open-their-forms-one-at-a-time ()
  (omacs-layout-test--with-session
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (omacs-show-conversation session 'left)
    (select-window code)
    (omacs-layout-test--with-question messages
      (omacs-layout-test--question session "first-question")
      (should (omacs-test-wait-until
               (lambda ()
                 (when-let* ((form (omacs-layout-test--form session)))
                   (get-buffer-window form)))))
      (let ((first (omacs-layout-test--form session)))
        ;; A second question waits while the form of the first is on screen.
        (setq messages nil)
        (omacs-layout-test--question session "second-question")
        (should (omacs-test-wait-until
                 (lambda () (omacs-layout-test--told-how-to-answer-p messages))))
        (should (get-buffer-window first))
        (should-not (omacs-dialog-request-buffer (cadr (omacs-dialog-requests session))))
        ;; The first form closed, the second opens without a key.
        (with-current-buffer first
          (cl-letf (((symbol-function 'yes-or-no-p) #'always))
            (call-interactively #'omacs-form-cancel)))
        (should-not (buffer-live-p first))
        (should (omacs-test-wait-until
                 (lambda ()
                   (when-let* ((second (omacs-layout-test--form session)))
                     (get-buffer-window second)))))
        (should (eq (selected-window) code))
        (should (eq (window-buffer code) source))))))

(ert-deftest omacs-window-pair-streaming-does-not-steal-code-focus ()
  (omacs-layout-test--with-session
    (let ((transcript (car (omacs-show-conversation session 'left))))
      (select-window code)
      (goto-char 4)
      (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
      (omacs-session-prompt session "Ping")
      (should (omacs-test-wait-until
               (lambda ()
                 (with-current-buffer (window-buffer transcript)
                   (save-excursion
                     (goto-char (point-min))
                     (search-forward "pong" nil t))))))
      (should (eq (selected-window) code))
      (should (eq (window-buffer code) source))
      (should (= (window-point code) 4)))))

(ert-deftest omacs-window-pair-returns-to-stopped-draft-from-code ()
  (omacs-layout-test--with-fixture "sessions-owner.jsonl"
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (should (omacs-session-file session))
    (pcase-let* ((`(,output . ,input) (omacs-show-conversation session 'left))
                 (transcript (window-buffer output))
                 (composer (window-buffer input)))
      (omacs-composer-set-text session "Keep my draft")
      (omacs-hide-conversation session)
      (should (eq (selected-window) code))
      (omacs-rpc-kill (omacs-session-rpc session))
      (should (omacs-test-wait-until (lambda () (eq (omacs-session-activity session) 'stopped))))
      (omacs-toggle)
      (should (eq omacs-buffer-session session))
      (should (equal (omacs-composer-text session) "Keep my draft"))
      (should (eq (window-buffer (selected-window)) composer))
      (should (get-buffer-window transcript))
      (omacs-transcript-flush transcript)
      (with-current-buffer transcript
        (should (string-match-p "\\[Restart omp\\]" (buffer-string)))))))

(ert-deftest omacs-window-pair-does-not-treat-todos-as-code ()
  (omacs-layout-test--with-session
    (let ((todos (omacs-window-test--buffer "layout-todos" 'todos)))
      (unwind-protect
          (progn
            (switch-to-buffer todos)
            (should-not (omacs-code-window-p code))
            (should-error (omacs-show-conversation session 'here) :type 'user-error)
            (should (eq (window-buffer code) todos)))
        (kill-buffer todos)))))

(ert-deftest omacs-window-pair-honors-configured-display-without-changing-focus ()
  (omacs-layout-test--with-session
    (let ((omacs-conversation-display-function
           (lambda (transcript composer _)
             (omacs--show-popup-pair transcript composer 'right)))
          (omacs-conversation-display-functions (list (lambda (pair) (select-window (cdr pair))))))
      (let ((pair (omacs-show-conversation session 'left)))
        (should (eq (window-parameter (car pair) 'window-side) 'right))
        (should (eq (window-parameter (cdr pair) 'window-side) 'right))
        (should (eq (selected-window) code))))))

(ert-deftest omacs-window-pair-modeline-mode-is-visible-without-doom ()
  (omacs-test-with-session (session "prompt-lifecycle-continue.jsonl")
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (omacs-session-prompt session "Start recorded work")
    (should (omacs-test-wait-until
             (lambda () (eq (omacs-session-activity session) 'working))))
    (let ((global-mode-string nil))
      (omacs-modeline-mode 1)
      (unwind-protect
          (should (string-match-p "omacs 1 working"
                                  (format-mode-line 'mode-line-misc-info)))
        (omacs-modeline-mode -1))
      (should-not (string-match-p "omacs"
                                  (format-mode-line 'mode-line-misc-info))))))

(ert-deftest omacs-window-composer-header-keeps-draft-on-the-same-row ()
  (let ((process-environment (cons "OMACS_FAKE_DELAY_SCALE=0.2" process-environment)))
    (omacs-layout-test--with-session
      (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
      (pcase-let* ((`(,transcript . ,composer) (omacs-show-conversation session 'here))
                   (buffer (window-buffer composer)))
        (dolist (window (list transcript composer))
          (set-window-parameter window 'mode-line-format 'none))
        (omacs-composer-set-text session "First draft line\nSecond draft line")
        (select-window composer)
        (goto-char (point-min))
        (redisplay t)
        (let ((draft-row (cadr (window-inside-pixel-edges composer))))
          (should (> (window-header-line-height composer) 0))
          (should (string-search "RET send" (format-mode-line header-line-format nil composer buffer)))
          (omacs-session-prompt session "Reply with the single word pong. Do not call any tools.")
          (dolist (state '((working . "RET steers") (idle . "RET send")))
            (should (omacs-test-wait-until
                     (lambda () (eq (omacs-session-activity session) (car state)))))
            (redisplay t)
            (should (> (window-header-line-height composer) 0))
            (should (string-search (cdr state) (format-mode-line header-line-format nil composer buffer)))
            (should (= draft-row (cadr (window-inside-pixel-edges composer))))
            (should (= (point-min) (window-start composer)))
            (should (equal "First draft line\nSecond draft line" (omacs-composer-text session)))))))))

(ert-deftest omacs-window-composer-arrows-count-wrapped-rows-as-lines ()
  (omacs-layout-test--with-session
    (should (omacs-test-wait-until (lambda () (omacs-test-ready-p session))))
    (let* ((omacs-history-file (expand-file-name "prompt-history" omacs-test-project-directory))
           (composer (cdr (omacs-show-conversation session 'here)))
           ;; One line that needs about three rows of this window.
           (wrapped (mapconcat #'identity (make-list (window-width composer) "ab") " ")))
      (omacs-composer--save-history session "Earlier prompt")
      (omacs-composer--save-history session wrapped)
      (select-window composer)
      (redisplay t)
      (execute-kbd-macro (kbd "<up>"))
      (should (equal wrapped (buffer-string)))
      (should (> (count-screen-lines (point-min) (point-max) nil composer) 1))
      ;; One press per prompt, also for one line on several rows.
      (execute-kbd-macro (kbd "<up>"))
      (should (equal "Earlier prompt" (buffer-string)))
      (execute-kbd-macro (kbd "<down>"))
      (should (equal wrapped (buffer-string)))
      ;; On its last row, up is a cursor key again.
      (let ((end (point)))
        (execute-kbd-macro (kbd "<up>"))
        (should (equal wrapped (buffer-string)))
        (should (< (point) end))))))

(ert-deftest omacs-window-reopened-conversation-leaves-a-file-window-the-cursor ()
  ;; Layout, whether the selected window visits a file, whether the pair is
  ;; shown, and the window that has the cursor afterwards.
  (dolist (sample '((left nil shown composer) (left t shown origin)
                    (here nil shown composer) (here t hidden origin)))
    (pcase-let ((`(,layout ,visiting ,visibility ,cursor) sample))
      (save-window-excursion
        (omacs-test-with-replay ("prompt-lifecycle-continue.jsonl")
          (let* ((display-buffer-alist nil)
                 (display-buffer-overriding-action nil)
                 (window-sides-slots '(nil nil nil nil))
                 (root omacs-test-project-directory)
                 (saved (expand-file-name "../saved.jsonl" root))
                 (omacs-session--registry nil)
                 (omacs-sessions--last-noted nil)
                 (omacs-last-session-file (expand-file-name "../last-session" root))
                 (omacs-reopen-last-session t)
                 (omacs-layout layout)
                 (start (if visiting
                            (find-file-noselect (expand-file-name "notes.txt" root))
                          (generate-new-buffer "omacs-layout-test start")))
                 session)
            (unwind-protect
                (progn
                  (write-region "" nil saved nil 'silent)
                  (write-region (json-serialize (vector root saved (emacs-pid) "reopened"))
                                nil omacs-last-session-file nil 'silent)
                  (delete-other-windows)
                  (switch-to-buffer start)
                  (let ((origin (selected-window)))
                    (setq session (omacs-sessions-reopen-last))
                    (should session)
                    (pcase-let ((`(,transcript . ,composer) (omacs-conversation-windows session)))
                      (if (eq visibility 'shown)
                          (should (and transcript composer))
                        (should-not (or transcript composer)))
                      (should (eq (selected-window)
                                  (if (eq cursor 'composer) composer origin))))))
              (when session
                (omacs-test--cleanup-session session)
                (dolist (buffer (list (omacs-session-transcript-buffer session)
                                      (omacs-session-composer-buffer session)))
                  (when (buffer-live-p buffer)
                    (kill-buffer buffer))))
              (kill-buffer start))))))))

(provide 'omacs-layout-windows-test)
;;; omacs-layout-windows-test.el ends here
