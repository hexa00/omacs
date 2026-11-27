;;; omacs-form-test.el --- Tests for omacs form buffers  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is part of omacs.
;;
;; omacs is free software: you can redistribute it and/or modify it under
;; the terms of the GNU General Public License as published by the Free
;; Software Foundation, either version 3 of the License, or (at your option)
;; any later version.
;;
;; omacs is distributed in the hope that it will be useful, but WITHOUT ANY
;; WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
;; FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with omacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Drive real widgets and compare submissions with the captured omp exchange.

;;; Code:

(require 'ert)
(require 'json)
(require 'omacs-form)
(require 'omacs-test)

(defconst omacs-form-test--fixture
  (expand-file-name "fixtures/host-ui-forms.jsonl"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defmacro omacs-form-test--with (html &rest body)
  (declare (indent 1) (debug t))
  `(let (answer cancelled)
     (let ((buffer (omacs-form-open ,html :name "*omacs form test*"
                                   :on-submit (lambda (data) (setq answer data))
                                   :on-cancel (lambda () (setq cancelled t)))))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (kill-buffer buffer)))))

(defun omacs-form-test--view (name)
  (cl-find name omacs-form--views :test #'equal
           :key (lambda (view) (omacs-form--field-name (omacs-form--control-view-field view)))))

(defun omacs-form-test--entry (name)
  (omacs-form--control-view-entry (omacs-form-test--view name)))

(defun omacs-form-test--set (widget value)
  (goto-char (widget-field-start widget))
  (delete-region (point) (widget-field-end widget))
  (insert value))

(defun omacs-form-test--toggle (name value)
  (let* ((view (omacs-form-test--view name))
         (pairs (omacs-form--control-view-options view))
         (pair (cl-find value pairs :test #'equal
                        :key (lambda (item) (omacs-form--option-value (car item))))))
    (should pair)
    (widget-apply-action (cdr pair))))

(defun omacs-form-test--other (name value)
  (let ((view (omacs-form-test--view name)))
    (widget-apply-action (omacs-form--control-view-other-toggle view))
    (omacs-form-test--set (omacs-form--control-view-other-entry view) value)))

(defun omacs-form-test--same-data (actual expected)
  (should (hash-table-p actual))
  (should (= (hash-table-count actual) (hash-table-count expected)))
  (maphash (lambda (key value) (should (equal (gethash key actual) value))) expected))

(defun omacs-form-test--assert-error (message &optional widget)
  (let ((error (should-error (omacs-form-submit) :type 'user-error)))
    (should (string-match-p (regexp-quote message) (error-message-string error)))
    (should (overlayp omacs-form--error))
    (should (string-match-p (regexp-quote message) (overlay-get omacs-form--error 'after-string)))
    (when widget
      (should (= (point) (widget-field-start widget))))))

(ert-deftest omacs-form-captured-accepted-answer-and-rejected-cancel ()
  ;; The capture contains a successful submission and an aborted run.  It
  ;; does not contain a wire-level malformed submission; test those below.
  (let ((requests (make-hash-table :test #'equal))
        (accepted 0)
        (aborted 0)
        pending outcomes)
    (with-temp-buffer
      (insert-file-contents omacs-form-test--fixture)
      (while (not (eobp))
        (let* ((record (json-parse-string (buffer-substring-no-properties (point) (line-end-position))
                                         :null-object nil :false-object nil))
               (frame (gethash "frame" record))
               (type (and (hash-table-p frame) (gethash "type" frame)))
               (id (and type (gethash "id" frame))))
          (cond
           ((and (equal type "extension_ui_request") (equal (gethash "method" frame) "form"))
            (puthash id (gethash "html" frame) requests))
           ((and (equal type "extension_ui_response") (gethash id requests))
            (setq pending (cons (gethash id requests) frame)))
           ((and pending (equal type "tool_execution_end") (equal (gethash "toolName" frame) "ask"))
            (push (list (car pending) (cdr pending) frame) outcomes)
            (setq pending nil))))
        (forward-line 1)))
    (dolist (case (nreverse outcomes))
      (pcase-let ((`(,html ,reply ,result) case))
        (omacs-form-test--with html
          (should (equal (omacs-form-first-question html) "Choose"))
          (if-let* ((data (gethash "data" reply)))
              (progn
                (should-not (gethash "isError" result))
                (omacs-form-test--assert-error "Required")
                (should-not answer)
                (omacs-form-test--toggle "single" "b")
                (omacs-form-test--toggle "single" (gethash "single" data))
                (seq-doseq (value (gethash "multi" data))
                  (omacs-form-test--toggle "multi" value))
                (omacs-form-test--set (omacs-form-test--entry "text") (gethash "text" data))
                (omacs-form-test--set (omacs-form-test--entry "count") (number-to-string (gethash "count" data)))
                (omacs-form-submit)
                (omacs-form-test--same-data answer data)
                (should-not (buffer-live-p buffer))
                (cl-incf accepted))
            (should (gethash "cancelled" reply))
            (should (gethash "isError" result))
            (should-not cancelled)
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (prompt) (should (string-match-p "abort the agent's run" prompt)) t)))
              (omacs-form-cancel))
            (should cancelled)
            (should-not answer)
            (should-not (buffer-live-p buffer))
            (cl-incf aborted)))))
    (should (= accepted 1))
    (should (= aborted 1))))

(ert-deftest omacs-form-untitled-groups-show-their-names-and-inline-other ()
  (omacs-form-test--with
      (concat "<form><p>Choose the default.</p>"
              "<label><input type=radio name=database_pool value=a required>Local</label>"
              "<label><input type=radio name=database_pool value=b>Remote</label>"
              "<label><input type=checkbox name=extras value=x>X</label>"
              "<label><input type=checkbox name=extras value=y>Y</label></form>")
    (should (string-search "Database Pool (required)\n  ( )  Local\n  ( )  Remote\n"
                           (buffer-string)))
    (should (string-search "Extras\n  [ ]  X\n  [ ]  Y\n" (buffer-string)))
    (let ((other (omacs-form--control-view-other-entry (omacs-form-test--view "database_pool")))
          (inhibit-field-text-motion t))
      (goto-char (widget-field-start other))
      (should (string-match-p "Other: \\[$"
                              (buffer-substring-no-properties (line-beginning-position) (point)))))
    (omacs-form-test--toggle "database_pool" "a")
    (omacs-form-test--set (omacs-form--control-view-other-entry
                           (omacs-form-test--view "database_pool")) "Custom database")
    (omacs-form-test--toggle "extras" "x")
    (omacs-form-submit)
    (should (equal (gethash "database_pool" answer) "Custom database"))
    (should (equal (gethash "extras" answer) ["x"]))))

(ert-deftest omacs-form-initial-answer-shapes ()
  (omacs-form-test--with
      (concat "<form><input type=hidden name=__proto__ value=token>"
              "<input type=radio name=radio value=first checked>"
              "<input type=radio name=radio value=last checked>"
              "<input type=radio name=unchecked value=no>"
              "<input type=checkbox name=lone checked>"
              "<input type=checkbox name=off>"
              "<input type=checkbox name=checks value=y><input type=checkbox name=checks value=z>"
              "<select name=pick><option disabled>Unavailable</option><option>Next best</option></select>"
              "<select name=marked><option>First</option><option selected value=b>Second</option></select>"
              "<select name=blocked><option selected disabled>Locked</option><option>Open</option></select>"
              "<select name=multi multiple><option selected value=a>A</option><option selected disabled>B</option>"
              "<option selected>C</option></select>"
              "<select name=one multiple><option selected>Solo</option></select>"
              "<input name=some_text value='  keep  '><input name=empty>"
              "<textarea name=area>\nfirst\nsecond\n</textarea>"
              "<input type=number name=count value=2e2><input type=range name=range value=0x10>"
              "<input type=date name=when value=2026-11-26><input type=email name=email value='a@b'>"
              "<input type=url name=url value='https://example.org'><input type=number name=nothing>"
              "<input type=color name=plain value=red><input value=unnamed required>"
              "<input type=file name=upload><input name=button type=submit><button name=ignored>Ignored</button></form>")
    (should (string-match-p "Unavailable (disabled)" (buffer-string)))
    (omacs-form-submit)
    (omacs-form-test--same-data
     answer (json-parse-string (concat "{\"__proto__\":\"token\",\"radio\":\"last\",\"lone\":\"on\","
                                       "\"checks\":[],\"pick\":\"Next best\",\"marked\":\"b\","
                                       "\"multi\":[\"a\",\"C\"],\"one\":\"Solo\","
                                       "\"some_text\":\"  keep  \",\"empty\":\"\",\"nothing\":\"\","
                                       "\"area\":\"first\\nsecond\\n\",\"count\":200.0,\"range\":16,"
                                       "\"when\":\"2026-11-26\",\"email\":\"a@b\","
                                       "\"url\":\"https://example.org\",\"plain\":\"red\"}")))
    (should-not cancelled)))

(ert-deftest omacs-form-labels-context-and-groups-across-sections ()
  (let ((html (concat "<p>Outside</p><form><h2>Read <em>this</em></h2><p>First<br>second <code>inline</code>.</p>"
                      "<ol><li>One</li><li>Two</li></ol><ul><li>Bullet</li></ul>"
                      "<pre>\n  preserve\n    indentation\n</pre>"
                      "<table><thead><tr><th>Mode</th><th>Cost</th></tr></thead>"
                      "<tr><td>Fast</td><td>Low</td></tr></table>"
                      "<img src='file:///tmp/should-not-fetch' alt='Diagram only'>"
                      "<svg aria-label='Vector description'></svg>"
                      "<script>Not content</script><style>Not style</style><iframe>Not frame</iframe>"
                      "<fieldset><legend>Outer</legend><fieldset><legend>Nested</legend>"
                      "<p>Pick a mode</p><ul><li><label><input type=radio name=mode value=a>Alpha</label></li></ul>"
                      "</fieldset></fieldset><fieldset><legend>Matrix</legend>"
                      "<table><tr><th>Mode</th><th>Beta</th></tr><tr><td>Option two</td>"
                      "<td><input name=mode type=radio value=b required></td></tr></table></fieldset>"
                      "<label for=external>Detached <strong>label</strong></label><input id=external name=ext>"
                      "<label for=external>Second label stays in context</label>"
                      "<input name=aria aria-label='ARIA label' title='Ignored title'>"
                      "<input name=title title='Title label'>"
                      "<label><img alt='Icon label'><input name=icon></label></form>"
                      "<form><input name=second-form value=outside></form>")))
    (should (equal (omacs-form-first-question html) "Pick a mode"))
    (omacs-form-test--with html
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (dolist (phrase '("Read this" "First\nsecond inline." "1. One\n2. Two" "- Bullet"
                          "  preserve\n    indentation" "Mode | Cost\nFast | Low" "Diagram only"
                          "Vector description" "Outer" "Nested" "Matrix" "Option two" "Beta"
                          "Detached label" "Second label stays in context" "ARIA label"
                          "Title label" "Icon label"))
          (should (string-match-p (regexp-quote phrase) text)))
        (dolist (phrase '("Outside" "Not content" "Not style" "Not frame" "Ignored title" "second-form"))
          (should-not (string-match-p (regexp-quote phrase) text))))
      (save-excursion
        (goto-char (point-min))
        (search-forward "inline")
        (should (eq (get-text-property (1- (point)) 'face) 'fixed-pitch)))
      (omacs-form-test--assert-error "Required")
      (omacs-form-test--toggle "mode" "b")
      (omacs-form-submit)
      (should (equal (gethash "mode" answer) "b"))
      (should-not (gethash "second-form" answer)))))

(ert-deftest omacs-form-other-and-disabled-choice-validation ()
  (omacs-form-test--with
      (concat "<form><input type=radio name=radio required checked value=a aria-label=Alpha>"
              "<input type=radio name=radio value=b aria-label=Beta>"
              "<input type=checkbox name=multi value=x checked aria-label=One>"
              "<input type=checkbox name=multi value=y disabled aria-label=Two>"
              "<input type=checkbox name=multi value=x checked aria-label=Duplicate>"
              "<input type=radio name=existing value=x aria-label='Other value'>"
              "<input type=radio name=existing value=y aria-label=Else></form>")
    (should-not (omacs-form--control-view-other-toggle (omacs-form-test--view "existing")))
    (omacs-form-test--other "radio" "  ")
    (omacs-form-test--assert-error "Required")
    (omacs-form-test--set (omacs-form--control-view-other-entry (omacs-form-test--view "radio")) "  Custom  ")
    (omacs-form-test--other "multi" "y")
    (omacs-form-test--assert-error "Choose an enabled option")
    (omacs-form-test--set (omacs-form--control-view-other-entry (omacs-form-test--view "multi")) " extra ")
    (omacs-form-submit)
    (should (equal (gethash "radio" answer) "Custom"))
    (should (equal (gethash "multi" answer) ["x" "extra"]))
    (should-not (gethash "existing" answer))))

(ert-deftest omacs-form-same-name-text-validates-the-sent-value ()
  (omacs-form-test--with "<form><input name=x required><input name=x value=two minlength=4></form>"
    (let ((last (omacs-form--control-view-entry (cadr omacs-form--views))))
      (omacs-form-test--assert-error "Needs at least 4" last)
      (omacs-form-test--set last "three")
      (omacs-form-submit)
      (should (equal (gethash "x" answer) "three")))))

(ert-deftest omacs-form-validation-and-field-error-position ()
  (dolist (row '(("required" " \t " "Required" "  hi  ")
                 ("type=number" "Infinity" "Enter a number" "-1.5")
                 ("type=number min=1" "0" "Must be at least 1" "1")
                 ("type=range max=8" "9" "Must be at most 8" "8")
                 ("minlength=3" "ab" "Needs at least 3" "abc")
                 ("maxlength=1" "😀" "At most 1" "A")
                 ("type=email" "a @b" "Enter an email" "a@b")
                 ("type=url" "example.org" "Enter a full URL" "https://[::1]:8443/a")
                 ("type=url" "https://example.org:99999" "Enter a full URL" "mailto:a@b")
                 ("type=url" "http://xn--a.com" "Enter a full URL" "https://xn--bcher-kva.de")
                 ("type=url" "http://xn--0.com" "Enter a full URL" "https://XN--e28h.example")
                 ("type=url" "http://xn--a-ecp.ru" "Enter a full URL" "http://xn--n3h.example")
                 ("pattern='[A-Z]{2}\\d+'" "xAB12" "Must match" "AB12")
                 ("pattern='(?:a|b)+'" "AB" "Must match" "ab")
                 ("type=number pattern='[0-9]{2}'" "0001" "Must match" "0012")))
    (pcase-let ((`(,attrs ,bad ,message ,good) row))
      (omacs-form-test--with (format "<form><input name=foo value=untouched><input name=x %s></form>" attrs)
        (let ((widget (omacs-form-test--entry "x")))
          (omacs-form-test--set widget bad)
          (omacs-form-test--assert-error message widget)
          (should-not answer)
          (omacs-form-test--set widget good)
          (omacs-form-submit)
          (should answer)
          (should buffer-read-only))))))

(ert-deftest omacs-form-pattern-reports-untranslated-constructs ()
  (dolist (pattern '("(?=abc)abc" "[a-z&&[^aeiou]]+" "\\p{Letter}+" "\\bword\\b" "["))
    (omacs-form-test--with (format "<form><input name=x value=sample pattern='%s'></form>" pattern)
      (should (string-match-p "Pattern not checked locally" (buffer-string)))
      (omacs-form-submit)
      (should (equal (gethash "x" answer) "sample"))))
  (omacs-form-test--with "<form><input name=x value=y pattern='x|y'></form>"
    (should-not (string-match-p "Pattern not checked locally" (buffer-string)))
    (omacs-form-submit)
    (should (equal (gethash "x" answer) "y"))))

(ert-deftest omacs-form-does-not-run-unsafe-patterns-locally ()
  (dolist (pattern (list "(a+)+b" "(?:a|aa)+b" "a+a+a+b"
                        (concat (apply #'concat (make-list 8 "(a|a)")) "b")
                        (make-string 513 ?a)))
    (omacs-form-test--with (format "<form><input name=x pattern='%s'></form>" pattern)
      (let ((value (concat (make-string 24 ?a) "c")))
        (omacs-form-test--set (omacs-form-test--entry "x") value)
        (should (string-search "Pattern not checked locally" (buffer-string)))
        (omacs-form-submit)
        (should (equal (gethash "x" answer) value))))))

(defun omacs-form-test--password-button ()
  (let ((view (omacs-form-test--view "p")))
    (should-not (omacs-form--control-view-entry view))
    (omacs-form--control-view-focus view)))

(defun omacs-form-test--read-password (button value)
  (cl-letf (((symbol-function 'read-passwd)
             (lambda (prompt &rest args)
               (should (equal prompt "Password (empty clears it): "))
               (should-not args)
               (copy-sequence value))))
    (widget-apply-action button)))

(defun omacs-form-test--no-password-leak (value)
  (let ((print-circle t)
        (print-escape-multibyte nil)
        (kill-ring nil)
        (interprogram-cut-function nil))
    (kill-ring-save (point-min) (point-max))
    (dolist (surface (list (buffer-string) kill-ring buffer-undo-list))
      (should-not (string-search value (prin1-to-string surface))))
    (let ((pos (point-min)))
      (while (< pos (point-max))
        (should-not (string-search value (prin1-to-string (text-properties-at pos))))
        (setq pos (next-property-change pos nil (point-max)))))
    (dolist (overlay (overlays-in (point-min) (point-max)))
      (should-not (string-search value (prin1-to-string (overlay-properties overlay)))))))

(ert-deftest omacs-form-password-button-sends-exact-input-without-logging-it ()
  (let ((omacs-debug t)
        (values '("ascii-pass-A7 " "clé-🔑-密碼ß ")))
    (omacs-test-with-session (session "idle-steer-steer.jsonl")
      (should (omacs-test-wait-until (lambda () (omacs-session-startup-ready session))))
      (cl-loop for secret in values for index from 1 do
               (let ((id (format "password-%d" index)))
                 (omacs-session--receive
                  session (json-parse-string
                           (json-serialize
                            (list :type "extension_ui_request" :method "form" :id id
                                  :html "<form><label>Password<input type=password name=p required></label></form>"))))
                 (let* ((request (car (omacs-dialog-requests session)))
                        (buffer (omacs-dialog--form-buffer request)))
                   (unwind-protect
                       (save-window-excursion
                         (switch-to-buffer buffer)
                         (let* ((button (omacs-form-test--password-button))
                                (field (omacs-form--control-view-field (omacs-form-test--view "p"))))
                           (should (equal (widget-value button) "Set password: Not set"))
                           (goto-char (point-min))
                           (execute-kbd-macro (kbd "TAB"))
                           (should (eq (widget-at) button))
                           (cl-letf (((symbol-function 'read-passwd)
                                      (lambda (&rest _) (copy-sequence secret))))
                             (execute-kbd-macro (kbd "RET")))
                           (should (equal (widget-value button) "Change password: Set"))
                           (should (equal (omacs-form--field-value field) secret))
                           (omacs-form-test--no-password-leak secret)
                           (execute-kbd-macro (kbd "C-c C-c"))
                           (should-not (buffer-live-p buffer))
                           (should (string-empty-p (omacs-form--field-value field)))
                           (should (omacs-test-wait-until
                                    (lambda () (>= (length (omacs-test-received "extension_ui_response")) index))))
                           (let ((reply (nth (1- index) (omacs-test-received "extension_ui_response"))))
                             (should (equal (omacs-get reply "id") id))
                             (should (equal (omacs-get (omacs-get reply "data") "p") secret)))))
                     (when (buffer-live-p buffer) (kill-buffer buffer))))))
      (dolist (secret values)
        (with-current-buffer "*omacs-log*"
          (should (string-search "RPC send extension_ui_response" (buffer-string)))
          (should-not (string-search secret (buffer-string))))
        (with-current-buffer "*Messages*"
          (should-not (string-search secret (buffer-string))))))))

(ert-deftest omacs-form-password-required-length-and-pattern-mark-button ()
  (omacs-form-test--with "<form><input type=password name=p required minlength=3 maxlength=6 pattern='[a-z]+'></form>"
    (let ((button (omacs-form-test--password-button)))
      (dolist (case '(("" . "Required") ("ab" . "Needs at least 3 characters")
                      ("toolong" . "At most 6 characters") ("12!" . "Must match") ("" . "Required")))
        (omacs-form-test--read-password button (car case))
        (goto-char (point-min))
        (omacs-form-test--assert-error (cdr case))
        (should (eq (widget-at) button))
        (should-not answer))
      (should (equal (widget-value button) "Set password: Not set"))
      (omacs-form-test--read-password button "abc")
      (setq omacs-form--on-submit (lambda (data) (setq answer (copy-sequence (gethash "p" data)))))
      (omacs-form-submit)
      (should (equal answer "abc")))))

(defun omacs-form-test--password-wiped-p (password)
  (and (> (length password) 0)
       (string-match-p "\\`\0+\\'" password)))

(ert-deftest omacs-form-password-cleared-on-cancel-expiry-and-buffer-kill ()
  (dolist (action '(submit cancel expire kill))
    (omacs-form-test--with "<form><input type=password name=p value=preloaded-secret></form>"
      (let* ((button (omacs-form-test--password-button))
             (field (omacs-form--control-view-field (omacs-form-test--view "p")))
             (prefill (omacs-form--field-value field)))
        (should (equal prefill "preloaded-secret"))
        (omacs-form-test--no-password-leak "preloaded-secret")
        (omacs-form-test--read-password button "updated-secret")
        (should (omacs-form-test--password-wiped-p prefill))
        (let ((old (omacs-form--field-value field)))
          (omacs-form-test--read-password button "")
          (should (omacs-form-test--password-wiped-p old))
          (should (string-empty-p (omacs-form--field-value field))))
        (omacs-form-test--read-password button "updated-sécret🔑")
        (let ((secret (omacs-form--field-value field)))
          (pcase action
            ('submit
             (setq omacs-form--on-submit
                   (lambda (data)
                     (should (eq (gethash "p" data) secret))
                     (should (equal secret "updated-sécret🔑"))
                     t))
             (omacs-form-submit))
            ('cancel (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
                       (omacs-form-cancel))
                     (should cancelled))
            ('expire (omacs-form-expire buffer "Cancelled by omp"))
            ('kill (should (kill-buffer buffer))))
          (should (omacs-form-test--password-wiped-p secret))
          (should (string-empty-p (omacs-form--field-value field))))
        (if (eq action 'expire)
            (progn
              (should buffer-read-only)
              (omacs-form-test--no-password-leak "updated-sécret🔑"))
          (should-not (buffer-live-p buffer)))))))

(ert-deftest omacs-form-password-input-returning-after-expiry-is-discarded ()
  (omacs-form-test--with "<form><input type=password name=p></form>"
    (let* ((button (omacs-form-test--password-button))
           (field (omacs-form--control-view-field (omacs-form-test--view "p"))))
      (cl-letf (((symbol-function 'read-passwd)
                 (lambda (&rest _)
                   (omacs-form-expire buffer "Cancelled by omp")
                   (copy-sequence "too-late"))))
        (widget-apply-action button))
      (should (string-empty-p (omacs-form--field-value field)))
      (should buffer-read-only)
      (should-not answer))))

(ert-deftest omacs-form-refused-answer-stays-open-and-accepted-one-closes ()
  (omacs-form-test--with "<form><input name=x value=answer></form>"
    (let ((submit omacs-form--on-submit))
      (setq omacs-form--on-submit (lambda (_) nil))
      (omacs-form-submit)
      (should (buffer-live-p buffer))
      (should-not buffer-read-only)
      (setq omacs-form--on-submit submit)
      (omacs-form-submit)
      (should-not (buffer-live-p buffer))
      (should (equal (gethash "x" answer) "answer")))))

(ert-deftest omacs-form-boolean-attribute-pass-preserves-values-and-raw-elements ()
  (omacs-form-test--with
      (concat "<form><!-- <input name=comment required> -->"
              "<script>const txt = '<input name=script required>';</script>"
              "<input NAME=a REQUIRED value='literal <input required> &amp; checked'>"
              "<input name=b value=required title='disabled > required'>"
              "<input name=c required = 'false' value=ok>"
              "<textarea name=notes required>\nA <input name=intruder required> &lt; B</textarea>"
              "<select name=m multiple><option selected value=x>X</option>"
              "<option disabled selected value=y>Y</option></select></form>")
    (should (omacs-form--field-required (omacs-form--control-view-field (omacs-form-test--view "c"))))
    (omacs-form-test--set (omacs-form-test--entry "a") "")
    (omacs-form-test--assert-error "Required" (omacs-form-test--entry "a"))
    (omacs-form-test--set (omacs-form-test--entry "a") "literal <input required> & checked")
    (omacs-form-submit)
    (should (equal (gethash "a" answer) "literal <input required> & checked"))
    (should (equal (gethash "b" answer) "required"))
    (should (equal (gethash "notes" answer) "A <input name=intruder required> < B"))
    (should (equal (gethash "m" answer) ["x"]))
    (dolist (key '("comment" "script" "intruder")) (should-not (gethash key answer)))))

(ert-deftest omacs-form-native-navigation-return-and-submit ()
  (omacs-form-test--with
      (concat "<form><input name=first value=one><textarea name=notes>two</textarea>"
              "<select name=choice><option>Keep</option><option disabled>Off</option>"
              "<option value=x>New</option></select></form>")
    (save-window-excursion
      (switch-to-buffer buffer)
      (let ((first (omacs-form-test--entry "first"))
            (notes (omacs-form-test--entry "notes")))
        (should (eq omacs-buffer-kind 'form))
        (should (= (point) (widget-field-start first)))
        (should-not (key-binding (kbd "C-c l y")))
        (execute-kbd-macro (kbd "TAB"))
        (should (= (point) (widget-field-start notes)))
        (execute-kbd-macro (kbd "<backtab>"))
        (should (= (point) (widget-field-start first)))
        (execute-kbd-macro (kbd "RET"))
        (should (= (point) (widget-field-start notes)))
        (goto-char (widget-field-end notes))
        (execute-kbd-macro (kbd "RET"))
        (insert "three")
        (should (equal (widget-value notes) "two\nthree"))
        (execute-kbd-macro (kbd "TAB"))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt choices &rest _)
                     (should (equal (mapcar #'car choices) '("1. Keep" "3. New")))
                     "3. New")))
          (execute-kbd-macro (kbd "RET")))
        (goto-char (widget-field-start notes))
        (execute-kbd-macro (kbd "C-c C-c"))
        (should (equal (gethash "notes" answer) "two\nthree"))
        (should (equal (gethash "choice" answer) "x"))
        (should-not (buffer-live-p buffer))))))

(ert-deftest omacs-form-fallback-offers-only-explicit-cancellation ()
  (dolist (html '("not a form" "<form><input type=file name=upload></form>"
                  "<form><input type=radio name=s><input type=checkbox name=s></form>"
                  "<form><input type=hidden name=s><input type=text name=s></form>"))
    (omacs-form-test--with html
      (should (string-match-p (regexp-quote html) (buffer-string)))
      (should (string-match-p "\\[Cancel\\]" (buffer-string)))
      (should-not (string-match-p "\\[Submit\\]" (buffer-string)))
      (should-not cancelled)
      (should-error (omacs-form-submit) :type 'user-error)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
        (omacs-form-cancel))
      (should-not cancelled)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (let ((button (car omacs-form--widgets)))
          (widget-apply-action button)))
      (should cancelled)
      (should-not (buffer-live-p buffer))
      (should-not answer))))

(ert-deftest omacs-form-fallback-masks-password-values-without-changing-source ()
  (let* ((html (concat "<form><input type=radio name=m><input name=m>"
                       "<!-- <span title=\" --><script>const test = \"<span title='\";</script>"
                       "<INPUT VALUE='sensitive > one' id=p TYPE=\"PaSsWoRd\" value=\"another > secret\">\n"
                       "<input type=password value=unquoted-secret>"
                       "<input value = \"split\nsecret\" type=p&#97;ssword>"
                       "<input type=text value='keep this'></form>"))
         (unmodified (copy-sequence html))
         (masked (concat "<form><input type=radio name=m><input name=m>"
                         "<!-- <span title=\" --><script>const test = \"<span title='\";</script>"
                         "<INPUT VALUE=\"…\" id=p TYPE=\"PaSsWoRd\" value=\"…\">\n"
                         "<input type=password value=\"…\">"
                         "<input value = \"…\" type=p&#97;ssword>"
                         "<input type=text value='keep this'></form>")))
    (dolist (libxml '(t nil))
      (let ((omacs-form--warned-no-libxml t))
        (cl-letf (((symbol-function 'libxml-available-p) (lambda () libxml)))
          (omacs-form-test--with html
            (should-not omacs-form--model)
            (should (equal html unmodified))
            (should (string-search masked (buffer-string)))
            (dolist (secret '("sensitive > one" "another > secret" "unquoted-secret" "split\nsecret"))
              (omacs-form-test--no-password-leak secret))
            (should-error (omacs-form-submit) :type 'user-error)
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
              (omacs-form-cancel))
            (should cancelled)
            (should-not answer)))))))

(ert-deftest omacs-form-expiry-during-confirmation-keeps-draft-and-never-answers ()
  (omacs-form-test--with "<form><textarea name=why></textarea></form>"
    (save-window-excursion
      (switch-to-buffer buffer)
      (let ((entry (omacs-form-test--entry "why")))
        (omacs-form-test--set entry "unsent draft")
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (prompt)
                     (should (string-match-p "abort the agent's run" prompt))
                     (omacs-form-expire buffer "omp timed out")
                     t)))
          (should-error (execute-kbd-macro (kbd "C-c C-k")) :type 'user-error))
        (should buffer-read-only)
        (should (string-prefix-p "omp timed out\n" (buffer-string)))
        (should (equal (widget-value entry) "unsent draft"))
        (should-error (insert "late") :type 'buffer-read-only)
        (should-error (omacs-form-submit) :type 'user-error)
        (should-not answer)
        (should-not cancelled)))))

(ert-deftest omacs-form-no-libxml-warns-once-and-leaves-cancellation-to-user ()
  (let ((omacs-form--warned-no-libxml nil)
        (warnings 0))
    (cl-letf (((symbol-function 'libxml-available-p) (lambda () nil))
              ((symbol-function 'message) (lambda (&rest _) (cl-incf warnings))))
      (dotimes (_ 2)
        (omacs-form-test--with "<form><input name=answer></form>"
          (should (string-match-p "source is shown" (buffer-string)))
          (should-not cancelled)
          (should-not answer)))
      (should (= warnings 1)))))

(provide 'omacs-form-test)
;;; omacs-form-test.el ends here
