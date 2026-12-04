;;; omacs.el --- Emacs frontend for oh-my-pi  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Antoine Tremblay
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (transient "0.7.2"))
;; Keywords: tools
;; URL: https://github.com/hexa00/omacs

;; This file is free software: you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation, either version 3 of the License, or (at your
;; option) any later version.
;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Options, `omacs-command-map', buffer identities and common helpers.
;; Use `omacs-project-root', `omacs-conversation-buffer-p', `omacs-get',
;; `omacs-log' and `omacs-log-debug' from the individual modules.
;; `omacs-toggle' and `omacs-here' open the conversation.  Other modules
;; use `omacs-show-conversation', `omacs-hide-conversation',
;; `omacs-conversation-windows', `omacs-display-auxiliary' and
;; `omacs-close-auxiliary'.  A display rule can place an auxiliary buffer
;; with the action `omacs-display-buffer-in-auxiliary-stack'.
;; `omacs-modeline-mode' enables the optional global status segment.
;; `omacs-sched' opens the scheduled task list.

;;; Code:

(require 'project)
(require 'cl-lib)

(defgroup omacs nil
  "Interact with oh-my-pi over RPC."
  :group 'tools
  :prefix "omacs-")

(defcustom omacs-omp-program "omp"
  "Program to run for oh-my-pi."
  :type 'string)
(defcustom omacs-omp-extra-args nil
  "Extra arguments passed to `omacs-omp-program'."
  :type '(repeat string))
(defcustom omacs-approval-mode nil
  "Approval mode to pass to omp, or nil to keep its setting."
  :type '(choice (const nil) (const always-ask) (const always-ask-cached)
                 (const write) (const yolo)))
(defcustom omacs-default-model nil
  "Model to pass to omp, or nil to keep its setting."
  :type '(choice (const nil) string))
(defcustom omacs-default-thinking nil
  "Thinking level to pass to omp, or nil to keep its setting."
  :type '(choice (const nil) string))
(defcustom omacs-start-behavior 'new
  "Behavior when a project has no live session."
  :type '(choice (const new) (const continue) (const ask)))
(defcustom omacs-layout 'left
  "Where to show the transcript and composer."
  :type '(choice (const left) (const right) (const bottom) (const here)))
(defcustom omacs-conversation-width 0.42
  "Fraction of the frame width used in left and right layouts."
  :type 'number)
(defcustom omacs-composer-height 8
  "Height of the composer window, in lines."
  :type 'natnum)
(defcustom omacs-quit-interrupts t
  "Whether \\[keyboard-quit] in the conversation interrupts the agent."
  :type 'boolean)
(defcustom omacs-save-before-send 'ask
  "Whether to offer to save modified project buffers before sending."
  :type '(choice (const ask) (const nil)))
(defcustom omacs-show-thinking t
  "Whether to show thinking blocks unfolded.
`omacs-toggle-thinking' flips this for the running Emacs, in every
transcript.  The value set here is the state Emacs starts with."
  :type 'boolean)
(defcustom omacs-edit-preview-lines 8
  "Number of diff lines shown on a folded edit card."
  :type 'natnum)
(defcustom omacs-initial-turns 20
  "Number of turns initially drawn for a resumed session."
  :type 'natnum)
(defcustom omacs-stream-flush-interval 0.04
  "Seconds between transcript render flushes."
  :type 'number)
(defcustom omacs-fontify-code-max-lines 400
  "Largest code block to fontify in its language mode, in lines."
  :type 'natnum)
(defcustom omacs-tool-body-max-lines 400
  "Largest tool card body shown without truncating, in lines."
  :type 'natnum)
(defcustom omacs-follow nil
  "Whether to follow edits in new sessions."
  :type 'boolean)
(defcustom omacs-file-split-direction 'right
  "Direction in which to split off a code window in the here layout."
  :type '(choice (const right) (const below) (const left) (const above)))
(defcustom omacs-display-file-function nil
  "Function replacing the built-in code window choice, or nil.
Call it with BUFFER and PEEK; it displays without selecting and returns
the window used, or nil."
  :type '(choice (const nil) function))
(defcustom omacs-baseline-max-file-bytes (* 1024 1024)
  "Maximum size of an individual file snapshot, in bytes."
  :type 'natnum)
(defcustom omacs-baseline-max-total-bytes (* 64 1024 1024)
  "Snapshot budget per session, in bytes."
  :type 'natnum)
(defcustom omacs-inline-image-max-bytes (* 512 1024)
  "Largest image attached inline instead of as a mention, in bytes."
  :type 'natnum)
(defcustom omacs-subagent-subscription 'events
  "Level of sub-agent data sent by omp."
  :type '(choice (const events) (const progress) (const off)))
(defcustom omacs-auto-name-sessions t
  "Whether to name a session from its first prompt."
  :type 'boolean)
(defcustom omacs-sessions-directory (expand-file-name "~/.omp/agent/sessions")
  "Directory where omacs looks for saved sessions."
  :type 'directory)
(defcustom omacs-idle-timeout nil
  "Seconds after which to stop a hidden, settled session with no draft, or nil."
  :type '(choice (const nil) number))
(defcustom omacs-notify-function nil
  "Function to call when a hidden or unfocused session needs attention.
The function receives the session, event symbol, and event data."
  :type '(choice (const nil) function))
(defcustom omacs-history-file (locate-user-emacs-file "omacs-history")
  "File holding prompt history."
  :type 'file)
(defcustom omacs-reopen-last-session nil
  "Whether to re-open the conversation shown last when Emacs starts.
When non-nil, omacs writes down which conversation was shown last, in
`omacs-last-session-file'.  When Emacs starts, it runs omp on that
conversation again and shows it, with the model and the thinking level
saved in the session.  For this omacs has to be loaded while Emacs
starts: require it in the init file.  The Doom module does so when
there is a conversation to re-open.

A conversation stopped with `omacs-kill-session' is not re-opened.
Neither is one that another Emacs still has open, or whose lease
another omp holds.  omp takes that lease at its first write, so an
omp outside Emacs that has only opened the conversation is not seen."
  :type 'boolean)
(defcustom omacs-last-session-file (locate-user-emacs-file "omacs-last-session")
  "File naming the conversation shown last, for `omacs-reopen-last-session'."
  :type 'file)

(defun omacs--project-root (buffer)
  "Find the project containing BUFFER, falling back to its directory."
  (with-current-buffer buffer
    (if-let* ((project (project-current)))
        (project-root project)
      default-directory)))

(defcustom omacs-project-root-function #'omacs--project-root
  "Function called with a buffer to determine its project root."
  :type 'function)
(defcustom omacs-debug nil
  "Whether to include small RPC frame payloads in the log.
Frames that may carry secrets and large frames are logged without payloads."
  :type 'boolean)

(autoload 'omacs-sched "omacs-sched" "Show the scheduled task list." t)
(autoload 'omacs-mr "omacs-mr" "Show the open GitLab merge requests." t)
(autoload 'omacs-mr-open "omacs-mr" "Open the review of a merge request." t)

;;;###autoload
(autoload 'omacs-command-map "omacs" "Keymap for omacs commands." nil 'keymap)
(defvar omacs-command-map
  (let ((map (make-sparse-keymap)))
    (dolist (binding '(("c" "Toggle conversation" omacs-toggle)
                       ("C" "Conversation here" omacs-here)
                       ("n" "New session" omacs-new-session)
                       ("r" "Resume session" omacs-resume)
                       ("x" "Stop session" omacs-kill-session)
                       ("q" "Quick prompt" omacs-quick-prompt)
                       ("a" "Add region" omacs-add-region)
                       ("b" "Add buffer" omacs-add-buffer)
                       ("f" "Add file" omacs-add-file)
                       ("e" "Add diagnostics" omacs-add-diagnostics)
                       ("i" "Attach image" omacs-attach-image)
                       ("l" "Changed files" omacs-changed-files)
                       ("j" "Last edit" omacs-visit-last-edit)
                       ("F" "Follow edits" omacs-follow-mode)
                       ("d" "Review" omacs-review)
                       ("k" "Interrupt" omacs-interrupt)
                       ("RET" "Respond" omacs-respond)
                       ("y" "Approve" omacs-approve)
                       ("N" "Deny" omacs-deny)
                       ("m" "Select model" omacs-select-model)
                       ("t" "Cycle thinking" omacs-cycle-thinking)
                       ("T" "Show thinking" omacs-toggle-thinking)
                       ("/" "Slash command" omacs-slash-command)
                       ("!" "Shell command" omacs-shell-command)
                       ("?" "Side question" omacs-btw)
                       ("h" "Session tree" omacs-tree)
                       ("g" "Sub-agents" omacs-agents)
                       ("o" "Todos" omacs-todos)
                       ("s" "Scheduled tasks" omacs-sched)
                       ("v" "Merge requests" omacs-mr)
                       ("V" "Open merge request" omacs-mr-open)
                       ("." "Menu" omacs-menu)))
      (keymap-set map (car binding) (cons (cadr binding) (caddr binding))))
    map)
  "Prefix keymap for omacs commands.")
(fset 'omacs-command-map omacs-command-map)

(defvar-local omacs-buffer-session nil
  "Session represented by the current buffer, or nil.")
(defvar-local omacs-buffer-kind nil
  "Kind of omacs view represented by the current buffer, or nil.")

(define-error 'omacs-error "Omacs error")

(defun omacs-conversation-buffer-p (buffer)
  "Return non-nil if live BUFFER is a conversation view, not a code view."
  (and (buffer-live-p buffer)
       (memq (buffer-local-value 'omacs-buffer-kind buffer)
             '(transcript composer form edit files tree agents btw todos models))))

(defun omacs-get (object &rest keys)
  "Look up KEYS in nested OBJECT; return nil for a missing level.
Use strings for JSON objects and zero-based integers for arrays."
  (while (and object keys)
    (let ((key (pop keys)))
      (setq object
            (cond ((hash-table-p object) (gethash key object))
                  ((and (vectorp object) (natnump key) (< key (length object)))
                   (aref object key))))))
  object)

(defun omacs-local-file-name-p (name)
  "Return non-nil for a nonempty local file NAME, not a URI.
Reject remote syntax and NULs without accessing the file system."
  (and (stringp name) (> (length name) 0)
       (not (string-match-p "\0\\|\\`[[:alpha:]][[:alnum:].+-]*://" name))
       (not (file-remote-p name))))

(defun omacs-web-url-p (url)
  "Return non-nil if URL is a plain HTTP or HTTPS URL."
  (and (stringp url)
       (let ((case-fold-search t))
         (string-match-p "\\`https?://[^[:space:][:cntrl:]]+\\'" url))))

(defun omacs-call-handler (description function &rest args)
  "Call FUNCTION with ARGS, isolating failures and labeling them DESCRIPTION.
Return its result, or nil if FUNCTION is nil or signals an error or quit."
  (when function
    (condition-case err
        (save-match-data
          (save-current-buffer
            (apply function args)))
      ((error quit)
       (omacs-log "%s handler signalled %s" description (car err))
       nil))))

(defconst omacs--log-max-lines 1000)
(defconst omacs--log-max-line-length 4096)
(defvar-local omacs--log-lines 0)

(defun omacs-log (format-string &rest args)
  "Append a timestamped line from FORMAT-STRING and ARGS to *omacs-log*.
Callers must not include secrets."
  (with-current-buffer (get-buffer-create "*omacs-log*")
    (unless (eq major-mode 'special-mode)
      (special-mode)
      (buffer-disable-undo)
      (setq omacs-buffer-kind 'log))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (let* ((print-escape-newlines t)
               (text (apply #'format format-string args))
               (end (min (length text) omacs--log-max-line-length)))
          (insert (format-time-string "%Y-%m-%d %H:%M:%S ")
                  (replace-regexp-in-string "[\n\r]+" " " (substring text 0 end))
                  (if (< end (length text)) "…" "") "\n"))
        (when (> (cl-incf omacs--log-lines) omacs--log-max-lines)
          (goto-char (point-min))
          (forward-line (- omacs--log-lines omacs--log-max-lines))
          (delete-region (point-min) (point))
          (setq omacs--log-lines omacs--log-max-lines))))))

(defmacro omacs-log-debug (format-string &rest args)
  "Log FORMAT-STRING and ARGS only if `omacs-debug' is non-nil."
  (declare (indent 1) (debug t))
  `(when omacs-debug
     (omacs-log ,format-string ,@args)))

(defun omacs-project-root (&optional buffer)
  "Return the absolute project directory of BUFFER, with a trailing slash."
  (with-current-buffer (or buffer (current-buffer))
    (file-name-as-directory
     (expand-file-name (funcall omacs-project-root-function (current-buffer))))))

(declare-function omacs-session-get "omacs-session" (session key &optional default))
(declare-function omacs-session-put "omacs-session" (session key value))
(declare-function omacs-session-set-current "omacs-session" (session))
(declare-function omacs-session-activity "omacs-session" (session))
(declare-function omacs-sessions "omacs-session" ())
(declare-function omacs-ensure-session "omacs-sessions" (&optional root))
(declare-function omacs-transcript-buffer "omacs-transcript" (session &optional create))
(declare-function omacs-composer-buffer "omacs-composer" (session &optional create))
(declare-function omacs-dialog-requests "omacs-dialog" (session))
(declare-function omacs-code-window-p "omacs-files" (window))

(cl-defstruct (omacs--placement (:constructor omacs--make-placement))
  origin previous layout)

(defun omacs--placement (session)
  "Return SESSION's placement history on the selected frame."
  (let* ((table (or (omacs-session-get session 'layout-frames)
                    (omacs-session-put session 'layout-frames
                                       (make-hash-table :test #'eq :weakness 'key))))
         (frame (selected-frame)))
    (or (gethash frame table)
        (puthash frame (omacs--make-placement) table))))

(defun omacs--view-kind (window)
  "Return the kind of pair view in WINDOW, or nil."
  (let ((kind (buffer-local-value 'omacs-buffer-kind (window-buffer window))))
    (and (memq kind '(transcript composer)) kind)))

(defun omacs--pair-windows (session frame)
  "Return the windows of SESSION's pair on FRAME, including duplicates."
  (cl-remove-if-not
   (lambda (window)
     (and (omacs--view-kind window)
          (eq (buffer-local-value 'omacs-buffer-session (window-buffer window)) session)))
   (window-list frame 'nomini)))

(defun omacs-conversation-windows (session &optional frame)
  "Return SESSION's (TRANSCRIPT-WINDOW . COMPOSER-WINDOW) on FRAME.
Either window may be nil.  FRAME defaults to the selected frame."
  (let (transcript composer)
    (dolist (window (omacs--pair-windows session frame))
      (pcase (omacs--view-kind window)
        ('transcript (unless transcript (setq transcript window)))
        ('composer (unless composer (setq composer window)))))
    (cons transcript composer)))

(defun omacs--pair-layout (windows)
  "Return the layout of WINDOWS when they form a complete pair."
  (when (= (length windows) 2)
    (let* ((first (car windows))
           (second (cadr windows))
           (layout (or (window-parameter first 'omacs--layout)
                       (window-parameter first 'window-side))))
      (and (not (eq (omacs--view-kind first) (omacs--view-kind second)))
           (eq layout (or (window-parameter second 'omacs--layout)
                          (window-parameter second 'window-side)))
           layout))))

(defun omacs--buffer-state (window)
  "Capture WINDOW's buffer, positions and dedication for a later return."
  (list (window-buffer window) (window-start window) (window-point window)
        (window-dedicated-p window)))

(defun omacs--recent-code-window ()
  "Return the most recently used code window of the selected frame."
  (let (recent)
    (dolist (window (window-list nil 'nomini) recent)
      (when (and (omacs-code-window-p window)
                 (or (not recent) (> (window-use-time window) (window-use-time recent))))
        (setq recent window)))))

(defun omacs--remember-origin (placement)
  "Record the selected window and most recent code buffer in PLACEMENT."
  (let ((origin (selected-window))
        (code (omacs--recent-code-window)))
    (unless (window-minibuffer-p origin)
      (setf (omacs--placement-origin placement) origin))
    (when code
      (setf (omacs--placement-previous placement) (omacs--buffer-state code)))))

(defun omacs--code-buffer-p (buffer)
  "Return non-nil if BUFFER can be restored instead of a conversation."
  (and (buffer-live-p buffer) (not (omacs-conversation-buffer-p buffer))))

(defun omacs--previous-buffer-state (window placement)
  "Find a code buffer to reclaim WINDOW, using PLACEMENT as a fallback."
  (or (cl-find-if #'omacs--code-buffer-p (window-prev-buffers window) :key #'car)
      (let ((previous (omacs--placement-previous placement)))
        (and (omacs--code-buffer-p (car previous)) previous))
      (list (or (cl-find-if (lambda (buffer)
                             (and (omacs--code-buffer-p buffer)
                                  (not (string-prefix-p " " (buffer-name buffer)))))
                           (buffer-list (window-frame window)))
                (get-buffer-create "*scratch*")))))

(defun omacs--set-pair-parameters (window)
  "Install omacs' \\[delete-other-windows] behavior on WINDOW."
  (set-window-parameter window 'no-delete-other-windows t)
  (set-window-parameter window 'delete-other-windows #'omacs--maximize-pair))

(defun omacs--clear-pair-parameters (window)
  "Remove omacs' layout parameters from WINDOW."
  (when (eq (window-parameter window 'delete-other-windows) #'omacs--maximize-pair)
    (set-window-parameter window 'delete-other-windows nil)
    (set-window-parameter window 'no-delete-other-windows nil))
  (set-window-parameter window 'omacs--layout nil)
  (set-window-parameter window 'omacs--replaced nil))

(defun omacs--clear-unused-pair-parameters (frame)
  "Clear pair parameters on FRAME's windows that no longer show a view."
  (dolist (window (window-list frame 'nomini))
    (when (and (eq (window-parameter window 'delete-other-windows) #'omacs--maximize-pair)
               (not (omacs--view-kind window)))
      (omacs--clear-pair-parameters window))))

(add-hook 'window-buffer-change-functions #'omacs--clear-unused-pair-parameters)

(defun omacs-popup-window-parameters-h ()
  "Set omacs' window parameters on a newly opened popup.
Use on Doom's `+popup-create-window-hook', which selects the popup
and runs also when Doom restores it."
  (let ((window (selected-window)))
    (cond
     ((omacs--view-kind window)
      (omacs--set-pair-parameters window))
     ;; Doom hides the mode line after it has recorded the height to
     ;; preserve, and a height that no longer matches is not preserved.
     ((eq (window-parameter window 'window-side) 'omacs-auxiliary)
      (window-preserve-size window nil t)))))

(defun omacs--restore-window (window state)
  "Give WINDOW back to the buffer and positions recorded in STATE."
  (cl-destructuring-bind (buffer &optional start point dedication) state
    (omacs--clear-pair-parameters window)
    (set-window-dedicated-p window nil)
    (set-window-buffer window buffer)
    (when start (set-window-start window start))
    (when point (set-window-point window point))
    (set-window-dedicated-p window dedication)))

(defun omacs--remove-pair (windows placement)
  "Remove the pair WINDOWS, reclaiming any taken-over main window.
PLACEMENT records the code buffer to restore if window history is gone."
  (dolist (window (reverse windows))
    (let ((replaced (window-parameter window 'omacs--replaced))
          (ordinary (not (or (window-parameter window 'window-side)
                             (window-parameter window 'popup)))))
      (if (or replaced
              (and ordinary (not (window-parameter window 'omacs--layout)))
              (not (eq (window-deletable-p window) t)))
          (omacs--restore-window
           window (if (omacs--code-buffer-p (car replaced))
                      replaced
                    (omacs--previous-buffer-state window placement)))
        (delete-window window)))))

(defun omacs-hide-conversation (session)
  "Hide SESSION's pair on this frame, leaving both buffers alive."
  (when-let* ((windows (omacs--pair-windows session nil)))
    (let* ((placement (omacs--placement session))
           (origin (omacs--placement-origin placement))
           (inside (memq (selected-window) windows)))
      (omacs--remove-pair windows placement)
      (when (and inside (window-live-p origin))
        (select-window origin)))))

(defun omacs--composer-height (layout)
  "Return the desired composer height in lines for LAYOUT."
  (max 1 (- omacs-composer-height (if (eq layout 'bottom) 2 0))))

(defun omacs--fit-height (window height)
  "Resize WINDOW toward HEIGHT, as far as space permits."
  (let* ((delta (- height (window-total-height window)))
         (change (window-resizable window delta nil 'preserved)))
    (unless (zerop change)
      (window-resize window change nil 'preserved))))

(defun omacs--show-here (transcript composer)
  "Display TRANSCRIPT in the selected window and COMPOSER below it."
  (let* ((window (selected-window))
         (window-combination-limit t)
         (switch-to-buffer-obey-display-actions nil))
    (when (or (window-minibuffer-p window)
              (window-parameter window 'window-side)
              (omacs-conversation-buffer-p (window-buffer window)))
      (user-error "Select an ordinary code window for the here layout"))
    (let* ((state (omacs--buffer-state window))
           (input (or (split-window-no-error window (- (omacs--composer-height 'here)) 'below)
                      (split-window-no-error window nil 'below))))
      (unless input
        (user-error "Not enough room for the omacs conversation"))
      (set-window-parameter window 'omacs--replaced state)
      (set-window-dedicated-p window nil)
      (switch-to-buffer transcript nil t)
      (set-window-dedicated-p input nil)
      (set-window-buffer input composer)
      (cons window input))))

(defun omacs--next-side-slot (side)
  "Return a free slot after existing windows on SIDE."
  (let ((slot 0))
    (dolist (window (window-list nil 'nomini) slot)
      (let ((occupied (window-parameter window 'window-slot)))
        (when (and (eq (window-parameter window 'window-side) side)
                   (numberp occupied))
          (setq slot (max slot (1+ occupied))))))))

(defun omacs--display-below (buffer alist)
  "Display BUFFER below the window in ALIST's `omacs-above' entry."
  (let* ((above (alist-get 'omacs-above alist))
         (side (window-parameter above 'window-side))
         (parent (window-parent above))
         (stack (and side parent (eq (window-parameter parent 'window-side) side)))
         (slot (and side (omacs--next-side-slot side)))
         (height (alist-get 'window-height alist))
         (window-combination-resize (and side 'side))
         ;; Separate the first bottom pair from the main area's combination.
         (window-combination-limit (not stack)))
    (when (or (not stack) (window-combined-p above))
      (when-let* ((window (or (and (integerp height)
                                  (split-window-no-error above (- height) 'below))
                             (split-window-no-error above nil 'below))))
        (when side
          (set-window-parameter window 'window-slot slot))
        (window--display-buffer buffer window 'window alist)))))

(defun omacs--bottom-tail (side-window)
  "Return the last leaf of a vertical bottom SIDE-WINDOW, if any."
  (if (window-live-p side-window)
      side-window
    (when-let* ((child (window-child side-window))
                ((window-combined-p child)))
      (while (window-next-sibling child)
        (setq child (window-next-sibling child)))
      child)))

(defun omacs--display-new-side (buffer alist)
  "Display BUFFER in a fresh native side window using ALIST.
Unlike `display-buffer-in-side-window', never reuse an occupied slot."
  (let* ((side (alist-get 'side alist))
         (root (window-with-parameter 'window-side side nil t))
         (before (and root (current-window-configuration)))
         (tail (and root (eq side 'bottom) (omacs--bottom-tail root)))
         (windows (and root (window-list nil 'nomini)))
         (window
          (if tail
              (let* ((size (alist-get 'window-height alist))
                     (height (if (floatp size) (round (* size (frame-height))) size)))
                (when (integerp height)
                  (omacs--fit-height root (+ height (window-total-height root))))
                (omacs--display-below
                 buffer `((omacs-above . ,tail) (window-height . ,height)
                          (dedicated . side) ,@alist)))
            (display-buffer-in-side-window
             buffer (cons (cons 'slot (omacs--next-side-slot side)) alist)))))
    (if (and before (or (not window) (memq window windows)))
        (progn (set-window-configuration before) nil)
      window)))

(defun omacs--display-popup-view (buffer action)
  "Display BUFFER using ACTION unless a rule takes another view's window.
In that case leave the other view in place and use the package's action."
  (if (not (or display-buffer-alist display-buffer-overriding-action))
      (display-buffer buffer action)
    (let* ((configuration (current-window-configuration))
           (windows (window-list nil 'nomini))
           (window (display-buffer buffer action)))
      (if (memq window windows)
          (progn
            (set-window-configuration configuration)
            (let ((display-buffer-overriding-action action))
              (display-buffer buffer)))
        window))))

(defun omacs--show-popup-pair (transcript composer layout)
  "Display TRANSCRIPT and then COMPOSER through actions for LAYOUT."
  (let* ((height (omacs--composer-height layout))
         (size (if (eq layout 'bottom)
                   (cons 'window-height (+ 18 height))
                 (cons 'window-width omacs-conversation-width)))
         (output (omacs--display-popup-view
                  transcript
                  `((omacs--display-new-side display-buffer-no-window)
                    (allow-no-window . t) (side . ,layout) ,size
                    (window-parameters . ((no-other-window . t))))))
         (input (and output
                     (omacs--display-popup-view
                      composer
                      `((omacs--display-below display-buffer-no-window)
                        (allow-no-window . t) (omacs-above . ,output)
                        (window-height . ,height) (dedicated . side)
                        (window-parameters . ((no-other-window . t))))))))
    (and input (cons output input))))

(defcustom omacs-conversation-display-function nil
  "Optional function for displaying a non-here conversation pair.
It receives TRANSCRIPT and COMPOSER buffers and the LAYOUT symbol, and
returns a cons of their windows, or nil to use the built-in display."
  :type '(choice (const nil) function)
  :group 'omacs)

(defvar omacs-conversation-display-functions nil
  "Abnormal hook called with the displayed (TRANSCRIPT . COMPOSER) window pair.
Runs when the pair is shown, including when an existing pair is reused.")

(defvar omacs-auxiliary-display-functions nil
  "Abnormal hook called with the live window displaying an auxiliary view.")

(defun omacs--build-pair (session layout windows placement)
  "Replace WINDOWS with SESSION's pair in LAYOUT.
Use PLACEMENT to repair any window a view took over."
  (let ((configuration (current-window-configuration))
        (inside (memq (selected-window) windows))
        (origin (omacs--placement-origin placement))
        complete)
    (unwind-protect
        (progn
          (omacs--remove-pair windows placement)
          (when (and inside (eq layout 'here) (window-live-p origin))
            (select-window origin))
          (let* ((transcript (omacs-transcript-buffer session t))
                 (composer (omacs-composer-buffer session t))
                 (pair (if (eq layout 'here)
                           (omacs--show-here transcript composer)
                         (or (when omacs-conversation-display-function
                               (funcall omacs-conversation-display-function
                                        transcript composer layout))
                             (omacs--show-popup-pair transcript composer layout)))))
            (unless (and pair (eq (window-buffer (car pair)) transcript)
                         (eq (window-buffer (cdr pair)) composer))
              (user-error "Not enough room for the omacs conversation"))
            (omacs--fit-height (cdr pair) (omacs--composer-height layout))
            (dolist (window (list (car pair) (cdr pair)))
              (set-window-parameter window 'omacs--layout layout)
              (omacs--set-pair-parameters window))
            (setq complete pair)))
      (unless complete
        (set-window-configuration configuration)))))

;;;###autoload
(defun omacs-show-conversation (session &optional layout)
  "Show SESSION's pair without selecting its windows.
With LAYOUT use that layout; otherwise keep an intact pair or use
`omacs-layout'.  Return (TRANSCRIPT-WINDOW . COMPOSER-WINDOW)."
  (let* ((placement (omacs--placement session))
         (windows (omacs--pair-windows session nil))
         (intact (omacs--pair-layout windows))
         (wanted (or layout intact
                     (and windows (omacs--placement-layout placement))
                     omacs-layout))
         (pair
          (save-selected-window
            (unless (memq (selected-window) windows)
              (omacs--remember-origin placement))
            (if (eq intact wanted)
                (omacs-conversation-windows session)
              (omacs--build-pair session wanted windows placement)))))
    (setf (omacs--placement-layout placement) wanted)
    (omacs-session-set-current session)
    (save-selected-window
      (run-hook-with-args 'omacs-conversation-display-functions pair))
    pair))

(defun omacs--maximize-pair (window)
  "Replace WINDOW's frame layout with its conversation in ordinary windows."
  (let ((session (buffer-local-value 'omacs-buffer-session (window-buffer window)))
        (kind (omacs--view-kind window)))
    (if (not (and session kind))
        (progn
          (omacs--clear-pair-parameters window)
          (delete-other-windows window))
      (with-selected-window window
        (let* ((placement (omacs--placement session))
               (code (omacs--recent-code-window))
               (previous (if code (omacs--buffer-state code)
                           (omacs--placement-previous placement))))
          (omacs-hide-conversation session)
          (when (window-live-p code)
            (select-window code))
          (let ((ignore-window-parameters t))
            (delete-other-windows))
          (when (omacs--code-buffer-p (car previous))
            (omacs--restore-window (selected-window) previous))
          (let ((pair (omacs-show-conversation session 'here)))
            (select-window (if (eq kind 'transcript) (car pair) (cdr pair)))))))))

;;;###autoload
(defun omacs-toggle ()
  "Show the current conversation, enter its composer, or hide the pair."
  (interactive)
  (let* ((local-session omacs-buffer-session)
         (local-windows (and local-session (omacs--pair-windows local-session nil)))
         (session
          (cond
           ((not local-session) (omacs-ensure-session))
           ((or (omacs-session-live-p local-session) (omacs-session-file local-session)
                (and (omacs--pair-layout local-windows) (memq (selected-window) local-windows)))
            local-session)
           (t (omacs-ensure-session (omacs-session-root local-session)))))
         (windows (if (eq session local-session) local-windows (omacs--pair-windows session nil))))
    (cond
     ((not (omacs--pair-layout windows))
      (select-window (cdr (omacs-show-conversation session))))
     ((memq (selected-window) windows)
      (omacs-hide-conversation session))
     (t
      (omacs--remember-origin (omacs--placement session))
      (omacs-session-set-current session)
      (let ((pair (omacs-conversation-windows session)))
        (run-hook-with-args 'omacs-conversation-display-functions pair)
        (select-window (cdr pair)))))))

;;;###autoload
(defun omacs-here ()
  "Show the current conversation here once and select its composer."
  (interactive)
  (let ((session (or omacs-buffer-session (omacs-ensure-session))))
    (select-window (cdr (omacs-show-conversation session 'here)))))

(defun omacs--free-window-p (window)
  "Return non-nil if WINDOW holds a live window that is free for code.
A side window is not free, nor is a window that shows a conversation view."
  (if (window-live-p window)
      (not (or (window-parameter window 'window-side)
               (omacs-conversation-buffer-p (window-buffer window))))
    (let ((child (window-child window))
          free)
      (while (and child (not free))
        (setq free (omacs--free-window-p child)
              child (window-next-sibling child)))
      free)))

(defun omacs--free-area ()
  "Return the smallest window that holds every free window of the frame.
Return the root window of the selected frame if none of its windows is free."
  (let ((area (frame-root-window))
        only)
    (while (let ((child (window-child area))
                 (count 0))
             (while child
               (when (omacs--free-window-p child)
                 (setq only child
                       count (1+ count)))
               (setq child (window-next-sibling child)))
             (= count 1))
      (setq area only))
    area))

(defun omacs--split-for-auxiliary (head height)
  "Return a new window on top of the auxiliary stack whose top is HEAD.
The window above the stack gives the new window HEIGHT lines, and at most
half of its own.  The first window of a stack, with HEAD nil, takes the
bottom of the free area.  Return nil if `window-min-height' lines cannot
be had."
  (let* ((above (if head
                    (and (window-combined-p head) (window-prev-sibling head))
                  (omacs--free-area)))
         (half (if above (/ (window-total-height above) 2) 0))
         (lines (if height (min height half) half))
         ;; Doom redirects the split of a popup, and Emacs the split of a
         ;; frame's root window beside side windows.
         (ignore-window-parameters t)
         (window-combination-resize nil)
         ;; A parent of its own keeps the stack with the area above it.
         (window-combination-limit (not head)))
    (when (>= lines window-min-height)
      (split-window-no-error above (- lines) 'below))))

(defun omacs-display-buffer-in-auxiliary-stack (buffer alist)
  "Display BUFFER on top of the selected frame's auxiliary stack.
This is a `display-buffer' action function.  The stack is at the bottom of
the area that side windows and conversations leave free, which is the
bottom right of the frame in the `left' layout.  A number as the
`window-height' in ALIST is the height of the new window.  It never takes
more than half of the area above the stack.  When that area is too small
to split, BUFFER takes the place of the buffer in the top stack window.

A stack window is a sibling of the area above it, so closing it returns
its lines to that area.  Its `window-side' parameter is `omacs-auxiliary'.
Emacs then treats it as a side window: it does not show other buffers
in it, and it keeps the windows above the stack in one combination.  The
stack is not one of the four side window groups, because `delete-window'
fails in a group whose windows all preserve their height."
  (let* ((size (alist-get 'window-height alist))
         (height (cond ((integerp size) size)
                       ((floatp size)
                        (round (* size (window-total-height (frame-root-window)))))))
         (head (window-with-parameter 'window-side 'omacs-auxiliary))
         (new (omacs--split-for-auxiliary head height))
         (window (or new head)))
    (when new
      (set-window-parameter new 'window-side 'omacs-auxiliary)
      (add-to-list 'window-persistent-parameters '(window-side . writable)))
    (when window
      ;; The window has its height; `display-buffer' would take the lines
      ;; that are missing from every window around it.
      (window--display-buffer buffer window (if new 'window 'reuse)
                              `((window-height) (preserve-size nil . t)
                                (dedicated . side) ,@alist)))))

(defun omacs-display-auxiliary (buffer &optional no-select)
  "Display and select auxiliary BUFFER on top of the auxiliary stack.
With NO-SELECT, leave the cursor in the window that has it."
  (let* ((origin (selected-window))
         (kind (buffer-local-value 'omacs-buffer-kind buffer))
         (height (if (memq kind '(form edit)) 0.4 0.3))
         (window (display-buffer
                  buffer
                  `((display-buffer-reuse-window omacs-display-buffer-in-auxiliary-stack
                                                 display-buffer-no-window)
                    (allow-no-window . t) (window-height . ,height)))))
    (when (window-live-p window)
      (cond
       ((not no-select) (select-window window))
       ;; A display rule may have selected the popup, as Doom's rules do.
       ((window-live-p origin) (select-window origin)))
      (run-hook-with-args 'omacs-auxiliary-display-functions window))
    window))

(defun omacs-close-auxiliary (buffer)
  "Kill auxiliary BUFFER and give back the window that shows it.
Select the window that was selected when BUFFER was displayed.  Killing
the buffer alone would leave that choice to Emacs, which skips windows
marked `no-other-window', as Doom marks the conversation."
  (let ((window (get-buffer-window buffer t)))
    (if window
        (quit-restore-window window 'kill)
      (kill-buffer buffer))))

(defun omacs-modeline-string ()
  "Return a global segment counting working sessions and user requests.
Read only cached state, counting each waiting session once."
  (let ((working 0) (waiting 0))
    (dolist (session (omacs-sessions))
      (cond
       ((omacs-dialog-requests session) (cl-incf waiting))
       ((memq (omacs-session-activity session) '(working waiting compacting retrying))
        (cl-incf working))))
    (unless (and (zerop working) (zerop waiting))
      (concat " omacs"
              (when (> working 0) (format " %d working" working))
              (when (> waiting 0) (format " %d waiting" waiting))))))

(defconst omacs--modeline-item '(:eval (omacs-modeline-string)))

(defun omacs--modeline-update (_session what _data)
  "Redisplay the global segment when cached state WHAT changes."
  (when (memq what '(activity dialog exit))
    (force-mode-line-update t)))

(defvar omacs-session-change-functions)

;;;###autoload
(define-minor-mode omacs-modeline-mode
  "Display the omacs status segment in `global-mode-string'."
  :global t
  :group 'omacs
  (if omacs-modeline-mode
      (progn
        (add-to-list 'global-mode-string omacs--modeline-item t)
        (add-hook 'omacs-session-change-functions #'omacs--modeline-update))
    (setq global-mode-string (delete omacs--modeline-item global-mode-string))
    (remove-hook 'omacs-session-change-functions #'omacs--modeline-update))
  (force-mode-line-update t))

(provide 'omacs)

;; The modules load after the base is provided, because each of them
;; requires it.  Keep the list in dependency order.
(require 'omacs-rpc)
(require 'omacs-session)
(require 'omacs-host)
(require 'omacs-markdown)
(require 'omacs-transcript)
(require 'omacs-form)
(require 'omacs-files)
(require 'omacs-review)
(require 'omacs-agents)
(require 'omacs-sessions)
(require 'omacs-tools)
(require 'omacs-composer)
(require 'omacs-dialog)
(require 'omacs-menu)
(require 'omacs-models)

;;; omacs.el ends here
