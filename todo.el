;;; todo.el --- Two-pane todo.txt interface -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: sekva
;; Keywords: convenience
;; Package-Requires: ((emacs "27.1"))

;;; Commentary:

;; Run `todo-txt-open' and choose a directory containing todo.txt and
;; done.txt.  Changes remain in memory until `todo-txt-commit' is called.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup todo-txt nil
  "A small two-pane interface for todo.txt files."
  :group 'convenience)

(defcustom todo-txt-todo-file-name "todo.txt"
  "File name used for active tasks."
  :type 'string)

(defcustom todo-txt-done-file-name "done.txt"
  "File name used for completed tasks."
  :type 'string)

(defface todo-txt-priority-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face used for todo.txt priorities.")

(defface todo-txt-date-face
  '((t :inherit font-lock-constant-face))
  "Face used for dates.")

(defface todo-txt-completed-face
  '((t :inherit shadow :strike-through t))
  "Face used for completed tasks.")

(cl-defstruct (todo-txt-task (:constructor todo-txt--make-task))
  line completed completion-date creation-date sequence)

(cl-defstruct (todo-txt-session (:constructor todo-txt--make-session))
  directory tasks dirty todo-buffer done-buffer)

(defvar-local todo-txt--session nil)
(defvar-local todo-txt--pane nil)
(defvar-local todo-txt--closing nil)

(defvar todo-txt-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'todo-txt-next-line)
    (define-key map (kbd "p") #'todo-txt-previous-line)
    (define-key map (kbd "TAB") #'todo-txt-other-pane)
    (define-key map (kbd "<tab>") #'todo-txt-other-pane)
    (define-key map (kbd "x") #'todo-txt-toggle-done)
    (define-key map (kbd "a") #'todo-txt-add)
    (define-key map (kbd "e") #'todo-txt-edit)
    (define-key map (kbd "d") #'todo-txt-delete)
    (define-key map (kbd "c") #'todo-txt-commit)
    (define-key map (kbd "g") #'todo-txt-reload)
    (define-key map (kbd "q") #'todo-txt-quit)
    (define-key map (kbd "?") #'todo-txt-help)
    map))

(define-derived-mode todo-txt-mode special-mode "Todo.txt"
  "Major mode for a pane in the todo.txt interface."
  (setq-local truncate-lines t)
  (setq-local revert-buffer-function #'todo-txt-reload)
  (add-hook 'kill-buffer-query-functions #'todo-txt--confirm-buffer-kill nil t))

(defun todo-txt--date-today ()
  (format-time-string "%Y-%m-%d"))

(defun todo-txt--valid-date-p (date)
  (and (string-match-p
        "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" date)
       (condition-case nil
           (let* ((year (string-to-number (substring date 0 4)))
                  (month (string-to-number (substring date 5 7)))
                  (day (string-to-number (substring date 8 10)))
                  (decoded
                   (decode-time (encode-time 0 0 0 day month year))))
             (and (= day (decoded-time-day decoded))
                  (= month (decoded-time-month decoded))
                  (= year (decoded-time-year decoded))))
         (error nil))))

(defun todo-txt--read-date (prompt default)
  (let ((date (read-string prompt nil nil default)))
    (unless (todo-txt--valid-date-p date)
      (user-error "Invalid date: %s (expected YYYY-MM-DD)" date))
    date))

(defun todo-txt--parse-line (line sequence)
  (let ((completed (string-match-p "\\`x[ \t]+" line))
        completion-date
        creation-date)
    (if completed
        (when (string-match
               "\\`x[ \t]+\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)\\(?:[ \t]+([A-Z])\\)?\\(?:[ \t]+\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)\\)?"
               line)
          (setq completion-date (match-string 1 line)
                creation-date (match-string 2 line)))
      (when (string-match
             "\\`\\(?:([A-Z])[ \t]+\\)?\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)"
             line)
        (setq creation-date (match-string 1 line))))
    (todo-txt--make-task
     :line line
     :completed completed
     :completion-date completion-date
     :creation-date creation-date
     :sequence sequence)))

(defun todo-txt--read-file (file start-sequence)
  (with-temp-buffer
    (insert-file-contents file)
    (let ((sequence start-sequence)
          tasks)
      (dolist (line (split-string (buffer-string) "\n" t))
        (push (todo-txt--parse-line line sequence) tasks)
        (setq sequence (1+ sequence)))
      (nreverse tasks))))

(defun todo-txt--load-tasks (directory)
  (let* ((todo-file (expand-file-name todo-txt-todo-file-name directory))
         (done-file (expand-file-name todo-txt-done-file-name directory))
         (todo-tasks (todo-txt--read-file todo-file 0)))
    (append todo-tasks
            (todo-txt--read-file done-file (length todo-tasks)))))

(defun todo-txt--task-date (task)
  (if (todo-txt-task-completed task)
      (or (todo-txt-task-completion-date task)
          (todo-txt-task-creation-date task)
          "")
    (or (todo-txt-task-creation-date task) "")))

(defun todo-txt--task-newer-p (left right)
  (let ((left-date (todo-txt--task-date left))
        (right-date (todo-txt--task-date right)))
    (if (string= left-date right-date)
        (< (todo-txt-task-sequence left)
           (todo-txt-task-sequence right))
      (string> left-date right-date))))

(defun todo-txt--tasks-for-pane (session pane)
  (sort
   (cl-remove-if-not
    (if (eq pane 'done)
        #'todo-txt-task-completed
      (lambda (task) (not (todo-txt-task-completed task))))
    (copy-sequence (todo-txt-session-tasks session)))
   #'todo-txt--task-newer-p))

(defun todo-txt--fontify-line (start end completed)
  (when completed
    (add-text-properties start end '(face todo-txt-completed-face)))
  (save-excursion
    (goto-char start)
    (when (re-search-forward
           "\\(?:^\\|[ \t]\\)\\(([A-Z])\\)\\(?:[ \t]\\|$\\)" end t)
      (add-face-text-property (match-beginning 1) (match-end 1)
                              'todo-txt-priority-face t))
    (goto-char start)
    (while (re-search-forward
            "\\_<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\_>" end t)
      (add-face-text-property (match-beginning 0) (match-end 0)
                              'todo-txt-date-face t))))

(defun todo-txt--render-buffer (buffer session pane)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (line-number (line-number-at-pos)))
        (erase-buffer)
        (insert (propertize
                 (format "%s  %s\n\n"
                         (if (eq pane 'todo) "TODO" "DONE")
                         (abbreviate-file-name
                          (todo-txt-session-directory session)))
                 'face 'header-line))
        (dolist (task (todo-txt--tasks-for-pane session pane))
          (let ((start (point)))
            (insert (todo-txt-task-line task) "\n")
            (add-text-properties start (point)
                                 `(todo-txt-task ,task
                                   mouse-face highlight))
            (todo-txt--fontify-line
             start (1- (point)) (todo-txt-task-completed task))))
        (goto-char (point-min))
        (forward-line (max 2 (1- line-number)))
        (unless (get-text-property (point) 'todo-txt-task)
          (goto-char (point-min))
          (forward-line 2))))))

(defun todo-txt--render (session)
  (todo-txt--render-buffer
   (todo-txt-session-todo-buffer session) session 'todo)
  (todo-txt--render-buffer
   (todo-txt-session-done-buffer session) session 'done))

(defun todo-txt--task-at-point ()
  (or (get-text-property (point) 'todo-txt-task)
      (get-text-property (line-beginning-position) 'todo-txt-task)
      (user-error "No task on this line")))

(defun todo-txt--mark-dirty (session)
  (setf (todo-txt-session-dirty session) t)
  (todo-txt--update-mode-lines session))

(defun todo-txt--update-mode-lines (session)
  (dolist (buffer (list (todo-txt-session-todo-buffer session)
                        (todo-txt-session-done-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq mode-name
              (if (todo-txt-session-dirty session)
                  "Todo.txt*"
                "Todo.txt"))
        (force-mode-line-update)))))

(defun todo-txt-next-line ()
  "Move to the next task."
  (interactive)
  (forward-line 1)
  (unless (get-text-property (point) 'todo-txt-task)
    (forward-line -1)))

(defun todo-txt-previous-line ()
  "Move to the previous task."
  (interactive)
  (forward-line -1)
  (unless (get-text-property (point) 'todo-txt-task)
    (forward-line 1)))

(defun todo-txt-other-pane ()
  "Select the other todo.txt pane."
  (interactive)
  (let* ((session todo-txt--session)
         (other (if (eq todo-txt--pane 'todo)
                    (todo-txt-session-done-buffer session)
                  (todo-txt-session-todo-buffer session)))
         (window (get-buffer-window other)))
    (if window
        (select-window window)
      (pop-to-buffer other))))

(defun todo-txt-toggle-done ()
  "Complete the task at point, or reopen it from the done pane."
  (interactive)
  (let ((task (todo-txt--task-at-point))
        (session todo-txt--session))
    (if (todo-txt-task-completed task)
        (let ((line (todo-txt-task-line task)))
          (when (string-match "\\`x[ \t]+" line)
            (setq line (substring line (match-end 0))))
          (when (string-match
                 "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[ \t]+"
                 line)
            (setq line (substring line (match-end 0))))
          (setf (todo-txt-task-line task) line
                (todo-txt-task-completed task) nil
                (todo-txt-task-completion-date task) nil))
      (let ((date (todo-txt--date-today)))
        (setf (todo-txt-task-line task)
              (format "x %s %s" date (todo-txt-task-line task))
              (todo-txt-task-completed task) t
              (todo-txt-task-completion-date task) date)))
    (todo-txt--mark-dirty session)
    (todo-txt--render session)))

(defun todo-txt--read-priority ()
  (let ((priority (upcase (string-trim
                           (read-string "Priority (A-Z, empty for none): ")))))
    (unless (or (string-empty-p priority)
                (string-match-p "\\`[A-Z]\\'" priority))
      (user-error "Priority must be one letter from A to Z"))
    priority))

(defun todo-txt-add ()
  "Prompt for and add a new active task."
  (interactive)
  (let* ((description (string-trim (read-string "Task: ")))
         (priority (todo-txt--read-priority))
         (date (todo-txt--read-date "Creation date: " (todo-txt--date-today)))
         (session todo-txt--session)
         (tasks (todo-txt-session-tasks session))
         (sequence (if tasks
                       (1+ (apply #'max
                                  (mapcar #'todo-txt-task-sequence tasks)))
                     0))
         (line (concat
                (unless (string-empty-p priority)
                  (format "(%s) " priority))
                date " " description)))
    (when (string-empty-p description)
      (user-error "Task description cannot be empty"))
    (setf (todo-txt-session-tasks session)
          (append tasks (list (todo-txt--parse-line line sequence))))
    (todo-txt--mark-dirty session)
    (todo-txt--render session)))

(defun todo-txt-edit ()
  "Edit the complete todo.txt line at point."
  (interactive)
  (let* ((task (todo-txt--task-at-point))
         (old-line (todo-txt-task-line task))
         (new-line (string-trim (read-string "Todo.txt line: " old-line))))
    (when (string-empty-p new-line)
      (user-error "Task cannot be empty"))
    (let ((parsed (todo-txt--parse-line
                   new-line (todo-txt-task-sequence task))))
      (setf (todo-txt-task-line task) (todo-txt-task-line parsed)
            (todo-txt-task-completed task) (todo-txt-task-completed parsed)
            (todo-txt-task-completion-date task)
            (todo-txt-task-completion-date parsed)
            (todo-txt-task-creation-date task)
            (todo-txt-task-creation-date parsed)))
    (todo-txt--mark-dirty todo-txt--session)
    (todo-txt--render todo-txt--session)))

(defun todo-txt-delete ()
  "Delete the task at point after confirmation."
  (interactive)
  (let ((task (todo-txt--task-at-point))
        (session todo-txt--session))
    (when (yes-or-no-p (format "Delete \"%s\"? " (todo-txt-task-line task)))
      (setf (todo-txt-session-tasks session)
            (delq task (todo-txt-session-tasks session)))
      (todo-txt--mark-dirty session)
      (todo-txt--render session))))

(defun todo-txt--file-contents (tasks completed)
  (let ((selected
         (cl-remove-if-not
          (if completed
              #'todo-txt-task-completed
            (lambda (task) (not (todo-txt-task-completed task))))
          tasks)))
    (if selected
        (concat (mapconcat #'todo-txt-task-line selected "\n") "\n")
      "")))

(defun todo-txt--atomic-write (file contents)
  (let ((temporary (make-temp-file
                    (expand-file-name ".todo-txt-" (file-name-directory file)))))
    (unwind-protect
        (progn
          (write-region contents nil temporary nil 'silent)
          (set-file-modes temporary
                          (or (and (file-exists-p file) (file-modes file))
                              #o600))
          (rename-file temporary file t))
      (when (file-exists-p temporary)
        (delete-file temporary)))))

(defun todo-txt-commit ()
  "Write all pending changes to todo.txt and done.txt."
  (interactive)
  (let* ((session todo-txt--session)
         (directory (todo-txt-session-directory session))
         (tasks (todo-txt-session-tasks session)))
    (todo-txt--atomic-write
     (expand-file-name todo-txt-todo-file-name directory)
     (todo-txt--file-contents tasks nil))
    (todo-txt--atomic-write
     (expand-file-name todo-txt-done-file-name directory)
     (todo-txt--file-contents tasks t))
    (setf (todo-txt-session-dirty session) nil)
    (todo-txt--update-mode-lines session)
    (message "Committed todo.txt and done.txt")))

(defun todo-txt-reload (&rest _ignored)
  "Discard the in-memory view and reload both files."
  (interactive)
  (let ((session todo-txt--session))
    (when (or (not (todo-txt-session-dirty session))
              (yes-or-no-p "Discard pending todo.txt changes? "))
      (setf (todo-txt-session-tasks session)
            (todo-txt--load-tasks (todo-txt-session-directory session))
            (todo-txt-session-dirty session) nil)
      (todo-txt--update-mode-lines session)
      (todo-txt--render session)
      (message "Reloaded todo.txt and done.txt"))))

(defun todo-txt--confirm-buffer-kill ()
  (or todo-txt--closing
      (not (and todo-txt--session
                (todo-txt-session-dirty todo-txt--session)))
      (yes-or-no-p "Todo.txt has uncommitted changes; close both panes? ")))

(defun todo-txt-quit ()
  "Close both panes, prompting when changes are pending."
  (interactive)
  (let* ((session todo-txt--session)
         (buffers (list (todo-txt-session-todo-buffer session)
                        (todo-txt-session-done-buffer session))))
    (when (or (not (todo-txt-session-dirty session))
              (yes-or-no-p "Todo.txt has uncommitted changes; close anyway? "))
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (setq todo-txt--closing t))
          (kill-buffer buffer)))
      (delete-other-windows))))

(defun todo-txt-help ()
  "Display the todo.txt key bindings."
  (interactive)
  (message
   "n/p move, TAB other pane, x complete/reopen, a add, e edit, d delete, c commit, g reload, q quit"))

;;;###autoload
(defun todo-txt-open (directory)
  "Open the todo.txt interface for DIRECTORY."
  (interactive
   (list (read-directory-name "Todo.txt directory: " nil nil t)))
  (setq directory (file-name-as-directory (expand-file-name directory)))
  (let ((todo-file (expand-file-name todo-txt-todo-file-name directory))
        (done-file (expand-file-name todo-txt-done-file-name directory)))
    (unless (file-readable-p todo-file)
      (user-error "Cannot read %s" todo-file))
    (unless (file-readable-p done-file)
      (user-error "Cannot read %s" done-file))
    (let* ((label (directory-file-name (abbreviate-file-name directory)))
           (todo-buffer (generate-new-buffer (format "*TODO: %s*" label)))
           (done-buffer (generate-new-buffer (format "*DONE: %s*" label)))
           (session (todo-txt--make-session
                     :directory directory
                     :tasks (todo-txt--load-tasks directory)
                     :dirty nil
                     :todo-buffer todo-buffer
                     :done-buffer done-buffer)))
      (dolist (entry `((,todo-buffer . todo) (,done-buffer . done)))
        (with-current-buffer (car entry)
          (todo-txt-mode)
          (setq todo-txt--session session
                todo-txt--pane (cdr entry))))
      (delete-other-windows)
      (switch-to-buffer todo-buffer)
      (let ((done-window (split-window-right)))
        (set-window-buffer done-window done-buffer))
      (todo-txt--render session)
      (message "Todo.txt: press ? for help"))))

(provide 'todo)

;;; todo.el ends here
