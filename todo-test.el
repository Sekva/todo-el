;;; todo-test.el --- Tests for todo.el -*- lexical-binding: t; -*-

(require 'ert)
(require 'todo)

(defmacro todo-txt-test--with-directory (todo done &rest body)
  (declare (indent 2))
  `(let ((directory (make-temp-file "todo-txt-test-" t)))
     (unwind-protect
         (progn
           (write-region ,todo nil (expand-file-name "todo.txt" directory)
                         nil 'silent)
           (write-region ,done nil (expand-file-name "done.txt" directory)
                         nil 'silent)
           ,@body)
       (delete-directory directory t))))

(ert-deftest todo-txt-parse-active-task ()
  (let ((task (todo-txt--parse-line
               "(A) 2026-06-14 Buy bread @shop" 0)))
    (should-not (todo-txt-task-completed task))
    (should (equal (todo-txt-task-creation-date task) "2026-06-14"))))

(ert-deftest todo-txt-parse-completed-task ()
  (let ((task (todo-txt--parse-line
               "x 2026-06-14 (B) 2026-06-10 Fix sink" 0)))
    (should (todo-txt-task-completed task))
    (should (equal (todo-txt-task-completion-date task) "2026-06-14"))
    (should (equal (todo-txt-task-creation-date task) "2026-06-10"))))

(ert-deftest todo-txt-validates-calendar-dates ()
  (should (todo-txt--valid-date-p "2024-02-29"))
  (should-not (todo-txt--valid-date-p "2026-02-29"))
  (should-not (todo-txt--valid-date-p "2026-13-01")))

(ert-deftest todo-txt-directory-prompt-reuses-last-directory ()
  (let ((todo-txt-last-directory "/tmp/remembered/"))
    (cl-letf (((symbol-function 'read-directory-name)
               (lambda (prompt directory default must-match)
                 (should (equal prompt "Todo.txt directory: "))
                 (should (equal directory "/tmp/remembered/"))
                 (should (equal default "/tmp/remembered/"))
                 (should must-match)
                 directory)))
      (should (equal (todo-txt--read-directory) "/tmp/remembered/")))))

(ert-deftest todo-txt-extracts-display-components-without-changing-line ()
  (let* ((line "x 2026-06-14 (B) 2026-06-10 Fix sink @home +house")
         (task (todo-txt--parse-line line 0))
         (components (todo-txt--display-components task)))
    (should (equal (plist-get components :priority) "B"))
    (should (equal (plist-get components :creation-date) "2026-06-10"))
    (should (equal (plist-get components :completion-date) "2026-06-14"))
    (should (equal (plist-get components :body)
                   "Fix sink @home +house"))
    (should (equal (todo-txt-task-line task) line))))

(ert-deftest todo-txt-formats-relative-dates-and-age-faces ()
  (cl-letf (((symbol-function 'todo-txt--date-today)
             (lambda () "2026-06-14")))
    (should (equal (todo-txt--relative-date "2026-06-14") "Hoje"))
    (should (equal (todo-txt--relative-date "2026-06-13") "Ontem"))
    (should (equal (todo-txt--relative-date "2026-06-09") "há 5 dias"))
    (should (eq (todo-txt--date-face "2026-06-14")
                'todo-txt-date-today-face))
    (should (eq (todo-txt--date-face "2025-01-01")
                'todo-txt-date-old-face))))

(ert-deftest todo-txt-highlights-due-dates-by-urgency ()
  (cl-letf (((symbol-function 'todo-txt--date-today)
             (lambda () "2026-06-14")))
    (should (eq (todo-txt--due-face "2026-06-13")
                'todo-txt-due-overdue-face))
    (should (eq (todo-txt--due-face "2026-06-18")
                'todo-txt-due-soon-face))
    (should (eq (todo-txt--due-face "2026-07-01")
                'todo-txt-date-face))))

(ert-deftest todo-txt-assigns-stable-distinct-metadata-colors ()
  (let ((context (todo-txt--metadata-face "@home" 'context))
        (same-context (todo-txt--metadata-face "@home" 'context))
        (project (todo-txt--metadata-face "+home" 'project)))
    (should (equal context same-context))
    (should-not (equal context project))))

(ert-deftest todo-txt-renders-visual-line-without-file-syntax ()
  (let* ((line "x 2026-06-14 (A) 2026-06-13 Task @home +house")
         (task (todo-txt--parse-line line 0)))
    (cl-letf (((symbol-function 'todo-txt--date-today)
               (lambda () "2026-06-14")))
      (with-temp-buffer
        (todo-txt--insert-task task)
        (let ((rendered (buffer-substring-no-properties
                         (point-min) (point-max))))
          (should (string-prefix-p "  ✓ " rendered))
          (should (string-match-p " A " rendered))
          (should-not (string-match-p "(A)" rendered))
          (should (string-match-p "Ontem" rendered))
          (should (string-match-p "concl\\. Hoje" rendered))
          (should (equal (todo-txt-task-line task) line)))))))

(ert-deftest todo-txt-colors-survive-face-unfontification ()
  (let ((task (todo-txt--parse-line
               "(A) 2026-06-14 Task @home due:2026-06-13" 0)))
    (with-temp-buffer
      (todo-txt--insert-task task)
      (font-lock-unfontify-region (point-min) (point-max))
      (goto-char (point-min))
      (search-forward " A ")
      (should (eq (get-text-property (match-beginning 0) 'font-lock-face)
                  'todo-txt-priority-a-face))
      (goto-char (point-min))
      (search-forward "@home")
      (should (get-text-property (match-beginning 0) 'font-lock-face))
      (goto-char (point-min))
      (search-forward "due:2026-06-13")
      (should (eq (get-text-property (match-beginning 0) 'font-lock-face)
                  'todo-txt-due-overdue-face)))))

(ert-deftest todo-txt-header-shows-count-and-dirty-state ()
  (let* ((task (todo-txt--parse-line "2026-06-14 Task" 0))
         (todo-txt--session
          (todo-txt--make-session :tasks (list task) :dirty t))
         (todo-txt--pane 'todo)
         (header (substring-no-properties (todo-txt--header-line))))
    (should (string-match-p "TODO" header))
    (should (string-match-p "1 tarefa" header))
    (should (string-match-p "alterações não salvas" header))))

(ert-deftest todo-txt-sort-most-recent-first ()
  (let* ((older (todo-txt--parse-line "2026-01-01 Older" 0))
         (newer (todo-txt--parse-line "2026-06-14 Newer" 1))
         (session (todo-txt--make-session :tasks (list older newer))))
    (should (equal (mapcar #'todo-txt-task-line
                           (todo-txt--tasks-for-pane session 'todo))
                   '("2026-06-14 Newer" "2026-01-01 Older")))))

(ert-deftest todo-txt-loads-completed-lines-from-either-file ()
  (todo-txt-test--with-directory
      "2026-06-14 Active\nx 2026-06-14 2026-06-13 Already done\n"
      "x 2026-06-12 2026-06-11 Archived\n"
    (let* ((tasks (todo-txt--load-tasks directory))
           (session (todo-txt--make-session :tasks tasks)))
      (should (= (length (todo-txt--tasks-for-pane session 'todo)) 1))
      (should (= (length (todo-txt--tasks-for-pane session 'done)) 2)))))

(ert-deftest todo-txt-commit-partitions-files ()
  (todo-txt-test--with-directory
      "2026-06-14 Active\nx 2026-06-13 2026-06-12 Misplaced\n"
      "x 2026-06-11 2026-06-10 Done\n"
    (let* ((session (todo-txt--make-session
                     :directory (file-name-as-directory directory)
                     :tasks (todo-txt--load-tasks directory)))
           (todo-txt--session session))
      (todo-txt-commit)
      (should (equal (with-temp-buffer
                       (insert-file-contents
                        (expand-file-name "todo.txt" directory))
                       (buffer-string))
                     "2026-06-14 Active\n"))
      (should (equal (with-temp-buffer
                       (insert-file-contents
                        (expand-file-name "done.txt" directory))
                       (buffer-string))
                     (concat "x 2026-06-13 2026-06-12 Misplaced\n"
                             "x 2026-06-11 2026-06-10 Done\n"))))))

(ert-deftest todo-txt-toggle-round-trip ()
  (let* ((task (todo-txt--parse-line "(A) 2026-06-14 Task" 0))
         (session (todo-txt--make-session :tasks (list task)))
         (todo-txt--session session))
    (cl-letf (((symbol-function 'todo-txt--task-at-point)
               (lambda () task))
              ((symbol-function 'todo-txt--render) #'ignore)
              ((symbol-function 'todo-txt--update-mode-lines) #'ignore)
              ((symbol-function 'todo-txt--date-today)
               (lambda () "2026-06-15")))
      (todo-txt-toggle-done)
      (should (equal (todo-txt-task-line task)
                     "x 2026-06-15 (A) 2026-06-14 Task"))
      (todo-txt-toggle-done)
      (should (equal (todo-txt-task-line task)
                     "(A) 2026-06-14 Task"))
      (should-not (todo-txt-task-completed task)))))

(ert-deftest todo-txt-reopens-nonstandard-completed-line ()
  (let* ((task (todo-txt--parse-line "x finished without dates" 0))
         (session (todo-txt--make-session :tasks (list task)))
         (todo-txt--session session))
    (cl-letf (((symbol-function 'todo-txt--task-at-point)
               (lambda () task))
              ((symbol-function 'todo-txt--render) #'ignore)
              ((symbol-function 'todo-txt--update-mode-lines) #'ignore))
      (todo-txt-toggle-done)
      (should (equal (todo-txt-task-line task) "finished without dates"))
      (should-not (todo-txt-task-completed task)))))

(ert-deftest todo-txt-preserves-unknown-lines ()
  (todo-txt-test--with-directory
      "A line outside the usual format\n"
      ""
    (let ((tasks (todo-txt--load-tasks directory)))
      (should (equal (todo-txt-task-line (car tasks))
                     "A line outside the usual format"))
      (should-not (todo-txt-task-completed (car tasks))))))

(provide 'todo-test)

;;; todo-test.el ends here
