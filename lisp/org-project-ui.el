;;; org-project-ui.el --- Live WebSocket browser dashboard for Org projects -*- lexical-binding: t; -*-

;; Serves a local browser dashboard for Org-mode projects, habits, writing
;; pipeline, and reading queue, with live bi-directional WebSocket sync to
;; Emacs (inspired by `org-roam-ui', without colliding with `simple-httpd').

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'org)
(require 'org-clock)
(require 'org-element)
(require 'org-id)
(require 'subr-x)
(require 'websocket)

(declare-function citar-create-note "citar")

(defgroup org-project-ui nil
  "Live browser dashboard for Org-mode project management."
  :group 'org
  :prefix "org-project-ui-")

(defcustom org-project-ui-http-port 35910
  "Localhost HTTP port serving the dashboard UI."
  :type 'integer)

(defcustom org-project-ui-ws-port 35911
  "Localhost WebSocket port for live bi-directional sync."
  :type 'integer)

(defcustom org-project-ui-projects-directory "~/Org/agenda/1-projects/"
  "Directory containing active per-project `.org' files.
Files tagged with `project' in `#+FILETAGS:' are surfaced as active projects."
  :type 'directory)

(defcustom org-project-ui-areas-directory "~/Org/agenda/2-areas/"
  "Directory containing active area `.org' files (scanned for habits)."
  :type 'directory)

(defcustom org-project-ui-writing-file "~/Org/agenda/writing.org"
  "Org file holding the blog / garden writing pipeline."
  :type 'file)

(defcustom org-project-ui-reading-file "~/Org/roam/reading_list.org"
  "Org file holding the ebib reading list."
  :type 'file)

(defcustom org-project-ui-inbox-file "~/Org/agenda/inbox.org"
  "Org file holding inbox items."
  :type 'file)

(defcustom org-project-ui-personal-file "~/Org/agenda/personal.org"
  "Optional personal agenda Org file."
  :type 'file)

(defcustom org-project-ui-srs-file
  "~/Org/agenda/1-projects/srs-diary/srs-diary.org"
  "Org file where SRS dilation sessions are logged under `* Dilation Log'."
  :type 'file)

(defcustom org-project-ui-garden-directory "~/garden/content/"
  "Root directory of the Quartz / Obsidian Markdown vault."
  :type 'directory)

(defcustom org-project-ui-roam-directory "~/Org/roam/"
  "Directory holding Org-roam source files (including ox-hugo blog posts)."
  :type 'directory)

(defcustom org-project-ui-hugo-author "Suzumi Nagata"
  "Author string stamped into new ox-hugo Org blog posts."
  :type 'string)

(defcustom org-project-ui-html-file
  (expand-file-name "org-project-ui/index.html" user-emacs-directory)
  "Path to the self-contained dashboard HTML file."
  :type 'file)

(defcustom org-project-ui-default-colors
  '("#6366f1" "#ec4899" "#f59e0b" "#10b981" "#38bdf8" "#a855f7")
  "Fallback accent colors assigned to projects without `#+PROPERTY: COLOR'."
  :type '(repeat string))

;;; Internal state

(defvar org-project-ui--http-server nil
  "Network process for the local HTTP server.")

(defvar org-project-ui--ws-server nil
  "Network process for the local WebSocket server.")

(defvar org-project-ui--ws-clients nil
  "List of currently connected WebSocket clients.")

(defvar org-project-ui--broadcast-timer nil
  "Debounce timer for live broadcasts.")

;;; Helpers

(defun org-project-ui--bool (val)
  "Convert VAL to a `json-serialize' boolean."
  (if val t :false))

(defun org-project-ui--vec (lst)
  "Convert LST to a vector so `json-serialize' always emits a JSON array."
  (vconcat (or lst '())))

(defun org-project-ui--str (val)
  "Return VAL as a string, or empty string when nil."
  (if (stringp val) val ""))

(defun org-project-ui--file-keywords (buffer-text)
  "Extract top-of-file Org keywords from BUFFER-TEXT as an alist."
  (let ((case-fold-search t)
        (title nil)
        (category nil)
        (filetags nil)
        (garden nil)
        (color nil))
    (with-temp-buffer
      (insert buffer-text)
      (goto-char (point-min))
      (while (re-search-forward "^#\\+\\([A-Z_]+\\):[ \t]*\\(.*\\)$" nil t)
        (let ((key (upcase (match-string 1)))
              (val (string-trim (match-string 2))))
          (pcase key
            ("TITLE" (setq title val))
            ("CATEGORY" (setq category val))
            ("FILETAGS"
             (setq filetags
                   (append filetags
                           (split-string val "[: \t]+" t))))
            ("PROPERTY"
             (when (string-match "\\`\\([A-Za-z0-9_-]+\\)[ \t]+\\(.+\\)\\'" val)
               (let ((pkey (upcase (match-string 1 val)))
                     (pval (string-trim (match-string 2 val))))
                 (pcase pkey
                   ("GARDEN" (setq garden pval))
                   ("COLOR" (setq color pval))))))))))
    `((title . ,title)
      (category . ,category)
      (filetags . ,filetags)
      (garden . ,garden)
      (color . ,color))))

(defun org-project-ui--read-file-text (file)
  "Return live buffer text for FILE if visited, else read FILE from disk."
  (let ((expanded (expand-file-name file)))
    (if-let* ((buf (find-buffer-visiting expanded)))
        (with-current-buffer buf
          (save-restriction
            (widen)
            (buffer-substring-no-properties (point-min) (point-max))))
      (when (file-readable-p expanded)
        (with-temp-buffer
          (insert-file-contents expanded)
          (buffer-substring-no-properties (point-min) (point-max)))))))

(defun org-project-ui--state-type (state)
  "Classify Org TODO STATE string into a UI category."
  (let ((s (upcase (string-trim (or state "")))))
    (cond
     ((string-empty-p s) "none")
     ((or (string-match-p "DONE\\|PUBLISHED" s)) "done")
     ((or (string-match-p "CXLD\\|CANCEL\\|DROPPED" s)) "cxld")
     ((or (string-match-p "PROG\\|DRAFT\\|EDIT" s)) "prog")
     ((or (string-match-p "WAIT\\|HOLD" s)) "wait")
     ((string-match-p "TO-READ" s) "toread")
     (t "todo"))))

(defun org-project-ui--parse-clock-minutes (text)
  "Return (WEEK-MIN . TOTAL-MIN) of Org CLOCK entries in TEXT."
  (let ((week-cutoff (time-subtract (current-time) (days-to-time 7)))
        (week-min 0)
        (total-min 0))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward
              "CLOCK:[ \t]*\\[\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^]]*\\)\\]--\\[[^]]*\\][ \t]*=>[ \t]*\\([0-9]+\\):\\([0-9]+\\)"
              nil t)
        (let* ((date-str (match-string 1))
               (hours (string-to-number (match-string 2)))
               (mins (string-to-number (match-string 3)))
               (dur (+ (* hours 60) mins))
               (ts (ignore-errors (org-time-string-to-time date-str))))
          (setq total-min (+ total-min dur))
          (when (and ts (not (time-less-p ts week-cutoff)))
            (setq week-min (+ week-min dur))))))
    (cons week-min total-min)))

(defun org-project-ui--extract-done-dates (subtree-text)
  "Extract unique YYYY-MM-DD completion dates from SUBTREE-TEXT logbook/repeat."
  (let ((dates (make-hash-table :test 'equal)))
    (with-temp-buffer
      (insert subtree-text)
      (goto-char (point-min))
      (while (re-search-forward
              "State \"[^\"]*\\(?:DONE\\|PUBLISHED\\)[^\"]*\"[^[]*\\[\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)"
              nil t)
        (puthash (match-string 1) t dates))
      (goto-char (point-min))
      (while (re-search-forward
              ":LAST_REPEAT:[ \t]*\\[\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)"
              nil t)
        (puthash (match-string 1) t dates)))
    dates))

(defun org-project-ui--habit-stats (dates-table scheduled-str)
  "Compute habit stats alist from DATES-TABLE and SCHEDULED-STR."
  (let* ((today (current-time))
         (today-str (format-time-string "%Y-%m-%d" today))
         (done-today (and (gethash today-str dates-table) t))
         (history '())
         (streak 0)
         (streak-alive t)
         (overdue nil))
    ;; Build 14-day history from oldest -> today.
    (dotimes (i 14)
      (let* ((offset (- 13 i))
             (day (time-subtract today (days-to-time offset)))
             (day-str (format-time-string "%Y-%m-%d" day))
             (hit (and (gethash day-str dates-table) t)))
        (push `((date . ,day-str)
                (done . ,(org-project-ui--bool hit)))
              history)))
    (setq history (nreverse history))
    ;; Compute streak backwards starting from today (or yesterday if not done yet today).
    (let ((start (if done-today 0 1)))
      (dotimes (i 60)
        (when streak-alive
          (let* ((day (time-subtract today (days-to-time (+ start i))))
                 (day-str (format-time-string "%Y-%m-%d" day)))
            (if (gethash day-str dates-table)
                (setq streak (1+ streak))
              (setq streak-alive nil))))))
    ;; Check overdue against scheduled date.
    (when (and scheduled-str
               (string-match "\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)" scheduled-str))
      (let ((sched-date (match-string 1 scheduled-str)))
        (setq overdue (and (not done-today) (string< sched-date today-str)))))
    `((doneToday . ,(org-project-ui--bool done-today))
      (overdue . ,(org-project-ui--bool overdue))
      (streak . ,streak)
      (history . ,(org-project-ui--vec history)))))

(defun org-project-ui--garden-md-count (garden-path)
  "Count Markdown files inside GARDEN-PATH when it is a directory."
  (if (and garden-path (not (string-empty-p garden-path)))
      (let ((expanded (expand-file-name garden-path)))
        (cond
         ((file-directory-p expanded)
          (length (cl-remove-if
                   (lambda (f)
                     (string= (downcase (file-name-nondirectory f)) "index.md"))
                   (directory-files expanded nil "\\`[^.#].*\\.md\\'"))))
         ((file-exists-p expanded) 1)
         (t 0)))
    0))

(defun org-project-ui--ts-parts (ts-str)
  "Extract (DATE TIME REPEATER) strings from Org timestamp TS-STR."
  (if (and ts-str (not (string-empty-p ts-str)))
      (let ((date (if (string-match "\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)" ts-str)
                      (match-string 1 ts-str) ""))
            (tm (if (string-match "\\([0-9]\\{2\\}:[0-9]\\{2\\}\\)" ts-str)
                    (match-string 1 ts-str) ""))
            (rep (if (string-match "\\([.+]*\\+[0-9]+[hdwmy]\\)" ts-str)
                     (match-string 1 ts-str) "")))
        (list date tm rep))
    (list "" "" "")))

(defun org-project-ui--today-done-times (subtree-text today-str)
  "Return list of HH:MM completion times for TODAY-STR from SUBTREE-TEXT."
  (let ((times '())
        (re (concat "State \"[^\"]*\\(?:DONE\\|PUBLISHED\\)[^\"]*\"[^[]*\\["
                    (regexp-quote today-str)
                    "[^]]*?\\(?: \\([0-9]\\{2\\}:[0-9]\\{2\\}\\)\\)?\\]")))
    (with-temp-buffer
      (insert subtree-text)
      (goto-char (point-min))
      (while (re-search-forward re nil t)
        (push (or (match-string 1) "") times)))
    (when (null times)
      (with-temp-buffer
        (insert subtree-text)
        (goto-char (point-min))
        (when (re-search-forward
               (concat ":LAST_REPEAT:[ \t]*\\["
                       (regexp-quote today-str)
                       "[^]]*?\\(?: \\([0-9]\\{2\\}:[0-9]\\{2\\}\\)\\)?\\]")
               nil t)
          (push (or (match-string 1) "") times))))
    (nreverse times)))

(defun org-project-ui--parse-dilation-log (file)
  "Parse recent SRS dilation entries under `* Dilation Log' in FILE."
  (let* ((expanded (expand-file-name file))
         (text (org-project-ui--read-file-text expanded))
         (today-str (format-time-string "%Y-%m-%d"))
         (entries '())
         (sessions-today 0))
    (when text
      (with-temp-buffer
        (insert text)
        (goto-char (point-min))
        (when (re-search-forward "^\\* +Dilation Log[ \t]*$" nil t)
          (let ((start (point))
                (end (if (re-search-forward "^\\* " nil t)
                         (match-beginning 0)
                       (point-max))))
            (goto-char start)
            (while (re-search-forward
                    "^[ \t]*-[ \t]*\\[\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)[^]]*?\\(?: \\([0-9]\\{2\\}:[0-9]\\{2\\}\\)\\)?\\][ \t]*\\(.*\\)$"
                    end t)
              (let ((d (match-string 1))
                    (tm (or (match-string 2) ""))
                    (body (string-trim (match-string 3))))
                (when (string= d today-str)
                  (setq sessions-today (1+ sessions-today)))
                (push `((date . ,d)
                        (time . ,tm)
                        (summary . ,body))
                      entries)))))))
    ;; Show newest first, up to 20 recent sessions.
    (let ((recent (cl-subseq (nreverse entries) 0 (min 20 (length entries)))))
      `((file . ,expanded)
        (sessionsToday . ,sessions-today)
        (entries . ,(org-project-ui--vec recent))))))

(defun org-project-ui--parse-org-entries (file)
  "Parse Org FILE and return a plist of keywords, tasks, habits, and clock."
  (let* ((expanded (expand-file-name file))
         (text (org-project-ui--read-file-text expanded)))
    (when text
      (let* ((kw (org-project-ui--file-keywords text))
             (clock (org-project-ui--parse-clock-minutes text))
             (tasks '())
             (habits '())
             (objective '())
             (project-title (or (alist-get 'title kw)
                                (file-name-base expanded))))
        (with-temp-buffer
          (insert text)
          (let ((org-mode-hook nil)
                (org-inhibit-startup nil)
                (org-startup-with-inline-images nil))
            (org-mode))
          (let ((tree (org-element-parse-buffer)))
            ;; Collect bullet lines under * Objective
            (org-element-map tree 'headline
              (lambda (hl)
                (when (and (= (org-element-property :level hl) 1)
                           (string-match-p "\\`objective"
                                           (downcase (or (org-element-property :raw-value hl) ""))))
                  (org-element-map hl 'item
                    (lambda (it)
                      (let* ((cb (org-element-property :contents-begin it))
                             (ce (org-element-property :contents-end it)))
                        (when (and cb ce)
                          (push (string-trim
                                 (replace-regexp-in-string
                                  "[ \t\n]+" " "
                                  (buffer-substring-no-properties cb ce)))
                                objective))))))))
            ;; Collect all headings that carry a TODO keyword
            (org-element-map tree 'headline
              (lambda (hl)
                (let* ((todo (org-element-property :todo-keyword hl)))
                  (when todo
                    (let* ((begin (org-element-property :begin hl))
                           (end (org-element-property :end hl))
                           (line (line-number-at-pos begin))
                           (raw-title (string-trim
                                       (replace-regexp-in-string
                                        "[ \t]*\\[[0-9]+\\(?:/[0-9]+\\|%\\)\\][ \t]*\\'" ""
                                        (or (org-element-property :raw-value hl) ""))))
                           (prio-char (org-element-property :priority hl))
                           (priority (if prio-char (char-to-string prio-char) ""))
                           (tags (org-element-property :tags hl))
                           (sched (org-element-property :scheduled hl))
                           (sched-str (if sched (org-element-property :raw-value sched) ""))
                           (dead (org-element-property :deadline hl))
                           (dead-str (if dead (org-element-property :raw-value dead) ""))
                           (effort (or (org-element-property :EFFORT hl) ""))
                           (style (downcase (or (org-element-property :STYLE hl) "")))
                           (is-habit (string= style "habit"))
                           (garden (or (org-element-property :GARDEN hl) ""))
                           (source (or (org-element-property :SOURCE hl) ""))
                           (roam-id (or (org-element-property :ROAM_ID hl) ""))
                           (ref (or (org-element-property :REF hl) ""))
                           (created (or (org-element-property :CREATED hl) ""))
                           (parent (org-element-property :parent hl))
                           (parent-target (and (eq (org-element-type parent) 'headline)
                                               (org-element-property :TARGET parent)))
                           (target (downcase
                                    (or (org-element-property :TARGET hl)
                                        parent-target
                                        (cond
                                         ((not (string-empty-p source)) "hugo")
                                         ((not (string-empty-p garden)) "garden")
                                         (t "")))))
                           (section (if (eq (org-element-type parent) 'headline)
                                        (string-trim
                                         (replace-regexp-in-string
                                          "[ \t]*\\[[0-9]+\\(?:/[0-9]+\\|%\\)\\][ \t]*\\'" ""
                                          (or (org-element-property :raw-value parent) "")))
                                      ""))
                           (subtree-text (buffer-substring-no-properties begin end))
                           (today-str (format-time-string "%Y-%m-%d"))
                           (today-times (org-project-ui--today-done-times subtree-text today-str))
                           (sched-parts (org-project-ui--ts-parts sched-str))
                           (dead-parts (org-project-ui--ts-parts dead-str))
                           (state-type (org-project-ui--state-type todo))
                           (task-obj
                            `((file . ,expanded)
                              (line . ,line)
                              (title . ,raw-title)
                              (state . ,todo)
                              (stateType . ,state-type)
                              (priority . ,priority)
                              (scheduled . ,sched-str)
                              (schedDate . ,(nth 0 sched-parts))
                              (schedTime . ,(nth 1 sched-parts))
                              (schedRepeater . ,(nth 2 sched-parts))
                              (deadline . ,dead-str)
                              (deadDate . ,(nth 0 dead-parts))
                              (deadTime . ,(nth 1 dead-parts))
                              (todayTimes . ,(org-project-ui--vec today-times))
                              (effort . ,effort)
                              (tags . ,(org-project-ui--vec tags))
                              (isHabit . ,(org-project-ui--bool is-habit))
                              (garden . ,garden)
                              (source . ,source)
                              (roamId . ,roam-id)
                              (target . ,target)
                              (ref . ,ref)
                              (created . ,created)
                              (section . ,section)
                              (project . ,project-title))))
                      (push task-obj tasks)
                      (when is-habit
                        (let* ((dates (org-project-ui--extract-done-dates subtree-text))
                               (stats (org-project-ui--habit-stats dates sched-str)))
                          (push (append task-obj stats) habits))))))))))
        (list :keywords kw
              :tasks (nreverse tasks)
              :habits (nreverse habits)
              :objective (nreverse objective)
              :clock clock)))))

(defun org-project-ui--discover-project-files ()
  "Return sorted list of active project `.org' files."
  (let ((dir (expand-file-name org-project-ui-projects-directory))
        (found '()))
    (when (file-directory-p dir)
      (dolist (file (directory-files-recursively dir "\\.org\\'"))
        (unless (or (string-match-p "/archive/" file)
                    (string-match-p "_archive\\'" file)
                    (string-prefix-p "." (file-name-nondirectory file)))
          (let* ((text (org-project-ui--read-file-text file))
                 (kw (and text (org-project-ui--file-keywords text)))
                 (tags (mapcar #'downcase (alist-get 'filetags kw))))
            (when (member "project" tags)
              (push file found))))))
    (sort found #'string<)))

(defun org-project-ui--discover-area-files ()
  "Return list of active area `.org' files (excluding archives)."
  (let ((dir (expand-file-name org-project-ui-areas-directory))
        (found '()))
    (when (file-directory-p dir)
      (dolist (file (directory-files-recursively dir "\\.org\\'"))
        (unless (or (string-match-p "/archive/" file)
                    (string-match-p "_archive\\'" file)
                    (string-prefix-p "." (file-name-nondirectory file)))
          (push file found))))
    (sort found #'string<)))

(defun org-project-ui--clock-state ()
  "Return alist describing the currently active Org clock, if any."
  (if (and (fboundp 'org-clocking-p) (org-clocking-p))
      (let* ((marker org-clock-marker)
             (buf (and marker (marker-buffer marker)))
             (file (and buf (buffer-file-name buf)))
             (line (and buf (with-current-buffer buf
                              (save-excursion
                                (goto-char marker)
                                (line-number-at-pos)))))
             (started (if (boundp 'org-clock-start-time)
                          (floor (float-time org-clock-start-time))
                        (floor (float-time (current-time)))))
             (elapsed (max 0 (- (floor (float-time (current-time))) started))))
        `((active . t)
          (heading . ,(org-project-ui--str (and (boundp 'org-clock-heading)
                                                (substring-no-properties org-clock-heading))))
          (file . ,(org-project-ui--str file))
          (line . ,(or line 1))
          (startedAt . ,started)
          (elapsedSec . ,elapsed)))
    `((active . :false)
      (heading . "")
      (file . "")
      (line . 0)
      (startedAt . 0)
      (elapsedSec . 0))))

(defun org-project-ui--collect-agenda-from-tasks (tasks source-kind agenda-ref completed-ref)
  "Append scheduled/deadlined items and today's completions from TASKS.
AGENDA-REF and COMPLETED-REF are single-element cons cells whose car
accumulates items; SOURCE-KIND is \"project\", \"area\", or \"inbox\"."
  (dolist (tk tasks)
    (let* ((st-type (alist-get 'stateType tk))
           (st (or (alist-get 'state tk) ""))
           (s-date (or (alist-get 'schedDate tk) ""))
           (d-date (or (alist-get 'deadDate tk) ""))
           (today-times (append (alist-get 'todayTimes tk) nil))
           (is-hold (string-match-p "HOLD" (upcase st))))
      ;; Record items completed today (from :LOGBOOK: / :LAST_REPEAT:).
      (when today-times
        (setcar completed-ref
                (cons (append tk `((sourceKind . ,source-kind)
                                   (completedTimes . ,(org-project-ui--vec today-times))))
                      (car completed-ref))))
      ;; Record open scheduled/deadlined items (excluding done/cxld/HOLD).
      (when (and (not (member st-type '("done" "cxld")))
                 (not is-hold)
                 (or (not (string-empty-p s-date))
                     (not (string-empty-p d-date))))
        (let* ((eff-date (cond
                          ((and (not (string-empty-p s-date))
                                (not (string-empty-p d-date)))
                           (if (string< d-date s-date) d-date s-date))
                          ((not (string-empty-p s-date)) s-date)
                          (t d-date)))
               (eff-time (if (and (not (string-empty-p s-date))
                                  (string= eff-date s-date))
                             (or (alist-get 'schedTime tk) "")
                           (or (alist-get 'deadTime tk) "")))
               (kind (cond
                      ((and (not (string-empty-p s-date))
                            (not (string-empty-p d-date))) "both")
                      ((not (string-empty-p d-date)) "deadline")
                      (t "scheduled"))))
          (setcar agenda-ref
                  (cons (append tk `((sourceKind . ,source-kind)
                                     (agendaDate . ,eff-date)
                                     (agendaTime . ,eff-time)
                                     (agendaKind . ,kind)))
                        (car agenda-ref))))))))

(defun org-project-ui--collect-state ()
  "Collect the full dashboard state as an alist suitable for `json-serialize'."
  (let* ((project-files (org-project-ui--discover-project-files))
         (projects '())
         (all-habits '())
         (areas '())
         (agenda-acc (list nil))
         (completed-acc (list nil))
         (weekly-clock '())
         (idx 0))
    ;; 1. Active projects
    (dolist (file project-files)
      (when-let* ((parsed (org-project-ui--parse-org-entries file)))
        (let* ((kw (plist-get parsed :keywords))
               (tasks (plist-get parsed :tasks))
               (habits (mapcar (lambda (h) (append h '((isProjectHabit . t))))
                               (plist-get parsed :habits)))
               (objective (plist-get parsed :objective))
               (clock (plist-get parsed :clock))
               (non-habit-tasks (cl-remove-if (lambda (tk) (eq (alist-get 'isHabit tk) t)) tasks))
               (total (length non-habit-tasks))
               (done (cl-count-if (lambda (tk) (string= (alist-get 'stateType tk) "done")) non-habit-tasks))
               (in-prog (cl-count-if (lambda (tk) (string= (alist-get 'stateType tk) "prog")) non-habit-tasks))
               (todo (cl-count-if (lambda (tk) (member (alist-get 'stateType tk) '("todo" "toread"))) non-habit-tasks))
               (stuck (and (= in-prog 0) (= todo 0) (or (= total 0) (< done total))))
               (title (or (alist-get 'title kw) (file-name-base file)))
               (category (or (alist-get 'category kw) (file-name-base file)))
               (color (or (alist-get 'color kw)
                          (nth (mod idx (length org-project-ui-default-colors))
                               org-project-ui-default-colors)))
               (garden (org-project-ui--str (alist-get 'garden kw)))
               (garden-count (org-project-ui--garden-md-count garden)))
          (setq idx (1+ idx))
          (setq all-habits (append all-habits habits))
          (org-project-ui--collect-agenda-from-tasks tasks "project" agenda-acc completed-acc)
          (push `((label . ,title)
                  (category . ,category)
                  (color . ,color)
                  (minutes . ,(car clock)))
                weekly-clock)
          (push `((id . ,(file-name-base file))
                  (title . ,title)
                  (category . ,category)
                  (file . ,(expand-file-name file))
                  (color . ,color)
                  (garden . ,garden)
                  (gardenFileCount . ,garden-count)
                  (tags . ,(org-project-ui--vec (alist-get 'filetags kw)))
                  (objective . ,(org-project-ui--vec objective))
                  (total . ,total)
                  (done . ,done)
                  (inProgress . ,in-prog)
                  (todo . ,todo)
                  (stuck . ,(org-project-ui--bool stuck))
                  (clockWeekMin . ,(car clock))
                  (clockTotalMin . ,(cdr clock))
                  (tasks . ,(org-project-ui--vec non-habit-tasks)))
                projects))))
    ;; 2. Active 2-areas (habits, scheduled agenda items, and non-project maintenance tasks)
    (dolist (file (org-project-ui--discover-area-files))
      (when-let* ((parsed (org-project-ui--parse-org-entries file)))
        (let* ((kw (plist-get parsed :keywords))
               (tasks (plist-get parsed :tasks))
               (habits (mapcar (lambda (h) (append h '((isProjectHabit . :false))))
                               (plist-get parsed :habits)))
               (open-tasks (cl-remove-if
                            (lambda (tk) (member (alist-get 'stateType tk) '("done" "cxld")))
                            tasks))
               (hold-count (cl-count-if
                            (lambda (tk) (string-match-p "HOLD" (upcase (or (alist-get 'state tk) ""))))
                            open-tasks))
               (area-title (or (alist-get 'title kw) (capitalize (file-name-base file)))))
          (when habits
            (setq all-habits (append all-habits habits)))
          (org-project-ui--collect-agenda-from-tasks tasks "area" agenda-acc completed-acc)
          (when open-tasks
            (push `((id . ,(file-name-base file))
                    (title . ,area-title)
                    (file . ,(expand-file-name file))
                    (openCount . ,(- (length open-tasks) hold-count))
                    (holdCount . ,hold-count)
                    (tasks . ,(org-project-ui--vec open-tasks)))
                  areas)))))
    ;; 2b. Optional personal.org
    (let ((personal-file (expand-file-name org-project-ui-personal-file)))
      (when (file-readable-p personal-file)
        (when-let* ((parsed (org-project-ui--parse-org-entries personal-file)))
          (org-project-ui--collect-agenda-from-tasks
           (plist-get parsed :tasks) "area" agenda-acc completed-acc))))
    ;; 3. Writing pipeline
    (let* ((writing-file (expand-file-name org-project-ui-writing-file))
           (writing-parsed (and (file-readable-p writing-file)
                                (org-project-ui--parse-org-entries writing-file)))
           (writing-items
            (mapcar (lambda (item)
                      (let* ((g (alist-get 'garden item))
                             (s (alist-get 'source item))
                             (g-exists (and g (not (string-empty-p g))
                                            (file-exists-p (expand-file-name g))))
                             (s-exists (and s (not (string-empty-p s))
                                            (file-exists-p (expand-file-name s)))))
                        (append item
                                `((gardenExists . ,(org-project-ui--bool g-exists))
                                  (sourceExists . ,(org-project-ui--bool s-exists))))))
                    (plist-get writing-parsed :tasks)))
           ;; 4. Reading queue
           (reading-file (expand-file-name org-project-ui-reading-file))
           (reading-parsed (and (file-readable-p reading-file)
                                (org-project-ui--parse-org-entries reading-file)))
           (reading-items
            (mapcar (lambda (item)
                      (let* ((ref (or (alist-get 'ref item) ""))
                             (citekey (string-remove-prefix "cite:" ref))
                             (lit-path (and (not (string-empty-p citekey))
                                            (expand-file-name
                                             (concat "Literature/" citekey ".md")
                                             org-project-ui-garden-directory)))
                             (note-exists (and lit-path (file-exists-p lit-path))))
                        (append item `((citekey . ,citekey)
                                       (noteExists . ,(org-project-ui--bool note-exists))))))
                    (plist-get reading-parsed :tasks)))
           ;; 5. Inbox
           (inbox-file (expand-file-name org-project-ui-inbox-file))
           (inbox-parsed (and (file-readable-p inbox-file)
                              (org-project-ui--parse-org-entries inbox-file)))
           (inbox-all (plist-get inbox-parsed :tasks))
           (inbox-items
            (cl-remove-if (lambda (item)
                            (member (alist-get 'stateType item) '("done" "cxld")))
                          inbox-all))
           ;; 6. SRS Dilation Log
           (dilation (org-project-ui--parse-dilation-log org-project-ui-srs-file)))
      (org-project-ui--collect-agenda-from-tasks inbox-all "inbox" agenda-acc completed-acc)
      `((type . "state")
        (meta . ((generatedAt . ,(format-time-string "%Y-%m-%dT%H:%M:%S%z"))
                 (today . ,(format-time-string "%Y-%m-%d"))
                 (httpPort . ,org-project-ui-http-port)
                 (wsPort . ,org-project-ui-ws-port)
                 (writingFile . ,writing-file)
                 (readingFile . ,reading-file)
                 (inboxFile . ,inbox-file)
                 (srsFile . ,(expand-file-name org-project-ui-srs-file))
                 (gardenDir . ,(expand-file-name org-project-ui-garden-directory))
                 (clock . ,(org-project-ui--clock-state))))
        (projects . ,(org-project-ui--vec (nreverse projects)))
        (habits . ,(org-project-ui--vec all-habits))
        (agenda . ,(org-project-ui--vec (nreverse (car agenda-acc))))
        (completedToday . ,(org-project-ui--vec (nreverse (car completed-acc))))
        (areas . ,(org-project-ui--vec (nreverse areas)))
        (dilation . ,dilation)
        (writing . ,(org-project-ui--vec writing-items))
        (reading . ,(org-project-ui--vec reading-items))
        (inbox . ,(org-project-ui--vec inbox-items))
        (weeklyClock . ,(org-project-ui--vec (nreverse weekly-clock)))))))

;;; Bi-directional Org mutations

(defun org-project-ui--goto-heading (file line &optional expected-title)
  "Visit FILE and move point to the heading at LINE (or matching EXPECTED-TITLE)."
  (let ((buf (find-file-noselect (expand-file-name file))))
    (set-buffer buf)
    (widen)
    (goto-char (point-min))
    (forward-line (max 0 (1- (or line 1))))
    (unless (org-at-heading-p)
      (when (and expected-title (not (string-empty-p expected-title)))
        (goto-char (point-min))
        (when (re-search-forward
               (concat "^\\*+ .*?" (regexp-quote expected-title)) nil t)
          (beginning-of-line))))
    (unless (org-at-heading-p)
      (user-error "No Org heading found at %s:%s" file line))
    buf))

(defun org-project-ui--slugify (title)
  "Convert TITLE to a lowercase underscore filename slug for Quartz."
  (let ((s (downcase (string-trim title))))
    (setq s (replace-regexp-in-string "[^a-z0-9]+" "_" s))
    (setq s (replace-regexp-in-string "\\`_\\|_\\'" "" s))
    (if (string-empty-p s) "untitled" s)))

(defun org-project-ui--raise-emacs ()
  "Raise and focus the current Emacs frame when running graphically."
  (when (display-graphic-p)
    (ignore-errors (select-frame-set-input-focus (selected-frame)))))

(defun org-project-ui--action-jump (msg)
  "Jump Emacs to the Org heading specified by MSG."
  (let ((file (alist-get 'file msg))
        (line (alist-get 'line msg))
        (title (alist-get 'title msg)))
    (when (and file (file-exists-p (expand-file-name file)))
      (let ((buf (with-current-buffer (find-file-noselect (expand-file-name file))
                   (org-project-ui--goto-heading file line title))))
        (pop-to-buffer buf)
        (org-fold-show-context 'agenda)
        (recenter)
        (org-project-ui--raise-emacs)))))

(defun org-project-ui--action-set-state (msg)
  "Change the TODO state of the heading in MSG without blocking for notes."
  (let ((file (alist-get 'file msg))
        (line (alist-get 'line msg))
        (title (alist-get 'title msg))
        (state (alist-get 'state msg)))
    (with-current-buffer (find-file-noselect (expand-file-name file))
      (org-project-ui--goto-heading file line title)
      ;; Convert interactive note logging ('note) into silent timestamp ('time)
      ;; so WebSocket mutations never block Emacs waiting for minibuffer input.
      (let ((orig-add-log (symbol-function 'org-add-log-setup)))
        (cl-letf (((symbol-function 'org-add-log-setup)
                   (lambda (&optional purpose st prev how extra)
                     (funcall orig-add-log purpose st prev
                              (if (eq how 'note) 'time how) extra))))
          (org-todo (if (or (null state) (string-empty-p state)) 'none state))))
      (save-buffer))))

(defun org-project-ui--action-set-priority (msg)
  "Set Org priority on the heading in MSG."
  (let ((file (alist-get 'file msg))
        (line (alist-get 'line msg))
        (title (alist-get 'title msg))
        (prio (alist-get 'priority msg)))
    (with-current-buffer (find-file-noselect (expand-file-name file))
      (org-project-ui--goto-heading file line title)
      (if (or (null prio) (string-empty-p prio))
          (org-priority 'remove)
        (org-priority (string-to-char (upcase prio))))
      (save-buffer))))

(defun org-project-ui--action-clock-in (msg)
  "Clock in on the heading in MSG."
  (let ((file (alist-get 'file msg))
        (line (alist-get 'line msg))
        (title (alist-get 'title msg)))
    (with-current-buffer (find-file-noselect (expand-file-name file))
      (org-project-ui--goto-heading file line title)
      (org-clock-in)
      (save-buffer))))

(defun org-project-ui--action-clock-out ()
  "Clock out of the currently active Org clock."
  (when (and (fboundp 'org-clocking-p) (org-clocking-p))
    (let ((buf (marker-buffer org-clock-marker)))
      (org-clock-out)
      (when (and buf (buffer-live-p buf))
        (with-current-buffer buf
          (save-buffer))))))

(defun org-project-ui--action-open-garden (msg)
  "Open or create a Quartz Markdown note or folder from MSG."
  (let* ((raw-path (alist-get 'path msg))
         (title (or (alist-get 'title msg) "Untitled"))
         (create (eq (alist-get 'create msg) t))
         (org-file (alist-get 'file msg))
         (org-line (alist-get 'line msg))
         (tags (alist-get 'tags msg))
         (target
          (cond
           ((and raw-path (not (string-empty-p raw-path)))
            (expand-file-name raw-path))
           (create
            (expand-file-name
             (concat "Thoughts/" (org-project-ui--slugify title) ".md")
             org-project-ui-garden-directory))
           (t (expand-file-name org-project-ui-garden-directory)))))
    (cond
     ((file-directory-p target)
      (dired target)
      (org-project-ui--raise-emacs))
     ((file-exists-p target)
      (find-file target)
      (org-project-ui--raise-emacs))
     (create
      (make-directory (file-name-directory target) t)
      (with-current-buffer (find-file target)
        (insert "---\n"
                "title: " title "\n"
                "date: " (format-time-string "%Y-%m-%d") "\n"
                "tags:\n")
        (dolist (tg (or tags '("thoughts")))
          (insert "  - " tg "\n"))
        (insert "---\n\n# " title "\n\n")
        (save-buffer))
      ;; Link back to the Org heading via :GARDEN: property when provided.
      (when (and org-file org-line (file-exists-p (expand-file-name org-file)))
        (let ((rel-garden (replace-regexp-in-string
                           (concat "\\`" (regexp-quote (expand-file-name "~")))
                           "~" target)))
          (with-current-buffer (find-file-noselect (expand-file-name org-file))
            (org-project-ui--goto-heading org-file org-line title)
            (org-set-property "GARDEN" rel-garden)
            (save-buffer))))
      (org-project-ui--raise-emacs))
     (t
      (user-error "Garden path does not exist: %s" target)))))

(defun org-project-ui--action-open-hugo-draft (msg)
  "Open or create an Org-roam ox-hugo blog post from MSG."
  (let* ((raw-path (alist-get 'path msg))
         (title (or (alist-get 'title msg) "Untitled"))
         (org-file (alist-get 'file msg))
         (org-line (alist-get 'line msg))
         (tags (alist-get 'tags msg))
         (existing (and raw-path (not (string-empty-p raw-path))
                        (expand-file-name raw-path))))
    (cond
     ((and existing (file-exists-p existing))
      (find-file existing)
      (org-project-ui--raise-emacs))
     (t
      (let* ((uuid (org-id-uuid))
             (stamp (format-time-string "%Y%m%d%H%M%S"))
             (slug (org-project-ui--slugify title))
             (target (or existing
                         (expand-file-name
                          (format "%s-%s.org" stamp slug)
                          org-project-ui-roam-directory)))
             (iso-now (format-time-string "%Y-%m-%dT%H:%M:%S%z"))
             (filetags (if (and tags (> (length tags) 0))
                           (mapconcat #'identity tags " ")
                         "")))
        (make-directory (file-name-directory target) t)
        (with-current-buffer (find-file target)
          (insert ":PROPERTIES:\n"
                  ":ID:       " uuid "\n"
                  ":END:\n"
                  "#+TITLE: " title "\n\n"
                  "#+author: " org-project-ui-hugo-author "\n"
                  "#+date: " iso-now "\n"
                  "#+hugo_auto_set_lastmod: t\n"
                  "#+filetags: " filetags "\n"
                  "#+hugo_draft: true\n"
                  "#+hugo_section: posts\n"
                  "#+cite_export: csl elsevier-vancouver.csl\n\n"
                  "* Introduction\n\n")
          (save-buffer))
        (when (and org-file org-line (file-exists-p (expand-file-name org-file)))
          (let ((rel-source (replace-regexp-in-string
                             (concat "\\`" (regexp-quote (expand-file-name "~")))
                             "~" target)))
            (with-current-buffer (find-file-noselect (expand-file-name org-file))
              (org-project-ui--goto-heading org-file org-line title)
              (org-set-property "TARGET" "hugo")
              (org-set-property "ROAM_ID" uuid)
              (org-set-property "SOURCE" rel-source)
              (save-buffer))))
        (org-project-ui--raise-emacs))))))

(defun org-project-ui--action-open-reading-note (msg)
  "Create or open the literature note for MSG's citekey using `citar'."
  (let ((citekey (alist-get 'citekey msg)))
    (unless (and citekey (not (string-empty-p citekey)))
      (user-error "Missing citekey"))
    (require 'citar)
    (citar-create-note citekey)
    (org-project-ui--raise-emacs)))

(defun org-project-ui--format-schedule-spec (date time repeater)
  "Build an `org-schedule' timestamp string from DATE, TIME, and REPEATER."
  (let* ((parts (delq nil
                      (list (and date (not (string-empty-p date)) date)
                            (and time (not (string-empty-p time)) time)
                            (and repeater (not (string-empty-p repeater)) repeater)))))
    (mapconcat #'identity parts " ")))

(defun org-project-ui--action-add-task (msg)
  "Append a new Org task heading to a project, area, writing, or inbox file."
  (let* ((file (expand-file-name (alist-get 'file msg)))
         (title (string-trim (or (alist-get 'title msg) "")))
         (state (or (alist-get 'state msg) "> TODO"))
         (prio (string-trim (or (alist-get 'priority msg) "")))
         (tags (alist-get 'tags msg))
         (target (downcase (string-trim (or (alist-get 'target msg) ""))))
         (sched-date (string-trim (or (alist-get 'schedDate msg) "")))
         (sched-time (string-trim (or (alist-get 'schedTime msg) "")))
         (sched-rep (string-trim (or (alist-get 'schedRepeater msg) "")))
         (is-habit (eq (alist-get 'isHabit msg) t))
         (section (or (alist-get 'section msg)
                      (pcase target
                        ("hugo" "Hugo Blog")
                        ("garden" "Digital Garden")
                        (_ nil))))
         (prio-str (if (string-empty-p prio) "" (format " [#%s]" (upcase prio))))
         (tag-str (if (and tags (> (length tags) 0))
                      (concat " :" (mapconcat #'identity tags ":") ":")
                    ""))
         (props '()))
    (when (string-empty-p title)
      (user-error "Task title cannot be empty"))
    (when (not (string-empty-p target))
      (push (cons "TARGET" target) props)
      (push (cons "CREATED" (format-time-string "[%Y-%m-%d %a]")) props))
    (when is-habit
      (push (cons "STYLE" "habit") props))
    (let* ((props (nreverse props))
           (props-str (if props
                          (concat "   :PROPERTIES:\n"
                                  (mapconcat (lambda (kv)
                                               (format "   :%s: %s\n" (car kv) (cdr kv)))
                                             props "")
                                  "   :END:\n")
                        "")))
      (with-current-buffer (find-file-noselect file)
        (widen)
        (let ((level 2)
              (heading-pos nil))
          (goto-char (point-min))
          (cond
           ((and section (not (string-empty-p section))
                 (re-search-forward
                  (concat "^\\* +" (regexp-quote section)) nil t))
            (org-end-of-subtree t t)
            (unless (bolp) (insert "\n"))
            (setq heading-pos (point))
            (insert (format "%s %s%s %s%s\n%s"
                            (make-string level ?*) state prio-str title tag-str props-str)))
           ((re-search-forward "^\\* +\\(?:Tasks\\|Book Structure\\|Milestones\\|Restart Plan\\|Hugo Blog\\|Digital Garden\\|Blog & Garden Posts\\|Inbox\\)" nil t)
            (org-end-of-subtree t t)
            (unless (bolp) (insert "\n"))
            (setq heading-pos (point))
            (insert (format "%s %s%s %s%s\n%s"
                            (make-string level ?*) state prio-str title tag-str props-str)))
           (t
            (goto-char (point-max))
            (unless (bolp) (insert "\n"))
            (setq heading-pos (point))
            (insert (format "* %s%s %s%s\n%s" state prio-str title tag-str props-str))))
          (when (and heading-pos (not (string-empty-p sched-date)))
            (goto-char heading-pos)
            (org-schedule nil (org-project-ui--format-schedule-spec
                               sched-date sched-time sched-rep))))
        (save-buffer)))))

(defun org-project-ui--set-or-delete-prop (prop val)
  "Set Org property PROP to VAL, or delete PROP when VAL is empty."
  (let ((trimmed (string-trim (or val ""))))
    (if (string-empty-p trimmed)
        (org-delete-property prop)
      (org-set-property prop trimmed))))

(defun org-project-ui--action-edit-task (msg)
  "Edit an existing Org heading's title, state, priority, tags, and properties."
  (let* ((file (alist-get 'file msg))
         (line (alist-get 'line msg))
         (old-title (alist-get 'oldTitle msg))
         (new-title (string-trim (or (alist-get 'title msg) "")))
         (state (alist-get 'state msg))
         (prio (alist-get 'priority msg))
         (tags-present (assq 'tags msg))
         (raw-tags (alist-get 'tags msg))
         (effort-present (assq 'effort msg))
         (effort (alist-get 'effort msg))
         (target-present (assq 'target msg))
         (target (alist-get 'target msg))
         (garden-present (assq 'garden msg))
         (garden (alist-get 'garden msg))
         (source-present (assq 'source msg))
         (source (alist-get 'source msg))
         (sched-present (assq 'schedDate msg))
         (sched-date (string-trim (or (alist-get 'schedDate msg) "")))
         (sched-time (string-trim (or (alist-get 'schedTime msg) "")))
         (sched-rep (string-trim (or (alist-get 'schedRepeater msg) ""))))
    (when (string-empty-p new-title)
      (user-error "Title cannot be empty"))
    (with-current-buffer (find-file-noselect (expand-file-name file))
      (org-project-ui--goto-heading file line old-title)
      ;; 1. Title
      (org-edit-headline new-title)
      ;; 2. State (non-blocking log)
      (when (and state (not (string= (or (org-get-todo-state) "") state)))
        (let ((orig-add-log (symbol-function 'org-add-log-setup)))
          (cl-letf (((symbol-function 'org-add-log-setup)
                     (lambda (&optional purpose st prev how extra)
                       (funcall orig-add-log purpose st prev
                                (if (eq how 'note) 'time how) extra))))
            (org-todo (if (string-empty-p state) 'none state)))))
      ;; 3. Priority
      (when (assq 'priority msg)
        (let ((p (string-trim (or prio ""))))
          (if (string-empty-p p)
              (org-priority 'remove)
            (org-priority (string-to-char (upcase p))))))
      ;; 4. Tags
      (when tags-present
        (let ((clean-tags
               (delq nil
                     (mapcar (lambda (tg)
                               (let ((s (replace-regexp-in-string
                                         "[^[:alnum:]_@#%]" "" (string-trim tg))))
                                 (unless (string-empty-p s) s)))
                             raw-tags))))
          (org-set-tags clean-tags)))
      ;; 5. Schedule
      (when sched-present
        (if (string-empty-p sched-date)
            (org-schedule '(4))
          (org-schedule nil (org-project-ui--format-schedule-spec
                             sched-date sched-time sched-rep))))
      ;; 6. Properties
      (when effort-present
        (org-project-ui--set-or-delete-prop "Effort" effort))
      (when target-present
        (org-project-ui--set-or-delete-prop "TARGET" (downcase (or target ""))))
      (when garden-present
        (org-project-ui--set-or-delete-prop "GARDEN" garden))
      (when source-present
        (org-project-ui--set-or-delete-prop "SOURCE" source))
      (save-buffer))))

(defun org-project-ui--kebab-slug (title)
  "Convert TITLE to a lowercase hyphenated directory/file slug."
  (let ((s (downcase (string-trim title))))
    (setq s (replace-regexp-in-string "[^a-z0-9]+" "-" s))
    (setq s (replace-regexp-in-string "\\`-\\|-\\'" "" s))
    (if (string-empty-p s) "project" s)))

(defun org-project-ui--action-create-project (msg)
  "Create a new per-project Org file in `org-project-ui-projects-directory'.
Supports optional habit and bulk numbered task generation (with optional
sub-parts per item, e.g. 15 days x 2 parts for Advent of Code)."
  (let* ((title (string-trim (or (alist-get 'title msg) "")))
         (slug (org-project-ui--kebab-slug title))
         (category (let ((c (string-trim (or (alist-get 'category msg) ""))))
                     (if (string-empty-p c) (capitalize slug) c)))
         (color (let ((c (string-trim (or (alist-get 'color msg) ""))))
                  (if (string-empty-p c) (car org-project-ui-default-colors) c)))
         (garden (string-trim (or (alist-get 'garden msg) "")))
         (objective (string-trim (or (alist-get 'objective msg) "")))
         (habit (string-trim (or (alist-get 'habit msg) "")))
         (raw-tags (alist-get 'tags msg))
         (clean-tags
          (delete-dups
           (cons "project"
                 (delq nil
                       (mapcar (lambda (tg)
                                 (let ((s (replace-regexp-in-string
                                           "[^[:alnum:]_@#%]" ""
                                           (downcase (string-trim tg)))))
                                   (unless (string-empty-p s) s)))
                               raw-tags)))))
         (bulk-prefix (string-trim (or (alist-get 'bulkPrefix msg) "")))
         (bulk-count (max 0 (min 100 (or (alist-get 'bulkCount msg) 0))))
         (bulk-parts (max 1 (min 5 (or (alist-get 'bulkParts msg) 1))))
         (dir (expand-file-name slug org-project-ui-projects-directory))
         (file (expand-file-name (concat slug ".org") dir))
         (total-tasks (* bulk-count bulk-parts)))
    (when (string-empty-p title)
      (user-error "Project title cannot be empty"))
    (when (file-exists-p file)
      (user-error "Project already exists: %s" file))
    (make-directory dir t)
    (with-current-buffer (find-file-noselect file)
      (erase-buffer)
      (insert "#+TITLE: " title "\n"
              "#+CATEGORY: " category "\n"
              "#+FILETAGS: :" (mapconcat #'identity clean-tags ":") ":\n")
      (unless (string-empty-p garden)
        (insert "#+PROPERTY: GARDEN " garden "\n"))
      (insert "#+PROPERTY: COLOR " color "\n\n")
      (when (not (string-empty-p objective))
        (insert "* Objective\n- " objective "\n\n"))
      (when (not (string-empty-p habit))
        (insert "* Habits\n"
                "** > TODO " habit "\n"
                "   SCHEDULED: <" (format-time-string "%Y-%m-%d %a") " .+1d>\n"
                "   :PROPERTIES:\n"
                "   :STYLE:    habit\n"
                "   :END:\n\n"))
      (insert (format "* Tasks [0/%d]\n" total-tasks))
      (when (> bulk-count 0)
        (let ((prefix (if (string-empty-p bulk-prefix) "Task" bulk-prefix)))
          (dotimes (i bulk-count)
            (let ((n (1+ i)))
              (if (= bulk-parts 1)
                  (insert (format "** > TODO %s %02d\n" prefix n))
                (dotimes (p bulk-parts)
                  (insert (format "** > TODO %s %02d — Part %d\n"
                                  prefix n (1+ p)))))))))
      (save-buffer))
    (when (boundp 'org-agenda-files)
      (add-to-list 'org-agenda-files file))))

(defun org-project-ui--action-reschedule (msg)
  "Reschedule the Org heading in MSG to DATE, preserving existing time & repeater."
  (let* ((file (alist-get 'file msg))
         (line (alist-get 'line msg))
         (title (alist-get 'title msg))
         (date (string-trim (or (alist-get 'date msg)
                                (format-time-string "%Y-%m-%d"))))
         (explicit-time (alist-get 'time msg)))
    (with-current-buffer (find-file-noselect (expand-file-name file))
      (org-project-ui--goto-heading file line title)
      (let* ((existing (org-entry-get nil "SCHEDULED"))
             (parts (org-project-ui--ts-parts existing))
             (tm (if (and explicit-time (not (string-empty-p explicit-time)))
                     explicit-time
                   (nth 1 parts)))
             (rep (nth 2 parts)))
        (if (string-empty-p date)
            (org-schedule '(4))
          (org-schedule nil (org-project-ui--format-schedule-spec date tm rep))))
      (save-buffer))))

(defun org-project-ui--action-log-dilation (msg)
  "Append a timestamped dilation session to `* Dilation Log' in `srs-diary.org'."
  (let* ((file (expand-file-name org-project-ui-srs-file))
         (stages (string-trim (or (alist-get 'stages msg) "")))
         (total-min (or (alist-get 'totalMin msg) 0))
         (note (string-trim (or (alist-get 'note msg) "")))
         (stamp (format-time-string "[%Y-%m-%d %a %H:%M]"))
         (entry (concat "- " stamp " "
                        (if (string-empty-p stages) "Dilation" stages)
                        (format " (Total: %sm)" total-min)
                        (if (string-empty-p note) "" (concat " — " note))
                        "\n")))
    (make-directory (file-name-directory file) t)
    (with-current-buffer (find-file-noselect file)
      (widen)
      (goto-char (point-min))
      (if (re-search-forward "^\\* +Dilation Log[ \t]*$" nil t)
          (progn
            (forward-line 1)
            (insert entry))
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert "\n* Dilation Log\n" entry))
      (save-buffer))))

(defun org-project-ui--handle-message (ws frame)
  "Handle incoming JSON WebSocket FRAME from WS."
  (let ((text (websocket-frame-text frame)))
    (condition-case err
        (let* ((msg (json-parse-string text
                                       :object-type 'alist
                                       :array-type 'list
                                       :null-object nil
                                       :false-object :false))
               (type (alist-get 'type msg)))
          (pcase type
            ("refresh"
             (org-project-ui--send-state ws))
            ("jump"
             (org-project-ui--action-jump msg))
            ("set-state"
             (org-project-ui--action-set-state msg)
             (org-project-ui-broadcast))
            ("set-priority"
             (org-project-ui--action-set-priority msg)
             (org-project-ui-broadcast))
            ("reschedule"
             (org-project-ui--action-reschedule msg)
             (org-project-ui-broadcast))
            ("log-dilation"
             (org-project-ui--action-log-dilation msg)
             (org-project-ui-broadcast))
            ("clock-in"
             (org-project-ui--action-clock-in msg)
             (org-project-ui-broadcast))
            ("clock-out"
             (org-project-ui--action-clock-out)
             (org-project-ui-broadcast))
            ("open-garden"
             (org-project-ui--action-open-garden msg)
             (org-project-ui-broadcast))
            ("open-hugo-draft"
             (org-project-ui--action-open-hugo-draft msg)
             (org-project-ui-broadcast))
            ("open-reading-note"
             (org-project-ui--action-open-reading-note msg)
             (org-project-ui-broadcast))
            ("add-task"
             (org-project-ui--action-add-task msg)
             (org-project-ui-broadcast))
            ("edit-task"
             (org-project-ui--action-edit-task msg)
             (org-project-ui-broadcast))
            ("create-project"
             (org-project-ui--action-create-project msg)
             (org-project-ui-broadcast))
            (_
             (websocket-send-text
              ws (json-serialize `((type . "error")
                                   (message . ,(format "Unknown action: %s" type))))))))
      (error
       (when (websocket-openp ws)
         (websocket-send-text
          ws (json-serialize `((type . "error")
                               (message . ,(error-message-string err))))))))))

;;; Broadcasting

(defun org-project-ui--send-state (ws)
  "Send current JSON state snapshot to WebSocket client WS."
  (when (websocket-openp ws)
    (let ((payload (json-serialize (org-project-ui--collect-state))))
      (websocket-send-text ws payload))))

(defun org-project-ui-broadcast ()
  "Broadcast current state to all connected WebSocket clients."
  (interactive)
  (setq org-project-ui--ws-clients
        (cl-remove-if-not #'websocket-openp org-project-ui--ws-clients))
  (when org-project-ui--ws-clients
    (let ((payload (json-serialize (org-project-ui--collect-state))))
      (dolist (ws org-project-ui--ws-clients)
        (ignore-errors (websocket-send-text ws payload))))))

(defun org-project-ui--schedule-broadcast ()
  "Debounce a broadcast so bursts of saves push once."
  (when org-project-ui--ws-clients
    (when (timerp org-project-ui--broadcast-timer)
      (cancel-timer org-project-ui--broadcast-timer))
    (setq org-project-ui--broadcast-timer
          (run-with-timer 0.25 nil #'org-project-ui-broadcast))))

(defun org-project-ui--relevant-buffer-p ()
  "Non-nil when the current buffer is an Org file tracked by the dashboard."
  (and buffer-file-name
       (string-suffix-p ".org" buffer-file-name)
       (let ((f (expand-file-name buffer-file-name)))
         (or (string-prefix-p (expand-file-name org-project-ui-projects-directory) f)
             (string-prefix-p (expand-file-name org-project-ui-areas-directory) f)
             (file-equal-p f (expand-file-name org-project-ui-writing-file))
             (file-equal-p f (expand-file-name org-project-ui-reading-file))
             (file-equal-p f (expand-file-name org-project-ui-inbox-file))))))

(defun org-project-ui--on-after-save ()
  "Broadcast dashboard updates when a tracked Org file is saved."
  (when (org-project-ui--relevant-buffer-p)
    (org-project-ui--schedule-broadcast)))

;;; Dedicated lightweight HTTP server (isolated from `simple-httpd')

(defun org-project-ui--render-html ()
  "Read `org-project-ui-html-file' and inject the live WebSocket port."
  (if (file-readable-p org-project-ui-html-file)
      (with-temp-buffer
        (insert-file-contents org-project-ui-html-file)
        (goto-char (point-min))
        (when (search-forward "</head>" nil t)
          (goto-char (match-beginning 0))
          (insert (format "<script>window.__ORG_PROJECT_UI_WS_PORT__=%d;</script>\n"
                          org-project-ui-ws-port)))
        (buffer-string))
    (format "<!doctype html><html><body><h1>Missing %s</h1></body></html>"
            org-project-ui-html-file)))

(defun org-project-ui--http-respond (proc status content-type body)
  "Send an HTTP/1.1 response with STATUS, CONTENT-TYPE, and UTF-8 BODY on PROC."
  (let* ((bytes (encode-coding-string body 'utf-8))
         (headers (format "HTTP/1.1 %s\r\nContent-Type: %s; charset=utf-8\r\nContent-Length: %d\r\nCache-Control: no-store\r\nConnection: close\r\n\r\n"
                          status content-type (string-bytes bytes))))
    (when (process-live-p proc)
      (process-send-string proc headers)
      (process-send-string proc bytes)
      (delete-process proc))))

(defun org-project-ui--http-filter (proc chunk)
  "Accumulate HTTP request CHUNK on PROC and serve the dashboard once complete."
  (let ((acc (concat (or (process-get proc :http-buf) "") chunk)))
    (process-put proc :http-buf acc)
    (when (string-match-p "\r\n\r\n" acc)
      (cond
       ((string-match "\\`GET /api/state" acc)
        (org-project-ui--http-respond
         proc "200 OK" "application/json"
         (json-serialize (org-project-ui--collect-state))))
       ((string-match "\\`GET /favicon\\.ico" acc)
        (org-project-ui--http-respond proc "204 No Content" "text/plain" ""))
       ((string-match "\\`GET /" acc)
        (org-project-ui--http-respond
         proc "200 OK" "text/html" (org-project-ui--render-html)))
       (t
        (org-project-ui--http-respond proc "404 Not Found" "text/plain" "Not found"))))))

(defun org-project-ui--start-servers ()
  "Start the isolated HTTP and WebSocket servers."
  (unless (and org-project-ui--http-server
               (process-live-p org-project-ui--http-server))
    (setq org-project-ui--http-server
          (make-network-process
           :name "org-project-ui-http"
           :server t
           :host 'local
           :family 'ipv4
           :service org-project-ui-http-port
           :coding 'binary
           :noquery t
           :filter #'org-project-ui--http-filter)))
  (unless (and org-project-ui--ws-server
               (process-live-p org-project-ui--ws-server))
    (setq org-project-ui--ws-server
          (websocket-server
           org-project-ui-ws-port
           :host 'local
           :on-open (lambda (ws)
                      (push ws org-project-ui--ws-clients)
                      (org-project-ui--send-state ws))
           :on-message #'org-project-ui--handle-message
           :on-close (lambda (ws)
                       (setq org-project-ui--ws-clients
                             (delq ws org-project-ui--ws-clients)))
           :on-error (lambda (ws _type _err)
                       (setq org-project-ui--ws-clients
                             (delq ws org-project-ui--ws-clients)))))))

(defun org-project-ui--stop-servers ()
  "Stop both HTTP and WebSocket servers and clear connected clients."
  (when (timerp org-project-ui--broadcast-timer)
    (cancel-timer org-project-ui--broadcast-timer)
    (setq org-project-ui--broadcast-timer nil))
  (when org-project-ui--ws-server
    (ignore-errors (websocket-server-close org-project-ui--ws-server))
    (setq org-project-ui--ws-server nil))
  (setq org-project-ui--ws-clients nil)
  (when (and org-project-ui--http-server
             (process-live-p org-project-ui--http-server))
    (delete-process org-project-ui--http-server))
  (setq org-project-ui--http-server nil))

;;; User-facing interactive commands & minor mode

;;;###autoload
(define-minor-mode org-project-ui-mode
  "Run the live WebSocket browser dashboard server for Org projects."
  :global t
  :lighter " ProjUI"
  (if org-project-ui-mode
      (progn
        (org-project-ui--start-servers)
        (add-hook 'after-save-hook #'org-project-ui--on-after-save)
        (add-hook 'org-after-todo-state-change-hook #'org-project-ui--schedule-broadcast)
        (add-hook 'org-clock-in-hook #'org-project-ui--schedule-broadcast)
        (add-hook 'org-clock-out-hook #'org-project-ui--schedule-broadcast)
        (message "org-project-ui listening on http://127.0.0.1:%d (ws :%d)"
                 org-project-ui-http-port org-project-ui-ws-port))
    (remove-hook 'after-save-hook #'org-project-ui--on-after-save)
    (remove-hook 'org-after-todo-state-change-hook #'org-project-ui--schedule-broadcast)
    (remove-hook 'org-clock-in-hook #'org-project-ui--schedule-broadcast)
    (remove-hook 'org-clock-out-hook #'org-project-ui--schedule-broadcast)
    (org-project-ui--stop-servers)
    (message "org-project-ui stopped")))

;;;###autoload
(defun org-project-ui-open ()
  "Start `org-project-ui-mode' if needed and open the dashboard in the browser."
  (interactive)
  (unless org-project-ui-mode
    (org-project-ui-mode 1))
  (browse-url (format "http://127.0.0.1:%d/" org-project-ui-http-port)))

(provide 'org-project-ui)
;;; org-project-ui.el ends here
