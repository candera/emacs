;;; -*- lexical-binding: t; -*-
;; Raise the GC threshold well above the 800KB default.  agent-shell
;; streams MB-scale buffers, and at the default Emacs spends a large
;; fraction of its time in GC, which shows up as stalls in the shells.
(setq gc-cons-threshold (* 100 1024 1024)) ; 100 MB

;; Loading an Elisp file whose first line has no `lexical-binding'
;; cookie makes `internal--get-default-lexical-binding' call
;; `display-warning' with type `(files missing-lexbind-cookie ...)'
;; (files.el).  `display-warning' then displays *Warnings* in a new
;; window, reconfiguring the frame's window layout.  Agent tooling
;; loads lots of tiny temp files without cookies, so the popups are
;; constant.  Suppress the immediate display of just this warning
;; type; it's still logged to *Warnings* for the rare case you want to
;; look, and every other warning still pops up normally.
(add-to-list 'warning-suppress-types '(files missing-lexbind-cookie))

(defun load-file-if-exists (path)
  (if (file-exists-p path)
      (load-file path)))

;; Disable vc for files opened with TRAMP, because it's slow and I
;; neve really want to do that.
(setq vc-ignore-dir-regexp
      (format "\\(%s\\)\\|\\(%s\\)"
              vc-ignore-dir-regexp
              tramp-file-name-regexp))

(defmacro comment (&rest body)
       "Comment out one or more s-expressions."
         nil)

;; Add the following to your init file to have packages installed by
;; Homebrew added to your load-path:
;; (let ((default-directory "/usr/local/share/emacs/site-lisp/"))
;;   (normal-top-level-add-subdirs-to-load-path))

(require 'package)
(setq package-archives
 (append package-archives
         '(("melpa" . "http://melpa.org/packages/")
           ("melpa-stable" . "http://stable.melpa.org/packages/"))))
(when (< emacs-major-version 27)
  (package-initialize))


;; Bug in 28 means that SVG is inadvertantly not included
(when (= emacs-major-version 28)
  (setq image-types (append image-types '(svg))))

(unless (fboundp 'use-package)
  (package-install 'use-package))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; el-get
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package el-get
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; org-mode
;; 
;; OMFG: cider requires org-mode, which will pull in the default
;; version built in to Emacs if I don't set it up before
;; clojure-mode/cider.
;;
;; Set up later version of org-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package org-plus-contrib
;;   :pin org)

(defun setup-org-mode ()
  (turn-on-flyspell)
  (visual-line-mode 1)
  ;; I always type this instead of C-c C-t
  (auto-revert-mode 1)
  (add-to-list 'org-modules 'org-habit)
  (when (fboundp 'lsp-bridge-mode)
    (lsp-bridge-mode -1))
  ;; Org files can get big and have lots of
  ;; folded content. There's not much benefit
  ;; in line numbers, and they slow down org
  ;; noticably.
  ;; (linum-mode 0)
  ;; Weird that I have to do this, but I
  ;; can't figure out how to get habits
  ;; turned on outside of the customization
  ;; interface, which I prefer not to use.
  (require 'org-habit)
  ;; Automatically save org-mode buffers when
  ;; idle. Important because I use Dropbox to
  ;; sync them, and forgetting to save when
  ;; switching computers means conflicts.
  (add-to-list 'idle-save-buffer-list (current-buffer))
  ;; Don't populate the initial input with
  ;; "^" when refiling - allows me just to
  ;; type what I'm after without having it
  ;; match the beginning of the string.
  (delete '(org-refile . "^") ivy-initial-inputs-alist)
  (delete '(org-agenda-refile . "^") ivy-initial-inputs-alist)
  (delete '(org-capture-refile . "^") ivy-initial-inputs-alist)
  (unbind-key (kbd "o") org-agenda-mode-map)
  (add-to-list 'ivy-initial-inputs-alist '(org-refile . ""))
  (add-to-list 'ivy-initial-inputs-alist '(org-agenda-refile . ""))
  (add-to-list 'ivy-initial-inputs-alist '(org-capture-refile . "")))

(defun setup-org-agenda-mode ()
  ;; I always type this instead of C-c C-t
  (define-key org-agenda-mode-map (kbd "C-c t") 'org-agenda-todo)
  (define-key org-agenda-mode-map (kbd "C-c s") 'candera/org-agenda-cycle-todo-sort-strategy)
  (display-line-numbers-mode 0))

(use-package org
  :ensure t
  :pin gnu

  :config
  ;; (global-set-key (kbd "C-c a") 'org-agenda-view-mode-dispatch)
  (global-set-key (kbd "C-c l") 'org-store-link) 
  ;; ;; Bizarrely, org-clock defaults to showing the current year only
  ;; (setq org-clock-display-default-range 'untilnow)
  ;; This requests logging when going from TODO to INPROGRESS and from INPROGRESS to DONE
  (setq org-todo-keywords (quote ((sequence "TODO(t!)" "INPROGRESS(i!)" "PAUSED(p@)" "BLOCKED(b@)" "DONE(d!)"))))

  ;; Don't render inline images on open (large ones were crashing Emacs);
  ;; C-c C-x C-v previews them on demand.
  (setq org-startup-with-link-previews nil)
 
  :hook
  ((org-mode . setup-org-mode)
   (org-agenda-mode . setup-org-agenda-mode))

  :bind
  (:map org-mode-map
	("C-c w" . org-refile-goto-last-stored)
	("C-c t" . org-todo)
	("M-." . org-open-at-point)
	("M-," . org-mark-ring-goto)
	("C-c a" . org-agenda)
	;; (define-key org-mode-map (kbd "H-g") 'counsel-org-goto)

	))


;; Skip items with the noagenda tag
(defun org-init-skip-tags ()
  "Skip the \"noagenda\" tags."
  (let ((tags (org-get-tags-at (point))))
    (when (member "noagenda" tags)
      (save-excursion
        (or
         (ignore-errors (org-forward-element)
                        (point))
         (point-max))))))
(setq org-agenda-skip-function-global 'org-init-skip-tags)

(global-set-key
 (kbd "C-c a")
 (lambda ()
   (interactive)
   (if (get-buffer "*Org Agenda*")
       (switch-to-buffer "*Org Agenda*")
     (org-agenda))))

;; ;; org-mode refuses to invoke org-indent-mode in emacs 23, claiming
;; ;; that it might crash. So I set this variable, which gets me the same
;; ;; effect.
;; (setq org-hide-leading-stars t)

;; Allow slash-separated paths when refiling
;; (setq org-refile-use-outline-path 'file)
;; (setq org-outline-path-complete-in-steps nil)
(setq org-refile-use-outline-path 'file)
(setq org-outline-path-complete-in-steps nil)
(setq org-refile-targets  
      '(
	;; (org-agenda-files . (:tag . "active"))
	(org-agenda-files . (:maxlevel . 3))
	)
      )

;; Ivy breaks org-refile for some reason
(defadvice org-refile-disable-ivy (around org-refile)
  (ivy-mode 0)
  (let ((result ad-do-it))
    (ivy-mode 1)
    result))

;; ;; Log into a drawer, which is nice
;; (setq org-log-into-drawer t)

;; Include things in the diary file
(setq org-agenda-include-diary t)

;; The heading shown by `org-agenda-goto' / follow mode / SPC is marked
;; with the `org-hl' overlay, which uses the stock `highlight' face --
;; very subtle on the candera theme.  Give it a face of its own.
(defface candera/org-agenda-followed-heading
  '((t :background "#7a3fd1" :foreground "white" :weight bold :extend t))
  "Face for the source heading shown from the agenda.")

(with-eval-after-load 'org-agenda
  (overlay-put org-hl 'face 'candera/org-agenda-followed-heading))

;; Make events sort by newest first in the agenda view
(setq org-agenda-sorting-strategy
      '((agenda priority-down timestamp-down habit-down time-up category-keep)
        (todo priority-down category-keep)
        (tags priority-down category-keep)
        (search category-keep)))

;; `org-agenda-sorting-strategy' is a static defcustom -- there's no
;; built-in way to cycle through alternate sort orders from the agenda
;; buffer itself. This adds one for the `todo' entry (the strategy used
;; by TODO-type agenda views, e.g. `org-todo-list' and the `alltodo'
;; custom command above), bound to `C-c s' in `setup-org-agenda-mode'
;; below.
(defvar candera/org-agenda-todo-sort-strategies
  '(("Priority" . (todo priority-down category-keep))
    ("Category, then priority, then status, then title" . (todo category-up priority-down todo-state-down alpha-up))
    ("Title" . (todo alpha-up)))
  "Named sorting strategies `candera/org-agenda-cycle-todo-sort-strategy' cycles through.
Each cdr replaces the `todo' entry of `org-agenda-sorting-strategy'.")

(defvar candera/org-agenda-todo-sort-index 0
  "Index into `candera/org-agenda-todo-sort-strategies' of the strategy
currently in effect for TODO-type agenda views.")

(defun candera/org-agenda-cycle-todo-sort-strategy ()
  "Cycle the sort order of the current TODO-type agenda view.
`org-agenda-sorting-strategy' is a single global setting, not
per-buffer, so this changes the `todo' entry for all TODO-type agenda
views, not just the current buffer -- same as editing the variable by
hand would."
  (interactive)
  (setq candera/org-agenda-todo-sort-index
        (mod (1+ candera/org-agenda-todo-sort-index)
             (length candera/org-agenda-todo-sort-strategies)))
  (let* ((entry (nth candera/org-agenda-todo-sort-index candera/org-agenda-todo-sort-strategies))
         (name (car entry))
         (strategy (cdr entry)))
    (setq org-agenda-sorting-strategy
          (cons strategy (assq-delete-all 'todo (copy-sequence org-agenda-sorting-strategy))))
    (org-agenda-redo)
    (message "Todo sort: %s" name)))

(setq org-agenda-custom-commands
      '(("A" "Active projects" alltodo ""
         ((org-agenda-files '("~/projects/planning/active.org"))))))

;; Store captured notes in notes.org, and bind capture to C-c c
(setq org-default-notes-file "~/notes.org")
(define-key global-map (kbd "C-c c") 'org-capture)

;; ;; Log time task was closed
(setq org-log-done t)

(setq org-agenda-log-mode-items '(closed clock state))

;; ;; Turn off the annoying mouse highlight in agenda views
;; (add-hook 'org-finalize-agenda-hook
;;           (lambda () (remove-text-properties
;;                       (point-min) (point-max) '(mouse-face t))))

;; ;; Set up for agendas and mobile org
;; (when (file-exists-p "~/Dropbox/org/")
;;   ;; Set to the location of your Org files on your local system
;;   (setq org-directory "~/Dropbox/org/")
;;   ;; Set to the name of the file where new notes will be stored
;;   (setq org-mobile-inbox-for-pull "~/Dropbox/org/flagged.org")
;;   ;; Set to <your Dropbox root directory>/MobileOrg.
;;   (setq org-mobile-directory "~/Dropbox/MobileOrg")
;;   ;; A file that lists which org files should be pulled into the agenda
;;   (setq org-agenda-files "~/Dropbox/org/agendas.org"))

(defun org-time-difference (ts1 ts2)
  "Given two org time strings, return the floating point time
  difference between them."
  (let* ((time1 (org-time-string-to-time ts1))
         (time2 (org-time-string-to-time ts2))
         (t1 (org-float-time time1))
         (t2 (org-float-time time2)))
    (- t2 t1)))

(defun org-custom-todo-sort-fn ()
  "Returns a value that sorts tasks according to my personal
heuristic. Namely, by task state: INPROGRESS, then BLOCKED, then
TODO, then PAUSED, then nothing, then DONE. Within the non-done
states, sort by scheduled, or by deadline if not scheduled, with
oldest dates first. Within in-progress tasks, sort by priority
before scheduled. Within DONE, most-recently done first. Archived
items are always last."
  (format "%s/%s-%s/%s"
          (if (member "ARCHIVE" (org-get-tags)) "1" "0")
          (pcase (org-get-todo-state)
            ("INPROGRESS" (format "1%s" (or (org-entry-get (point) "PRIORITY") "Z")))
            ("BLOCKED" 2)
            ("TODO" (format "3%s" (or (org-entry-get (point) "PRIORITY") "Z")))
	    ("PAUSED" 4)
            (`nil 5)
            ("DONE" (format "6%20d" (let ((ct (org-entry-get (point) "CLOSED")))
                                      (if ct
                                          (org-time-difference ct "2038-01-01")
                                        1.0e23))))
            (otherwise 9))
          (let ((etime (or (org-entry-get (point) "SCHEDULED")
                           (org-entry-get (point) "DEADLINE"))))
            (if etime
                (format "%013.2f" (org-float-time (org-time-string-to-time etime)))
              "zzzzzzzzzzzzzz"))

          (org-get-heading :no-tags :no-todo)))

(defun org-custom-entry-sort ()
  "Sorts entries according to my personal heuristic"
  (interactive)
  (org-sort-entries nil ?f 'org-custom-todo-sort-fn))

;; ;; Compute my own custom scores for habits

;; (defun org-candera-habit-penalty (days-since-last)
;;   (- (if days-since-last
;;          (if (< 1 days-since-last)
;;              (- (expt 2 days-since-last)
;;                 2)
;;            0)
;;        0)))

;; (defun org-candera-habit-score (days today initial-value)
;;   (when days
;;     (let ((score-info
;;            (reduce (lambda (acc d)
;;                      (let* ((last-day (gethash :last-day acc))
;;                             (days-since-last (when last-day (- d last-day)))
;;                             (on-streak? (when days-since-last (= 1 days-since-last)))
;;                             (streak (if on-streak? (1+ (gethash :streak acc 0)) 1))
;;                             (streak-bonus (if on-streak?
;;                                               (if (zerop (mod streak 3))
;;                                                   (/ streak 3)
;;                                                 0)
;;                                             0))
;;                             (score (gethash :score acc 0)))
;;                        (puthash :last-day d acc)
;;                        (puthash :streak streak acc)
;;                        (puthash :score (max 1 (+ (or score 0)
;;                                                  streak-bonus
;;                                                  1
;;                                                  (org-candera-habit-penalty days-since-last)))
;;                                 acc)
;;                        acc))
;;                    days
;;                    :initial-value initial-value)))
;;       (let ((today-penalty (org-candera-habit-penalty (- (1+ today)
;;                                                          (first (last days))))))
;;         (puthash :score
;;                  (max 0 (+ (gethash :score score-info) today-penalty))
;;                  score-info)
;;         (unless (zerop today-penalty)
;;           (puthash :streak 0 score-info))
;;         score-info))))

;; (defun org-collect-dates-for-element ()
;;   "Gets all the dates for the element at point"
;;   (let* ((element (org-element-at-point))
;;          (start (org-element-property :begin element))
;;          (end (org-element-property :end element)))
;;     (org-get-all-dates start end nil nil t)))

;; (defun org-collect-dates (match)
;;   "Returns all the unique dates that appear in items that match MATCH"
;;   ;; TODO: Figure how to keep it from scanning both parents and
;;   ;; children, since that's redundant
;;   ;; TODO: Skipping archived items doesn't seem to work,
;;   ;; although skipping commented items does.
;;   (let* ((dates (apply #'append
;;                        (org-map-entries #'org-collect-dates-for-element
;;                                         match
;;                                         'file
;;                                         'archive
;;                                         'comment)))
;;          (uniques (cl-remove-duplicates dates))
;;          (sorted ))
;;     (cl-sort uniques #'<)))

;; (defun org-dblock-write:compute-habit-score (params)
;;   "Returns a 'score' for entries that match `match` (e.g. a tag)
;;   based on timestamps that appear in them.

;;   One point is given for each consecutive day that appears. A day
;;   without activity drops the score by (expt 2
;;   days-since-last-activity). Every third day of a streak, a bonus
;;   of (/ streak-length 3) is awarded.

;;   If not all data is recorded in the org file initially, initial
;;   values can be provided via :last-day, :initial-streak,
;;   and :initial-score params."
;;   (interactive)
;;   (let* ((last-day-param (plist-get params :last-day))
;;          (last-day (when last-day-param
;;                      (time-to-days (org-time-string-to-time last-day-param))))
;;          (initial-streak (plist-get params :initial-streak))
;;          (initial-score (plist-get params :initial-score))
;;          (initial-value (make-hash-table))
;;          (match (plist-get params :match)))
;;     (puthash :last-day last-day initial-value)
;;     (puthash :streak initial-streak initial-value)
;;     (puthash :score initial-score initial-value)
;;     (save-excursion
;;       (let* ((dates (org-collect-dates match))
;;              (score-info (org-candera-habit-score
;;                           (if last-day
;;                               (remove-if (lambda (d) (<= d last-day)) dates)
;;                             dates)
;;                           (time-to-days (current-time))
;;                           initial-value)))
;;         (insert
;;          (format "Score as of %s: %s\nStreak: %d"
;;                  (format-time-string "%Y-%m-%d" (current-time))
;;                  (if score-info (or (gethash :score score-info) "No score") "No score")
;;                  (if score-info (or (gethash :streak score-info) 0) 0)))))))

;; (defun candera:goal-achieved?
;;   (achieved?)
;;   (string-prefix-p achieved? "y" t))

;; (defun candera:streak-game-compute-elapsed
;;   (current-date prior-date current-achievement prior-achievement prior-elapsed)
;;   (let ((date-difference (floor
;;                           (/ (org-time-difference current-date prior-date)
;;                              (* 24 60 60.0)))))
;;     (if (candera:goal-achieved? current-achievement)
;;         (+ prior-elapsed date-difference)))
;;   )

;; ;; I don't want to see days in cumulative durations, thanks
;; (setq org-time-clocksum-format
;;       '(:hours "%d" :require-hours t :minutes ":%02d" :require-minutes t))


;; cl is deprecated as of Emacs 27
(require 'cl-lib)

;; ;; At some point, things started breaking on absence of this symbol,
;; ;; probably because it got added to emacs 27. But emacs 27 isn't
;; ;; working so great for me at the moment.
;; (unless (fboundp 'flatten-tree)
;;   (defun flatten-tree (tree)
;;     "Take TREE and \"flatten\" it.
;; This always returns a list containing all the terminal nodes, or
;; \"leaves\", of TREE.  Dotted pairs are flattened as well, and nil
;; elements are removed.
;; \(flatten-tree \\='(1 (2 . 3) nil (4 5 (6)) 7))
;; => (1 2 3 4 5 6 7)
;; TREE can be anything that can be made into a list.  For each
;; element in TREE, if it is a cons cell return its car
;; recursively.  Otherwise return the element."
;;     (let (elems)
;;       (setq tree (list tree))
;;       (while (let ((elem (pop tree)))
;;                (cond ((consp elem)
;;                       (setq tree (cons (car elem) (cons (cdr elem) tree))))
;;                      (elem
;;                       (push elem elems)))
;;                tree))
;;       (nreverse elems)))

;;   ;; Technically, `flatten-list' is a misnomer, but we provide it here
;;   ;; for discoverability:
;;   (defalias 'flatten-list 'flatten-tree))

;; ;; This would be great if it didn't just cause cider to completely disappear
;; ;; (add-to-list 'package-pinned-packages '(cider . "melpa-stable") t)

;; ;; Someone broke org-mobile. We have to load from a fixed copy.
;; ;; (setq load-path (append '("~/.emacs.d/custom/org-mode/lisp"
;; ;;                           "~/.emacs.d/custom/org-mode/contrib/lisp")
;; ;;                         load-path))

;; ;; Fix garbage collection so that it doesn't happen when the
;; ;; minibuffer is open. See
;; ;; http://bling.github.io/blog/2016/01/18/why-are-you-changing-gc-cons-threshold/

;; (defun my-minibuffer-setup-hook ()
;;   (setq gc-cons-threshold most-positive-fixnum))

;; (defun my-minibuffer-exit-hook ()
;;   (setq gc-cons-threshold 800000))

;; (add-hook 'minibuffer-setup-hook #'my-minibuffer-setup-hook)
;; (add-hook 'minibuffer-exit-hook #'my-minibuffer-exit-hook)

(require 'calendar)  ;; for calendar-absolute-from-gregorian

(defface my-org-agenda-current-block-face
  '((t :background "gray20"))
  "Face used to highlight the currently active scheduled block in the agenda.")

(defun my-org-agenda-highlight-current-block ()
  "Highlight today's agenda item whose time range includes the current time.

Only touches lines for the current day, highlights the whole line,
and shows a leading * without changing indentation."
  (when (eq org-agenda-type 'agenda)
    (let* ((today-abs (org-today))
           (now-minutes (let ((hh (string-to-number (format-time-string "%H")))
                              (mm (string-to-number (format-time-string "%M"))))
                          (+ (* hh 60) mm))))
      ;; Clear older highlights (line + star overlays)
      (remove-overlays (point-min) (point-max) 'my-current-block t)
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (let* ((date-prop  (get-text-property (point) 'date))
                 (date-abs   (when (consp date-prop)
                               (calendar-absolute-from-gregorian date-prop)))
                 (start-hhmm (get-text-property (point) 'time-of-day))
                 (duration   (get-text-property (point) 'duration)))
            ;; Only consider lines belonging to *today* with a time + duration
            (when (and date-abs
                       (= date-abs today-abs)
                       start-hhmm
                       duration)
              (let* ((hh (/ start-hhmm 100))
                     (mm (% start-hhmm 100))
                     (start-minutes (+ (* hh 60) mm))
                     (end-minutes   (+ start-minutes duration)))
                (when (and (>= now-minutes start-minutes)
                           (<  now-minutes end-minutes))
                  ;; 1) Highlight the whole line
                  (let* ((line-beg (line-beginning-position))
                         (line-end (line-end-position))
                         (ov      (make-overlay line-beg line-end)))
                    (overlay-put ov 'face 'my-org-agenda-current-block-face)
                    (overlay-put ov 'my-current-block t))
                  ;; 2) Replace the first character (usually a space) with "*"
                  (let* ((line-beg (line-beginning-position))
                         (star-ov (make-overlay line-beg (1+ line-beg))))
                    (overlay-put star-ov 'display "*")
                    (overlay-put star-ov 'my-current-block t)))))
            (forward-line 1)))))))

(add-hook 'org-agenda-finalize-hook #'my-org-agenda-highlight-current-block)

(setq org-agenda-use-time-grid nil)


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; org-gcal
;; ;;
;; ;; Sync an org file with Google Calendar
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (setq org-gcal-default-calendar "7d9f481f8f2db790af8a25b1c87036285fc3ea1eaf6b97d4a187e6fccba632a7@group.calendar.google.com")

;; (defmacro when-not (cond &rest body)
;;   "Execute BODY when COND is nil (the inverse of `when')."
;;   `(unless ,cond
;;      ,@body))

;; ;; Indent it like `unless`
;; (put 'when-not 'lisp-indent-function '1)

;; (use-package org-gcal
;;   :ensure t

;;   :config
;;   (setq org-gcal-client-id (encrypted-file-contents "~/.emacs.d/org-gcal/client-id.asc")
;; 	org-gcal-client-secret (encrypted-file-contents "~/.emacs.d/org-gcal/client-secret.asc")
;; 	org-gcal-fetch-file-alist `((,org-gcal-default-calendar .  "~/personal.org")))
;;   (org-gcal-reload-client-id-secret)
;;   (setq plstore-cache-passphrase-for-symmetric-encryption t))

;; (defun my/org-gcal-post-all-scheduled-in-buffer ()
;;   "Create or update Google Calendar events for all SCHEDULED/DEADLINE
;; headings in the current buffer using org-gcal."
;;   (interactive)
;;   ;; Cache gets horked sometimes. Freezes the function
;;   (org-element-cache-reset)
;;   (save-excursion
;;     (org-map-entries
;;      (lambda ()
;;        (when (org-get-scheduled-time (point))
;; 	 (when-not (org-entry-get (point) org-gcal-calendar-id-property)
;; 	   (org-entry-put (point) org-gcal-calendar-id-property org-gcal-default-calendar))
;; 	 (when-not (string= "DONE" (org-get-todo-state))
;; 	   (org-gcal-post-at-point))))
;;      nil 'file)))

;; (defun my/debug-org-heading-enumeration ()
;;   "Sometimes org-map-entries hangs. Use this to figure out where."
;;   (interactive)
;;   ;; If the cache is messed up, try setting this to nil. This does fix it sometimes. M-x org-element-cache-reset
;;   (let ((org-element-use-cache t))
;;     (delete-file "/tmp/progress.txt")
;;     (setq my/testing-counter 0)
;;     (save-excursion
;;       (org-map-entries
;;        (lambda ()
;; 	 (setq my/testing-counter (1+ my/testing-counter))
;; 	 (when (zerop (mod my/testing-counter 100))
;; 	   (message "Counter %d" my/testing-counter))
;; 	 (append-to-file (s-concat (org-get-heading) "\n") nil "/tmp/progress.txt")
;; 	 (when (org-get-scheduled-time (point))
;; 	   (when-not (string= "DONE" (org-get-todo-state))
;; 	     (message "Found one %s" (org-get-heading)))))
;;        nil 'file))))

;; (defun my/org-gcal-post-all-scheduled-in-subtree ()
;;   "Post all scheduled/deadline entries in the current subtree."
;;   (interactive)
;;   (save-restriction
;;     (org-narrow-to-subtree)
;;     (my/org-gcal-post-all-scheduled-in-buffer)))


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Load nxhtml-mode (with MuMaMo)
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (load "~/.emacs.d/custom/nxhtml/autostart.el")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Deletion moves to trash rather than permanently deleting
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq trash-directory "~/.Trash")

;; See `trash-directory' as it requires defining `system-move-file-to-trash'.
(defun system-move-file-to-trash (file)
  "Use \"trash\" to move FILE to the system trash."
  (cl-assert (executable-find "trash") nil "'trash' must be installed. Needs \"brew install trash\"")
  (call-process "trash" nil 0 nil "-F"  file))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Start an emacs server except on Windows,
;; where it would open a TCP socket. But don't
;; start one if one is already running
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'server)
(unless (or (eq system-type 'windows-nt)
            (if (fboundp 'server-running-p)
                (server-running-p)
              server-process))
  (server-start))

;; Subprocesses that want an editor should get this Emacs, not vi. Claude Code
;; checks $VISUAL then $EDITOR for `chat:externalEditor'; with both unset it
;; falls back to vi, which is how C-g used to drop into a vim-like buffer.
;; emacsclient blocks the caller until C-x # (`server-edit').
(setenv "EDITOR" "emacsclient")
(setenv "VISUAL" "emacsclient")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Do any initialization that's specific to this machine
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(load-file-if-exists "~/local-init.el")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Set up the load-path. Generally it is best to set all the load
;; paths here in case there are dependencies between libraries.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(setq custom-load-paths
      '("~/.emacs.d/custom/candera/"
        "~/.emacs.d/custom/"

        "~/.emacs.d/custom/flexwiki"))

(setq load-path (append custom-load-paths load-path))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Stuff we want to load right away
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (require 'font-lock)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Do stuff whenever emacs is idle
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar idle-save-buffer-list '())
(defvar idle-save-buffer-time 10)

(defvar idle-save-timer
  (run-with-idle-timer
   idle-save-buffer-time
   t
   (lambda ()
     (dolist (b idle-save-buffer-list)
       (if (buffer-live-p b)
           (when (and (buffer-file-name b)
                      (buffer-modified-p b))
             (save-excursion
               (save-window-excursion
                 (message "Saving %s because emacs is idle." (buffer-name b))
                 (switch-to-buffer b)
                 (save-buffer))))
         ;; Buffer has been killed toss it out of the list
         (setq idle-save-buffer-list (remove b idle-save-buffer-list)))))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Change the way emacs handles buffer
;; ;; names for files with the same name.
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (require 'uniquify)
;; (setq
;;  uniquify-buffer-name-style 'forward ;; 'post-forward
;;  uniquify-separator ":")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; This section sets various miscellaneous settings
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Show search counts
(setopt isearch-lazy-count t)

;; Don't make me type out 'yes' or 'no'
(setopt use-short-answers t)

;; Don't pop up dialog boxes
(setopt use-dialog-box nil)

;; Display line numbers
(global-display-line-numbers-mode t)
;; And make sure they line up properly
(setq display-line-numbers-width-start t)
(setq display-line-numbers-grow-only t)

;; Highlight current line
(global-hl-line-mode 1)

;; ;; Enable CUA-style undo, cut, copy, paste, and selection
;; ;;(cua-mode t)

;; ;; For the love of all that is holy, unify the emacs kill ring and the
;; ;; clipboard
;; (setq x-select-enable-clipboard t)

;; ;; And don't allow tabs to be inserted
;; (setq-default indent-tabs-mode nil)

;; ;; Enable ido-mode
;; (ido-mode 1)

;; ;; And add a space after the line number in text-only terminals
;; ;; (unless window-system (setq linum-format "%d "))

;; (defun scroll-other-window-up-one ()
;;   "Scrolls other window towards top of buffer by one line"
;;   (interactive)
;;   (scroll-other-window-down 1))

;; (defun scroll-other-window-down-one ()
;;   "Scrolls other window towards bottom of buffer by one line"
;;   (interactive)
;;   (scroll-other-window-down -1))

;; (defun scroll-window-up-one ()
;;   "Scrolls other window towards top of buffer by one line"
;;   (interactive)
;;   (scroll-down 1))

;; (defun scroll-window-down-one ()
;;   "Scrolls other window towards bottom of buffer by one line"
;;   (interactive)
;;   (scroll-down -1))

;;; I like this function because I run emacs maximized on a wide
;;; monitor, and it always looks weird to me to edit text way off to
;;; the left edge of the monitor. So I can use this to get something
;;; more visually balanced.
;;;
;;; This function needs a little work to ensure that the other windows
;;; contain interesting stuff, too, like maybe the windows that were
;;; already on the screen.
(defvar former-window-configuration nil
  "Stores previous window configurations, e.g. those that were in effect when center-window-horizontally was called.")

(defun center-window-horizontally (width)
  "Arrange windows three as side-by-side, with the center one
having width WIDTH.
With a numeric prefix arg, specifies width. Otherwise sets
width to 60% frame width, or 85, whichever is larger."
  (interactive "P")
  (push (current-window-configuration) former-window-configuration)
  (let ((width (or width (max 85 (/ (* (frame-parameter nil 'width) 2) 5)))))
    (let ((side-window-width (/ (* (- (frame-parameter nil 'width) width) 10) 19)))
      (delete-other-windows)
      (set-window-buffer (split-window-horizontally side-window-width)
                         (other-buffer nil nil))
      (other-window 1)
      (set-window-buffer (split-window-horizontally (- side-window-width))
                         (other-buffer nil nil)))))

(defun temporarily-display-one-window ()
  "Temporarily go to single-window configuration, saving the old
  configuration."
  (interactive)
  (push (current-window-configuration) former-window-configuration)
  (delete-other-windows))

(defun temporarily-display-two-windows (split-vertically?)
  "Temporarily go to two side-by-side windows, saving the old
  configuration. With a prefix argument, the windows are split
  vertically (i.e. one window above the other). By default they
  are split horizontally."
  (interactive "P")
  (push (current-window-configuration) former-window-configuration)
  (delete-other-windows)
  (if split-vertically?
      (split-window-vertically)
    (split-window-horizontally)))

(defun temporarily-display-three-windows (large-window-horizontal?)
  "Temporarily go to a three-window configuration, with one large
  window and two small ones, saving the old configuration. With a
  prefix argument, the largest window is fills the frame
  horizontally. Otherwise it fills the frame vertically."
  (interactive "P")
  (push (current-window-configuration) former-window-configuration)
  (delete-other-windows)
  (if large-window-horizontal?
      (split-window-vertically)
    (split-window-horizontally))
  (other-window 1)
  (if large-window-horizontal?
      (split-window-horizontally)
    (split-window-vertically)))

(defun temporarily-display-four-windows ()
  "Temporarily go to four equally-sized windows, saving the old
  configuration."
  (interactive)
  (push (current-window-configuration) former-window-configuration)
  (delete-other-windows)
  (split-window-vertically)
  (split-window-horizontally)
  (other-window 2)
  (split-window-horizontally))

(defun restore-former-window-configuration ()
  "Restore the window configuration that was in effect before
  `center-window-horizontally' was called."
  (interactive)
  (let ((former (pop former-window-configuration)))
    (if former
        (set-window-configuration former)
      (message "No previous window configuration"))))

(defun candera-next-window ()
  "Move to the next window."
  (interactive)
  (other-window 1))

(defun candera-previous-window ()
  "Move to the previous window."
  (interactive)
  (other-window -1))

(global-set-key (kbd "C-x 4 C-c") 'center-window-horizontally)
(global-set-key (kbd "C-x 4 C-r") 'restore-former-window-configuration)
(global-set-key (kbd "C-x 4 1") 'temporarily-display-one-window)
(global-set-key (kbd "C-x 4 2") 'temporarily-display-two-windows)
(global-set-key (kbd "C-x 4 3") 'temporarily-display-three-windows)
(global-set-key (kbd "C-x 4 4") 'temporarily-display-four-windows)
(global-set-key (kbd "C-x 5 n") 'candera/select-frame-by-name)
(global-set-key (kbd "M-N") 'candera-next-window)
(global-set-key (kbd "M-P") 'candera-previous-window)
(global-set-key (kbd "M-`") 'other-frame)
;; NOTE: don't bind `M-[' (or `M-]') -- in a terminal frame ESC [ is the CSI
;; prefix that begins every escape sequence the terminal sends. When `M-['
;; carries a binding, Emacs runs it the moment it sees ESC [ instead of reading
;; ahead to translate the whole sequence through `input-decode-map': shift-Tab
;; arrives as ESC [ Z, so it ran `previous-buffer' and then self-inserted the
;; `Z'. `M-]' does the same to OSC replies. The built-in `C-x <left>' and
;; `C-x <right>' already run these two commands. See the "iTerm ssh setup"
;; section below.
(global-set-key (kbd "s-[") 'previous-buffer)
(global-set-key (kbd "s-]") 'next-buffer)
(global-set-key (kbd "C-c d") 'sdcv-search)
(global-set-key (kbd "C-c D") 'define-word-at-point)
;; `font-lock-flush' only marks the buffer as needing refontification;
;; jit-lock then does the actual work lazily on redisplay, and only for
;; the visible region. That's why an org src block edited off-screen (or
;; one whose containing #+begin_src/#+end_src match spans past the edit)
;; stays stale until scrolled into view. `font-lock-ensure' forces it
;; synchronously instead. It isn't a command, though, and under jit-lock
;; it skips text already marked `fontified', so flush first.
(defun candera/refontify-buffer ()
  "Synchronously refontify the whole buffer."
  (interactive)
  (font-lock-flush)
  (font-lock-ensure))

(global-set-key (kbd "C-c f") 'candera/refontify-buffer)
(global-unset-key (kbd "s-q"))
(global-unset-key (kbd "s-w"))
(global-unset-key (kbd "s-k"))
(global-set-key (kbd "s-n") 'candera/select-frame-by-name)
(global-set-key (kbd "s-k") 'candera/select-frame-by-name)
(global-unset-key (kbd "s-N"))
(global-unset-key (kbd "s-X"))
(global-unset-key (kbd "s-e"))

;; Auto-complete customization. Might want to make this mode-specific
;; (global-set-key (kbd "M-/") 'auto-complete)
;; (require 'auto-complete)
;; (define-key ac-completing-map (kbd "C-n") 'ac-next)
;; (define-key ac-completing-map (kbd "C-p") 'ac-previous)

;; ;; Aliases for super-keys I confuse with the meta equivalent.
;; (global-set-key (kbd "s-N") 'other-window)
;; (global-set-key (kbd "s-y") 'yank-pop)
;; (global-set-key (kbd "s-b") 'backward-word)

;; Flips the left and right windows. Taken from
;; http://whattheemacsd.com//buffer-defuns.el-02.html
(defun rotate-windows ()
  "Rotate your windows"
  (interactive)
  (cond ((not (> (count-windows) 1))
         (message "You can't rotate a single window!"))
        (t
         (setq i 1)
         (setq numWindows (count-windows))
	 (while  (< i numWindows)
           (let* ((w1 (elt (window-list) i))
                  (w2 (elt (window-list) (+ (% i numWindows) 1)))

                  (b1 (window-buffer w1))
                  (b2 (window-buffer w2))

                  (s1 (window-start w1))
                  (s2 (window-start w2)))
             (set-window-buffer w1  b2)
             (set-window-buffer w2 b1)
             (set-window-start w1 s2)
             (set-window-start w2 s1)
             (setq i (1+ i)))))))


;; Cursor-style setting functions
(defun set-cursor-type (cursor)
  "Modify the cursor to the specified type"
  (interactive "sCursor type (bar, box, etc.): ")
  (modify-frame-parameters
   (selected-frame)
   (list (cons 'cursor-type (intern cursor)))))

(defun set-bar-cursor ()
  "Change the cursor to a bar rather than the (default) box"
  (interactive)
  (set-cursor-type "bar"))

(defun set-box-cursor ()
  "Change the cursor to a box (the default style)"
  (interactive)
  (set-cursor-type "box"))

(defun json-unescape-region ()
  "Replaces JSON escaped characters like newlines and quotes with their literal equivalents in the region."
  (interactive)
  (save-excursion 
    (replace-string-in-region "\\n" "\n" (region-beginning) (region-end))
    (replace-string-in-region "\\\"" "\"" (region-beginning) (region-end))))

(defun set-random-background-color ()
  "Set a random darkish background color for the current frame"
  (interactive)
  (set-background-color (format "#%02x%02x%02x" (random 60) (random 60) (random 60))))


(defun my/do-something (&optional user-str)
  "Do something. With a prefix arg (C-u), prompt for USER-STR; without, don't."
  (interactive
   ;; Only prompt if a prefix argument was supplied.
   (if current-prefix-arg
       (list (read-string "String: "))
     (list nil)))
  ;; Example behavior: just report what we got (or that we didn't prompt).
  (if user-str
      (message "You entered: %s" user-str)
    (message "No prompt; running with defaults.")))


(defvar candera/frame-mru-list nil
  "Live frames, most recently selected first.
Updated by `candera/frame-mru--record' on every window/frame selection
change; consumed by `candera/select-frame-by-name' so the frame you
were on right before this one is offered as the default choice.")

(defun candera/frame-selectable-p (frame)
  "Return non-nil if FRAME is a real, user-switchable top-level frame.
Excludes dead frames, child frames (any frame with a `parent-frame'),
and frames marked `no-other-frame' -- the standard convention a
package uses to hide an auxiliary frame it manages internally from
frame-switching commands. Corfu's terminal backend, for instance,
keeps one such frame alive and reparents it to whichever real frame
last showed a completion popup, so without this filter it shows up in
`candera/select-frame-by-name' under its own fixed name (e.g.
\"EmacsCorfuGUI\"), and selecting it just raises whatever frame it's
currently parented to."
  (and (frame-live-p frame)
       (not (frame-parameter frame 'parent-frame))
       (not (frame-parameter frame 'no-other-frame))))

(defun candera/frame-mru--record (&optional _window)
  "Move the newly selected frame to the front of `candera/frame-mru-list'.
Also drops any frame that's no longer selectable per
`candera/frame-selectable-p' (dead, or a hidden/child frame), so the
list can't grow without bound over a long-running session and never
accumulates auxiliary frames a package manages internally."
  (let ((frame (selected-frame)))
    (setq candera/frame-mru-list
          (append (and (candera/frame-selectable-p frame) (list frame))
                  (seq-filter (lambda (f) (and (candera/frame-selectable-p f) (not (eq f frame))))
                              candera/frame-mru-list)))))

(add-hook 'window-selection-change-functions #'candera/frame-mru--record)

(defun candera/select-frame-by-name ()
  "Like `select-frame-by-name', but ordered most-recently-used first
and without the current frame in the list -- switching to the frame
you're already in is a no-op, and the frame you were on right before
this one is usually the one you actually want, so it's the default
\(just hit RET)."
  (interactive)
  (let* ((current (selected-frame))
         (ordered (delete-dups (append candera/frame-mru-list (frame-list))))
         (others (seq-filter (lambda (f) (and (candera/frame-selectable-p f) (not (eq f current))))
                              ordered))
         (alist (mapcar (lambda (f) (cons (frame-parameter f 'name) f)) others)))
    (unless alist
      (user-error "No other frame to select"))
    (let* ((default (car (car alist)))
           (input (completing-read (format-prompt "Select Frame" default)
                                    alist nil t nil 'frame-name-history)))
      (select-frame-set-input-focus
       (cdr (assoc (if (= (length input) 0) default input) alist))))))

(defun candera-new-frame (&optional frame-name)
  "Makes a new frame, sets a random background color, and configures it the
way Craig likes it. If called with a prefix argument, does not prompts
for a frame name."
  (interactive
   (if (not current-prefix-arg)
       (list (read-string "Frame name: "))
     (list nil)))
  (when (and frame-name
	     (cl-some (lambda (n) (string= n frame-name))
		      (cl-map 'list 'car (make-frame-names-alist))))
    (error "Frame with name %s already exists" frame-name))
  (let ((frame (make-frame)))
    (set-random-background-color)
    (set-bar-cursor)
    (set-frame-parameter frame 'fullscreen 'maximized)
    (when frame-name
      (set-frame-name frame-name))))

(global-set-key (kbd "C-x 5 C") 'candera-new-frame)
(global-set-key (kbd "s-N") 'candera-new-frame)
;; Because this is the key in Chromium, and I can't stop typing it
(global-set-key (kbd "s-A") 'candera/select-frame-by-name)

(defun google-word-at-point ()
  "Opens a browser for the word at point on google.co"
  (interactive)
  (browse-url (format "https://www.google.com/search?q=%s" (word-at-point))))

(set-bar-cursor)

;; A single space ends a sentence
(setq sentence-end-double-space nil)

;; ;; Use forward slashes between directory elements
;; ;; TODO: This symbol has been deprecated. Change if there's a problem
;; (setq directory-sep-char ?\/)

;; ;; Don't blink the cursor
;; (setq blink-cursor nil)

;; ;; Move the mouse pointer out of the way when the cursor is near it
;; (mouse-avoidance-mode 'cat-and-mouse)

;; Turn off the menu bar and the tool bar, since I never use them.
;; Except under OS X, where they don't take up space
(unless (eq system-type 'darwin) (menu-bar-mode -1))

;; On some machines, tool-bar-mode is not bound, and it causes
;; initialization to bomb.
(if (fboundp 'tool-bar-mode)
    (tool-bar-mode -1))

;; ;; Set up some keybindings that I like
;; (global-set-key (quote [C-M-down]) 'scroll-other-window-down-one)
;; (global-set-key (quote [C-M-up])   'scroll-other-window-up-one)
;; (global-set-key (quote [C-up]) 'scroll-window-up-one)
;; (global-set-key (quote [C-down]) 'scroll-window-down-one)
(global-set-key (kbd "C-x C-b") 'ibuffer)

;; (global-set-key (quote [C-tab]) 'other-window)

;; (global-set-key [f12] 'eshell)
;; ;;(global-set-key [f11] (lambda () (interactive) (switch-to-buffer "*nrepl*")))
;; (global-set-key [f4] 'call-last-kbd-macro)
;; (global-set-key [f8] 'next-error)
;; (column-number-mode ())

;; (setq default-major-mode 'text-mode)
;; (setq display-time-day-and-date 'true)
;; ;; display-time has the wonderful effect of causing my emacs to
;; ;; totally hang for the first five seconds of every minute on windows.
;; ;;(display-time)

;; text-mode-hook runs even in modes derived from text-mode, like
;; javascript-mode, where having flyspell turned on is not exactly
;; handy. Turn it off in modes where we don't want it.
(defun turn-on-flyspell ()
  "Turns on flyspell-mode"
  (interactive)
  (flyspell-mode 1))

(defun turn-off-flyspell ()
  "Turns off flyspell-mode"
  (interactive)
  (flyspell-mode 0))

(add-hook 'emacs-lisp-mode-hook 'turn-off-flyspell)
(add-hook 'ruby-mode-hook 'turn-off-flyspell)

(defun inside-comment-q ()
  "Returns non-nil if inside comment, else nil.
Result depends on syntax table's comment character."
  (interactive)
  (let ((result (nth 4 (syntax-ppss))))
    (message "%s" result)
    result))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Calendar customization
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;;; 38.8526° N, 77.3044° W
;; (setq calendar-latitude 38.9)
;; (setq calendar-longitude -77.3)
;; (setq calendar-location-name "Fairfax, VA")

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Whitespace cleanup and display
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Friends don't let friends save source code with tabs in it
(defun detabify-buffer ()
  "Calls untabify on the current buffer"
  (interactive)
  (untabify (point-min) (point-max)))

(defvar detabify-modes '(javascript-mode emacs-lisp-mode ruby-mode clojure-mode java-mode)
  "A list of the modes that will have tabs converted to spaces before saving.")

(defun mode-aware-detabify ()
  "Calls untabify on the current buffer if the major mode is one of 'detabify-modes'"
  (interactive)
  (when (member major-mode detabify-modes)
    (detabify-buffer)))

(defvar delete-trailing-whitespace-modes detabify-modes
  "A list of the modes that will have trailing whitespace before saving.")

(defun mode-aware-trailing-whitespace-cleanup ()
  "Calls delete-trailing-whitespace-modes on the current buffer
if the major mode is one of 'delete-trailing-whitespace-modes'"
  (interactive)
  (when (member major-mode delete-trailing-whitespace-modes)
    (delete-trailing-whitespace)))

;; Removing these in favor of doing it manually
; (add-hook 'before-save-hook 'mode-aware-detabify)
; (add-hook 'before-save-hook 'mode-aware-trailing-whitespace-cleanup)

(defun clean-up-whitespace ()
  "Calls untabify and delete-trailing-whitespace on the current buffer."
  (interactive)
  (detabify-buffer)
  (delete-trailing-whitespace))

(global-set-key (kbd "C-x t") 'clean-up-whitespace)

;; (defface extra-whitespace-face
;;    '((t (:background "pale green")))
;;    "Used for tabs and such.")

;; (defvar extra-whitespace-keywords
;;   '(("\t" . 'extra-whitespace-face)))

;; (defun setup-highlight-whitespace ()
;;   (font-lock-add-keywords nil extra-whitespace-keywords)
;;   (setq show-trailing-whitespace t))

;; (defun stop-highlighting-whitespace ()
;;   (interactive)
;;   (font-lock-remove-keywords nil extra-whitespace-keywords)
;;   (setq show-trailing-whitespace nil))

;; (add-hook 'emacs-lisp-mode-hook 'setup-highlight-whitespace)
;; (add-hook 'text-mode-hook 'setup-highlight-whitespace)
;; (add-hook 'lisp-mode-hook 'setup-highlight-whitespace)
;; (add-hook 'ruby-mode 'setup-highlight-whitespace)


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set M-. to do something useful
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; ctags command: ctags -R -e . --language-force=Clojure

;; (global-set-key (kbd "M-.") 'projectile-find-tag)
;; ;; (global-set-key (kbd "M-.") 'xref-find-definitions)
;; ;;(global-set-key (kbd "M-.") 'imenu)
;; ;; (global-set-key (kbd "M-,") 'dumb-jump-back)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set M-' to do completion
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (global-set-key (kbd "M-'") 'completion-at-point)

;; ;; (add-hook 'slime-mode-hook
;; ;;           (lambda ()
;; ;;             (define-key slime-mode-map (kbd "M-'") 'slime-complete-symbol)
;; ;;             (define-key slime-mode-map (kbd "C-c M-q") nil)))

;; ;; (add-hook 'slime-repl-mode-hook
;; ;;           (lambda ()
;; ;;             (define-key slime-repl-mode-map (kbd "M-'") 'slime-complete-symbol)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set up emacs-lisp-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun turn-on-paredit-mode ()
  (interactive)
  (paredit-mode 1))

(unless (string= "raspberrypi" system-name)
  (add-hook 'emacs-lisp-mode-hook 'turn-on-eldoc-mode)
  (add-hook 'emacs-lisp-mode-hook 'turn-on-paredit-mode))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; Work around a bug in Ubuntu 10.10
;; (setq flyspell-issue-welcome-flag nil)

;; ;; Turn on font-lock by default in all modes
;; (global-font-lock-mode t)

;; ;; Highlight region between point and mark
;; (transient-mark-mode t)

;; (defun insert-new-line-above ()
;;   "Insert a new, blank line above the point"
;;   (interactive)
;;   (progn
;;     (move-to-column 0)
;;     (newline)
;;     (previous-line 1)
;;     (indent-according-to-mode)))

;; (global-set-key [\C-return] 'insert-new-line-above)

;; (defun set-big-font ()
;;   "sets the font to something readable from more than 3 inches away"
;;   (interactive)
;;   (modify-frame-parameters
;;    nil
;;    '( (font . "-outline-Courier-bold-r-normal-normal-19-142-96-96-c-110-iso10646-1"))))

;; (defun set-small-font ()
;;   "sets the font to something readable from more than 3 inches away"
;;   (interactive)
;;   (modify-frame-parameters
;;    nil
;;    '( (font . "-outline-Courier-bold-r-normal-normal-12-142-96-96-c-110-iso10646-1"))))

(defun set-default-font-size (height)
  "Sets the default font size to `height`."
  (interactive "nFont size: ")
  (set-face-attribute 'default nil :height height))

;; (defun set-default-frame-properties ()
;;   "Sets the frame properties back to the defaults"
;;   (interactive)
;;   (modify-frame-parameters
;;    nil
;;    default-frame-alist))

;; (defun insert-current-time ()
;;   "Inserts the current time at point"
;;   (interactive)
;;   (insert (format-time-string "%Y/%m/%d %H:%M:%S")))

;; (global-set-key "\C-c\C-t" 'insert-current-time)

;; ;; Turn on parathesis highlighting in .el files
;; ;(add-hook 'emacs-lisp-mode-hook
;; ;         (lambda () (highlight-parentheses-mode 1)))


;; ;; Tell emacs to wrap lines in vertically split windows
;; ;; Much as I would like to leave this set to nil, it seems to cause all sorts of problems.
;; ;;(setq truncate-partial-width-windows nil)
;; (setq truncate-lines t)

;; ;; Except in inferior-lisp, where it screws things up
;; ;; (add-hook 'inferior-lisp-mode-hook
;; ;;           (lambda ()
;; ;;              (setq truncate-lines t)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set up ido
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; ;; Make ido-mode list things vertically
;; ;; (setq ido-decorations
;; ;;       (quote
;; ;;        ("\n-> "           ; Opening bracket around prospect list
;; ;;         ""                ; Closing bracket around prospect list
;; ;;         "\n   "           ; separator between prospects
;; ;;         "\n   ..."        ; appears at end of truncated list of prospects
;; ;;         "["               ; opening bracket around common match string
;; ;;         "]"               ; closing bracket around common match string
;; ;;         " [No match]"     ; displayed when there is no match
;; ;;         " [Matched]"      ; displayed if there is a single match
;; ;;         " [Not readable]" ; current diretory is not readable
;; ;;         " [Too big]"      ; directory too big
;; ;;         " [Confirm]")))   ; confirm creation of new file or buffer

;; ;; ;; And let us use standard navagation keys that make sense vertically
;; ;; (add-hook 'ido-setup-hook
;; ;;           (lambda ()
;; ;;             (define-key ido-completion-map [down] 'ido-next-match)
;; ;;             (define-key ido-completion-map [up] 'ido-prev-match)
;; ;;             (define-key ido-completion-map (kbd "C-n") 'ido-next-match)
;; ;;             (define-key ido-completion-map (kbd "C-p") 'ido-prev-match)))

;; ;; ;; Make ido stop prompting me about whether I want to create a new buffer
;; ;; (setq ido-create-new-buffer 'always)

;; (use-package ido-vertical-mode
;;   :ensure t)

;; (require 'ido-vertical-mode)
;; (ido-mode 1)
;; (ido-vertical-mode 1)
;; (setq ido-vertical-define-keys 'C-n-C-p-up-down-left-right)


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set up dired-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun dired-insert-this-directory-recursively (include-hidden)
  "Recursively insert the subdirectories of the current dired directory."
  (interactive "P")
  (dired-insert-subdir dired-directory (if (null include-hidden)
                                           "-lR"
                                         "-alR")))

(defun dired-recursive-copy-marked-files-async (target-dir)
  "Recursively moves marked files."
  (interactive "DTarget directory: ")
  (dired-do-shell-command (format "gcp ? --parents '%s'" target-dir)))

;; (defun mrc-dired-do-command (command)
;;   "Run COMMAND on marked files. Any files not already open will be opened.
;; After this command has been run, any buffers it's modified will remain
;; open and unsaved."
;;   (interactive "CRun on marked files M-x ")
;;   (save-window-excursion
;;     (mapc (lambda (filename)
;;             ;; (find-file filename)
;;             (call-interactively command))
;;           (dired-get-marked-files))))

;; (defun emms-dired-play-file ()
;;   "Plays the file at point using emms."
;;   (interactive)
;;   (emms-play-file (dired-get-filename)))

(defun candera/image-data-extension (data)
  "Return the file extension matching the image format of DATA, or nil.
Goes by the magic bytes rather than by which pasteboard type the data
was fetched under, since the two don't always agree: a JPEG can arrive
labelled as `image/png', and then a `.png' name would be a lie that
image viewers and Org's previews trip over."
  (cond ((string-prefix-p "\x89PNG\r\n\x1a\n" data) "png")
        ((string-prefix-p "\xff\xd8\xff" data) "jpg")
        ((string-prefix-p "GIF8" data) "gif")
        ((or (string-prefix-p "II*\0" data) (string-prefix-p "MM\0*" data)) "tiff")
        ((and (> (length data) 12)
              (string= (substring data 0 4) "RIFF")
              (string= (substring data 8 12) "WEBP"))
         "webp")
        ((and (> (length data) 12)
              (string= (substring data 4 8) "ftyp")
              (member (substring data 8 12) '("heic" "heix" "mif1" "msf1")))
         "heic")))

(defun candera/clipboard-image ()
  "Return (DATA . EXTENSION) for an image on the clipboard, or nil.
EXTENSION comes from the bytes themselves (`candera/image-data-extension'),
falling back to the pasteboard type only for a format that isn't sniffed.

PNG first: it is what macOS screenshots and most applications put on
the pasteboard, and it needs no re-encoding on the way out.

`gui-get-selection' hands back a unibyte string of the raw bytes, so
DATA can be written straight to a file. Two things it does NOT do are
worth knowing: it answers with a zero-length string rather than nil for
an image type the pasteboard isn't carrying, and with plain text on the
clipboard an `image/png' request has also been seen to come back as a
short *multibyte* string of that text. Neither is an image, and both
would otherwise be written out as one, which is why the test here is
`unibyte and non-empty' rather than just non-nil."
  (seq-some (lambda (entry)
              (let ((data (ignore-errors
                            (gui-get-selection 'CLIPBOARD (car entry)))))
                (and (stringp data)
                     (not (string-empty-p data))
                     (not (multibyte-string-p data))
                     (cons data (or (candera/image-data-extension data)
                                    (cdr entry))))))
            '((image/png  . "png")
              (image/jpeg . "jpg")
              (image/tiff . "tiff")
              (image/gif  . "gif"))))

(defun candera/clipboard-image-file-name (image &optional dir)
  "Read a file name for IMAGE, defaulting to a timestamped name in DIR.
DIR defaults to `default-directory'. IMAGE is the (DATA . EXTENSION) pair
from `candera/clipboard-image'; only the extension is used here, to build
a default that the prompt accepts with a bare RET."
  (let* ((dir (or dir default-directory))
         (default (format-time-string (concat "%Y%m%d-%H%M%S." (cdr image)))))
    (read-file-name "Save clipboard image as: "
                    dir (expand-file-name default dir) nil default)))

(defun candera/write-clipboard-image (filename image)
  "Write IMAGE to FILENAME, asking first if that file already exists.
Returns the expanded file name. IMAGE is the (DATA . EXTENSION) pair from
`candera/clipboard-image'."
  (let* ((file (expand-file-name filename))
         (ext (cdr image))
         (given (downcase (or (file-name-extension file) ""))))
    ;; Make the name tell the truth about the bytes: a name typed (or
    ;; defaulted) as `.png' over JPEG data gets `.jpg' instead. `.jpeg'
    ;; and `.tif' are accepted as they stand.
    (unless (or (string= given ext)
                (and (string= ext "jpg") (string= given "jpeg"))
                (and (string= ext "tiff") (string= given "tif")))
      (setq file (concat (file-name-sans-extension file) "." ext))
      (message "Saving as %s: the clipboard image is %s data"
               (file-name-nondirectory file) (upcase ext)))
    (when (and (file-exists-p file)
               (not (y-or-n-p (format "%s exists.  Overwrite? "
                                      (abbreviate-file-name file)))))
      (user-error "Aborted"))
    ;; Typing a path into a directory that isn't there yet is an easy
    ;; thing to do at the prompt -- `images/foo.png' next to a document,
    ;; say -- and `with-temp-file' answers that with a bare "Opening
    ;; output file: No such file or directory". Ask, the way saving a new
    ;; file in Emacs does.
    (let ((dir (file-name-directory file)))
      (unless (file-directory-p dir)
        (unless (y-or-n-p (format "Directory %s does not exist.  Create it? "
                                  (abbreviate-file-name dir)))
          (user-error "Aborted"))
        (make-directory dir t)))
    ;; `coding-system-for-write' plus a unibyte temp buffer: DATA is raw
    ;; bytes, and any coding conversion here silently corrupts the image.
    (let ((coding-system-for-write 'binary))
      (with-temp-file file
        (set-buffer-multibyte nil)
        (insert (car image))))
    file))

(defun candera/dired-paste-image (filename &optional image)
  "Save the clipboard image into the current directory as FILENAME.
Interactively, offers a timestamped name in whatever directory Dired is
showing (the one at point when inside an inserted subdir), falling back
to `default-directory' outside Dired.

Refreshes the Dired listing, leaves point on the new file, and puts an
Org link to it on the kill ring, so a plain `yank' drops it into a
document right afterwards. IMAGE is the (DATA . EXTENSION) pair from
`candera/clipboard-image'; the interactive spec reads it once and
passes it along so the clipboard isn't fetched twice, which matters
when it holds a few megabytes of screenshot.

In an Org buffer use `candera/org-paste-image', on `C-y', which asks the
same question and inserts the link instead of leaving it on the kill
ring."
  (interactive
   (let ((image (or (candera/clipboard-image)
                    (user-error "No image on the clipboard"))))
     (list (candera/clipboard-image-file-name
            image
            (if (derived-mode-p 'dired-mode)
                (dired-current-directory)
              default-directory))
           image)))
  (let* ((image (or image
                    (candera/clipboard-image)
                    (user-error "No image on the clipboard")))
         (file (candera/write-clipboard-image filename image))
         (link (format "[[file:%s]]" (abbreviate-file-name file))))
    (when (derived-mode-p 'dired-mode)
      (revert-buffer)
      (ignore-errors (dired-goto-file file)))
    (kill-new link)
    (message "Wrote %s (%s); %s on the kill ring"
             (abbreviate-file-name file)
             (file-size-human-readable
              (file-attribute-size (file-attributes file)))
             link)))

(defun candera/read-image-caption ()
  "Prompt for an image caption, returning nil if left blank."
  (let ((caption (string-trim (read-string "Caption (RET for none): "))))
    (unless (string-empty-p caption) caption)))

(defun candera/org-paste-image (filename &optional image caption)
  "Save the clipboard image as FILENAME and insert an Org link to it.
Interactively, asks exactly what `candera/dired-paste-image' asks: a
timestamped default in the directory holding the current file, which a
bare RET accepts and completion can be used to change. It then asks for
a caption; a blank one inserts only the link, otherwise a \"#+caption:\"
line is put on the line above it (CAPTION is that string, or nil).
If point isn't at the start of a line, a newline is inserted first so
the keyword line stands alone.

An image saved under the document's own directory gets an explicitly
relative link, like file:./foo.png, and so keeps working if the directory
is moved. Anywhere else, the link is built by
`org-link-make-string-for-buffer' and follows `org-link-file-path-type'.

The link is inserted but not rendered: `org-startup-with-link-previews'
is off here, and `C-c C-x C-v' (`org-link-preview') previews images when
they're wanted.

This deliberately avoids `yank-media'. Org's handler saves as
`org-yank-image-save-method' says, and that defaults to `attach', which
files the image in the heading's attachment directory and stamps an ID
property onto the heading as a side effect; its prompt,
`org-yank-image-read-filename', also asks for a bare basename with no
default. IMAGE is the (DATA . EXTENSION) pair from
`candera/clipboard-image', passed along so a multi-megabyte screenshot
isn't pulled off the pasteboard twice."
  (interactive
   (let ((image (or (candera/clipboard-image)
                    (user-error "No image on the clipboard"))))
     (list (candera/clipboard-image-file-name image) image
           (candera/read-image-caption))))
  (let* ((image (or image
                    (candera/clipboard-image)
                    (user-error "No image on the clipboard")))
         (file (candera/write-clipboard-image filename image)))
    (when caption
      (unless (bolp) (insert "\n"))
      (insert "#+caption: " caption "\n"))
    (insert (if (file-in-directory-p file default-directory)
                ;; `org-link-make-string-for-buffer' would strip a
                ;; leading "./", so build this one by hand.
                (org-link-make-string
                 (concat "file:./" (file-relative-name file default-directory)))
              (org-link-make-string-for-buffer (concat "file:" file))))
    (message "Wrote %s (%s)"
             (abbreviate-file-name file)
             (file-size-human-readable
              (file-attribute-size (file-attributes file))))))

(defun candera/org-yank (&optional arg)
  "Paste, saving and linking the clipboard image if there is one.
With an image on the clipboard this runs `candera/org-paste-image';
otherwise ARG goes straight to `org-yank', so ordinary yanks and Org's
special handling of yanked subtrees are untouched.

This is cheap enough to sit on `C-y': the four `gui-get-selection' probes
`candera/clipboard-image' makes came back in under a millisecond apiece
whether the clipboard held text, a PNG, or nothing. It also doesn't
hijack `C-y' for long, because `select-enable-clipboard' is on -- any
kill inside Emacs replaces the image on the pasteboard, so the image
branch is taken only while copying one really was the most recent thing
that happened. `C-g' at the prompt backs out either way.

With a prefix ARG (`C-u C-y') the image check is skipped and the clipboard
text -- e.g. the path of an image file copied as a path -- is yanked as
text, by `org-yank' with ARG."
  (interactive "P")
  (let ((image (and (not arg) (candera/clipboard-image))))
    (if image
        (candera/org-paste-image (candera/clipboard-image-file-name image) image
                                 (candera/read-image-caption))
      (org-yank arg))))

(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-y") 'candera/org-yank))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Ultra HDR JPEG crash workaround
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Phone photos (Pixel, and iPhones set to HDR) are "Ultra HDR" JPEGs: an
;; ordinary JPEG plus an embedded gain map (XMP `hdrgm' metadata and an
;; MPF trailer holding a second image). On macOS 26 (seen on 26.6.2 with
;; Emacs 31.1), drawing a *partial* slice of such an image -- which is
;; what happens whenever the window is pixel-scrolled into it, by
;; ultra-scroll, pixel-scroll-precision-mode, or Emacs's own vscroll on a
;; line taller than the window -- goes through AppKit's HDR tone-mapping
;; path and faults in CoreGraphics (EXC_BAD_ACCESS in
;; CGDataProviderFromImageProvider_BlockIsNotBigEnough, under
;; -[NSImage drawInRect:fromRect:...] from ns_dumpglyphs_image). Emacs
;; dies with SIGABRT. It reproduces in `emacs -Q' with one `insert-image'
;; plus `set-window-vscroll', about four runs in five. The same pixels
;; with the gain map stripped never crash.
;;
;; Emacs on macOS always decodes JPEG through ImageIO (image.c prefers
;; the native image type), so there is no Lisp switch to use libjpeg
;; instead. The fix here is to hand org a gain-map-free copy: when an
;; inline-image file is a JPEG with gain-map metadata, convert it once with
;; ImageMagick (`FILE[0]' keeps only the primary image; `-auto-orient'
;; bakes in the EXIF rotation so nothing is lost) into a cache keyed on
;; path, size and mtime, and preview that instead. Conversion takes about
;; 0.2s per 12-megapixel photo on first view. Diagnosed 2026-10-23.

(defvar candera/sdr-jpeg-cache-directory
  (locate-user-emacs-file "sdr-jpeg-cache/")
  "Where `candera/sdr-jpeg-copy' keeps gain-map-free copies of JPEGs.")

(defun candera/jpeg-has-gain-map-p (file)
  "Non-nil if FILE is a JPEG carrying an Ultra HDR gain map.
Looks in the first 512KB, where the metadata segments live, for either
the `hdrgm' XMP namespace (Pixel and other Android files) or the ISO
21496-1 URN (newer encoders, including libultrahdr and iPhones). Files
can carry one or both."
  (and (string-match-p "\\.jpe?g\\'" file)
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (insert-file-contents-literally file nil 0 (* 512 1024))
         (goto-char (point-min))
         (re-search-forward "hdrgm\\|iso:ts:21496" nil t))))

(defun candera/sdr-jpeg-copy (file)
  "Return a gain-map-free, auto-oriented copy of FILE, converting if needed.
The copy lives in `candera/sdr-jpeg-cache-directory' under a name derived
from FILE's path, size and modification time, so an edited photo gets a
fresh copy and an unchanged one is converted only once. Returns FILE
itself if the conversion fails, so the worst case is the old crash, not
a missing image."
  (let* ((file (expand-file-name file))
         (attrs (file-attributes file))
         (key (secure-hash 'sha1
                           (format "%s|%s|%s" file
                                   (file-attribute-size attrs)
                                   (float-time
                                    (file-attribute-modification-time attrs)))))
         (out (expand-file-name (concat key ".jpg")
                                candera/sdr-jpeg-cache-directory)))
    (unless (file-exists-p out)
      (make-directory candera/sdr-jpeg-cache-directory t)
      (unless (eq 0 (call-process "magick" nil nil nil
                                  (concat file "[0]") "-auto-orient"
                                  "-quality" "92" out))
        (message "candera/sdr-jpeg-copy: magick failed on %s" file)))
    (if (file-exists-p out) out file)))

(defun candera/org-inline-image-sdr (args)
  "`:filter-args' advice for `org--create-inline-image'.
Swaps a gain-map JPEG for its cached SDR copy; see `candera/sdr-jpeg-copy'."
  (let ((file (car args)))
    (if (and (stringp file)
             (file-readable-p file)
             (candera/jpeg-has-gain-map-p file))
        (cons (candera/sdr-jpeg-copy file) (cdr args))
      args)))

(when (and (eq window-system 'ns) (executable-find "magick"))
  (advice-add 'org--create-inline-image :filter-args
              #'candera/org-inline-image-sdr))

(add-hook 'dired-mode-hook
          (lambda ()
            (define-key dired-mode-map (kbd "I") 'dired-insert-this-directory-recursively)
	    (define-key dired-mode-map (kbd "C-c C-c") 'wdired-change-to-wdired-mode)
	    (define-key dired-mode-map (kbd "C-c C-y") 'candera/dired-paste-image)
            ;; (define-key dired-mode-map (kbd "M-p") 'emms-dired-play-file)
	    ))

(setq dired-dwim-target t)

(define-key dired-mode-map (kbd "O") 'dired-display-file)

;; dired-preview: show the file under point (images, text, PDFs...) in a side
;; window that follows point, so you can arrow through a directory marking
;; files as you go. Toggled per-buffer rather than enabled globally, so it
;; doesn't try to preview everything (e.g. over TRAMP) in every Dired buffer.
(use-package dired-preview
  :ensure t
  :bind (:map dired-mode-map
         ("C-c C-p" . dired-preview-mode))
  :config
  (setq dired-preview-delay 0.1
        dired-preview-max-size (* 50 1024 1024)))

;; macOS ships BSD grep, which lacks the --null flag xref's default grep
;; command template requires. Use ripgrep instead (dired-do-find-regexp,
;; project-find-regexp, etc. all go through this).
(setq xref-search-program 'ripgrep)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; javascript-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(add-hook 'javascript-mode-hook 'turn-off-flyspell)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Associate ruby mode with ruby files
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (add-to-list 'auto-mode-alist '("Rakefile$\\|Gemfile$\\|\\.rake$\\|Capfile$\\|\\.watchr$\\|Guardfile$\\|\\.ru$\\|\\.gemspec$" . ruby-mode))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Associate yaml-mode with yml files
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package yaml-mode
  :ensure t
  :mode "\\.yml$")


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set M-. to be imenu where SLIME isn't available
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (add-hook 'ruby-mode-hook (lambda () (define-key ruby-mode-map (kbd "M-.") 'imenu)))
;; ;; (define-key emacs-lisp-mode-map (kbd "M-.") 'imenu)
;; ;; (add-hook 'javascript-mode-hook (lambda () (define-key js-mode-map (kbd "M-.") 'imenu)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; This section sets up simple refactoring support
;; ;; (only symbol renaming at this point)
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;(require 'refactor)


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set up lisp-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (add-to-list 'auto-mode-alist '("\\.lisp$" . lisp-mode))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;;
;; ;;; Support paredit for better paren
;; ;;; editing in Lisp mode
;; ;;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package paredit
  :ensure t
  :hook (emacs-lisp-mode-hook . (lambda () (paredit-mode +1)))
  :hook (lisp-mode-hook . (lambda () (paredit-mode +1)))
  :hook (emacs-lisp-mode-hook . (lambda () (paredit-mode +1)))
  :hook (clojure-mode-hook . (lambda () (paredit-mode +1)))
  :hook (javascript-mode-hook . (lambda () (paredit-mode +1)))
  :config
  (show-paren-mode t))

(define-key paredit-mode-map (kbd "M-)")
  'paredit-close-parenthesis-and-newline)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;;
;; ;;; Support for SLIME
;; ;;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (add-to-list 'load-path "~/.emacs.d/custom/slime-2010-05-19/")  ; your SLIME directory
;; ;; (add-to-list 'load-path "~/.emacs.d/custom/slime-2010-05-19/contrib")  ; your SLIME contrib directory


;; ;; ;;(add-to-list 'load-path "~/emacs/slime-2008-11-03/")  ; your SLIME directory
;; ;; ;;(add-to-list 'load-path "~/emacs/slime-2008-11-03/contrib")  ; your SLIME contrib directory
;; ;; ;; (setq
;; ;; ;;   ; inferior-lisp-program "C:/bin/clisp-2.45/clisp -K full"  ; your Lisp system
;; ;; ;;   ;inferior-lisp-program "C:/bin/sbcl-1.0.14.22/sbcl --core C:/bin/sbcl-1.0.14.22/sbcl.core"  ; your Lisp system
;; ;; ;;   slime-complete-symbol-function 'slime-fuzzy-complete-symbol  ; fuzzy symbol completion (requires slime-fuzzy from contrib)
;; ;; ;;   ;slime-complete-symbol-function 'slime-complete-symbol  ; standard symbol completion
;; ;; ;;   lisp-indent-function 'common-lisp-indent-function            ; How would you like to indent?
;; ;; ;;  )

;; ;; (require 'slime-autoloads)
;; ;; (slime-setup '(slime-repl slime-editing-commands slime-fuzzy slime-presentations slime-scratch))
;; ;; ;(slime-setup '(slime-fancy))

;; ;; ;(setq slime-complete-symbol-function 'slime-fuzzy-complete-symbol)  ; fuzzy symbol completion (requires slime-fuzzy from contrib)

;; ;; (if (functionp 'slime-local-setup)
;; ;;     (slime-local-setup))

;; ;; ;; Turn off the annoying SLIME version mismatch message

;; ;; (eval-after-load 'slime '(setq slime-protocol-version 'ignore))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Autocomplete for SLIME
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (require 'ac-slime)
;; ;; (add-hook 'slime-mode-hook 'set-up-slime-ac)
;; ;; (add-hook 'slime-repl-mode-hook 'set-up-slime-ac)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Allow input to be sent to somewhere other than inferior-lisp
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (defun shell-send-input (input &optional buf)
;;   "Send INPUT into the *shell* buffer (or `buf` if specified) and leave it visible."
;;   (save-selected-window
;;     (switch-to-buffer-other-window (or buf "*shell*"))
;;     (goto-char (point-max))
;;     (insert input)
;;     (comint-send-input)))

;; (defun defun-at-point ()
;;   "Return the text of the defun at point."
;;   (apply #'buffer-substring-no-properties
;;          (region-for-defun-at-point)))

;; (defun region-for-defun-at-point ()
;;   "Return the start and end position of defun at point."
;;   (save-excursion
;;     (save-match-data
;;       (end-of-defun)
;;       (let ((end (point)))
;;         (beginning-of-defun)
;;         (list (point) end)))))

;; (defun expression-preceding-point ()
;;   "Return the expression preceding point as a string."
;;   (buffer-substring-no-properties
;;    (save-excursion (backward-sexp) (point))
;;    (point)))

;; (defun shell-eval-last-expression ()
;;   "Send the expression preceding point to the *shell* buffer."
;;   (interactive)
;;   (shell-send-input (expression-preceding-point)))

;; (defun shell-eval-defun ()
;;   "Send the current toplevel expression to the *shell* buffer."
;;   (interactive)
;;   (shell-send-input (defun-at-point)))

;; (defun shell-eval-region ()
;;   "Send the contents of the region to the *shell* buffer."
;;   (interactive)
;;   (if (use-region-p)
;;     (shell-send-input (buffer-substring-no-properties
;;                        (region-beginning)
;;                        (region-end)))
;;     (error "The region is not active - nothing to evaluate")))


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set up org-babel
;; ;; Stolen from https://github.com/stuartsierra/dotfiles/blob/2ec5ab2a45c091d74c8e73d62683b15ddd8bd9c7/.emacs.d/local/init.el#L295
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (require 'org)
;; (require 'ob)
;; (require 'ob-tangle)
;; (require 'ob-clojure)
;; ;;(setq org-babel-clojure-backend 'cider)
;; ;;(require 'cider)

;; ;; Don't make me confirm evaluation every single time
;; (setq org-confirm-babel-evaluate nil)

;; (org-babel-do-load-languages
;;  'org-babel-load-languages
;;  '((emacs-lisp . t)
;;    (clojure . t)
;;    (shell . t)
;;    (dot . t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; org-trello
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Tried to set it up 2023-Jul, not working. Probably victim of Atlassian crapware issue.

;; (use-package org-trello
;;   :ensure t)


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; This section sets up clojure-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; Require clojure-mode to load and associate it to all .clj files.

(use-package clojure-mode
  :ensure t

  :bind
  (:map clojure-mode-map
	("C-x C-e" . inf-clojure-eval-last-sexp)))

;; (autoload 'clojure-mode "clojure-mode" "A major mode for Clojure" t)
;; (add-to-list 'auto-mode-alist '("\\.clj$" . clojure-mode))
;; (add-to-list 'auto-mode-alist '("\\.cljs$" . clojurescript-mode))
;; (add-to-list 'auto-mode-alist '("\\.hl$" . clojurescript-mode))
;; (add-to-list 'auto-mode-alist '("\\.cljc$" . clojurec-mode))
;; (add-to-list 'auto-mode-alist '("\\.edn$" . clojure-mode))
;; (add-to-list 'auto-mode-alist '("\\.dtm$" . clojure-mode))
;; (add-to-list 'auto-mode-alist '("\\.boot$" . clojure-mode))

;; ;; (require 'dumb-jump)
;; ;; (add-to-list 'dumb-jump-language-file-exts '(:language "clojure" :ext "cljc"))
;; ;; (add-to-list 'dumb-jump-language-file-exts '(:language "clojure" :ext "cljs"))
;; ;; (add-to-list 'dumb-jump-language-file-exts '(:language "clojure" :ext "cljs.hl"))

;; ;; Turn on paredit for clojure files
;; ;(require 'clojure-paredit)
;; (setq clojure-enable-paredit t)

;; ;; This gives us a way to turn off slime-mode via .dir-locals.el. Just
;; ;; execute add-dir-local-variable to set clojure-mode-no-slime to t,
;; ;; and after that slime-mode will be turned off in any clojure-mode
;; ;; buffer that gets opened in that directory structure.
;; (defvar clojure-mode-no-slime nil)

;; ;; We have to use hack-local-variables-hook, because apparently
;; ;; clojure-mode-hook runs before the local variables are set.
;; (add-hook 'hack-local-variables-hook
;;           '(lambda () (when clojure-mode-no-slime
;;                         (message "Disabling slime-mode because clojure-mode-no-slime is set")
;;                         (slime-mode -1))))

;; ;; Work around bug where inf-clojure-minor-mode sets
;; ;; comint-input-sender too aggressively
;; (make-variable-buffer-local comint-input-sender)

;; These are extra key defines because I kept typing them.
;; Within clojure-mode, have Ctrl-x Ctrl-e evaluate the last
;; expression.
;; Ctrl-c Ctrl-e is also there, because I kept typoing it.
(defun setup-clojure-mode ()
  ;; Buffer local variables are not visible in mode hooks
  (add-hook 'hack-local-variables-hook
            (lambda ()
              (when use-inf-clojure
                (inf-clojure-minor-mode 1)
                ;; (eldoc-mode 1)
                ;; (cider-mode 0)
                ))
            nil
            t)
  ;; (highlight-parentheses-mode 1)
  ;; (unless (eq major-mode 'cider-repl-mode)
  ;;   (display-line-numbers-mode 1))
  (highlight-symbol-mode t)
  (paredit-mode 1)
  (hs-minor-mode 1)
  (setq show-trailing-whitespace t)
  (flyspell-mode 0)
  (when (and (not use-inf-clojure)
             (fboundp 'clojure-enable-nrepl))
    (clojure-enable-nrepl))
  (define-key clojure-mode-map (kbd "C-c e") 'shell-eval-last-expression)
  (define-key clojure-mode-map (kbd "C-c x") 'shell-eval-defun)
  (define-key clojure-mode-map (kbd "C-c C-e") 'lisp-eval-last-sexp)
  (define-key clojure-mode-map (kbd "C-x C-e") 'lisp-eval-last-sexp)
  ;; Fix the keys that paredit screws up
  (define-key paredit-mode-map (kbd "<C-left>") nil)
  (define-key paredit-mode-map (kbd "<C-right>") nil)
  ;; And define some new bindings since the OS eats some of the useful ones
  (define-key paredit-mode-map (kbd "<C-S-left>") 'paredit-backward-slurp-sexp)
  (define-key paredit-mode-map (kbd "<C-S-right>") 'paredit-forward-slurp-sexp)
  (define-key paredit-mode-map (kbd "<M-S-left>") 'paredit-backward-barf-sexp)
  (define-key paredit-mode-map (kbd "<M-S-right>") 'paredit-forward-barf-sexp)
  ;; Not all terminals can transmit the standard key sequencences for
  ;; paredit-forward-slurp-sexp, which is super-useful
  (define-key paredit-mode-map (kbd "C-c )") 'paredit-forward-slurp-sexp)
  (define-key paredit-mode-map (kbd "M-)") 'paredit-forward-slurp-sexp))

(add-hook 'clojure-mode-hook #'setup-clojure-mode)

;; Not really specific to clojure-mode: make comments fill as if they
;; were multi-line, which they often are
(setq comment-multi-line t)

;; For core.match
;; (put-clojure-indent 'match 1) ; Like let

;; ;; clojure-fill-docstring got changed rather radically in a newer
;; ;; version of clojure-mode than the one I use. I prefer the one I
;; ;; wrote, so I override it here. I also made a few changes, like
;; ;; respecting markdown syntax to give me things like correctly
;; ;; indenting bulleted lists.
;; (defun clojure-fill-docstring ()
;;   "Fill the definition that the point is on appropriate for Clojure.

;; Fills so that every paragraph has a minimum of two initial spaces,
;; with the exception of the first line.  Fill margins are taken from
;; paragraph start, so a paragraph that begins with four spaces will
;; remain indented by four spaces after refilling."
;;   (interactive)
;;   (if (and (fboundp 'paredit-in-string-p) paredit-mode)
;;       (unless (paredit-in-string-p)
;;         (error "Must be inside a string")))
;;   ;; Oddly, save-excursion doesn't do a good job of preserving point.
;;   ;; It's probably because we delete the string and then re-insert it.
;;   (let ((old-point (point)))
;;     (save-restriction
;;       (save-excursion
;;         (let* ((clojure-fill-column 70)
;;                (string-region (clojure-docstring-start+end-points))
;;                (string-start (1+ (car string-region)))
;;                (string-end (1- (cdr string-region)))
;;                (string (buffer-substring-no-properties string-start
;;                                                        string-end)))
;;           (delete-region string-start string-end)
;;           (insert
;;            (with-temp-buffer
;;              ;; Bah, this doesn't work, because it isn't idempotent.
;;              ;; To make it so, and to preserve correctly line flow for
;;              ;; things like bulleted lists, it looks like we might
;;              ;; have to heuristically detect that every non-blank line
;;              ;; starts with two spaces and remove them before trying
;;              ;; again. I think the fix might be to make
;;              ;; `markdown-adaptive-fill-function` aware of
;;              ;; `left-margin`.
;;              (insert string)
;;              (markdown-mode)
;;              (setq fill-column (- clojure-fill-column 2))
;;              (fill-region (point-min) (point-max))
;;              (goto-char (point-min))
;;              (replace-regexp "^" "  ")
;;              (delete-trailing-whitespace)
;;              (buffer-substring-no-properties (+ 2 (point-min)) (point-max)))))))
;;     (goto-char old-point)))

(defun find-clojure-namespaced-tag ()
  "Find the tag to search for at point. Remove the namespace
  prefix, since xref doesn't do a good job of dealing with it."
  (let ((tag (find-tag-default)))
    (when tag
      (string-match "\\([^/]*/\\)?\\([^/]+\\)" tag)
      (match-string 2 tag))))

(put 'clojure-mode 'find-tag-default-function #'find-clojure-namespaced-tag)
(put 'clojurescript-mode 'find-tag-default-function #'find-clojure-namespaced-tag)
(put 'clojurec-mode 'find-tag-default-function #'find-clojure-namespaced-tag)

;; Don't ask before reading the updated TAGS file
(setq tags-revert-without-query t)

(defun clojure-edit-string-in-other-buffer ()
  "Opens a temporary buffer and populates it with the contents of
the string at point. Hitting C-c C-c in that buffer will save it
back to the original string."
  (interactive)
  (save-mark-and-excursion
    (paredit-backward-up)
    (let* ((orig (current-buffer))
                   (start (point))
                   (_ (paredit-forward))
                   (end (point))
                   (contents (buffer-substring-no-properties (1+ start) (1- end)))
		   (finish (lambda ()
                             (interactive)
                             (save-mark-and-excursion
                               (let* ((contents (buffer-substring-no-properties
                                                         (point-min)
                                                         (point-max))))
                                 (switch-to-buffer orig)
                                 (kill-region (1+ start) (1- end))
                                 (goto-char (1+ start))
                                 (insert contents))))))
      (let* ((new-buffer (switch-to-buffer (make-temp-name "clojure-string")))))
      (insert contents)
      (save-mark-and-excursion
        (mark-whole-buffer)
        (replace-string "\\n" "\n")
        (mark-whole-buffer)
	(replace-string "\\\"" "\""))
      (normal-mode)
      (local-set-key (kbd "C-c C-c") finish)
      (local-set-key (kbd "C-c C-f") finish))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; inferior-lisp
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (require 'inf-lisp)
;; (require 'clojure-mode)
;; (require 'paredit)

;; ;; Right now I only use inferior lisp for clojure, so we configure for that
;; (define-key clojure-mode-map (kbd "C-c C-c") 'lisp-eval-defun)

(add-hook 'inferior-lisp-mode-hook
          (lambda ()
            (paredit-mode t)))

;; (defun comint-clear-buffer ()
;;   (interactive)
;;   (let ((comint-buffer-maximum-size 0))
;;     (comint-truncate-buffer)))

;; (define-key inferior-lisp-mode-map (kbd "C-c M-o") #'comint-clear-buffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; cider
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package cider
;;   :ensure t)

;; ;; ;; Don't use on the Pi, due to excessive CPU
;; ;; (unless (string= "raspberrypi" system-name)
;; ;;   (add-hook 'cider-mode-hook
;; ;;             (lambda ()
;; ;;               (eldoc-mode)
;; ;;               (cider-eldoc-setup)
;; ;;               ;; Suppress some really stupid shit that cider is doing
;; ;;               ;; around background colors. I think it's assuming
;; ;;               ;; there's a theme. Or it could be the problem that when
;; ;;               ;; cider loads, the background color is still light.
;; ;;               ;; (setq cider-stacktrace-frames-background-color
;; ;;               ;;       (cider-scale-background-color))
;; ;;               )))

;; ;; (add-hook 'cider-repl-mode-hook
;; ;;           (lambda ()
;; ;;             (paredit-mode 1)
;; ;;             ;; For some reason this isn't defined correctly
;; ;;             (define-key cider-repl-mode-map (kbd "{") #'paredit-open-curly)
;; ;;             (define-key cider-repl-mode-map (kbd "}") #'paredit-close-curly)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; elein-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (require 'elein)

;; ;; (defun lein-repl ()
;; ;;   "Run 'lein repl' in an inferior-lisp."
;; ;;   (interactive)
;; ;;   (inferior-lisp "lein repl"))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; This section sets up Craig's web-lookup utilities
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'web-lookup)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; This section sets up Craig's typing-speed-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; (load "~/.emacs.d/custom/candera/typing-speed.el")
;; ;; (add-hook 'text-mode-hook (lambda ()
;; ;;                             (turn-on-typing-speed)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; This section sets up Craig's view-visited-file-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'view-visited-file)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; This section sets up Craig's craigandera-site-mode
;;
;; Completing insertion of links to craigandera.org pages (C-c C-l; C-u for
;; plain `org-insert-link'). Turned on for Org buffers by .dir-locals.el in
;; the site's repo.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'craigandera-links)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Org checklist roll-up
;;
;; Shows a "Checklist" subheading's [done/total] on its parent headline (so
;; it appears in the agenda). Off by default; a file opts in with
;; `candera/org-checklist-rollup: t' in its Local Variables block.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'org-checklist-rollup)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; This section sets up Craig's outline-presentation-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Turn on Craig's outline-presentation hacks.
(load "~/.emacs.d/custom/candera/outline-presentation.el")

;; (global-set-key (quote [f5]) 'outline-presentation-mode-on)
;; (global-set-key (quote [f6]) 'lisp-mode)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; This section sets up Craig's journal functionality
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(load-file "~/.emacs.d/custom/candera/journal.el")
(global-set-key (kbd "C-x y") 'find-yesterday-log-file)


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; This section sets up Craig's text-to-speech (read aloud)
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(require 'tts)


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; sgml-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (require 'sgml-mode)

;; (setq auto-mode-alist
;;       (append '(
;;              ("\\.xml$" . sgml-mode)
;;              ("\\.build$" . sgml-mode)
;;              ("\\.config$" . sgml-mode)
;;              ("\\.xslt$" . sgml-mode)
;;              ("\\.xsl$" . sgml-mode)
;;              ("\\.xsd$" . sgml-mode)
;;              ) auto-mode-alist ))

;; (defun sgml-pretty-print-buffer ()
;;   "Format the entire buffer using sgml-pretty-print"
;;   (interactive)
;;   (save-excursion
;;     (sgml-pretty-print (point-min) (point-max))))

;; (add-hook 'sgml-mode-hook
;;           (lambda ()
;;             (define-key sgml-mode-map (kbd "C-c p") 'sgml-pretty-print-buffer)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;
;; ; Set up the command shell
;; ;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun my-shell-setup ()
  "For cmdproxy shell under Emacs 20"
  (setq w32-quote-process-args ?\")
  (make-variable-buffer-local 'comint-completion-addsuffix))

(add-hook 'shell-mode-hook 'my-shell-setup)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;
;; ; This sets CVS to use plink, which SourceForge requires
;; ;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; (setenv "CVS_RSH" "plink")

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;
;; ; This sets up my FlexWiki mode
;; ;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; (add-to-list 'auto-mode-alist '("\\.wiki$" . flexwiki-mode))
;; (require 'flexwiki)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;
;; ; Sets up outline-mode
;; ;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; (add-to-list 'auto-mode-alist '("\\.outline$" . outline-mode))
;; (add-hook 'outline-mode-hook 'auto-fill-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Sets up highlight-symbol mode
;;
;; http://nschum.de/src/emacs/highlight-symbol/
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package highlight-symbol
  :ensure t)

;; (global-set-key [(control f3)] 'highlight-symbol-at-point)
;; (global-set-key [f3] 'highlight-symbol-next)
;; (global-set-key [(shift f3)] 'highlight-symbol-prev)
;; (global-set-key [(meta f3)] 'highlight-symbol-prev)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set up markdown-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package markdown-mode
  :ensure t
  :mode "\\.md"
  :config
  (add-hook 'markdown-mode-hook (lambda () (visual-line-mode 1)))
  (setq fill-column 130)

  ;; A pipe table is a single text block, and the bold/italic/link
  ;; matchers call `markdown-inline-code-at-pos' for every candidate,
  ;; which searches the whole block for code spans. Fontifying a table
  ;; is thus quadratic in its size: a 450 KB table in a kspecs proposal
  ;; took 70s (and froze Emacs after every auto-revert). A table row
  ;; can't hold a code span that crosses lines, so search only the row.
  ;; Fixed upstream in https://github.com/jrblevin/markdown-mode/pull/958;
  ;; the probe below detects that and skips the advice.
  (defvar candera/markdown--probe-max-last nil)
  (defun candera/markdown--probe-spy (last)
    (setq candera/markdown--probe-max-last
          (max (or candera/markdown--probe-max-last 0) last)))
  (defun candera/markdown-code-scan-unbounded-p ()
    "Non-nil if `markdown-inline-code-at-pos' scans past its table row.
Probes a tiny table with the unadvised function."
    (setq candera/markdown--probe-max-last nil)
    (advice-add 'markdown-match-code :before #'candera/markdown--probe-spy)
    (unwind-protect
        (with-temp-buffer
          (insert "| a | b |\n|---|---|\n| **x** | y |\n| z | w |\n")
          (delay-mode-hooks (markdown-mode))
          (goto-char (point-min))
          (forward-line 2)
          (let ((eol (line-end-position)))
            (markdown-inline-code-at-pos (+ (point) 3))
            (and candera/markdown--probe-max-last
                 (> candera/markdown--probe-max-last eol))))
      (advice-remove 'markdown-match-code #'candera/markdown--probe-spy)))
  (defun candera/markdown-inline-code-at-pos-in-row (fn pos &optional from)
    (let ((row (save-excursion
                 (goto-char pos)
                 (beginning-of-line)
                 (and (looking-at-p "[ \t]*|")
                      (cons (point) (line-end-position))))))
      (if row
          (save-restriction
            (narrow-to-region (car row) (cdr row))
            (funcall fn pos from))
        (funcall fn pos from))))
  ;; Re-evaluating this block must not mistake our own advice for an upstream fix.
  (if (or (advice-member-p #'candera/markdown-inline-code-at-pos-in-row
                           'markdown-inline-code-at-pos)
          (candera/markdown-code-scan-unbounded-p))
      (progn
        (advice-add 'markdown-inline-code-at-pos :around
                    #'candera/markdown-inline-code-at-pos-in-row)
        (message "markdown-mode: bounding inline-code scan to table rows (candera/markdown-inline-code-at-pos-in-row)"))
    (message "markdown-mode already bounds the inline-code scan to table rows; remove candera/markdown-inline-code-at-pos-in-row from init.el")))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Set up magit and magit-modes
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package magit
  :ensure t
  ;; Broken in the 20230107.2134 release
  ;; :straight (:host github :repo "magit/magit" :commit "161ab485209ecd0f304e16ca95f8a145327e7ffe")
  :config
  ;; For some weird reason, when this is true, delete does nothing. I
  ;; even debugged it and couldnt' figure out why.
  (setq magit-delete-by-moving-to-trash nil)
  )

(require 'magit)

(with-eval-after-load 'info
  (info-initialize)
  (add-to-list 'Info-directory-list
               "~/.emacs.d/custom/magit/Documentation/"))

;; C-x m is normally compose-mail, but I never do mail inside of
;; emacs, whereas I run magit-status all the time
(global-set-key (kbd "C-x m") 'magit-status)

(define-key magit-mode-map (kbd "^") 'magit-goto-parent-section)

(setq magit-default-tracking-name-function 'magit-default-tracking-name-branch-only)

;; Work around stupid bug where magit launches a second Emacs.
;; See https://github.com/magit/magit/issues/862
(when (eq 'darwin system-type)
  (set-variable 'magit-emacsclient-executable
                "/Applications/Emacs.app/Contents/MacOS/bin/emacsclient"))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set up gist.el
;; ;;
;; ;; http://github.com/defunkt/gist.el
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (require 'gist)

;; ;; ;; Turn on longlines mode whenever we're in an edit server buffer
;; ;; (add-hook 'edit-server-text-mode-hook
;; ;;           '(lambda ()
;; ;;              (longlines-mode 1)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; diary setup
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (setq diary-file "~/Dropbox/diary")

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set up nXhtml mode
;; ;;
;; ;; http://ourcomments.org/Emacs/nXhtml/doc/nxhtml.html
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;(load "~/.emacs.d/custom/nxhtml/autostart.el")


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Change zap-to-char not to kill the char
;; ;; it zaps to. Taken from
;; ;; http://www.emacswiki.org/emacs/ZapUpToChar
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (defadvice zap-to-char (after my-zap-to-char-advice (arg char) activate)
;;   "Kill up to the ARG'th occurence of CHAR, and leave CHAR.
;;   The CHAR is replaced and the point is put before CHAR."
;;   (insert char)
;;   (forward-char -1))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Interactively evaluate SPARQL
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (autoload 'sparql-mode "sparql-mode.el"
;;      "Major mode for editing SPARQL files" t)
;; (add-to-list 'auto-mode-alist '("\\.sparql$" . sparql-mode))

;; (setq sparql-default-base-url "http://localhost:2020/metamodl_test/")

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Set up ERC
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;;(add-hook 'erc-insert-post-hook 'ding)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; find-file-in-git-repo
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; Deprecating in favor of find-file-in-project
;; ;; (require 'find-file-in-git-repo)
;; ;; (global-set-key (kbd "C-x M-f") 'find-file-in-git-repo)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; find-file-in-project
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (require 'find-file-in-project)
;; ;; (global-set-key (kbd "C-x M-f") 'find-file-in-project)
;; ;; (setq ffip-patterns (append '("*.clj" "*.cljc" "*.cljs" "*.scss" ".css" "*.java" "*.dtm" "*.edn") ffip-patterns))
;; ;; (setq ffip-limit 2048)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; helm-projectile
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (use-package helm-projectile
;; ;;   :ensure t)

;; ;; (require 'helm-projectile)
;; ;; (global-set-key (kbd "C-x M-f") 'helm-projectile-find-file)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; helm-ag
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (use-package helm-ag
;; ;;   :ensure t)

;; ;; ;; Even though it breaks sometimes, it's still better than counsel-ag
;; ;; ;; because it uses a separate buffer.
;; ;; (require 'helm-ag)
;; ;; (global-set-key (kbd "C-x M-s") 'helm-do-ag-project-root)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; helm-org
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package helm-org
;;   :ensure t)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; align-cljlet, for aligning let forms
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (require 'align-cljlet)
;; ;; (define-key clojure-mode-map (kbd "C-c |") 'align-cljlet)

;; ;; Deprecated - replaced by clojure-mode support
;; (define-key clojure-mode-map (kbd "C-c |") 'clojure-align)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; SMEX
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package smex
  :ensure t
  :config
  (smex-initialize)
  ;; (global-set-key (kbd "M-x") 'smex)
  ;; (global-set-key (kbd "M-X") 'smex-major-mode-commands)
  ;; This is your old M-x.
  (global-set-key (kbd "C-c C-c M-x") 'execute-extended-command))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Ivy, Counsel, Company
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Background activity (auto-revert-mode buffers picking up changes
;; written by another process, e.g. a claude-code-ide agent) can try
;; to pop up a second minibuffer -- a confirmation prompt, say --
;; while an ivy minibuffer (switch-to-buffer, candera/select-frame-by-name,
;; etc.) is already active. With this nil (the default), that second
;; read is refused outright: "Command attempted to use minibuffer
;; while in minibuffer", which ivy reports via `ivy--resignal' and
;; which appears to leave the read loop just glitchy enough that the
;; next C-g doesn't register. Allowing recursive minibuffers lets it
;; stack as a nested prompt instead, so C-g reliably cancels it.
(setq enable-recursive-minibuffers t)

(defun candera-ivy-sort-by-length (x y)
  "Sort strings by length"
  ;; (message "candera-ivy-sort-by-length %s %s" x y)
  (< (length x) (length y)))

(defun candera-ivy-heuristic-sort (name candidates)
  "Use my heuristics to sort for a good match."
  ;; (message "heuristics sorting %s" name)
  candidates)

(use-package ivy
  :ensure t
  :config
  (setq ivy-re-builders-alist
	'((t . ivy--regex-plus)))
  ;; ivy-sort-functions-alist controls the initial sort;
  ;; (add-to-list 'ivy-sort-functions-alist
  ;; 	       '(ivy-switch-buffer    . candera-ivy-sort-by-length))
  ;; (add-to-list 'ivy-sort-functions-alist
  ;; 	       '(counsel-find-file    . candera-ivy-sort-by-length))
  ;; (add-to-list 'ivy-sort-functions-alist
  ;; 	       '(projectile-find-file . candera-ivy-sort-by-length))
  ;; ivy-sort-matches-functions-alist are called after each input to
  ;; sort what remains.
  ;; (add-to-list 'ivy-sort-matches-functions-alist
  ;; 	       '(ivy-switch-buffer . candera-ivy-heuristic-sort))
  ;; (global-set-key (kbd "C-s") 'swiper-isearch)

  :bind
  (:map ivy-minibuffer-map
	("RET" . 'ivy-alt-done)))

;; Better sorting for ivy--regex-fuzzy
(use-package flx
  :ensure t)

(use-package counsel
  :ensure t
  :config
  (global-set-key (kbd "M-x") 'counsel-M-x)
  (global-set-key (kbd "C-x C-f") 'counsel-find-file)
  ;; (global-set-key (kbd "C-y") 'counsel-yank-pop)
  )

(use-package prescient
  :ensure t
  :config
  (prescient-persist-mode 1)
  (setq prescient-filter-method '(literal fuzzy regexp initialism)))

(use-package ivy-prescient
  :ensure t
  :after (ivy prescient counsel)
  :config
  (ivy-prescient-mode 1)
  (prescient-persist-mode 1)
  :custom
  (ivy-prescient-enable-filtering t)
  (ivy-prescient-enable-sorting   t))

(require 'ivy)
(ivy-mode 1)

(require 'counsel)

;; Don't make M-x match on beginning of string
(add-to-list 'ivy-initial-inputs-alist '(counsel-M-x . ""))

(use-package company
  :ensure t
  :config
  (global-set-key (kbd "M-/") 'company-manual-begin)
  (global-company-mode 1)
  (setq company-idle-delay nil)
  (company-tng-mode)
  (setq company-selection-wrap-around t)
  ;; Gives me full control of when company auto completes. Keybindings
  ;; below don't work right otherwise.
  (setq copmany-auto-complete-chars nil)
  (company-flx-mode +1)

  :hook
  (org-mode . (lambda ()
		(setq-local company-idle-delay nil)))
  
  :bind
  ;; Source: https://chat.openai.com/c/aaa51304-65a0-4c69-b581-479984af4d51
  ;; 
  ;; In Emacs' company-mode, company-search-map and company-active-map
  ;; are keymaps used for different purposes within the completion
  ;; process.

  ;; company-search-map: This keymap is active when you are searching
  ;; for completions. It is used in the search phase, where you can
  ;; navigate through the available completions and select one. By
  ;; default, it inherits from company-active-map, so it includes the
  ;; key bindings defined in company-active-map. However, you can
  ;; customize company-search-map separately if you want to have
  ;; different key bindings specifically for the search phase.

  ;; company-active-map: This keymap is active when the completions
  ;; menu is displayed and you are interacting with it. It contains
  ;; key bindings that allow you to select and manipulate the
  ;; available completions. For example, you can use arrow keys, tab,
  ;; or numbers to navigate through the completions, select one, or
  ;; trigger additional actions. By default, company-active-map is the
  ;; main keymap for interacting with the completions menu.

  ;; In summary, company-search-map is used during the search phase to
  ;; navigate and select completions, while company-active-map is used
  ;; when the completions menu is active and you are interacting with
  ;; it. The latter includes the former by default, but you can
  ;; customize each map separately if desired.
  (:map company-active-map
	("M-/" . company-complete-common)
	("<RET>" . company-complete)
	("<return>" . company-complete)
	("[?\\t]" . company-complete-common-or-cycle))

  (:map company-search-map
	("<RET>" . company-complete-common-or-cycle)
	("<return>" . company-complete-common-or-cycle))
  )

(use-package company-ctags
  :ensure t

  :config
  (setq company-ctags-support-etags t)
  (setq company-ctags-fuzzy-match-p t)
  (with-eval-after-load 'company
    (company-ctags-auto-setup)))

(use-package company-wordfreq
  :ensure t)

;; Better sorting for company
(use-package company-flx
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Projectile
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package projectile
  :ensure t

  :config
  (projectile-mode 1)
  (projectile-load-known-projects)
  (setq projectile-tags-command "/usr/local/bin/ctags -Re -f \"%s\" %s")
  (setq projectile-switch-project-action 'projectile-dispatch)
  (setq projectile-current-project-on-switch 'keep))

(require 'projectile)

(projectile-mode +1)
(define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map)

;; ;; (global-set-key (kbd "C-x M-f") 'counsel-projectile-find-file)
;; ;;(global-set-key (kbd "C-x M-s") 'counsel-projectile-ag)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; expand-region
;; ;;   https://github.com/emacsmirror/expand-region.git
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package expand-region
;;   :ensure t
;;   :config
;;   (global-set-key (kbd "C-=") 'er/expand-region))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; auto-complete-mode
;;   https://github.com/auto-complete/auto-complete
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package auto-complete
  :ensure t
  :config
  (ac-config-default)
  ;; Turn off automatic start of auto-complete
  (setq ac-auto-start nil)

  (add-hook 'auto-complete-mode-hook
          (lambda ()
            (local-set-key (kbd "M-/") 'auto-complete)
            (define-key ac-completing-map (kbd "C-n") 'ac-next)
            (define-key ac-completing-map (kbd "C-p") 'ac-previous)
            (define-key ac-completing-map (kbd "C-g") 'ac-stop)
            (define-key ac-completing-map (kbd "ESC") 'ac-stop))))


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; command-log-mode
;; ;;  https://github.com/lewang/command-log-mode.git
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package command-log-mode
;;   :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; undo-tree-mode
;; http://www.dr-qubit.org/git/undo-tree.git
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package undo-tree
  :ensure t
  :config
  (global-undo-tree-mode 1))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; eshell customizations
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (defun eshell/clear ()
;;   "Clear the eshell buffer."
;;   (interactive)
;;   (let ((inhibit-read-only t))
;;     (erase-buffer)))


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; haml-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package haml-mode
;;   :ensure t
;;   :config
;;   (add-hook 'haml-mode-hook
;;             (lambda ()
;;               (setq indent-tabs-mode nil)
;;               (define-key haml-mode-map "\C-m" 'newline-and-indent))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; hs-minor-mode keybindings
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(add-hook 'hs-minor-mode-hook
          (lambda ()
            (define-key hs-minor-mode-map (kbd "C-c h TAB") 'hs-toggle-hiding)
            (define-key hs-minor-mode-map (kbd "C-c h a") 'hs-hide-all)
            (define-key hs-minor-mode-map (kbd "C-c h s") 'hs-show-all)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; gherkin-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package gherkin-mode
;;   :ensure t)

;; (require 'gherkin-mode)
;; (add-to-list 'auto-mode-alist '("\\.gk$" . gherkin-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; csv-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package csv-mode
  :ensure t
  :mode "\\.[Cc][Ss][Vv]\\'"
  :hook (csv-mode . (lambda () (csv-align-mode 1))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; inf-clojure
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; The mainline version has a bug (#152) where it collapses
;; ;; consecutive spaces. Although the bug itself bonkers, the maintainer
;; ;; is too busy to investigate fully to fix it. Easier just to use my
;; ;; own fork.
;;
;; 2026-03-03 Fixed?
;; (el-get-bundle candera/inf-clojure)

(use-package inf-clojure
  :ensure t)

(add-hook 'inf-clojure-mode-hook
          (lambda ()
            (paredit-mode 1)
            (eldoc-mode -1)
	    ))

(require 'inf-clojure)

(defvar use-inf-clojure nil
  "If true, indicate that clojure-mode should also set up to use inf-clojure-minor-mode")

(defun inf-clojure-jack-in (dir cmd name)
  "Starts a new inf-clojure process and renames the resulting
  buffer to whatever inf-clojure-buffer is set to. To get the
  defaults to fill in correctly, use a .dir-locals.el that looks
  like this:

  ((clojure-mode
    (inf-clojure-buffer . \"requestinator-repl\")
    (use-inf-clojure-program . \"lein repl\")
    (use-inf-clojure . t)))
"
  (interactive (let* ((program (or use-inf-clojure-program "clojure"))
                              (buffer (or inf-clojure-buffer "*inf-clojure*"))
                              (dir (read-directory-name "Project directory: "
                                                        (locate-dominating-file
                                                          default-directory
                                                          ".git")
                                                        nil
                                                        t))
                              (_   (switch-to-buffer-other-window "*inf-clojure*"))
                              (_   (cd dir))
                              (cmd (read-string "Run Clojure: " program))
                              (name (read-buffer "REPL buffer name: " buffer)))
                 (when (get-buffer name)
                   (when (string= "y" (read-string "REPL buffer exists. Delete existing? (Y/n): " "y"))
                       (kill-buffer name)))
                 (list dir cmd name)))
  (inf-clojure cmd)
  (setq inf-clojure-buffer name)
  (rename-buffer name)
  ;; Re-enable inf-clojure-minor-mode in all open clojure-mode buffers
  ;; for this project, since eldoc and completion don't work if you
  ;; start the REPL later.
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'clojure-mode)
                 (file-equal-p dir (inf-clojure-project-root)))
        (inf-clojure-minor-mode 1)))))

;; Make it so that I can set inf-clojure-buffer in a .dir-locals.el file
(put 'inf-clojure-buffer 'safe-local-variable #'stringp)
(put 'use-inf-clojure-program 'safe-local-variable #'stringp)
(put 'use-inf-clojure 'safe-local-variable #'booleanp)

;; Redefine C-c C-c since I always wind up killing the process
(defun comint-prevent-idiocy ()
  (interactive)
  (ding)
  (message "Command disabled because Craig is stupid. Use M-x <whatever> if you really meant it."))
(define-key inf-clojure-mode-map (kbd "C-c C-c") 'comint-prevent-idiocy)
(define-key inf-clojure-mode-map (kbd "C-c C-d") 'comint-prevent-idiocy)

(defun inf-clojure-refresh (start?)
  "Runs `(refresh)` in the attached REPL."
  (interactive "P")
  (let ((cur (current-buffer)))
    (pop-to-buffer inf-clojure-buffer)
    (goto-char (point-max))
    (insert (concat "(require 'clojure.tools.namespace.repl) (if-let [r (resolve 'user/reset)] (r) (clojure.tools.namespace.repl/refresh))"
                    (when start?
                      "(start)")))
    (comint-send-input)
    (pop-to-buffer cur)))

(define-key inf-clojure-minor-mode-map (kbd "M-R") 'inf-clojure-refresh)

;; I wonder if this is the source of the delays I would see in magit, ag, etc?
;; (add-to-list 'comint-output-filter-functions 'comint-truncate-buffer)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; scad-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package scad-mode
  :ensure t)

(require 'scad-mode)

(add-hook 'scad-mode-hook
          (lambda ()
            (setq c-basic-offset 2)))

(defun scad-make-stl ()
  "Compiles the current file into an STL."
  (interactive)
  (async-shell-command (concat "makestl " (buffer-file-name))))

(define-key scad-mode-map (kbd "M-q")
  (lambda ()
    (interactive)
    (save-excursion
      (if (inside-comment-q)
          (fill-paragraph)
        (progn
          (mark-defun)
          (indent-for-tab-command))))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Un-pork scrolling
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (setq mouse-wheel-scroll-amount '(1 ((shift) . 1))) ;; one line at a time
;; (setq mouse-wheel-progressive-speed nil) ;; don't accelerate scrolling
;; (setq mouse-wheel-follow-mouse 't) ;; scroll window under mouse
;; (setq scroll-step 1) ;; keyboard scroll one line at a time
;; (setq compilation-scroll-output 'first-error) ;; Can also be `t` for
;;                                               ;; scrolling to the end

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Hoplon support
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (add-to-list 'auto-mode-alist '("\\.cljs\\.hl\\'" . clojurescript-mode))

;; (add-hook 'clojure-mode-hook
;;           '(lambda ()
;;              ;; Hoplon functions and macros
;;              (dolist (pair '((page . 'defun)
;;                              (loop-tpl . 'defun)
;;                              (cell-let . 'defun)
;;                              (if-tpl . '1)
;;                              (for-tpl . '1)
;;                              (for-append . '1)
;;                              (keyed-for-tpl . '2)
;;                              (map-lens-tpl . '2)
;;                              (do-watch . '1)
;;                              (case-tpl . '1)
;;                              (cond-tpl . 'defun)
;;                              (formula-of . 'defun)
;;                              (GET . 'defun)
;;                              (PUT . 'defun)
;;                              (POST . 'defun)))
;;                (put-clojure-indent (car pair)
;;                                    (car (last pair))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; iedit
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package iedit
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; flyspell
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package flyspell
  :ensure t)

(defun flyspell-popup-correct-previous-word ()
  (interactive)
  ;; This hack brought to you courtesy of
  ;; http://endlessparentheses.com/understanding-letf-and-how-it-replaces-flet.html
  (cl-letf (((symbol-function 'flyspell-auto-correct-word) #'flyspell-popup-correct))
    (flyspell-auto-correct-previous-word (point))))

(use-package flyspell-popup
  :ensure t

  :bind
  (:map flyspell-mode-map
	("C-;" . 'flyspell-popup-correct-previous-word))

  :config
  (global-set-key (kbd "C-;") 'flyspell-popup-correct-previous-word))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; restclient
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; ;; Not working yet - the execution is asynchronous
;; ;; (defun org-babel-execute:restclient (body params)
;; ;;   (save-mark-and-excursion
;; ;;    (with-temp-buffer
;; ;;      (insert body)
;; ;;      (restclient-http-send-current nil t)
;; ;;      (switch-to-buffer "*HTTP Response*")
;; ;;      (buffer-substring (point-min) (point-max)))))

;; (use-package restclient
;;   :ensure t)

;; (use-package ob-restclient
;;   :ensure t
;;   :config
;;   (org-babel-do-load-languages
;;    'org-babel-load-languages
;;    '((restclient . t))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; csharp-mode
;; ;;
;; ;; Part of emacs as of v29
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; Unfortunately I can't get these to work. They rely on map-put!
;; ;; which I think might only be available in Emacs 27.
;; (use-package tree-sitter :ensure t)
;; (use-package tree-sitter-langs :ensure t)

;; (use-package csharp-mode
;;   :ensure t
;;   :hook (csharp-mode-hook . (lambda ()
;;                               ;; (display-line-numbers-mode 1)
;;                               (setq c-basic-offset 2)))
;;   :config
;;   ;; (add-to-list 'auto-mode-alist '("\\.cs\\'" . csharp-tree-sitter-mode))
;;   (unless (assoc 'csharp-mode hs-special-modes-alist)
;;           (push '(csharp-mode
;;                   "{" "}"
;;                   "/[*/]" nil hs-c-like-adjust-block-beginning)
;;                   hs-special-modes-alist)))
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; java-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (add-hook 'java-mode-hook (lambda ()
;;                             (setq c-basic-offset 2
;;                                   tab-width 2
;;                                   indent-tabs-mode nil
;;                                   c-default-style '((java-mode . "linux")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; sql-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package sql-mode
  :mode "\\.p?sql$"
  :config
  ;; Not sure why this is not working
  (setq sql-use-indent-support nil)
  (sqlind-minor-mode -1))

;; (use-package sqlup-mode
;;   :ensure t)

(require 'sql)

;; (define-key sql-mode-map (kbd "C-M") 'newline)

;; (require 'sqlup-mode)

;; (add-hook 'sql-mode-hook
;;           (lambda ()
;; 	    (unless (string= "postgres" sql-product)
;; 	      (sqlup-mode 1))))

;; sql-eval-mode

(defvar sql-eval-mode-shell-buffer "")
(make-variable-buffer-local 'sql-eval-mode-shell-buffer)

(defvar sql-eval-mode-style :sqlcmd)
(make-variable-buffer-local 'sql-eval-mode-style)

(defun sql-to-single-line (sql)
  "Given a SQL string, returns a one-line version of that string."
  (replace-regexp-in-string "\n" " "
                            (replace-regexp-in-string "--.*" "" sql)))

(defun sql-eval-prep-input (sql)
  "Modifies the given SQL as appropriate for the current eval style."
  (concat "/* "
          (current-time-string)
          " */ "
          (replace-regexp-in-string "\t"
				    "  "
				    (if (eq sql-eval-mode-style :dosql)
					(sql-to-single-line sql)
				      sql))))

(defun sql-eval-get-separator (product)
  "Given a product, return a separator we can use between statements."
  (cond
   ((or (string= product "ansi")
	(string= product "ms")) "\nGO\n")
   ((string= product "postgres") ";\n")
   (t ";\n")))

(defvar sql-eval-term-processor :term)

(defun sql-eval-send-string (string)
  (cl-case sql-eval-term-processor
    ((:term)
     (term-send-raw-string string)
     (term-send-raw-string "\n"))

    ((:vterm)
     (vterm-send-string string))

    ((:mistty)
     (mistty-send-string string))))

(defun sql-eval-buffer-subset (buf beg end)
  "Send the text in the buffer from `beg` to `end` to SQL eval buffer `buf`"
  (display-buffer buf)
  (save-excursion
    (save-match-data
      (goto-char beg)
      (let ((cur (point)))
        (while (< cur end)
          (goto-char cur)
          (let* ((next-go (re-search-forward "^GO$" nil t))
                         (block-end (min end (if next-go
                                                 (- next-go 2)
                                               end)))
                         (sql (buffer-substring-no-properties cur block-end))
                         (prepped-sql (sql-eval-prep-input sql)))
            (save-window-excursion
              (switch-to-buffer-other-window buf)
	      (sql-eval-send-string prepped-sql)
              (when (eq sql-eval-mode-style :sqlcmd)
              	(sql-eval-send-string (sql-eval-get-separator sql-product))
		))
            (setq cur (if next-go (1+ next-go) block-end))))))))

(defun sql-eval-region (buffer)
  "Send the contents of the region to the *shell* buffer. Strips newlines from the string first.

With a prefix arg, prompts for the buffer to send to."
  (interactive "P")
  (let ((buf (if (and (null buffer) (not (string= "" sql-eval-mode-shell-buffer)))
                sql-eval-mode-shell-buffer
              (read-buffer "Buffer: " "sql-mdev-default" t))))
    (if (use-region-p)
        (sql-eval-buffer-subset buf
                                (region-beginning)
                                (region-end))
      (error "The region is not active - nothing to evaluate"))))

(defun sql-eval-buffer (buffer)
  "Send the contents of the buffer to the *shell* buffer. Strips newlines from the string first.

With a prefix arg, prompts for the buffer to send to."
  (interactive "P")
  (let ((buf (if (and (null buffer) (not (string= "" sql-eval-mode-shell-buffer)))
                sql-eval-mode-shell-buffer
              (read-buffer "Buffer: " "sql-mdev-default" t))))
    (sql-eval-buffer-subset buf
                            (point-min)
                            (point-max))))

(defun sql-eval-defun (buffer)
  "Send the text surrounding point (to the nearest blank line) to the *shell* buffer.

With a prefix arg, prompts for the buffer to send to."
  (interactive "P")
  (let ((buf (if (and (null buffer) (not (string= "" sql-eval-mode-shell-buffer)))
                 sql-eval-mode-shell-buffer
               (read-buffer "Buffer: " "sql-mdev-default" t))))
    (save-excursion
      (save-match-data
        (let* ((p (point))
                       (empty (search-backward-regexp "^\\s-*$" nil t))
                       (beg (if empty (1+ empty) (buffer-end -1)))
                       (_   (goto-char p))
                       (end (or (re-search-forward "^\\s-*$" nil t) (buffer-end 1))))
          (sql-eval-buffer-subset buf beg end))))))

(defun sql-eval-mode-lighter ()
  "Returns the value for the ligther to use when sql-eval-mode is enabled."
  (propertize
   (format " sql-eval[%s]" sql-eval-mode-shell-buffer)
   ;; TODO: make this customizable
   'face '(:foreground "lightblue")))

(make-variable-buffer-local 'sql-eval-mode-shell-buffer)

(defun sql-eval-set-buffer (buffer)
  "Sets the shell buffer that will be used to receive for commands sent from this buffer."
  (interactive "bBuffer:")
  (setq sql-eval-mode-shell-buffer buffer))

(defvar sql-eval-interpreter "zclsql")

(defvar sql-eval-mode-map (make-keymap))
(define-key sql-eval-mode-map (kbd "C-c e") 'sql-eval-region)
(define-key sql-eval-mode-map (kbd "C-c C-r") 'sql-eval-region)
(define-key sql-eval-mode-map (kbd "C-M-x") 'sql-eval-defun)
(define-key sql-eval-mode-map (kbd "C-c C-b") 'sql-eval-set-buffer)

(defvar sql-keywords
  '("A" "ABORT" "ABS" "ABSOLUTE" "ACCESS" "ACTION" "ADA" "ADD" "ADMIN" "AFTER" "AGGREGATE" "ALIAS" "ALL" "ALLOCATE" "ALSO" "ALTER"
    "ALWAYS" "ANALYSE" "ANALYZE" "AND" "ANY" "ARE" "ARRAY" "AS" "ASC" "ASENSITIVE" "ASSERTION" "ASSIGNMENT" "ASYMMETRIC" "AT" "ATOMIC" "ATTRIBUTE"
    "ATTRIBUTES" "AUDIT" "AUTHORIZATION" "AUTO_INCREMENT" "AVG" "AVG_ROW_LENGTH" "BACKUP" "BACKWARD" "BEFORE" "BEGIN" "BERNOULLI" "BETWEEN" "BIGINT" "BINARY" "BIT" "BIT_LENGTH"
    "BITVAR" "BLOB" "BOOL" "BOOLEAN" "BOTH" "BREADTH" "BREAK" "BROWSE" "BULK" "BY" "C" "CACHE" "CALL" "CALLED" "CARDINALITY" "CASCADE"
    "CASCADED" "CASE" "CAST" "CATALOG" "CATALOG_NAME" "CEIL" "CEILING" "CHAIN" "CHANGE" "CHAR" "CHAR_LENGTH" "CHARACTER" "CHARACTER_LENGTH" "CHARACTER_SET_CATALOG" "CHARACTER_SET_NAME" "CHARACTER_SET_SCHEMA"
    "CHARACTERISTICS" "CHARACTERS" "CHECK" "CHECKED" "CHECKPOINT" "CHECKSUM" "CLASS" "CLASS_ORIGIN" "CLOB" "CLOSE" "CLUSTER" "CLUSTERED" "COALESCE" "COBOL" "COLLATE" "COLLATION"
    "COLLATION_CATALOG" "COLLATION_NAME" "COLLATION_SCHEMA" "COLLECT" "COLUMN" "COLUMN_NAME" "COLUMNS" "COMMAND_FUNCTION" "COMMAND_FUNCTION_CODE" "COMMENT" "COMMIT" "COMMITTED" "COMPLETION" "COMPRESS" "COMPUTE" "CONDITION"
    "CONDITION_NUMBER" "CONNECT" "CONNECTION" "CONNECTION_NAME" "CONSTRAINT" "CONSTRAINT_CATALOG" "CONSTRAINT_NAME" "CONSTRAINT_SCHEMA" "CONSTRAINTS" "CONSTRUCTOR" "CONTAINS" "CONTAINSTABLE" "CONTINUE" "CONVERSION" "CONVERT" "COPY"
    "CORR" "CORRESPONDING" "COUNT" "COVAR_POP" "COVAR_SAMP" "CREATE" "CREATEDB" "CREATEROLE" "CREATEUSER" "CROSS" "CSV" "CUBE" "CUME_DIST" "CURRENT" "CURRENT_DATE" "CURRENT_DEFAULT_TRANSFORM_GROUP"
    "CURRENT_PATH" "CURRENT_ROLE" "CURRENT_TIME" "CURRENT_TIMESTAMP" "CURRENT_TRANSFORM_GROUP_FOR_TYPE" "CURRENT_USER" "CURSOR" "CURSOR_NAME" "CYCLE" "DATA" "DATABASE" "DATABASES" "DATE" "DATETIME" "DATETIME_INTERVAL_CODE" "DATETIME_INTERVAL_PRECISION"
    "DAY" "DAY_HOUR" "DAY_MICROSECOND" "DAY_MINUTE" "DAY_SECOND" "DAYOFMONTH" "DAYOFWEEK" "DAYOFYEAR" "DBCC" "DEALLOCATE" "DEC" "DECIMAL" "DECLARE" "DEFAULT" "DEFAULTS" "DEFERRABLE"
    "DEFERRED" "DEFINED" "DEFINER" "DEGREE" "DELAY_KEY_WRITE" "DELAYED" "DELETE" "DELIMITER" "DELIMITERS" "DENSE_RANK" "DENY" "DEPTH" "DEREF" "DERIVED" "DESC" "DESCRIBE"
    "DESCRIPTOR" "DESTROY" "DESTRUCTOR" "DETERMINISTIC" "DIAGNOSTICS" "DICTIONARY" "DISABLE" "DISCONNECT" "DISK" "DISPATCH" "DISTINCT" "DISTINCTROW" "DISTRIBUTED" "DIV" "DO" "DOMAIN"
    "DOUBLE" "DROP" "DUAL" "DUMMY" "DUMP" "DYNAMIC" "DYNAMIC_FUNCTION" "DYNAMIC_FUNCTION_CODE" "EACH" "ELEMENT" "ELSE" "ELSEIF" "ENABLE" "ENCLOSED" "ENCODING" "ENCRYPTED"
    "END" "END-EXEC" "ENUM" "EQUALS" "ERRLVL" "ESCAPE" "ESCAPED" "EVERY" "EXCEPT" "EXCEPTION" "EXCLUDE" "EXCLUDING" "EXCLUSIVE" "EXEC" "EXECUTE" "EXISTING"
    "EXISTS" "EXIT" "EXP" "EXPLAIN" "EXTERNAL" "EXTRACT" "FALSE" "FETCH" "FIELDS" "FILE" "FILLFACTOR" "FILTER" "FINAL" "FIRST" "FLOAT" "FLOAT4"
    "FLOAT8" "FLOOR" "FLUSH" "FOLLOWING" "FOR" "FORCE" "FOREIGN" "FORTRAN" "FORWARD" "FOUND" "FREE" "FREETEXT" "FREETEXTTABLE" "FREEZE" "FROM" "FULL"
    "FULLTEXT" "FUNCTION" "FUSION" "G" "GENERAL" "GENERATED" "GET" "GLOBAL" "GO" "GOTO" "GRANT" "GRANTED" "GRANTS" "GREATEST" "GROUP" "GROUPING"
    "HANDLER" "HAVING" "HEADER" "HEAP" "HIERARCHY" "HIGH_PRIORITY" "HOLD" "HOLDLOCK" "HOST" "HOSTS" "HOUR" "HOUR_MICROSECOND" "HOUR_MINUTE" "HOUR_SECOND" "IDENTIFIED" "IDENTITY"
    "IDENTITY_INSERT" "IDENTITYCOL" "IF" "IGNORE" "ILIKE" "IMMEDIATE" "IMMUTABLE" "IMPLEMENTATION" "IMPLICIT" "IN" "INCLUDE" "INCLUDING" "INCREMENT" "INDEX" "INDICATOR" "INFILE"
    "INFIX" "INHERIT" "INHERITS" "INITIAL" "INITIALIZE" "INITIALLY" "INNER" "INOUT" "INPUT" "INSENSITIVE" "INSERT" "INSERT_ID" "INSTANCE" "INSTANTIABLE" "INSTEAD" "INT"
    "INT1" "INT2" "INT3" "INT4" "INT8" "INTEGER" "INTERSECT" "INTERSECTION" "INTERVAL" "INTO" "INVOKER" "IS" "ISAM" "ISNULL" "ISOLATION" "ITERATE"
    "JOIN" "K" "KEY" "KEY_MEMBER" "KEY_TYPE" "KEYS" "KILL" "LANCOMPILER" "LANGUAGE" "LARGE" "LAST" "LAST_INSERT_ID" "LATERAL" "LEADING" "LEAST" "LEAVE"
    "LEFT" "LENGTH" "LESS" "LEVEL" "LIKE" "LIMIT" "LINENO" "LINES" "LISTEN" "LN" "LOAD" "LOCAL" "LOCALTIME" "LOCALTIMESTAMP" "LOCATION" "LOCATOR"
    "LOCK" "LOGIN" "LOGS" "LONG" "LONGBLOB" "LONGTEXT" "LOOP" "LOW_PRIORITY" "LOWER" "M" "MAP" "MATCH" "MATCHED" "MAX" "MAX_ROWS" "MAXEXTENTS"
    "MAXVALUE" "MEDIUMBLOB" "MEDIUMINT" "MEDIUMTEXT" "MEMBER" "MERGE" "MESSAGE_LENGTH" "MESSAGE_OCTET_LENGTH" "MESSAGE_TEXT" "METHOD" "MIDDLEINT" "MIN" "MIN_ROWS" "MINUS" "MINUTE" "MINUTE_MICROSECOND"
    "MINUTE_SECOND" "MINVALUE" "MLSLABEL" "MOD" "MODE" "MODIFIES" "MODIFY" "MODULE" "MONTH" "MONTHNAME" "MORE" "MOVE" "MULTISET" "MUMPS" "MYISAM" "NAME"
    "NAMES" "NATIONAL" "NATURAL" "NCHAR" "NCLOB" "NESTING" "NEW" "NEXT" "NO" "NO_WRITE_TO_BINLOG" "NOAUDIT" "NOCHECK" "NOCOMPRESS" "NOCREATEDB" "NOCREATEROLE" "NOCREATEUSER"
    "NOINHERIT" "NOLOGIN" "NONCLUSTERED" "NONE" "NORMALIZE" "NORMALIZED" "NOSUPERUSER" "NOT" "NOTHING" "NOTIFY" "NOTNULL" "NOWAIT" "NULL" "NULLABLE" "NULLIF" "NULLS"
    "NUMBER" "NUMERIC" "OBJECT" "OCTET_LENGTH" "OCTETS" "OF" "OFF" "OFFLINE" "OFFSET" "OFFSETS" "OIDS" "OLD" "ON" "ONLINE" "ONLY" "OPEN"
    "OPENDATASOURCE" "OPENQUERY"
    "OPENROWSET" "OPENXML" "OPERATION" "OPERATOR" "OPTIMIZE" "OPTION" "OPTIONALLY" "OPTIONS" "OR" "ORDER" "ORDERING" "ORDINALITY" "OTHERS" "OUT"
    "OUTER" "OUTFILE" "OUTPUT" "OVER" "OVERLAPS" "OVERLAY" "OVERRIDING" "OWNER" "PACK_KEYS" "PAD" "PARAMETER" "PARAMETER_MODE" "PARAMETER_NAME" "PARAMETER_ORDINAL_POSITION" "PARAMETER_SPECIFIC_CATALOG" "PARAMETER_SPECIFIC_NAME"
    "PARAMETER_SPECIFIC_SCHEMA" "PARAMETERS" "PARTIAL" "PARTITION" "PASCAL" "PASSWORD" "PATH" "PCTFREE" "PERCENT" "PERCENT_RANK" "PERCENTILE_CONT" "PERCENTILE_DISC" "PLACING" "PLAN" "PLI" "POSITION"
    "POSTFIX" "POWER" "PRECEDING" "PRECISION" "PREFIX" "PREORDER" "PREPARE" "PREPARED" "PRESERVE" "PRIMARY" "PRINT" "PRIOR" "PRIVILEGES" "PROC" "PROCEDURAL" "PROCEDURE"
    "PROCESS" "PROCESSLIST" "PUBLIC" "PURGE" "QUOTE" "RAID0" "RAISERROR" "RANGE" "RANK" "RAW" "READ" "READS" "READTEXT" "REAL" "RECHECK" "RECONFIGURE"
    "RECURSIVE" "REF" "REFERENCES" "REFERENCING" "REGEXP" "REGR_AVGX" "REGR_AVGY" "REGR_COUNT" "REGR_INTERCEPT" "REGR_R2" "REGR_SLOPE" "REGR_SXX" "REGR_SXY" "REGR_SYY" "REINDEX" "RELATIVE"
    "RELEASE" "RELOAD" "RENAME" "REPEAT" "REPEATABLE" "REPLACE" "REPLICATION" "REQUIRE" "RESET" "RESIGNAL" "RESOURCE" "RESTART" "RESTORE" "RESTRICT" "RESULT" "RETURN"
    "RETURNED_CARDINALITY" "RETURNED_LENGTH" "RETURNED_OCTET_LENGTH" "RETURNED_SQLSTATE" "RETURNS" "REVOKE" "RIGHT" "RLIKE" "ROLE" "ROLLBACK" "ROLLUP" "ROUTINE" "ROUTINE_CATALOG" "ROUTINE_NAME" "ROUTINE_SCHEMA" "ROW"
    "ROW_COUNT" "ROW_NUMBER" "ROWCOUNT" "ROWGUIDCOL" "ROWID" "ROWNUM" "ROWS" "RULE" "SAVE" "SAVEPOINT" "SCALE" "SCHEMA" "SCHEMA_NAME" "SCHEMAS" "SCOPE" "SCOPE_CATALOG"
    "SCOPE_NAME" "SCOPE_SCHEMA" "SCROLL" "SEARCH" "SECOND" "SECOND_MICROSECOND" "SECTION" "SECURITY" "SELECT" "SELF" "SENSITIVE" "SEPARATOR" "SEQUENCE" "SERIALIZABLE" "SERVER_NAME" "SESSION"
    "SESSION_USER" "SET" "SETOF" "SETS" "SETUSER" "SHARE" "SHOW" "SHUTDOWN" "SIGNAL" "SIMILAR" "SIMPLE" "SIZE" "SMALLINT" "SOME" "SONAME" "SOURCE"
    "SPACE" "SPATIAL" "SPECIFIC" "SPECIFIC_NAME" "SPECIFICTYPE" "SQL" "SQL_BIG_RESULT" "SQL_BIG_SELECTS" "SQL_BIG_TABLES" "SQL_CALC_FOUND_ROWS" "SQL_LOG_OFF" "SQL_LOG_UPDATE" "SQL_LOW_PRIORITY_UPDATES" "SQL_SELECT_LIMIT" "SQL_SMALL_RESULT" "SQL_WARNINGS"
   "SQLCA" "SQLCODE" "SQLERROR" "SQLEXCEPTION" "SQLSTATE" "SQLWARNING" "SQRT" "SSL" "STABLE" "START" "STARTING" "STATE" "STATEMENT" "STATIC" "STATISTICS" "STATUS"
    "STDDEV_POP" "STDDEV_SAMP" "STDIN" "STDOUT" "STORAGE" "STRAIGHT_JOIN" "STRICT" "STRING" "STRUCTURE" "STYLE" "SUBCLASS_ORIGIN" "SUBLIST" "SUBMULTISET" "SUBSTRING" "SUCCESSFUL" "SUM"
    "SUPERUSER" "SYMMETRIC" "SYNONYM" "SYSDATE" "SYSID" "SYSTEM" "SYSTEM_USER" "TABLE" "TABLE_NAME" "TABLES" "TABLESAMPLE" "TABLESPACE" "TEMP" "TEMPLATE" "TEMPORARY" "TERMINATE"
    "TERMINATED" "TEXT" "TEXTSIZE" "THAN" "THEN" "TIES" "TIME" "TIMESTAMP" "TIMEZONE_HOUR" "TIMEZONE_MINUTE" "TINYBLOB" "TINYINT" "TINYTEXT" "TO" "TOAST" "TOP"
    "TOP_LEVEL_COUNT" "TRAILING" "TRAN" "TRANSACTION" "TRANSACTION_ACTIVE" "TRANSACTIONS_COMMITTED" "TRANSACTIONS_ROLLED_BACK" "TRANSFORM" "TRANSFORMS" "TRANSLATE" "TRANSLATION" "TREAT" "TRIGGER" "TRIGGER_CATALOG" "TRIGGER_NAME" "TRIGGER_SCHEMA"
    "TRIM" "TRUE" "TRUNCATE" "TRUSTED" "TSEQUAL" "TYPE" "UESCAPE" "UID" "UNBOUNDED" "UNCOMMITTED" "UNDER" "UNDO" "UNENCRYPTED" "UNION" "UNIQUE" "UNKNOWN"
    "UNLISTEN" "UNLOCK" "UNNAMED" "UNNEST" "UNSIGNED" "UNTIL" "UPDATE" "UPDATETEXT" "UPPER" "USAGE" "USE" "USER" "USER_DEFINED_TYPE_CATALOG" "USER_DEFINED_TYPE_CODE" "USER_DEFINED_TYPE_NAME" "USER_DEFINED_TYPE_SCHEMA"
    "USING" "UTC_DATE" "UTC_TIME" "UTC_TIMESTAMP" "VACUUM" "VALID" "VALIDATE" "VALIDATOR" "VALUE" "VALUES" "VAR_POP" "VAR_SAMP" "VARBINARY" "VARCHAR" "VARCHAR2" "VARCHARACTER"
    "VARIABLE" "VARIABLES" "VARYING" "VERBOSE" "VIEW" "VOLATILE" "WAITFOR" "WHEN" "WHENEVER" "WHERE" "WHILE" "WIDTH_BUCKET" "WINDOW" "WITH" "WITHIN" "WITHOUT"
    "WORK" "WRITE" "WRITETEXT" "X509" "XOR" "YEAR" "YEAR_MONTH" "ZEROFILL" "ZONE"))

(define-minor-mode sql-highlight-minor-mode
  "A minor mode for highlighting SQL keywords."
  :init-value nil
  :lighter "highlight"
  :keymap nil
  (when sql-highlight-minor-mode
    (setq font-lock-keywords-case-fold-search t)
    (font-lock-add-keywords nil `((,(regexp-opt sql-keywords 'symbols) . font-lock-keyword-face)))
    (font-lock-fontify-buffer)))

(defvar clsql-keywords
  '())

(defvar clsql-record-separator
  "^\\*+ .*$")

(defvar clsql-keyword-specs
  `((,clsql-record-separator . font-lock-comment-face)
    ("^\\([A-Za-z_]+\\) *:" 1 font-lock-variable-name-face)))

(defun clsql-next-result ()
  "Moves to the next result in clsql output."
  (interactive)
  (re-search-forward clsql-record-separator))

(defun clsql-prev-result ()
  "Moves to the prior result in clsql output."
  (interactive)
  (re-search-backward clsql-record-separator))

(defvar clsql-mode-map (make-keymap))
(define-key clsql-mode-map (kbd "M-n") 'clsql-next-result)
(define-key clsql-mode-map (kbd "M-p") 'clsql-prev-result)
(define-key clsql-mode-map (kbd "q") 'bury-buffer)


(define-minor-mode clsql-minor-mode
  "A minor mode for highlighting cl-sql results and buffers."
  :init-value nil
  :lighter " clsql"
  :keymap clsql-mode-map
  (when clsql-minor-mode
    (setq font-lock-keywords-case-fold-search t)
    (font-lock-add-keywords nil (append `((,(regexp-opt clsql-keywords 'symbols) . font-lock-keyword-face))
					clsql-keyword-specs))
    (font-lock-fontify-buffer)))

(defun clsql-examine-last-result  ()
  "Clones the last results in the current buffer and highlights it assuming it is clsql output."
  (interactive)
  (let* ((prompt (cond
			  ((string= sql-product "postgres")
			   "^[[:alpha:]-]+=>")
			  (t "^[[:alpha:]-]+@[[:alnum:].-]+>")))
		 (b (get-buffer-create (concat (buffer-name) "-" (format-time-string "%m%d-%H%M%S"))))
		 (contents (save-excursion
			     (end-of-buffer)
			     (let* ((end (re-search-backward prompt))
					    (search1 (re-search-backward prompt nil t))
					    (search2 (re-search-forward prompt nil t))
					    (start (if search1 (point) (point-min))))
			       (buffer-substring-no-properties start end)))))
    (pop-to-buffer b)
    (insert contents)
    (beginning-of-buffer)
    (text-mode)
    (read-only-mode t)
    (clsql-minor-mode)
    (sql-highlight-minor-mode)))


(define-minor-mode sql-eval-mode
  "A minor mode for evaluating SQL statements by sending them to a comint buffer."
  :lighter (:eval (sql-eval-mode-lighter)))

(add-hook 'sql-mode-hook
          (lambda ()
            (sql-eval-mode 1)))

(defun sql-eval-create-term ()
  "Create a terminal buffer. Return its name"
  (cl-case sql-eval-term-processor
    ((:term)
     (progn
       (term "/usr/local/bin/bash")
       "*terminal*"))
    ;; TODO: Mistty and vterm if I ever need them
    ))

;; Old. Can be removed once I'm happy with the new setup
(defun db-eval-start-process-vterm (interpreter sql-product system &optional name envs)
  "Starts a shell that actually works with comint mode."
  ;; We need process-connection-type to be nil, or it chokes whenever
  ;; the input exceeds a certain length.
  (let* ((zone (read-string "Zone (mdev): " nil nil "mdev"))
         (deployment (read-string "Deployment (default): " nil nil "default"))
         (user (read-string "User (prod-user): " nil nil "prod-user"))
         (default-name (format "%s-%s-%s%s"
			       system
			       zone
			       deployment
			       (cond ((string= user "sa")
                                      "-sa")
				     ((string= user "readonly")
				      "-readonly")
                                     (""))))
         (name (or name (read-buffer (format "Buffer (%s): " default-name) default-name)))
         (process-connection-type nil)
         (temp-name (symbol-name (gensym)))
         ;; (process (make-comint temp-name "bash" nil "-i"))
         (starred-name (concat "*" temp-name "*"))
         ;; (temp-file (make-temp-file "encrypt" nil nil "throwaway"))
         (continue     (if (get-buffer name)
			 (let ((answer (read-string (format "A buffer named %s already exists. (K)ill and recreate, (s)witch to, or (a)bort? " name))))
			   (cond
			    ((string= answer "k") (progn (kill-buffer name) t))
			    ((string= answer "s") (progn (switch-to-buffer name) nil))
			    (t nil)))
			 t)))
    (when continue 
      (save-window-excursion
	(vterm starred-name))
      (switch-to-buffer-other-window starred-name)
      ;; Override keys that vterm does weird stuff with
      (local-set-key (kbd "M-N") 'candera-next-window)
      (local-set-key (kbd "M-P") 'candera-previous-window)

      (rename-buffer name)
      (sql-set-product sql-product)
      (vterm-set-min-window-width 1000)
      ;; Somehow inf-clojure is setting this variable in my SQL Eval
      ;; buffers, which is screwing things up royally. Clobber it back.
      (make-variable-buffer-local 'comint-input-sender)
      (setq comint-input-sender 'comint-simple-send)
      ;; This is a hack to get gpg-agent to have the keys we need. I
      ;; haven't been able to figure out how to get zerkenv to do it
      ;; correctly on its own when run under emacs
      ;; (epa-decrypt-file "~/dummy.asc" "/dev/null")
      ;; The sleeps give the prompt a chance to fully print, since otherwise we get weird coloring.
      ;; (sleep-for 0.25)
;;       (process-send-string vterm--process "bash -i\n")
      (process-send-string vterm--process (format "bash -i -c 'zerk; emacs-%s-setup --zone %s --deployment-name %s --user %s'\n" system zone deployment user)))))

(defun db-eval-start-process (interpreter sql-product system &optional name envs)
  "Starts a shell that actually works with comint mode."
  ;; We need process-connection-type to be nil, or it chokes whenever
  ;; the input exceeds a certain length.
  (let* ((zone (read-string "Zone (mdev): " nil nil "mdev"))
         (deployment (read-string "Deployment (default): " nil nil "default"))
         (user (read-string "User (prod-user): " nil nil "prod-user"))
         (default-name (format "%s-%s-%s%s"
			       system
			       zone
			       deployment
			       (cond ((string= user "sa")
                                      "-sa")
				     ((string= user "readonly")
				      "-readonly")
                                     (""))))
         (name (or name (read-buffer (format "Buffer (%s): " default-name) default-name)))
         (process-connection-type nil)
         (temp-name (symbol-name (gensym)))
         ;; (process (make-comint temp-name "bash" nil "-i"))
         (starred-name (concat "*" temp-name "*"))
         ;; (temp-file (make-temp-file "encrypt" nil nil "throwaway"))
         (continue     (if (get-buffer name)
			 (let ((answer (read-string (format "A buffer named %s already exists. (K)ill and recreate, (s)witch to, or (a)bort? " name))))
			   (cond
			    ((string= answer "k") (progn (kill-buffer name) t))
			    ((string= answer "s") (progn (switch-to-buffer name) nil))
			    (t nil)))
			 t)))
    (when continue 
      (save-window-excursion
	(switch-to-buffer (sql-eval-create-term))
	(rename-buffer starred-name))
      (switch-to-buffer-other-window starred-name)
      ;; Override keys that vterm does weird stuff with
      (local-set-key (kbd "M-N") 'candera-next-window)
      (local-set-key (kbd "M-P") 'candera-previous-window)

      (rename-buffer name)
      (sql-set-product sql-product)
      ;; (vterm-set-min-window-width 1000)
      ;; Somehow inf-clojure is setting this variable in my SQL Eval
      ;; buffers, which is screwing things up royally. Clobber it back.
      (make-variable-buffer-local 'comint-input-sender)
      (setq comint-input-sender 'comint-simple-send)
      ;; This is a hack to get gpg-agent to have the keys we need. I
      ;; haven't been able to figure out how to get zerkenv to do it
      ;; correctly on its own when run under emacs
      ;; (epa-decrypt-file "~/dummy.asc" "/dev/null")
      ;; The sleeps give the prompt a chance to fully print, since otherwise we get weird coloring.
      ;; (sleep-for 0.25)
      ;;       (process-send-string vterm--process "bash -i\n")
      (save-window-excursion
	(switch-to-buffer name)
	(local-set-key (kbd "C-c C-e") 'clsql-examine-last-result)
	(local-set-key (kbd "C-c e") 'clsql-examine-last-result)
	(sql-eval-send-string (format "bash -i -c 'zerk; emacs-%s-setup --zone %s --deployment-name %s --user %s'\n" system zone deployment user))))))

(defun sql-eval-start-process (interpreter &optional name envs)
  "Starts a shell that actually works with comint mode. Defaults
to `sql-eval-interpreter` for interpreter."
  (interactive "P")
  (let* ((interpreter (if (null interpreter)
			  sql-eval-interpreter
			(read-string "Interpreter: "))))
    (db-eval-start-process interpreter "ms" "sql" name envs)))

(defun itemdb-eval-start-process ()
  "Starts a shell for use with ItemDB."
  (interactive)
  (db-eval-start-process "psql" "postgres" "itemdb"))

(defun duckdb-eval-start-process ()
  "Starts a shell for use with DuckDB."
  (interactive)
  (db-eval-start-process "duckdb" "postgres" "duckdb"))

(define-key sql-mode-map (kbd "C-c s") 'sql-eval-start-process)

;; SQL Org Babel support

(defun org-babel-edit-prep:sql (babel-info)
  "Get an org src buffer ready to edit SQL. Looks for header
variables `:buffer-name` and `:eval-buffer`, which set the name
of the buffer and `sql-eval-mode-shell-buffer` in the Org source
buffer, respectively."
  (let* ((arguments (nth 2 babel-info))
         (buffer-name (alist-get :buffer-name arguments))
         (eval-buffer (alist-get :eval-buffer arguments))
         (sql-product-val (alist-get :engine arguments))
         (style (alist-get :sql-eval-mode-style arguments)))
    (when buffer-name
      (rename-buffer (format "*Org src %s*" buffer-name)))
    (when eval-buffer
      (sql-eval-set-buffer eval-buffer))
    (when sql-product
      (sql-set-product sql-product-val))
    (when style
      (setq sql-eval-mode-style (intern-soft style)))))

(defun org-babel-execute:sql (body params)
  "Execute SQL. This function is called by `org-babel-execute-src-block`."
  (with-temp-buffer
    (insert body)
    (shell-execute )
    (sql-eval-buffer-subset (alist-get :eval-buffer params) (point-min) (point-max))))

(defun buffer-contains (search)
  "Returns true if the buffer contains the regexp `search`, nil otherwise."
  (goto-char (point-min))
  (re-search-forward search nil t))

(defun org-babel-execute:sql (body params)
  "Execute SQL. This function is called by `org-babel-execute-src-block`."
  (save-excursion
    (org-babel-mark-block)
    (let ((sql (buffer-substring (mark) (point))))
      (with-temp-buffer
        (let ((ns (open-network-stream "SQL" (current-buffer) "localhost" 7788)))
          (process-send-string ns sql)
          (process-send-string ns "\nGO\n")
          (while (not (buffer-contains "^:end$"))
            (accept-process-output ns 0.1))
          (delete-process ns)
          (read (buffer-substring-no-properties (point-min) (point-max)))
	  )))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Adzerk stuff
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package pinentry
  :ensure t)

(require 'epa-file)

(setq epa-file-name-regexp "\\.\\(gpg\\)\\|\\(asc\\)\\(~\\|\\.~[0-9]+~\\)?\\'")
(epa-file-enable)
(epa-file-name-regexp-update)

;; Start the pinentry server for use from shells
(pinentry-start)

;; WARNING: Nonsense required:
;; - Uninstall all gpg stuff
;; - brew install gnupg21
;; - brew link --force gnupg21
;; - ln -s /usr/local/bin/gpg2 /usr/local/bin/gpg

;; This is what lets emacs do the password prompt, instead of that
;; weird terminal popup thing. Also need allow-emacs-pinentry in
;; ~/.gnupg/gpg-agent.conf
(setq epa-pinentry-mode 'loopback)

(defun get-adzerk-var (name)
  (save-mark-and-excursion
   (let ((temp-file (make-temp-file "adzerk")))
     (message temp-file)
     (unwind-protect
         (progn
           (epa-decrypt-file "~/.adzerk-defaults.asc" temp-file)
           (with-temp-buffer
             (insert-file-contents temp-file)
             (goto-char 0)
             (re-search-forward (format "^export %s=" (regexp-quote name)))
             (let ((start (point)))
               (end-of-line)
               (buffer-substring start (point)))))
       (delete-file temp-file)))))

(defvar adzerk-api-key-cache nil)

(defun adzerk-api-key ()
  (interactive)
  (or adzerk-api-key-cache
      (setq adzerk-api-key-cache (get-adzerk-var "ADZERK_API_KEY"))))

(defun read-gpg-file-to-string (filename)
  "Decrypt the GPG-encrypted FILENAME and return its contents as a string.
Uses a temporary file and ensures it is deleted afterward."
  (let ((tempfile (make-temp-file "emacs-gpg-decrypt-")))
    (unwind-protect
        (progn
          ;; Decrypt into a temporary buffer
          (with-temp-buffer
            (let ((coding-system-for-read 'binary)) ; ensure no decoding issues
              (epa-decrypt-file filename tempfile))
	    (insert-file-contents tempfile)
            (buffer-string)))
      ;; Always clean up
      (delete-file tempfile))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; mirror-image support
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; Lets you edit images in text in one buffer and see the changes live
;; ;; in another. Source:
;; ;; https://emacs.stackexchange.com/questions/7198/indirect-buffer-in-image-mode-main-buffer-in-text

;; (defun gpc/mirror-buffer (buffer-name &optional more-after-change)
;;   "Create a buffer whose contents will follow the current one's
;; and returns the new buffer.  Runs `more-after-change' after each
;; change if provided.

;; This differs from `clone-indirect-buffer' in that the new buffer
;; is not visiting a file.  It's really just a kludge to support
;; `gpc/mirror-image', which see."
;;   (interactive (list
;;                 (let ((default (concat (buffer-name) "<mirror>")))
;;                   (read-string "Buffer name: " default
;;                                nil nil default))))
;;   (make-local-variable 'after-change-functions)
;;   (make-local-variable 'kill-buffer-hook)
;;   (lexical-let*
;;       ((target-buffer (generate-new-buffer buffer-name))
;;        ;; Give lexical scope to arg
;;        (after-change more-after-change)
;;        (copy-change
;;         #'(lambda(start end old-len)
;;             (let ((inhibit-read-only t))
;;               ;; Quick and dirty: may not be suitable for large buffers.
;;               (copy-to-buffer target-buffer (point-min) (point-max))
;;               (when (functionp after-change)
;;                 (funcall after-change target-buffer))))))

;;     ;; Initialize the target buffer with the source text.
;;     (copy-to-buffer target-buffer (point-min) (point-max))

;;     (add-hook 'after-change-functions copy-change t t)

;;     ;; Cleanup hooks.

;;     ;; Kill the other buffer if the source buffer is closed.
;;     (add-hook 'kill-buffer-hook
;;               #'(lambda () (kill-buffer target-buffer)) t t)

;;     ;; Destroy the change hook if the other buffer is killed.
;;     (with-current-buffer target-buffer
;;       (make-local-variable 'kill-buffer-hook)
;;       (add-hook 'kill-buffer-hook
;;                 #'(lambda ()
;;                     (remove-hook 'after-change-functions copy-change t))
;;                 t t))))

;; (defun gpc/mirror-image ()
;;   "Open an `image-mode' buffer that tracks the content of the
;; current buffer.  Intended for use with svg files."
;;   (interactive)
;;   (image-mode-as-text)
;;   (let* ((buffer-name (concat (buffer-name) "<image>"))
;;          ;; An `image-mode' buffer will switch back to text when its contents
;;          ;; are replaced.  Besides, the image is not updated in-place when the
;;          ;; content changes, so you'd have to toggle back to image-mode anyway.
;;          (after-change '(lambda (buffer)
;;                           (with-current-buffer buffer (image-mode))))
;;          (mirror (gpc/mirror-buffer buffer-name after-change)))
;;     (split-window)
;;     (other-window 1)
;;     (switch-to-buffer buffer-name)
;;     (image-mode)
;;     (other-window 1)))

;; (dir-locals-set-class-variables
;;  'pubconsumer
;;  '((clojure-mode .
;;                  ((use-inf-clojure-program . "nc localhost 51336")
;;                   (inf-clojure-buffer . "pubconsumer-repl")
;;                   (use-inf-clojure . t)))))

;; (dir-locals-set-directory-class
;;  "~/adzerk/pubconsumer/" 'pubconsumer)

(dir-locals-set-class-variables
 'vmt
 '((clojure-mode
    (use-inf-clojure-program . "nc localhost 8728")
    (inf-clojure-buffer . "vmt-repl")
    (use-inf-clojure . t))))

(dir-locals-set-directory-class
 "~/projects/vmt/" 'vmt)

(dir-locals-set-class-variables
 'vmtfx
 '((clojure-mode
    (use-inf-clojure-program . "nc localhost 51363")
    (inf-clojure-buffer . "vmtfx-repl")
    (use-inf-clojure . t))))

(dir-locals-set-directory-class
 "~/projects/vmtfx/" 'vmtfx)

(dir-locals-set-class-variables
 'publisher
 '((clojure-mode .
                 ((use-inf-clojure-program . "nc localhost 5555")
                  (inf-clojure-buffer . "publisher-repl")
                  (use-inf-clojure . t)))))

(dir-locals-set-directory-class
 "~/adzerk/publisher/" 'publisher)

(dir-locals-set-class-variables
 'api-proxy
 '((clojure-mode .
                 ((use-inf-clojure-program . "nc localhost 5555")
                  (inf-clojure-buffer . "api-proxy-repl")
                  (use-inf-clojure . t)))))

(dir-locals-set-directory-class
 "~/adzerk/api-proxy/" 'api-proxy)

(dir-locals-set-class-variables
 'audit-log-writer
 '((clojure-mode .
                 ((use-inf-clojure-program . "nc localhost 9584")
                  (inf-clojure-buffer . "audit-log-writer-repl")
                  (use-inf-clojure . t)))))

(dir-locals-set-directory-class
 "~/adzerk/audit-log-writer/" 'audit-log-writer)

(dir-locals-set-class-variables
 'integration-tests
 '((clojure-mode .
                 ((use-inf-clojure-program . "nc localhost 5272")
                  (inf-clojure-buffer . "integration-tests-repl")
                  (use-inf-clojure . t)))))

(dir-locals-set-directory-class
 "~/adzerk/integration-tests/" 'integration-tests)

(dir-locals-set-class-variables
 'pipeline-sandbox
 '((clojure-mode .
                 ((use-inf-clojure-program . "clojure")
                  (inf-clojure-buffer . "pipeline-sandbox-repl")
                  (use-inf-clojure . t)))))

(dir-locals-set-directory-class
 "~/adzerk/pipeline-sandbox/" 'pipeline-sandbox)

(dir-locals-set-class-variables
 'adset-manager
 '((clojure-mode .
                 ((use-inf-clojure-program . "nc localhost 5555")
                  (inf-clojure-buffer . "adset-manager-repl")
                  (use-inf-clojure . t)))))

(dir-locals-set-directory-class
 "~/adzerk/adset-manager/" 'adset-manager)

(dir-locals-set-class-variables
 'custom-relevancy
 '((clojure-mode .
                 ((use-inf-clojure-program . "nc localhost 5555")
                  (inf-clojure-buffer . "custom-relevancy-repl")
                  (use-inf-clojure . t)))))

(dir-locals-set-directory-class
 "~/adzerk/custom-relevancy/" 'custom-relevancy)


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; image+
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package image+
;;   :ensure t
;;   :bind (:map imagex-sticky-mode-map
;;               ("+" . imagex-sticky-zoom-in)
;;               ("-" . imagex-sticky-zoom-out)
;;               ("g" . imagex-sticky-restore-original)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Edit server - edit in emacs from Chrome
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (require 'edit-server)
;; ;; (edit-server-start)


;; ;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;; ;;
;; ;; ;; Atomic Chrome - edit with Emacs from Chrome
;; ;; ;;
;; ;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (use-package atomic-chrome
;; ;;   :ensure t
;; ;;   :config
;; ;;   (atomic-chrome-start-server))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Miscellaneous customizations
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq confirm-nonexistent-file-or-buffer nil)

;;(load "~/.emacs.d/custom/colors.el")

(add-to-list 'auto-mode-alist '("\\.az$" . java-mode))
(add-to-list 'auto-mode-alist '("\\.scss$" . css-mode))

(setq save-interprogram-paste-before-kill t)

;; First indent, then complete
(setq tab-always-indent 'complete)

(defun clear-tags-tables ()
  "Removes all tags from the active tags lists."
  (interactive)
  (setq tags-table-list '()))

;; This prevents Emacs from creating lockfiles, which prevent two
;; people from editing the same file at the same time. Since my setup
;; is single-user, all this does is occasionally confuse me by telling
;; me a file is locked, and would I like to steal it?
(setq create-lockfiles nil)

(defun align-to-commas ()
  "Aligns regions as if they were a CSV."
  (interactive)
  (let ((buffer-invisibility-spec '()))
    (csv-align-fields nil (region-beginning) (region-end))))

(defun edit-json-string-in-other-buffer ()
  "Opens a temporary buffer and populates it with the contents of
the string at point. Hitting C-c C-c in that buffer will save it
back to the original string."
  (interactive)
  (save-mark-and-excursion
    (let* ((orig (current-buffer))
                   (start (region-beginning))
                   (end (region-end))
                   (contents (buffer-substring-no-properties start end))
		   (finish (lambda ()
                             (interactive)
                             (save-mark-and-excursion
                               (let* ((contents (buffer-substring-no-properties
                                                         (point-min)
                                                         (point-max))))
                                 (switch-to-buffer orig)
                                 (kill-region start end)
                                 (goto-char start)
                                 (insert contents))))))
      (let* ((new-buffer (switch-to-buffer (make-temp-name "json-string")))))
      (insert contents)
      (replace-string "\\n" "")
      (javascript-mode)
      (local-set-key (kbd "C-c C-c") finish)
      (local-set-key (kbd "C-c C-f") finish))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Mac customizations
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar dock-mode nil)

(defun docked-laptop-mode ()
  "When the laptop is connected to my DasKeyboard, different
  bindings work better."
  (interactive)
  ;; (setq ns-command-modifier 'meta)      ; Command key is meta
  (setq ns-command-modifier 'super)     ; Command key is super
  ;; (setq mac-right-option-modifier 'meta)
  (setq mac-right-option-modifier 'hyper)
  (setq mac-right-command-modifier 'meta)
  (setq mac-option-modifier 'meta)
  ;; (setq mac-option-modifier 'super)
  ;; Sadly, doesn't seem to work
  ;; (setq ns-function-modifier 'hyper)
  (setq dock-mode 'docked))

(defun undocked-laptop-mode ()
  "When the laptop isn't connected to my DasKeyboard, different
  bindings work better."
  (interactive)
  ;; (setq ns-command-modifier 'meta)      ; Command key is meta
  (setq ns-command-modifier 'super)     ; Command key is super
  (setq mac-right-option-modifier 'control)
  (setq mac-option-modifier 'meta)
  (setq dock-mode 'undocked))

;; Never really got this to work right
;; (defvar dock-mode-timer
;;   (when (or (string= system-name "valinor")
;;             (string= system-name "valinor.local")
;;             (string= system-name "brightmoon")
;;             (string= system-name "brightmoon.local"))
;;     (run-with-timer
;;      0 
;;      5
;;      (lambda ()
;;        (lexical-let ((currently-undocked (> 2000 (display-pixel-width))))
;;          (when (and (not (eq dock-mode 'undocked))
;;                     currently-undocked)
;;            (undocked-laptop-mode))
;;          (when (and (not (eq dock-mode 'docked))
;;                     (not currently-undocked))
;;            (docked-laptop-mode)))))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Compensate for the fact that I frequently fat-finger C-m instead of
;; ;; C-n by first mapping C-m away from return (which will only work
;; ;; when in a GUI session), and then binding C-m
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; Caused more problems than it solved.
;; ;; (define-key input-decode-map [?\C-m] [C-m])
;; ;; (global-set-key (kbd "<C-m>") 'next-line)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; prog-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package prog-mode
  :hook
  ;; Show glyphless chars
  (prog-mode . glyphless-display-mode)
  )

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; highlight-focus
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (el-get-bundle kriyative/highlight-focus)

;; (use-package highlight-focus
;;   :config
;;   ;; set the background of the mode-line
;;   (setq highlight-focus:face 'default
;;         highlight-focus:face-property :background
;;         highlight-focus:face-property-value "black"))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; floobits
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package floobits
;;   :ensure t)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; blockdiag-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package blockdiag-mode
;;   :ensure t)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; graphviz-dot-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package graphviz-dot-mode
;;   :ensure t)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; org-mind-map
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package org-mind-map
;;   :ensure t
;;   :init (require 'ox-org))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; plantuml-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package plantuml-mode
;;   :ensure t
;;   :config
;;   (progn
;;     (setq plantuml-jar-path "/usr/local/Cellar/plantuml/1.2018.0/libexec/plantuml.jar")
;;     (setq org-plantuml-jar-path "/usr/local/Cellar/plantuml/1.2018.0/libexec/plantuml.jar")
;;     (add-to-list
;;      'org-src-lang-modes '("plantuml" . plantuml))
;;     (org-babel-do-load-languages
;;      'org-babel-load-languages
;;      '((plantuml . t)))))

;; ;; (use-package flycheck-plantuml
;; ;;   :ensure t
;; ;;   :config
;; ;;   (flycheck-plantuml-setup))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; neotree
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (defun neotree-resize-window (&rest _args)
;;     "Resize neotree window.
;; https://github.com/jaypei/emacs-neotree/pull/110"
;;     (interactive)
;;     (neo-buffer--with-resizable-window
;;      (let ((fit-window-to-buffer-horizontally t))
;;        (fit-window-to-buffer))))

;; (use-package neotree
;;   :ensure t
;;   :config
;;   (add-hook 'neo-change-root-hook #'neotree-resize-window)
;;   (add-hook 'neo-enter-hook #'neotree-resize-window))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; php-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package php-mode
;;   :ensure t)


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; web-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package web-mode
;;   :ensure t
;;   :mode "\\.spark\\'")

;; ;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;; ;;
;; ;; ;; interleave-mode
;; ;; ;;
;; ;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; ;; Allows you to take notes on a PDF while reading it in Emacs.

;; ;; (use-package interleave
;; ;;   :ensure t)

;; ;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;; ;;
;; ;; ;; Capture snippet
;; ;; ;;
;; ;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; ;; Credit http://ul.io/nb/2018/04/30/better-code-snippets-with-org-capture/

;; ;; Unfortunately which-function-mode has a bug wherein
;; ;; `which-func-update` will totally bork exiting an ediff mode,
;; ;; forever displaying "selecting deleted buffer" and making Emacs
;; ;; impossible to use.

;; ;; (which-function-mode 1)

;; ;; (defun nb/org-capture-get-src-block-string (major-mode)
;; ;;   "Given a major mode symbol, return the associated org-src block
;; ;; string that will enable syntax highlighting for that language

;; ;; E.g. tuareg-mode will return 'ocaml', python-mode 'python', etc..."

;; ;;   (let ((mm (intern (replace-regexp-in-string "-mode" "" (format "%s" major-mode)))))
;; ;;     (or (car (rassoc mm org-src-lang-modes)) (format "%s" mm))))

;; ;; (defun nb/org-capture-region ()
;; ;;   (interactive)
;; ;;   (let ((code-snippet (buffer-substring-no-properties (mark) (- (point) 1)))
;; ;;         (func-name (which-function))
;; ;;         (file-name (buffer-file-name))
;; ;;         (line-number (line-number-at-pos (region-beginning)))
;; ;;         (org-src-mode (nb/org-capture-get-src-block-string major-mode)))
;; ;;     (kill-new (format
;; ;;                "file:%s::%s
;; ;; In ~%s~:
;; ;; #+BEGIN_SRC %s
;; ;; %s
;; ;; #+END_SRC"
;; ;;                file-name
;; ;;                line-number
;; ;;                func-name
;; ;;                org-src-mode
;; ;;                code-snippet))))

;; ;; ;; ;; Capture Template
;; ;; ;; ("s" "code snippet" entry (file ,(my/org-dir-file "snippets.org"))
;; ;; ;;  "* %?\n%(my/org-capture-code-snippet \"%F\")")

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Load a theme
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Customize it with (customize-create-theme 'candera nil)

(load-theme 'candera t)

;; (use-package haki-theme
;;   :ensure t
;;   :config
;;   (setq haki-region "#2e8b6d"
;; 	;; If you skip setting this, it will use 'default' font.
;; 	haki-heading-font "Maple Mono"
;; 	haki-sans-font "Iosevka Comfy Motion"
;; 	haki-title-font "Impress BT"
;; 	haki-link-font "VictorMono Nerd Font" ;; or Maple Mono looks good
;; 	haki-code-font "Maple Mono") ;; inline code/verbatim (org,markdown..)
;;   (load-theme 'haki t)
;;   (custom-theme-set-faces 'haki
;; 			  '(link ((t (:slant normal))))
;; 			  '(org-priority ((t (:foreground "grey")))))
;;   (set-default-font-size 200))

;; (use-package paganini-theme
;;   :ensure t
;;   :config
;;   (load-theme 'paganini t))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; clubhouse integration
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package dash
;;   :ensure t)

;; (use-package dash-functional
;;   :ensure t)

;; (use-package clubhouse-api
;;   :config
;;   (setq clubhouse-api-team-name "adzerk")
;;   (setq clubhouse-api-default-project "Management")
;;   (setq clubhouse-api-auth-token-path "~/.adzerk/secrets/candera/CLUBHOUSE_API_TOKEN.asc")
;;   (add-hook 'clubhouse-api-story-edit-minor-mode-hook
;;             (lambda ()
;;               (visual-line-mode 1))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Simple line references
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (defun save-line-reference ()
;;   "Saves a reference to the current line (like `foo.clj(23)` to the kill ring.")

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; git-link: link to a line on GitHub
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package git-link
  :ensure t
  :init
  (setq git-link-use-commit t))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; visible-mark: make mark visible in buffers
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (comment
;;  (use-package visible-mark
;;    :ensure t
;;    :init
;;    (defface visible-mark-active ;; put this before (require 'visible-mark)
;;      '((((type tty) (class mono)))
;;        (t (:box "magenta"))) "")
;;    (defface custom-visible-mark-face1
;;      '((((type tty) (class mono)))
;;        (t (:box "light red")))
;;      "Example face which can be customized and added to subsequent face lists.")
;;    (defface custom-visible-mark-face2
;;      '((((type tty) (class mono)))
;;        (t (:box "light green")))
;;      "Example face which can be customized and added to subsequent face lists.")

;;    :config
;;    (global-visible-mark-mode 1)
;;    (setq visible-mark-max 2)
;;    (setq visible-mark-faces `(custom-visible-mark-face1 custom-visible-mark-face2))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Make Tramp faster
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (setq remote-file-name-inhibit-cache nil)
;; (setq vc-ignore-dir-regexp
;;       (format "%s\\|%s"
;;                     vc-ignore-dir-regexp
;;                     tramp-file-name-regexp))
;; (setq tramp-verbose 3)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; ediff
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package ediff
;;   :custom
;;   (ediff-window-setup-function 'ediff-setup-windows-plain) ; No separate frame
;;   (ediff-diff-options "-w")
;;   (ediff-split-window-function 'split-window-horizontally) ; Default to horizontal split
;;   )

;; ;; TODO: disable projectile in tramp buffers if things are still slow. Somehow.

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Paradox: (hopefully) better package UI
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package paradox
;;   :ensure t

;;   :config
;;   (paradox-enable))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; copy-as-format: copy regions of emacs buffers to the kill ring in
;; ;; various formats.
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package copy-as-format
;;   :ensure t)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; github-review: support for reviewing pull requests from within
;; ;; emacs.
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package github-review
;;   :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; forge: pull request support for magit
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package forge
  :ensure t

  :bind
  (:map forge-topic-mode-map
	("r" . forge-topic-set-review-requests)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; multiple-cursors
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package multiple-cursors
  :ensure t
  :config
  (global-set-key (kbd "C-S-c C-S-c") 'mc/edit-lines))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; ggtags
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (use-package ggtags
;; ;;   :ensure t)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; ejc-sql
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; Complexity alert! Requires nREPL, Cider, Lein....
;; ;; (use-package ejc-sql
;; ;;   :ensure t)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; camp-letterize
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://concordia.campintouch.com/v2/login/login.aspx?ReturnUrl=%2f

(defun camp-letterize ()
  "Formats a letter to the kids at camp in a way that's
compatible with the Concordia web sysstem."
  (interactive)
  (unless (region-active-p)
      (let ((prior-point (point)))
	(search-backward "-----------")
	(next-line)
	(beginning-of-line)
	(set-mark (point))
	(goto-char prior-point)
	(search-forward "----------")
	(beginning-of-line)))
  (let ((end-marker (region-end)))
    (kill-ring-save (mark) (point))
    (let ((buffer-name (format "camp-letter-%s.txt" (format-time-string "%F")))
                  (line-count (count-lines (mark) (point)))
                  (chunk-size 45))
      (switch-to-buffer buffer-name)
      (yank)
      (beginning-of-buffer)
      (let ((page-number 1))
        (while (< (point) (point-max))
          (ignore-errors
            (next-line chunk-size)
            (re-search-backward "^$")
            (setq page-number (1+ page-number))
            (insert (format "\n[Continued in part %d]\n\n[Part %d]\n"
                            page-number
                            page-number)))))
      (set-fill-column 10000)
      (beginning-of-buffer)
      (set-mark (point))
      (end-of-buffer)
      (fill-paragraph nil t)
      (beginning-of-buffer)
      (set-mark (point))
      (end-of-buffer)
      (kill-ring-save (mark) (point))
      (message "Buffer saved to kill ring")
      (browse-url "https://concordia.campintouch.com/Email07/"))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Telega - Emacs Telegram client
;; ;;
;; ;; https://github.com/zevlg/telega.el
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ;; (require 'cursor-sensor)
;; ;; (setq load-path (append '("~/projects/telega.el" load-path)))

;; ;; (require 'telega)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; vterm
;; Terminal emulator for emacs via libvterm
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun toggle-vterm-copy-mode ()
  (interactive)
  (if vterm-copy-mode
      (vterm-copy-mode-done nil)
    (vterm-copy-mode 1)))

(defun vterm-clear-all ()
  "Clears both the buffer and the scrollback"
  (interactive)
  (vterm-clear)
  (vterm-clear-scrollback))

(defun vterm-set-min-window-width (min-width)
  "Sets the minimum window width in vterm buffers."
  (interactive "nBuffer size: ")
  (setq-local vterm-min-window-width min-width))

(use-package vterm
  :ensure t
  ;; Maybe I should just set this when I need it.
  ;; :custom
  ;; (vterm-min-window-width 1000 "I can scroll with emacs if I want to.")
  :config
  (make-variable-buffer-local 'global-hl-line-mode)
  (add-hook 'vterm-mode-hook
            (lambda ()
              (setq global-hl-line-mode nil)
	      (global-set-key (kbd "C-c C-t") 'toggle-vterm-copy-mode)
	      (local-set-key (kbd "C-c C-t") 'toggle-vterm-copy-mode)
	      (local-set-key (kbd "M-N") 'candera-next-window)
	      (local-set-key (kbd "M-P") 'candera-previous-window)))

  :bind
  (:map vterm-mode-map
	("C-c C-t" . toggle-vterm-copy-mode)
	("C-c C-l" . vterm-clear-all)
	("C-c C-c" . vterm-send-C-c)
	("M-N" . nil)
	("M-P" . nil)
	("C-c e" . clsql-examine-last-result))
  (:map vterm-copy-mode-map
	("C-c C-t" . toggle-vterm-copy-mode)
	("C-c C-l" . vterm-clear-all)
	("C-c C-c" . vterm-send-C-c)
	("M-N" . nil)
	("M-P" . nil)
	("C-c e" . clsql-examine-last-result)))

(defadvice vterm-copy-mode (after my-vterm-copy-mode-advice (arg) activate)
  "Set the cursor type according to whether we're in copy mode or not."
  (if vterm-copy-mode
      (setq cursor-type 'box)
    (setq cursor-type 'bar)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; gcode-mode
;; ;;
;; ;; http://pixpopuli.blogspot.com/2011/01/syntax-highlighting-for-cnc-g-code.html
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (require 'generic-x)

;; (define-generic-mode gcode-generic-mode
;;   '(";" ("(" . ")"))
;;   (apply 'append
;;          (mapcar #'(lambda (s) (list (upcase s) (downcase s) (capitalize s)))
;;                  '("sub" "endsub" "if" "do" "while" "endwhile" "call" "endif"
;;                    "sqrt" "return" "mod" "eq" "ne" "gt" "ge" "lt" "le" "and"
;;                    "or" "xor" "atan" "abs" "acos" "asin" "cos" "exp"
;;                    "fix" "fup" "round" "ln" "sin" "tan" "repeat" "endrepeat")))
;;   '(; ("\\(;.*\\)" (1 font-lock-comment-face))
;;     ("\\(#<_?[A-Za-z0-9_]+>\\)" (1 font-lock-type-face))
;;     ("\\([NnGgMmFfSsTtOo]\\)" (1 font-lock-function-name-face))
;;     ("\\([XxYyZzAaBbCcUuVvWwIiJjKkPpQqRr]\\)" (1 font-lock-string-face))
;;     ("\\([\-+]?[0-9]*\\.[0-9]+\\)" (1 font-lock-constant-face))
;;     ("\\(#[0-9]+\\)" (1 font-lock-type-face))
;;     ("\\([0-9]+\\)" (1 font-lock-constant-face)))
;;   '("\\.ngc\\'" "\\.gcode\\'" )
;;   nil
;;   "Generic mode for g-code files.")

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; A better json-pretty-print
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (defun candera-json-pretty-print-buffer ()
;;   "Pretty prints the entire buffer"
;;   (interactive)
;;   (shell-command-on-region (point-min) (point-max) "jq ." (current-buffer)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; edit-region-in-other-buffer
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (defun edit-region-in-other-buffer (edit-mode)
;;   "Opens a temporary buffer and populates it with the contents of
;; the region. Hitting C-c C-c in that buffer will save it
;; back to the original string."
;;   (interactive "amode: ")
;;   (save-mark-and-excursion
;;     (lexical-let* ((orig (current-buffer))
;;                    (start (region-beginning))
;;                    (end (region-end))
;;                    (contents (buffer-substring-no-properties start end)))
;;       (switch-to-buffer (make-temp-name "edit-string"))
;;       (eval (list edit-mode))
;;       (use-local-map (if (current-local-map)
;;                          (copy-keymap (current-local-map))
;;                        (make-sparse-keymap)))
;;       (local-set-key (kbd "C-c C-c") (lambda ()
;;                                        (interactive)
;;                                        (save-mark-and-excursion
;;                                          (lexical-let* ((contents (buffer-substring-no-properties
;;                                                                    (point-min)
;;                                                                    (point-max))))
;;                                            (switch-to-buffer orig)
;;                                            (kill-region start end)
;;                                            (goto-char start)
;;                                            (insert contents)))))
;;       (insert contents))))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; lilypond-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (setq load-path (append '("/Applications/LilyPond.app/Contents/Resources/share/emacs/site-lisp/")
;;                         load-path))
;; ;; Copied from /Applications/LilyPond.app/Contents/Resources/share/emacs/site-lisp/lilypond-init.el
;; (autoload 'LilyPond-mode "lilypond-mode" "LilyPond Editing Mode" t)
;; (add-to-list 'auto-mode-alist '("\\.ly$" . LilyPond-mode))
;; (add-to-list 'auto-mode-alist '("\\.ily$" . LilyPond-mode))
;; (add-hook 'LilyPond-mode-hook (lambda () (turn-on-font-lock)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; hyperbole
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package hyperbole
;;   :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; which-key
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun candera-which-key-show-keymap (map)
  "Show the which-key interface for the current mode.

With a prefix arg, prompts for the mode to show."
  (interactive "P")
  (let* ((mode-str (if (null map)
				(symbol-name major-mode)
			      (read-string "Mode: " (symbol-name major-mode))))
		 (mode-map-name  (concat mode-str "-map"))
		 (mode-map-symbol (intern mode-map-name))
		 (mode-map (symbol-value mode-map-symbol)))
    (if (keymapp mode-map) 
	(which-key-show-keymap mode-map-symbol)
      (message "Could not find map %s" mode-map-name))))

(use-package which-key
  :ensure t
  :config
  (which-key-mode 1)
  (global-set-key (kbd "C-c K") 'candera-which-key-show-keymap)
  (global-set-key (kbd "C-c k") 'which-key-show-top-level))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; exec-path-from-shell
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package exec-path-from-shell
  :ensure t
  :config
  (exec-path-from-shell-initialize))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; ag
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package ag
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; coffee-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package coffee-mode
  :ensure t

  ;; TODO: Not sure this works
  :after eglot

  :config
  (add-to-list 'eglot-server-programs '(coffee-mode . ("coffeesense-language-server" "--stdio"))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; bitly-shorten
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun bitly-shorten ()
  "Shortens link at point via bitly."
  (interactive)
  (let ((bounds (thing-at-point-bounds-of-url-at-point)))
    (save-mark-and-excursion
      (shell-command-on-region (car bounds) (cdr bounds) "bitly-shorten"nil t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; define-word
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package define-word
  :ensure t)

(defun flyspell-goto-previous-error ()
  "Go to the previous previously detected error.
In general FLYSPELL-GOTO-NEXT-ERROR must be used after
FLYSPELL-BUFFER."
  (interactive)
  (let ((pos (point))
	(min (point-min)))
    (if (and (eq (current-buffer) flyspell-old-buffer-error)
	     (eq pos flyspell-old-pos-error))
	(progn
	  (if (= flyspell-old-pos-error min)
	      ;; goto end of buffer
	      (progn
		(message "Restarting from end of buffer")
		(goto-char (point-max)))
	    (backward-word 1))
	  (setq pos (point))))
    ;; seek the next error
    (while (and (> pos min)
		(let ((ovs (overlays-at pos))
		      (r '()))
		  (while (and (not r) (consp ovs))
		    (if (flyspell-overlay-p (car ovs))
			(setq r t)
		      (setq ovs (cdr ovs))))
		  (not r)))
      (setq pos (1- pos)))
    ;; save the current location for next invocation
    (setq flyspell-old-pos-error pos)
    (setq flyspell-old-buffer-error (current-buffer))
    (goto-char pos)
    (if (= pos min)
	(message "No more miss-spelled word!"))))

(defun define-previous-erroneous-word ()
  "Print a definition of the most recent previously flagged word,
so we can check to see if flyspell is just lacking a definition."
  (interactive)
  (save-mark-and-excursion
    (flyspell-goto-previous-error)
    (define-word-at-point nil)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; slack mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (defun encrypted-file-contents (path)
;;   (save-mark-and-excursion
;;    (lexical-let ((temp-file (make-temp-file "epa-temp")))
;;      (message temp-file)
;;      (unwind-protect
;;          (progn
;;            (epa-decrypt-file path temp-file)
;;            (lexical-let ((s (with-temp-buffer
;; 			      (insert-file-contents temp-file)
;; 			      (buffer-string))))
;; 	     (delete-file temp-file)
;; 	     s))))))


;; (el-get-bundle yuya373/emacs-slack)
;; ;; (el-get-bundle yuya373/helm-slack) ;; optional
;; ;; (use-package helm-slack :after (slack)) ;; optional

;; (use-package alert
;;   :ensure t)
;; (use-package circe
;;   :ensure t)
;; (use-package oauth
;;   :ensure t)
;; (use-package request
;;   :ensure t)
;; (use-package websocket
;;   :ensure t)

;; ;; Get token following instructions at https://github.com/yuya373/emacs-slack/blob/9fbad25af792d1dee88aae0fc9550bd29dabe269/README.md

;; (use-package slack
;;   :commands (slack-start)
;;   :init
;;   (setq slack-buffer-emojify t) ;; if you want to enable emoji, default nil
;;   (setq slack-prefer-current-team t)
;;   :config
;;   (slack-register-team
;;    :name "Kevel"
;;    :default t
;;    ;; :token (encrypted-file-contents "~/.config/slack-token.asc")
;;    ;; :cookie (encrypted-file-contents "~/.config/slack-cookie.asc")
;;    :subscribed-channels '(teammgmt)
;;    :full-and-display-names t)

;;   ;; (slack-register-team
;;   ;;  :name "test"
;;   ;;  :token "xoxs-yyyyyyyyyy-zzzzzzzzzzz-hhhhhhhhhhh-llllllllll"
;;   ;;  :subscribed-channels '(hoge fuga))

;;   ;; (evil-define-key 'normal slack-info-mode-map
;;   ;;   ",u" 'slack-room-update-messages)
;;   ;; (evil-define-key 'normal slack-mode-map
;;   ;;   ",c" 'slack-buffer-kill
;;   ;;   ",ra" 'slack-message-add-reaction
;;   ;;   ",rr" 'slack-message-remove-reaction
;;   ;;   ",rs" 'slack-message-show-reaction-users
;;   ;;   ",pl" 'slack-room-pins-list
;;   ;;   ",pa" 'slack-message-pins-add
;;   ;;   ",pr" 'slack-message-pins-remove
;;   ;;   ",mm" 'slack-message-write-another-buffer
;;   ;;   ",me" 'slack-message-edit
;;   ;;   ",md" 'slack-message-delete
;;   ;;   ",u" 'slack-room-update-messages
;;   ;;   ",2" 'slack-message-embed-mention
;;   ;;   ",3" 'slack-message-embed-channel
;;   ;;   "\C-n" 'slack-buffer-goto-next-message
;;   ;;   "\C-p" 'slack-buffer-goto-prev-message)
;;   ;;  (evil-define-key 'normal slack-edit-message-mode-map
;;   ;;   ",k" 'slack-message-cancel-edit
;;   ;;   ",s" 'slack-message-send-from-buffer
;;   ;;   ",2" 'slack-message-embed-mention
;;   ;;   ",3" 'slack-message-embed-channel

;; ) 

;; (use-package alert
;;   :commands (alert)
;;   :init
;;   (setq alert-default-style 'notifier))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; jet - pretty print EDN
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun jet ()
  "Pretty print EDN in region"
  (interactive)
  (shell-command-on-region
   (region-beginning)
   (region-end)
   "jet --pretty --edn-reader-opts '{:default tagged-literal}'"
   (current-buffer)
   t
   "*jet error buffer*"
   t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; code-review - magit-like code reviews
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package code-review
;;   :ensure t)

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; sdcv-mode - StarDict dictionary support
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (el-get-bundle gucong/emacs-sdcv)

;; (use-package sdcv-mode)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; edit-with-emacs hammerspoon support
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://github.com/dmgerman/editWithEmacs.spoon

(load-file "~/.hammerspoon/Spoons/editWithEmacs.spoon/hammerspoon.el")


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; eglot - LSP server integration. 
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Disabled 2023-10-09 because it was hanging emacs when opening files via TRAMP 

;; ;; ;; Unfortunately the bundled version of project is old, overrides the
;; ;; ;; one eglot depends on, and does not contain the project-root var.
;; ;; ;; This is a backport workaround from
;; ;; ;; [[here][https://github.com/hlissner/doom-emacs/issues/3269#issuecomment-637945554]]
;; ;; (defun project-root (project)
;; ;;   (car (project-roots project)))

;; (use-package eglot
;;   :ensure t
;;   :config
;;   (add-hook 'clojure-mode-hook
;; 	    (lambda ()
;; 	      (eglot-ensure))))

;; As of [2023-11-02] Breaks paredit

;; Tried again [2025-02-11]. Hopefully better than lsp-bridge
;; 
;; It's built-in now: no need to ensure
(use-package eglot
  :hook
  ((python-mode . eglot-ensure)       ; Python
   (js-mode . eglot-ensure)           ; JavaScript
   (typescript-mode . eglot-ensure)   ; TypeScript
   (c-mode . eglot-ensure)            ; C
   (rust-mode . eglot-ensure)         ; Rust
   (clojure-mode . eglot-ensure)	; Clojure
   )
  :config
  (setq eglot-autoshutdown t) ;; Shutdown unused servers automatically
  ;; (add-to-list 'eglot-server-programs '(python-mode . ("pyright")))
  )

;; I don't like that docstrings show up in the echo area
(use-package eldoc-box
  :ensure t
  :bind
  (:map eglot-mode-map
	("C-h C-b" . eldoc-box-help-at-point)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; corfu - lightweight (supposedly) popup completion
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package corfu
  :ensure t
  ;; Optional customizations
  ;; :custom
  ;; (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  ;; (corfu-quit-at-boundary nil)   ;; Never quit at completion boundary
  ;; (corfu-quit-no-match nil)      ;; Never quit, even if there is no match
  ;; (corfu-preview-current nil)    ;; Disable current candidate preview
  ;; (corfu-preselect 'prompt)      ;; Preselect the prompt
  ;; (corfu-on-exact-match nil)     ;; Configure handling of exact matches

  ;; Enable Corfu only for certain modes. See also `global-corfu-modes'.
  ;; :hook ((prog-mode . corfu-mode)
  ;;        (shell-mode . corfu-mode)
  ;;        (eshell-mode . corfu-mode))

  ;; Recommended: Enable Corfu globally.  This is recommended since Dabbrev can
  ;; be used globally (M-/).  See also the customization variable
  ;; `global-corfu-modes' to exclude certain modes.
  :init
  (global-corfu-mode))

;; A few more useful configurations...
(use-package emacs
  :custom
  ;; TAB cycle if there are only few candidates
  ;; (completion-cycle-threshold 3)

  ;; Enable indentation+completion using the TAB key.
  ;; `completion-at-point' is often bound to M-TAB.
  (tab-always-indent 'complete)

  ;; Emacs 30 and newer: Disable Ispell completion function.
  ;; Try `cape-dict' as an alternative.
  (text-mode-ispell-word-completion nil)

  ;; Hide commands in M-x which do not apply to the current mode.  Corfu
  ;; commands are hidden, since they are not used via M-x. This setting is
  ;; useful beyond Corfu.
  (read-extended-command-predicate #'command-completion-default-include-p))


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; lsp-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package lsp-mode
;;   :ensure t
;;   :init
;;   ;; set prefix for lsp-command-keymap (few alternatives - "C-l", "C-c l")
;;   (setq lsp-keymap-prefix "C-c l")
;;   :hook (;; replace XXX-mode with concrete major-mode(e. g. python-mode)
;;          ;; (clojure-mode . lsp)
;;          ;; if you want which-key integration
;;          (lsp-mode . lsp-enable-which-key-integration))
;;   :commands lsp)

;; ;; optionally
;; (use-package lsp-ui
;;   :ensure t
;;   :commands lsp-ui-mode)
;; ;; if you are helm user
;; ;;(use-package helm-lsp :commands helm-lsp-workspace-symbol)
;; ;; if you are ivy user
;; (use-package lsp-ivy
;;   :ensure t
;;   :commands lsp-ivy-workspace-symbol)

;; (use-package lsp-treemacs
;;   :ensure t
;;   :commands lsp-treemacs-errors-list)

;; ;; optionally if you want to use debugger
;; (use-package dap-mode
;;   :ensure t)

;; ;; Add other languages with dap-LANGUAGE
;; ;; Instructions for Java here: https://emacs-lsp.github.io/dap-mode/page/clojure/
;; (use-package dap-java
;;   :ensure t)

;; ;; optional if you want which-key integration
;; (use-package which-key
;;   :config
;;   (which-key-mode))


;; Alternative formulation from https://emacs-lsp.github.io/lsp-mode/tutorials/clojure-guide/

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; lsp-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package lsp-mode
;;   :ensure t)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; lsp-bridge
;;
;; Supposedly faster LSP client
;;
;; https://github.com/manateelazycat/lsp-bridge
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package yasnippet
;;   :ensure t)

;; (use-package markdown-mode
;;   :ensure t)

;; (defun lsp-bridge-popup-diagnostic ()
;;   "Pops up a diagnostic for an error at point, if any."
;;   (interactive)
;;   (lsp-bridge-diagnostic-maybe-display-error-at-point))

;; (use-package lsp-bridge
;;   :straight '(lsp-bridge :type git :host github :repo "manateelazycat/lsp-bridge"
;;             :files (:defaults "*.el" "*.py" "acm" "core" "langserver" "multiserver" "resources")
;;             :build (:not compile))
;;   :init
;;   (global-lsp-bridge-mode)

;;   :config
;;   (setq lsp-bridge-enable-with-tramp nil)
;;   (setq lsp-bridge-complete-manually t)
;;   (company-mode -1)

;;   :bind
;;   (:map lsp-bridge-mode-map
;; 	("M-." . lsp-bridge-find-def)
;; 	("M-," . lsp-bridge-find-def-return)
;; 	("M-/" . lsp-bridge-popup-complete-menu)
;; 	("s-e" . lsp-bridge-popup-diagnostic)
;; 	("s-n" . lsp-bridge-diagnostic-jump-next)
;; 	("s-p" . lsp-bridge-diagnostic-jump-prev)))


;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; shell-script-mode
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(add-hook 'sh-mode-hook (lambda () (auto-complete-mode 1)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; elfeed
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar my-elfeed-sort-newest-first t
  "Whether to sort elfeed entries newest first.")

(defun my-elfeed-toggle-sort-order ()
  "Toggle between newest-first and oldest-first sorting."
  (interactive)
  (setq my-elfeed-sort-newest-first (not my-elfeed-sort-newest-first))
  (if my-elfeed-sort-newest-first
      (setq elfeed-search-sort-function 
            (lambda (a b) (> (elfeed-entry-date a) (elfeed-entry-date b))))
    (setq elfeed-search-sort-function 
          (lambda (a b) (< (elfeed-entry-date a) (elfeed-entry-date b)))))
  (elfeed-search-update--force)
  (message "Elfeed sort order: %s first" 
           (if my-elfeed-sort-newest-first "newest" "oldest")))

(use-package elfeed
  :ensure t
  :bind (:map elfeed-search-mode-map
	      ("/" . elfeed-search-set-filter)
	      ("s" . my-elfeed-toggle-sort-order))
  :config
  (setq elfeed-search-filter "@6months +unread -washpost")
  (setq elfeed-sort-order "descending")
  (add-hook 'elfeed-show-mode-hook
            (lambda ()
              (display-line-numbers-mode -1))))

(defun my-elfeed-fix-db-issue ()
    "Fix a broken or stuck elfeed setup.

Somtimes elfeed loses its brains and gives an error like 'wrong type argument: plistp blah. This appears to be because something is setting `elfeed-db` to a string. This resets it to nil."
  (interactive)
  (setq elfeed-db nil))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; elfeed-tube
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package elfeed-tube
;;   :ensure t
;;   ;; :straight (:host github :repo "karthink/elfeed-tube")
;;   :after elfeed
;;   :demand t
;;   :config
;;   ;; (setq elfeed-tube-auto-save-p nil) ;; t is auto-save (not default)
;;   ;; (setq elfeed-tube-auto-fetch-p t) ;;  t is auto-fetch (default)
;;   (elfeed-tube-setup)

;;   :bind (:map elfeed-show-mode-map
;;          ("F" . elfeed-tube-fetch)
;;          ([remap save-buffer] . elfeed-tube-save)
;;          :map elfeed-search-mode-map
;;          ("F" . elfeed-tube-fetch)
;;          ([remap save-buffer] . elfeed-tube-save)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; gcode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ===== Mach3 G-code help in Emacs (gcode-mode) ===============================

;; Core dictionary (Mach3 mill/router focus; many lathe codes included but marked)
(defvar gcode-mach3-docs
  '(;; --- Motion / Interp / Planes / Units ---
    ("G0"    . "Rapid positioning")
    ("G00"   . "Rapid positioning (same as G0)")
    ("G1"    . "Linear interpolation (feed move)")
    ("G01"   . "Linear interpolation (feed move)")
    ("G2"    . "CW arc move (I/J/K for center; R for radius)")
    ("G02"   . "CW arc move (I/J/K for center; R for radius)")
    ("G3"    . "CCW arc move (I/J/K for center; R for radius)")
    ("G03"   . "CCW arc move (I/J/K for center; R for radius)")
    ("G4"    . "Dwell (P seconds or X seconds in Mach3)")
    ("G04"   . "Dwell (P seconds or X seconds in Mach3)")
    ("G5"    . "Cubic spline (Mach3 optional/plug-in; often unsupported)")
    ("G17"   . "Select XY plane")
    ("G18"   . "Select ZX plane")
    ("G19"   . "Select YZ plane")
    ("G20"   . "Units: inches")
    ("G21"   . "Units: millimeters")
    ("G28"   . "Return to machine home (via optional intermediate in G91)")
    ("G28.1" . "Home axis/axes (Mach3: execute homing for specified axes)")
    ("G30"   . "Return to secondary reference position")
    ("G40"   . "Cancel cutter radius compensation (CRC)")
    ("G41"   . "CRC left of path (requires D/tool dia table)")
    ("G41.1" . "Dynamic CRC left using specified D value")
    ("G42"   . "CRC right of path (requires D/tool dia table)")
    ("G42.1" . "Dynamic CRC right using specified D value")
    ("G43"   . "Apply tool length offset (H#). Z moves are to tool tip.")
    ("G43.1" . "Set tool length offset to given value directly (Z comp)")
    ("G49"   . "Cancel tool length compensation")
    ("G52"   . "Local coordinate system shift (temporary work offset)")
    ("G53"   . "Move in machine coordinates (non-modal)")
    ("G54"   . "Work offset 1")
    ("G55"   . "Work offset 2")
    ("G56"   . "Work offset 3")
    ("G57"   . "Work offset 4")
    ("G58"   . "Work offset 5")
    ("G59"   . "Work offset 6")
    ("G59.1" . "Extended work offset 7 (Mach3)")
    ("G59.2" . "Extended work offset 8 (Mach3)")
    ("G59.3" . "Extended work offset 9 (Mach3)")
    ("G61"   . "Exact stop mode (no blending at corners)")
    ("G61.1" . "Exact path mode (Mach3)")
    ("G64"   . "Constant velocity mode (path blending)")
    ("G68"   . "Coordinate rotation (Mach3; A = angle, about current origin)")
    ("G69"   . "Cancel coordinate rotation")
    ("G70"   . "[Lathe] Finish cycle or inch units (Fanuc). Mach3 mill: N/A.")
    ("G71"   . "[Lathe] Roughing cycle or mm units (Fanuc). Mach3 mill: N/A.")
    ("G73"   . "High-speed peck drilling cycle")
    ("G80"   . "Cancel canned cycle")
    ("G81"   . "Drill (simple) canned cycle")
    ("G82"   . "Counterbore (drill with dwell) canned cycle")
    ("G83"   . "Peck drilling canned cycle")
    ("G84"   . "Right-hand tapping cycle (requires sync / rigid tapping config)")
    ("G85"   . "Bore, feed in / feed out")
    ("G86"   . "Bore, feed in / spindle stop / rapid out")
    ("G88"   . "Bore, manual dwell / manual retract (rarely used)")
    ("G89"   . "Bore with dwell, feed in / feed out")
    ("G90"   . "Absolute distance mode (programmed coords are absolute)")
    ("G91"   . "Incremental distance mode")
    ("G91.1" . "Arc center mode: I/J/K incremental (Mach3 default)")
    ("G92"   . "Set current position (coord system shift)")
    ("G92.1" . "Cancel G92 offsets")
    ("G92.2" . "Suspend G92 (store), set shift to zero")
    ("G92.3" . "Restore previously suspended G92")
    ("G94"   . "Feed rate: units per minute")
    ("G95"   . "Feed rate: units per revolution (Mach3 supports with spindle)")
    ("G96"   . "[Lathe] Constant surface speed (CSS)")
    ("G97"   . "[Lathe] Cancel CSS; use RPM")
    ("G98"   . "Canned cycle return to initial level")
    ("G99"   . "Canned cycle return to R level")
    ;; --- Probing (Mach3) ---
    ("G31"   . "Probe move (stop on trip). Axes with distances move at F.")
    ;; --- Misc / Overrides / Subroutines ---
    ("M0"    . "Program stop")
    ("M00"   . "Program stop")
    ("M1"    . "Optional stop (executes if optional stop enabled)")
    ("M01"   . "Optional stop (executes if optional stop enabled)")
    ("M2"    . "Program end")
    ("M02"   . "Program end")
    ("M3"    . "Spindle on clockwise (S = RPM)")
    ("M03"   . "Spindle on clockwise (S = RPM)")
    ("M4"    . "Spindle on counter-clockwise")
    ("M04"   . "Spindle on counter-clockwise")
    ("M5"    . "Spindle stop")
    ("M05"   . "Spindle stop")
    ("M6"    . "Tool change (T# must be set)")
    ("M06"   . "Tool change (T# must be set)")
    ("M7"    . "Mist coolant on (if configured)")
    ("M07"   . "Mist coolant on (if configured)")
    ("M8"    . "Flood coolant on")
    ("M08"   . "Flood coolant on")
    ("M9"    . "Coolant off")
    ("M09"   . "Coolant off")
    ("M30"   . "Program end and rewind")
    ("M48"   . "Enable feed/speed overrides")
    ("M49"   . "Disable feed/speed overrides")
    ("M98"   . "Call subprogram (P=sub id, L=repeat)")
    ("M99"   . "Return from subprogram / loop to start in subs")
    ;; --- Parameters / Notes (not codes but helpful) ---
    ("I"     . "Arc center X or incremental X distance (with G2/G3)")
    ("J"     . "Arc center Y or incremental Y distance (with G2/G3)")
    ("K"     . "Arc center Z or incremental Z distance (with G2/G3)")
    ("R"     . "Arc radius (alternative to IJK); canned-cycle R-plane")
    ("P"     . "Dwell seconds (G4); subprogram ID (M98); canned-cycle params")
    ("Q"     . "Peck depth (e.g., G83)")
    ("F"     . "Feed rate (G94 units/min, G95 units/rev)")
    ("S"     . "Spindle speed (RPM)")
    ("T"     . "Tool number")
    ("H"     . "Tool length offset register (for G43/G43.1)")
    ("D"     . "Diameter offset register (for G41/G42)")
    )
  "Alist mapping Mach3 G/M codes (strings) to short descriptions.")

(defun gcode-mach3--normalize-token (tok)
  "Normalize TOK like \"G01\" -> \"G1\"; keep decimals, upcase."
  (when tok
    (let* ((u (upcase tok))
           (m (string-match "\\`\\([GMT]\\)0*\\([0-9]+\\)\\(\\.[0-9]+\\)?\\'" u)))
      (if m
          (concat (match-string 1 u)
                  (number-to-string (string-to-number (match-string 2 u)))
                  (or (match-string 3 u) ""))
        u))))

(defun gcode-mach3--code-at-point ()
  "Return G/M/T code token at point like G1, G91.1, M3, T6, or parameter I/J/K/R/P."
  (save-excursion
    (let ((sym (thing-at-point 'symbol t)))
      ;; If point isn't on the token, try scanning around
      (or (and sym
               (when (string-match-p "\\`[GMTgmt][0-9]+\\(\\.[0-9]+\\)?\\'\\|\\`[IJKRPFSDHTD]\\'" sym)
                 sym))
          (progn
            (skip-chars-backward "A-Za-z0-9._")
            (when (looking-at "[GMTgmt][0-9]+\\(\\.[0-9]+\\)?\\|[IJKRPFSDHTD]")
              (match-string 0)))))))

(defun gcode-mach3-lookup (token)
  "Lookup TOKEN in `gcode-mach3-docs' with normalization and fallbacks."
  (let* ((norm (gcode-mach3--normalize-token token)))
    (or (cdr (assoc norm gcode-mach3-docs))
        (cdr (assoc (upcase token) gcode-mach3-docs)))))

(defun gcode-mach3-describe-at-point ()
  "Echo a short Mach3 description for the code/param at point."
  (interactive)
  (let* ((tok (gcode-mach3--code-at-point))
         (desc (and tok (gcode-mach3-lookup tok))))
    (if desc
        (message "%s — %s" (gcode-mach3--normalize-token tok) desc)
      (message "No Mach3 doc for token at point."))))

(defun gcode-mach3-describe (code)
  "Prompt for a code (e.g., G43, M3, G83) and show its description."
  (interactive
   (list (completing-read "Mach3 code: "
                          (delete-dups (mapcar #'car gcode-mach3-docs))
                          nil t)))
  (let* ((norm (gcode-mach3--normalize-token code))
         (desc (gcode-mach3-lookup code)))
    (if desc
        (message "%s — %s" norm desc)
      (message "No Mach3 doc for %s" norm))))

;; Eldoc integration: show help automatically in minibuffer
(defun gcode-mach3-eldoc ()
  (let* ((tok (gcode-mach3--code-at-point))
         (desc (and tok (gcode-mach3-lookup tok))))
    (when desc
      (format "%s — %s" (gcode-mach3--normalize-token tok) desc))))

(defun gcode-mach3-eldoc-setup ()
  (setq-local eldoc-documentation-function #'gcode-mach3-eldoc)
  (eldoc-mode 1)
  ;; Handy key to describe token under cursor:
  (local-set-key (kbd "C-c h") #'gcode-mach3-describe-at-point)
  ;; And a prompt-based describe:
  (local-set-key (kbd "C-c H") #'gcode-mach3-describe))

(use-package gcode
  :vc (:url "https://github.com/jasapp/gcode-emacs" :rev :newest)
  :config (eldoc-box-hover-at-point-mode 1)
  :mode (("\\.tap)?$" . gcode-mode)
	 ("\\.TAP)?$" . gcode-mode))
  :hook (gcode-mode . gcode-mach3-eldoc-setup))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; multi-vterm
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package multi-vterm
;;   :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; json-navigator
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Augments json tree navigation
(use-package tree-mode
  :ensure t)

(use-package json-navigator
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; org-remark
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package org-remark
  :ensure t

  :pin gnu

  :config
  (org-remark-global-tracking-mode +1)
  (define-key global-map (kbd "C-c n m") #'org-remark-mark)

  :bind
  (:map org-remark-mode-map
	("C-c n o" . #'org-remark-open)
	("C-c n ]" . #'org-remark-view-next)
	("C-c n [" . #'org-remark-view-prev)
	("C-c n r" . #'org-remark-remove)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; org-table-wrap
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Display-only word-wrapping of Org tables wider than the window. Not
;; enabled automatically yet; try it with `M-x org-table-wrap-mode'.
;; To enable everywhere: (add-hook 'org-mode-hook #'org-table-wrap-mode)
(use-package org-table-wrap
  :vc (:url "https://github.com/benthamite/org-table-wrap")
  :commands (org-table-wrap-mode global-org-table-wrap-mode)
  :config
  ;; The package only draws a rule where the Org source has an hline.
  ;; Insert one between every pair of data rows, so it's obvious where
  ;; a wrapped cell ends and the next row begins.
  (defun candera/org-table-wrap-row-separators (args)
    (let (rows)
      (dolist (row (car args))
        (when (and rows
                   (not (eq row 'hline))
                   (not (eq (car rows) 'hline)))
          (push 'hline rows))
        (push row rows))
      (cons (nreverse rows) (cdr args))))
  (advice-add 'org-table-wrap--build-display-string
              :filter-args #'candera/org-table-wrap-row-separators)

  ;; With point inside a table the package shows the raw, unwrapped
  ;; source, which `visual-line-mode' (and visual-fill-column's narrow
  ;; text area) would otherwise break across lines. Truncate instead
  ;; while point is in a table, and go back to wrapping when it leaves.
  ;; visual-fill-column's right margin is dead space for truncation, so
  ;; also let the text area span the whole window while in a table.
  (defun candera/org-table-wrap-truncate-in-table ()
    (when visual-line-mode
      (let ((in-table (and (org-at-table-p) t)))
        (unless (eq in-table truncate-lines)
          (setq-local truncate-lines in-table)
          (when (bound-and-true-p visual-fill-column-mode)
            (if in-table
                (setq-local visual-fill-column-width most-positive-fixnum)
              (kill-local-variable 'visual-fill-column-width))
            (visual-fill-column-adjust))))))
  ;; The wrapped table is an invisible overlay, and `next-line' treats
  ;; invisible text as one unit, so moving into a table from above
  ;; lands at its very end (and from below, at its very start).
  ;; Reveal the raw table just before such a move so point enters it
  ;; normally, at the same column.
  (defun candera/org-table-wrap-reveal-before-move ()
    (when (memq this-command '(next-line previous-line))
      (let ((down (eq this-command 'next-line)))
        (when (if down
                  (= (save-excursion (end-of-visual-line) (point))
                     (line-end-position))
                (= (save-excursion (beginning-of-visual-line) (point))
                   (line-beginning-position)))
          (let ((target (if down (line-beginning-position 2) (line-beginning-position))))
            (dolist (entry org-table-wrap--overlays)
              (when (= target (if down
                                  (org-table-wrap--overlay-entry-beg entry)
                                (org-table-wrap--overlay-entry-end entry)))
                (org-table-wrap--remove-overlay-at
                 (org-table-wrap--overlay-entry-beg entry)
                 (org-table-wrap--overlay-entry-end entry)))))))))
  ;; Re-wrapping a table temporarily moves point to it and forces a
  ;; redisplay to measure it. If the table is above the window, that
  ;; scrolls the window to it, and the next redisplay scrolls back with
  ;; point at the top line. Re-wrapping happens whenever the window is
  ;; resized, which includes our margin changes on entering a table,
  ;; so keep the window where it was.
  (defun candera/org-table-wrap-keep-window-start (fn &rest args)
    (let* ((win (get-buffer-window (current-buffer)))
           (start (and win (window-start win)))
           (vscroll (and win (window-vscroll win t))))
      (unwind-protect
          (apply fn args)
        (when (and win
                   (window-live-p win)
                   (eq (window-buffer win) (current-buffer)))
          (set-window-start win start t)
          (set-window-vscroll win vscroll t)))))
  (advice-add 'org-table-wrap--process-table
              :around #'candera/org-table-wrap-keep-window-start)
  (add-hook 'org-table-wrap-mode-hook
            (lambda ()
              (if org-table-wrap-mode
                  (progn
                    (add-hook 'post-command-hook
                              #'candera/org-table-wrap-truncate-in-table nil t)
                    (add-hook 'pre-command-hook
                              #'candera/org-table-wrap-reveal-before-move nil t))
                (remove-hook 'post-command-hook
                             #'candera/org-table-wrap-truncate-in-table t)
                (remove-hook 'pre-command-hook
                             #'candera/org-table-wrap-reveal-before-move t)
                (when visual-line-mode
                  (setq-local truncate-lines nil)
                  (when (bound-and-true-p visual-fill-column-mode)
                    (kill-local-variable 'visual-fill-column-width)
                    (visual-fill-column-adjust)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; mdwt (markdown wrapped tables)
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The Markdown counterpart of org-table-wrap: display-only
;; word-wrapping of pipe tables wider than the window, with in-grid
;; editing. Enabled in every `markdown-mode' buffer (and `gfm-mode',
;; which derives from it); toggle per buffer with `M-x mdwt-mode'.
(use-package mdwt
  :vc (:url "https://github.com/cmoxiv/md-wrap-tables" :rev :newest)
  :commands (mdwt-mode mdwt-toggle-source mdwt-refresh)
  :hook (markdown-mode . mdwt-mode)
  :config
  ;; mdwt sizes tables to `window-body-width', but `display-line-numbers'
  ;; draws inside the body, so tables came out a few columns too wide and
  ;; their rows got soft-wrapped. Leave room for the line numbers. Only
  ;; applies while mdwt returns the full body width, so this is a no-op
  ;; once the package accounts for line numbers itself (PR sent upstream).
  (defun candera/mdwt-avail-minus-line-numbers (avail)
    (let ((win (get-buffer-window (current-buffer) t)))
      (if (and win
               display-line-numbers
               (= avail (- (window-body-width win) mdwt-margin)))
          (- avail (ceiling (with-selected-window win
                              (line-number-display-width 'columns))))
        avail)))
  (advice-add 'mdwt--avail :filter-return
              #'candera/mdwt-avail-minus-line-numbers)
  ;; Cells are edited in the rendered grid, so the raw source is only
  ;; shown after `mdwt-toggle-source'. While it is, `visual-line-mode'
  ;; (and visual-fill-column's narrow text area) would soft-wrap the
  ;; raw table lines, so truncate instead and let the text area span
  ;; the window, as for org-table-wrap. Restored when the table is
  ;; re-rendered, which mdwt does on its own when point leaves it.
  (defun candera/mdwt-truncate-when-revealed ()
    (when visual-line-mode
      (let ((revealed (and mdwt--revealed t)))
        (unless (eq revealed truncate-lines)
          (setq-local truncate-lines revealed)
          (when (bound-and-true-p visual-fill-column-mode)
            (if revealed
                (setq-local visual-fill-column-width most-positive-fixnum)
              (kill-local-variable 'visual-fill-column-width))
            (visual-fill-column-adjust))))))
  (add-hook 'mdwt-mode-hook
            (lambda ()
              (if mdwt-mode
                  ;; Append, so it runs after mdwt's own post-command
                  ;; hook has updated `mdwt--revealed'.
                  (add-hook 'post-command-hook
                            #'candera/mdwt-truncate-when-revealed t t)
                (remove-hook 'post-command-hook
                             #'candera/mdwt-truncate-when-revealed t)
                (when visual-line-mode
                  (setq-local truncate-lines nil)
                  (when (bound-and-true-p visual-fill-column-mode)
                    (kill-local-variable 'visual-fill-column-width)
                    (visual-fill-column-adjust)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; dictionary-search (built in)
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Uses the 1913 Webster edition, advocated here:
;; https://irreal.org/blog/?p=10867
(setq dictionary-server "dict.org")

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; wc-mode
;;
;; Running count of words in buffer
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package wc-mode
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; visual-fill-column
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Usually you use this with visual-line-mode
(use-package visual-fill-column
  :ensure t
  :config
  (add-hook 'visual-line-mode-hook #'visual-fill-column-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; asciidoc mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package adoc-mode
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; org-roam
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package org-roam
;;   :ensure t
;;   :config
;;   (org-roam-db-autosync-enable)
;;   (require 'org-roam-protocol))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; log4j-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package log4j-mode
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; logview
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package logview
  :ensure t
  :config
  (make-variable-buffer-local 'datetime-timezone)
  (setq datetime-timezone  "Amerca/New_York")
  (setq logview-additional-submodes
	'(("format"
	   (format . "TIMESTAMP [THREAD] LEVEL NAME {} ")
	   (levels . "SLF4J")
	   (timestamp)
	   (aliases)))))

(defun logview-json-follow-mode-next ()
  "Move to next log message and disply it in the popup buffer."
  (interactive)
  (logview-next-entry)
  (let ((b (current-buffer))
		(exists (get-buffer "log-message")))
    (save-mark-and-excursion
      (set-mark (point))
      (end-of-line)
      (kill-ring-save (point) (mark))
      (pop-to-buffer "log-message")
      (unless exists
	(javascript-mode))
      (beginning-of-buffer)
      (yank)
      (set-mark (point))
      (end-of-buffer)
      (kill-region (point) (mark))
      (unwind-protect
	  (json-pretty-print-buffer))
      (beginning-of-buffer)
      (transient-mark-mode -1))
    (pop-to-buffer b)))

(defvar logview-json-follow-mode-map (make-keymap))

(define-key logview-json-follow-mode-map (kbd "n") 'logview-json-follow-mode-next)

(define-minor-mode logview-json-follow-mode
  "A minor mode for following the current log message when
navigating a logview buffer."
  :keymap logview-json-follow-mode-map)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; grammarly
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Doesn't work with TRAMP because Ubuntu 18 is too old

;; (use-package lsp-grammarly
;;   :ensure t
;;   :hook (text-mode . (lambda ()
;;                        (require 'lsp-grammarly)
;;                        (lsp))))  ; or lsp-deferred

;; (use-package flycheck-grammarly
;;   :ensure t)

(use-package langtool
  :ensure t
  :config
  ;; (setq langtool-language-tool-jar "/Users/candera/bin/languagetool/languagetool-commandline.jar")
  ;;(setq langtool-language-tool-server-jar "  ~/bin/languagetool/languagetool-server.jar")
  (setq langtool-language-tool-server-jar "/opt/homebrew/opt/languagetool/libexec/languagetool-server.jar")
  )

;; (use-package langtool-popup
;;   :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; mistty
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; 2023-10-15 doesn't work. Filed https://github.com/szermatt/mistty/issues/9

(use-package mistty
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Tengwar (Elvish) face
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; M-x buffer-face-set tengwar-annatar
(make-face 'tengwar-annatar)
(set-face-font 'tengwar-annatar "-*-Tengwar Annatar-regular-normal-normal-*-*-*-*-*-p-0-iso10646-1")


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Orderless
;; 
;; Provides completion without regard to order. The trick here is to
;; use space instead of dash in e.g. M-x completion. So type `M-x org
;; table insert`, not `M-x org-table-insert` to match everything with
;; those words regardless of order.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; I didn't like the way it messed up fuzzy matching

;; (use-package orderless
;;   :ensure t
;;   :custom
;;   (completion-styles '(initials orderless basic))
;;   (completion-category-overrides '((file (styles fuzzy basic partial-completion))))
;;   :config
;;   (setq ivy-re-builders-alist '((t . orderless-ivy-re-builder)))
;;   (add-to-list 'ivy-highlight-functions-alist '(orderless-ivy-re-builder . orderless-ivy-highlight)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Yeetube
;;
;; YouTube integration in Emacs
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package yeetube
  :ensure t
  :config
  (setf yeetube-display-thumbnails t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; clojure-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun inf-clojure-eval-ns-defun ()
  "Evaluates the top-level at point in the namespace of its buffer."
  (interactive)
  (save-mark-and-excursion
    (mark-defun)
    (let ((expr (buffer-substring-no-properties (point) (mark)))
		  (ns (clojure-find-ns)))
      (inf-clojure--send-string inf-clojure-buffer (format "(in-ns '%s)" ns))
      (inf-clojure--send-string inf-clojure-buffer expr)
      (inf-clojure--send-string inf-clojure-buffer "(in-ns 'user)"))))

(defun clojure-pretty-print-region ()
  "Pretty-prints the region. Requires use of external tool `jet`."
  (interactive)
  (shell-command-on-region (region-beginning) (region-end) "jet --pretty" :replace t))

(use-package clojure-mode
  :ensure t
  :bind
  :config
  (when (fboundp 'lsp-bridge-mode)
    (lsp-bridge-mode 1))

  :bind
  (:map clojure-mode-map
	("C-M-z" . inf-clojure-eval-ns-defun)
	("M-/" . complete-tag)
	("C-M-/" . hippie-expand)
	("s-n" . flymake-goto-next-error)
	("s-p" . flymake-goto-prev-error)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; typescript-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package typescript-mode
  :ensure t
  :config
  (setq typescript-indent-level 2))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; casual-dired: Interactive menu for dired
;;
;; http://yummymelon.com/devnull/announcing-casual-dired---an-opinionated-porcelain-for-the-emacs-file-manager.html
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package casual-dired
  :ensure t
  :bind
  (:map dired-mode-map
	("C-o" . casual-dired-tmenu)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Eat: emulate a terminal
;;
;; https://codeberg.org/akib/emacs-eat
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package eat
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; auto-package-update: update packages on startup
;;
;; https://github.com/rranelli/auto-package-update.el
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Slows startup down way too much
;; (use-package auto-package-update
;;   :ensure t
;;   :config
;;   (setq auto-package-update-delete-old-versions t)
;;   (setq auto-package-update-hide-results t)
;;   (auto-package-update-maybe))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; pdf-tools : view and edit PDFs
;;
;; https://github.com/vedang/pdf-tools
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; I had to do this to get installation to work:
;; https://github.com/politza/pdf-tools/issues/480#issuecomment-491440988

;; Later, this:
;;
;; export PKG_CONFIG_PATH=/opt/homebrew/lib/pkgconfig:$(brew --prefix libffi)/lib/pkgconfig/
;; /Users/candera/.emacs.d/elpa/pdf-tools-20240429.407/build/server/autobuild -i /Users/candera/.emacs.d/elpa/pdf-tools-20240429.407/

;; At some point, this also became necessary

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; # Make a per-user pkgconfig dir
;; mkdir -p ~/.pkgconfig

;; # Fill in a minimal bzip2.pc using Homebrew’s paths
;; BREW_BZ2_PREFIX="$(brew --prefix bzip2)"
;; cat > ~/.pkgconfig/bzip2.pc <<'EOF'
;; prefix=__PREFIX__
;; exec_prefix=${prefix}
;; libdir=${exec_prefix}/lib
;; includedir=${prefix}/include

;; Name: bzip2
;; Description: bzip2 compression library (Homebrew shim)
;; Version: 1.0.8
;; Libs: -L${libdir} -lbz2
;; Cflags: -I${includedir}
;; EOF

;; # Substitute the prefix
;; sed -i.bak "s#__PREFIX__#${BREW_BZ2_PREFIX}#g" ~/.pkgconfig/bzip2.pc
;; rm -f ~/.pkgconfig/bzip2.pc.bak

;; # Ensure pkg-config can see it (prepend is safest)
;; export PKG_CONFIG_PATH="$HOME/.pkgconfig:${PKG_CONFIG_PATH}"

;; # (Optional) also add common Homebrew pkgconfig dirs
;; export PKG_CONFIG_PATH="$(brew --prefix)/lib/pkgconfig:$(brew --prefix)/share/pkgconfig:${PKG_CONFIG_PATH}"
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Put that in e.g. /tmp/mkpc.sh then run `source /tmp/mkpc.sh` and then compile

;; [2026-01-15] I did all the above and put it into ~/bin/pdf-tools-rebuild. Just run that.

(use-package pdf-tools
  :ensure t

  :config
  (pdf-tools-install t)

  :hook
  (pdf-tools-enabled . (lambda ()
			 (display-line-numbers-mode -1)
			 (when iedit-mode
			   (iedit-done)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; wgrep-ag: writable ag results
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package wgrep-ag
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; casual-calc - menu system for calc
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package casual-calc
  :ensure t

  :bind
  (:map calc-mode-map
	("?" . casual-calc-tmenu)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Ultra-scroll: smooth mouse scrolling
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Prereq: evaluate `(package-vc-install '(ultra-scroll :vc-backend Git :url  "https://github.com/jdtsmith/ultra-scroll"))`

(use-package ultra-scroll
  ;:load-path "~/code/emacs/ultra-scroll" ; if you git clone'd instead of package-vc-install
  :init
  ;; scroll-margin must stay 0: ultra-scroll doesn't support a margin,
  ;; and with tall images redisplay can't keep point N lines from both
  ;; edges, so point bounces up and down. scroll-preserve-screen-position
  ;; fights tall images the same way (the preserved screen row lands
  ;; inside the image), so leave it at its default of nil.
  (setq scroll-conservatively 101 ; important!
        scroll-margin 0 ; important: scroll-margin>0 not supported by ultra-scroll
        scroll-error-top-bottom t) ; move point to the buffer boundary before signaling a scrolling error.
  :config
  (ultra-scroll-mode 1))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; term-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Built-in, no need for ensuring

(defun term-clear-to-beginning ()
  "Clears a term mode buffer from beginning of current line to top of buffer."
  (interactive)
  (save-excursion 
    (move-beginning-of-line nil)
    (push-mark)
    (beginning-of-buffer)
    (kill-region (point) (mark))))

;; Line mode
(define-key term-mode-map (kbd "C-c C-l") 'term-clear-to-beginning)

;; Char mode
(define-key term-raw-map (kbd "C-c C-l") 'term-clear-to-beginning)
(define-key term-raw-map (kbd "M-N") 'candera-next-window)
(define-key term-raw-map (kbd "M-P") 'candera-previous-window)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; gcmh - Garbage Collection Magic Hack
;;   Runs more GC when idle
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package gcmh
  :ensure t
  :config
  (gcmh-mode 1))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; fold-region
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun fold-region ()
  "Hides region using outline-minor-mode."
  (interactive)
  (unless outline-minor-mode
    (outline-minor-mode 1))
  (outline-flag-region (region-beginning) (region-end) t))

(defun unfold-region ()
  "Hides region using outline-minor-mode."
  (interactive)
  (unless outline-minor-mode
    (outline-minor-mode 1))
  (outline-flag-region (region-beginning) (region-end) nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; diff-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Fix some keys
(define-key diff-mode-map (kbd "M-N") 'candera-next-window)
(define-key diff-mode-map (kbd "M-P") 'candera-previous-window)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; expand-region : expands region around point by incrementally larger
;; units of text
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package expand-region
  :ensure t

  :config
  (global-set-key (kbd "C-=") 'er/expand-region))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Aider.el - AI assistive coding
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (use-package aider
;;   :ensure t
;;   :config
;;   ;; For latest claude sonnet model
;;   ;; (setq aider-args '("--model" "sonnet" "--no-auto-accept-architect"))
;;   ;; (setenv "ANTHROPIC_API_KEY" anthropic-api-key)
;;   ;; Or chatgpt model
;;   (setq aider-args '("--model" "o4-mini" "--no-auto-commits"))
;;   (setenv "OPENAI_API_KEY" (read-gpg-file-to-string "~/.config/openapi-api-key.asc"))
;;   ;; Or gemini model
;;   ;; (setq aider-args '("--model" "gemini-exp"))
;;   ;; (setenv "GEMINI_API_KEY" <your-gemini-api-key>)
;;   ;; Or use your personal config file
;;   ;; (setq aider-args `("--config" ,(expand-file-name "~/.aider.conf.yml")))
;;   ;; ;;
;;   ;; Optional: Set a key binding for the transient menu
;;   (global-set-key (kbd "C-c a") 'aider-transient-menu))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; ace-jump-mode
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package ace-jump-mode
  :ensure t
  :config
  (global-set-key (kbd "C-c C-j") 'ace-jump-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; tramp-rclone
;;
;; Use rclone to open remote files like on S3
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; claude-code-ide.el
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; C-/ is undo-tree-undo everywhere else in Emacs, but it is useless in a
;; ghostel buffer: `buffer-undo-list' is disabled there, and ghostty's key
;; encoder emits nothing at all for ctrl+/ once a program turns on the Kitty
;; keyboard protocol (Claude Code does), so the keypress vanishes. Send the C0
;; undo byte instead — 0x1f is what Claude Code binds as chat:undo and what
;; readline/zle treat as undo, and it survives both key-encoding modes.
(defun candera-ghostel-send-undo ()
  "Send the terminal undo key (C-_, 0x1f) to the ghostel terminal."
  (interactive)
  (ghostel-send-string "\C-_"))

;; Claude Code's TUI runs on the terminal's alternate screen, which has no
;; scrollback of its own — the app handles PageUp/PageDown itself and scrolls
;; its own transcript. An Apple wireless keyboard has no PageUp/PageDown keys,
;; so send the xterm escape sequences (ESC [ 5 ~ / ESC [ 6 ~) directly rather
;; than relying on physical keys. Mirrors Emacs's own C-v/M-v scroll direction.
(defun candera-ghostel-send-page-down ()
  "Send the terminal PageDown key to the ghostel terminal."
  (interactive)
  (ghostel-send-string "\e[6~"))

(defun candera-ghostel-send-page-up ()
  "Send the terminal PageUp key to the ghostel terminal."
  (interactive)
  (ghostel-send-string "\e[5~"))

;; Let `C-c C-v'/`C-c M-v' repeat with a bare `C-v'/`M-v' afterward, the same
;; way `repeat-mode' lets `C-x o o o' cycle windows. `:repeat t' tags both
;; commands' `repeat-map' property automatically.
(defvar-keymap candera-ghostel-scroll-repeat-map
  :repeat t
  "C-v" #'candera-ghostel-send-page-down
  "M-v" #'candera-ghostel-send-page-up)

;; `ghostel-next-prompt'/`ghostel-previous-prompt' (OSC 133) don't apply here:
;; `claude' is a full-screen TUI, not a shell, and never emits OSC 133 prompt
;; markers. Worse: unlike an ordinary shell, Claude Code's TUI runs on the
;; terminal's alternate screen (see the PageUp/PageDown comment above), and
;; ghostel mirrors only the CURRENT screen of an alt-screen program into the
;; buffer, not accumulated scrollback -- confirmed by sending a real PageUp
;; to a live session and watching the buffer's contents get overwritten with
;; older, previously-absent text rather than growing. So searching the
;; buffer alone -- what an earlier version of this command did -- only ever
;; finds a match if it happens to already be on screen. Finding an
;; arbitrarily-old message instead requires paging the live TUI backward,
;; screen by screen, until Claude Code's echo of it (a line starting with
;; "❯ ") actually gets painted into the buffer.
(defconst candera-ghostel-jump-to-last-input-max-pages 300
  "Safety cap on how many screens `candera-ghostel-jump-to-last-input'
pages backward before giving up.")

(defconst candera-ghostel-jump-to-last-input-settle-timeout 2.0
  "Max seconds `candera-ghostel--wait-for-redraw' waits for a screen to
stop changing before giving up and proceeding with whatever is there.")

(defun candera-ghostel--find-arrived-input ()
  "Return the buffer position of the LAST \"❯ \"-prefixed line in the
current ghostel screen -- Claude Code's echo of a submitted message --
or nil if there isn't one. Searches backward from the bottom of the
screen rather than forward from the top, so that when a screen
contains more than one submitted message, this finds the one closest
to the live tail (the most recent one reachable at this paging depth)
rather than the oldest one on screen.

Every submitted message rendered via scrollback (as opposed to the
live tail) gets the same dim, low-contrast face -- (:foreground
\"#505050\" :background \"#373737\") -- with no distinguishable
\"arrived\" version; two earlier attempts at filtering on that face,
or waiting longer for it to change, were both confirmed wrong by
direct testing. What DOES distinguish a match worth landing on --
see `candera-ghostel--find-arrived-input-p' -- is whether Claude Code
is still showing it as a sticky reminder pinned to the screen's top
line, which it does for as long as you're scrolled anywhere within
that message's own (possibly very long, e.g. autonomous-mode) response,
regardless of the dim styling."
  (save-excursion
    (goto-char (point-max))
    (when (re-search-backward "^❯ " nil t)
      (match-beginning 0))))

(defun candera-ghostel--top-line-p (pos)
  "Return non-nil if POS is on the current buffer's first line."
  (save-excursion (goto-char pos) (= (line-number-at-pos) 1)))

(defun candera-ghostel--match-line-text (pos)
  "Return the full text of the line at POS, for comparing whether two
matches found on different screens are the same submitted message."
  (save-excursion
    (goto-char pos)
    (buffer-substring-no-properties (line-beginning-position) (line-end-position))))

(defun candera-ghostel--find-arrived-input-p (&optional exclude-text)
  "Return the position `candera-ghostel--find-arrived-input' finds,
but only once it's no longer pinned to the screen's top line, and
(when EXCLUDE-TEXT is given) its line text doesn't match EXCLUDE-TEXT.

Confirmed directly (Craig watching it happen, and describing it
precisely): Claude Code pins whatever you most recently typed to the
screen's very first line as a sticky reminder while you're scrolled
anywhere within that message's own response -- which, in an
autonomous/auto-mode session, can span hundreds of screens of
unattended agent work. The reminder is identical, unchanging, dim
text no matter how many of those screens you page through; it only
moves off line 1 (with genuinely earlier content now above it) once
you've scrolled back far enough to reach where that message actually
occurred. A match still pinned to line 1 is therefore not a real
arrival -- keep paging instead of stopping on it. (The one exception,
the session's literal first command, can never move off line 1 since
nothing precedes it; `candera-ghostel-jump-to-last-input' handles that
separately by detecting when paging further stops changing the
screen at all.)

EXCLUDE-TEXT lets a repeated invocation keep going past whichever
message the previous invocation already landed on, to find an earlier
one, rather than just landing on the same one again -- see
`candera-ghostel--last-jump-text'."
  (let ((found (candera-ghostel--find-arrived-input)))
    (and found
         (not (candera-ghostel--top-line-p found))
         (not (and exclude-text
                    (equal exclude-text (candera-ghostel--match-line-text found))))
         found)))

(defun candera-ghostel--wait-for-redraw (before)
  "Wait for ghostel's async redraw pipeline to reflect input sent to
the terminal. BEFORE is the buffer's content just prior to sending,
captured by the caller. Returns non-nil once the buffer has changed
from BEFORE (plus one short additional pause in case that change is
itself still mid-transition), or nil if it never changes at all
within `candera-ghostel-jump-to-last-input-settle-timeout' -- meaning
the input had no effect (e.g. there's no more scrollback above to
reveal).

Only requires a single post-change confirmation, not a matching pair
of consecutive reads -- correctness here comes from
`candera-ghostel--find-arrived-input-p' checking screen *position*
across repeated pages, which tolerates a little visual noise from a
not-fully-settled frame, so there's no need to pay for the extra
round-trip a stricter stability check would cost on every single
page. Comparing only to BEFORE (captured by the caller prior to
sending), rather than to whatever the first poll happens to see,
avoids a poll that lands before ghostel's redraw timer has fired at
all being mistaken for \"no effect\"."
  (let ((deadline (+ (float-time) candera-ghostel-jump-to-last-input-settle-timeout))
        (changed nil))
    (while (and (not changed) (< (float-time) deadline))
      (if (process-live-p ghostel--process)
          (accept-process-output ghostel--process 0.1)
        (sit-for 0.1))
      (unless (equal (buffer-substring-no-properties (point-min) (point-max)) before)
        (setq changed t)))
    (when changed
      (if (process-live-p ghostel--process)
          (accept-process-output ghostel--process 0.1)
        (sit-for 0.1)))
    changed))

(defvar-local candera-ghostel--last-jump-text nil
  "Line text `candera-ghostel-jump-to-last-input' last landed on in
this buffer, so a repeated invocation can page past it to an earlier
message instead of landing on the same one again.")

(defun candera-ghostel-jump-to-last-input ()
  "Jump to your most recent submitted message in a Claude Code ghostel
buffer, paging the live TUI backward one screen at a time (up to
`candera-ghostel-jump-to-last-input-max-pages') until Claude Code
stops showing it as a sticky top-line reminder and it's genuinely
on-screen -- see `candera-ghostel--find-arrived-input-p'. Freezes the
view there via the read-only mode picked by
`ghostel-prompt-navigation-input-mode' (same as
`ghostel-previous-prompt') so it doesn't snap back to the live tail if
Claude is still producing output.

Repeating the command right after itself (`last-command') keeps
paging past whichever message it landed on last time to find an
earlier one, rather than restarting fresh and landing on the same
message again -- unavoidably just as slow as the first jump, since
switching back to live mode to send more PageUps snaps the terminal's
own scroll position back to the live tail; there's no way to resume
mid-scrollback across separate invocations.

Stops early if paging further stops changing the screen at all --
meaning there's nothing above to reveal, i.e. the sticky reminder is
for the session's literal first command -- and accepts whatever match
is present at that point even though it's still on the top line."
  (interactive)
  (let ((exclude (when (eq last-command 'candera-ghostel-jump-to-last-input)
                    candera-ghostel--last-jump-text)))
    (ghostel-semi-char-mode)
    (let ((pages 0) (stuck nil))
      (while (and (not (candera-ghostel--find-arrived-input-p exclude))
                  (not stuck)
                  (< pages candera-ghostel-jump-to-last-input-max-pages))
        (let ((before (buffer-substring-no-properties (point-min) (point-max))))
          (ghostel-send-string "\e[5~")
          (unless (candera-ghostel--wait-for-redraw before)
            (setq stuck t)))
        (setq pages (1+ pages))
        (when (zerop (mod pages 25))
          (message "candera-ghostel-jump-to-last-input: still looking (page %d)..." pages)))
      (ghostel--enter-readonly-input-mode ghostel-prompt-navigation-input-mode)
      ;; Re-search fresh rather than reusing a position found before the mode
      ;; switch above: entering read-only mode can itself trigger one more
      ;; redraw, and a position computed against the screen just before that
      ;; redraw could land somewhere else entirely once it lands. Take
      ;; whatever match is present here regardless of top-line/exclude
      ;; status: either the loop above already confirmed it qualifies, or
      ;; paging further stopped changing anything (nothing precedes it) and
      ;; this is the best available answer.
      (let ((found (candera-ghostel--find-arrived-input)))
        (unless found
          (user-error "No previous input found in %d screens of scrollback"
                      candera-ghostel-jump-to-last-input-max-pages))
        (setq candera-ghostel--last-jump-text (candera-ghostel--match-line-text found))
        (goto-char found)
        (recenter)))))

(use-package ghostel
  :ensure t
  :custom
  ;; Keep the native module outside package.el's `elpa/ghostel-<version>'
  ;; tree. Otherwise a package reinstall/upgrade can delete or overwrite
  ;; the module file while it's still mmap'd into a running Emacs (see
  ;; `ghostel-module-directory''s docstring) -- that's what was causing
  ;; the recurring "native module not found" re-download prompts.
  (ghostel-module-directory (expand-file-name "ghostel-module/" user-emacs-directory))
  ;; Keys listed here are skipped when `ghostel--rebuild-semi-char-keymap'
  ;; populates the semi-char keymap, so they fall through to the global map.
  ;; M-N / M-P are candera-next-window / candera-previous-window. C-/ falls
  ;; through to the `ghostel-mode-map' binding below. C-s / M-w are kept so
  ;; isearch and kill-ring-save work over the terminal's own text (Claude
  ;; Code's chat:stash and chat:workflowKeywordToggle are remapped off them in
  ;; ~/.claude/keybindings.json).
  (ghostel-keymap-exceptions '("C-c" "C-x" "C-u" "C-h" "M-x" "M-:" "C-\\"
                               "M-N" "M-P" "C-/" "C-s" "M-w"))
  ;; Claude's TUI (and other full-screen programs) ask the terminal for a block
  ;; cursor via DECSCUSR, and ghostel faithfully mirrors that into
  ;; `cursor-type'. Ignore the request so the global bar cursor wins.
  (ghostel-ignore-cursor-change t)
  :custom-face
  ;; The `ghostel-color-*' faces seed the terminal's 16-slot palette; they
  ;; default to the `ansi-color-*' faces, whose blues (blue2 / blue1) are
  ;; unreadable against a dark background. Run `ghostel-sync-theme' after
  ;; changing these — the palette is pushed into the native terminal, so
  ;; already-painted cells keep their old color until they repaint.
  ;;
  ;; That said, it's not clear this does anything. I changed the theme in
  ;; claude code itself, which means these might not be getting picked
  ;; up. Going to leave it for now and come back to it if I have more
  ;; readability problems.
  (ghostel-color-blue ((t (:foreground "#4a90d9"))))
  (ghostel-color-bright-blue ((t (:foreground "#7aa2f7"))))
  :bind
  ;; `ghostel-mode-map' is the parent of `ghostel-semi-char-mode-map', so this
  ;; is what the C-/ exception above falls through to.
  (:map ghostel-mode-map
        ("C-/" . candera-ghostel-send-undo)
        ("C-c C-v" . candera-ghostel-send-page-down)
        ("C-c M-v" . candera-ghostel-send-page-up)
        ("C-c C-u" . candera-ghostel-jump-to-last-input)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Dock badge
;;
;; Shows a small dot on Emacs's Dock icon whenever a Claude
;; notification (agent-shell or claude-code-ide, below) is pending,
;; and clears it once the last one is dismissed. Shared by both
;; use-package blocks, so it's defined here rather than inside either
;; one's :config, where load order could leave it undefined when the
;; other block's handlers run.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar candera/dock-badge-groups (make-hash-table :test 'equal)
  "Hash table of pending Claude notifications, keyed by notification
group (see `candera/agent-shell--notify-group'). Each value is a plist
of :buffer, :title, :message, and :time -- the badge clears once the
last entry is gone, and `candera/list-pending-notifications' uses the
rest to describe and jump to each one.")

(defun candera/dock-badge-set (label)
  "Set Emacs's Dock badge to LABEL; an empty string clears it.
Runs via `do-applescript' rather than shelling out to `osascript', so
the script executes inside this Emacs process -- that makes `current
application' in the AppleScript resolve to Emacs itself, which is
what lets it reach its own `NSDockTile' via AppleScriptObjC."
  (do-applescript
   (format "use framework \"AppKit\"
use scripting additions
tell current application
  (its NSApplication's sharedApplication)'s dockTile's setBadgeLabel:\"%s\"
end tell" label)))

(defun candera/dock-badge-add (group &optional buffer title message)
  "Record GROUP as a pending notification and show the badge dot.
BUFFER, TITLE, and MESSAGE are stored so
`candera/list-pending-notifications' can describe and jump to it."
  (puthash group (list :buffer buffer :title title :message message
                        :time (current-time))
           candera/dock-badge-groups)
  (candera/dock-badge-set "●"))

(defun candera/dock-badge-remove (group)
  "Clear GROUP's pending notification; clear the badge if none remain."
  (remhash group candera/dock-badge-groups)
  (when (zerop (hash-table-count candera/dock-badge-groups))
    (candera/dock-badge-set "")))

(defun candera/dock-badge--live-entries ()
  "Return pending notifications as an alist of (GROUP . PLIST), most
recent first, dropping (and forgetting) any whose buffer has since
been killed."
  (let (dead live)
    (maphash (lambda (group info)
               (if (buffer-live-p (plist-get info :buffer))
                   (push (cons group info) live)
                 (push group dead)))
             candera/dock-badge-groups)
    (dolist (group dead)
      (candera/dock-badge-remove group))
    (sort live (lambda (a b)
                 (time-less-p (plist-get (cdr b) :time)
                              (plist-get (cdr a) :time))))))

(defun candera/goto-notification-buffer (buffer)
  "Switch to BUFFER, raising and focusing its frame if it's visible
there, or showing it in the selected window otherwise."
  (if-let* ((window (get-buffer-window buffer 'visible)))
      (progn
        (raise-frame (window-frame window))
        (select-frame-set-input-focus (window-frame window))
        (select-window window))
    (switch-to-buffer buffer)))

(defun candera/list-pending-notifications ()
  "Prompt for one of the buffers with a pending Claude notification and
jump to it, dismissing that notification (and its terminal-notifier
alert and Dock badge, if it's the last one pending). Defaults to the
most recently fired notification."
  (interactive)
  (let ((entries (candera/dock-badge--live-entries)))
    (unless entries
      (user-error "No pending Claude notifications"))
    (let* ((candidates
            (mapcar (lambda (entry)
                      (let* ((info (cdr entry))
                             (buffer (plist-get info :buffer)))
                        (cons (format "%s: %s%s"
                                      (buffer-name buffer)
                                      (plist-get info :title)
                                      (if (plist-get info :message)
                                          (format " (%s)" (plist-get info :message))
                                        ""))
                              entry)))
                    entries))
           (default (caar candidates))
           (choice (completing-read (format-prompt "Pending notification" default)
                                     candidates nil t nil nil default)))
      (let* ((entry (cdr (assoc choice candidates)))
             (group (car entry))
             (buffer (plist-get (cdr entry) :buffer)))
        (candera/goto-notification-buffer buffer)
        (candera/agent-shell--remove-notification group)))))

(global-set-key (kbd "s-i") #'candera/list-pending-notifications)

(use-package claude-code-ide
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el"
       :rev :newest)
  :custom
  (claude-code-ide-terminal-backend 'ghostel)
  ;; Start conservatively: Claude otherwise may evaluate Elisp directly.
  (claude-code-ide-enable-execute-code nil)
  :bind
  ("C-c C-'" . claude-code-ide-menu)
  :config
  (claude-code-ide-emacs-tools-setup)
  ;; Line numbers are meaningless in Claude's terminal UI and just add
  ;; visual noise, but `global-display-line-numbers-mode' (see
  ;; `init.el') turns them on everywhere by default, so opt this
  ;; buffer back out. Matched by buffer name rather than restricting
  ;; to `claude-code-ide' buffers via some other means because
  ;; `ghostel-mode' is a general terminal mode also used outside
  ;; claude-code-ide.
  (add-hook 'ghostel-mode-hook
            (lambda ()
              (when (string-prefix-p "*claude-code[" (buffer-name))
                (display-line-numbers-mode -1))))
  ;; Workaround for https://github.com/manzaltu/claude-code-ide.el/pull/217:
  ;; claude-code-ide-mcp-http-server--dispatch signals 'json-rpc-error for
  ;; unrecognized MCP methods (e.g. resources/list, prompts/list, ping), but
  ;; that condition is never registered with `define-error'. An unregistered
  ;; error symbol isn't a subclass of `error', so the surrounding
  ;; condition-case's (error ...) handler doesn't catch it, and it escapes the
  ;; process filter as "peculiar error: -32601, ...". Registering it here
  ;; makes it a proper `error' subclass so the existing handler catches it and
  ;; sends a real JSON-RPC error response instead. Once PR 217 merges, upstream
  ;; will register it before this :config form runs, so the check below will
  ;; skip re-registering and log that this shim can be deleted.
  (if (get 'json-rpc-error 'error-conditions)
      (message "claude-code-ide: json-rpc-error already registered upstream; remove the workaround in init.el")
    (define-error 'json-rpc-error "JSON-RPC Error" 'error))
  ;; Desktop notifications when Claude needs input, mirroring the
  ;; agent-shell notification setup below. claude-code-ide has no ACP
  ;; event stream (it just drives the CLI in a terminal buffer), so we
  ;; get "needs input" signals from the CLI's own Notification/Stop
  ;; hooks in ~/.claude/settings.json instead of a subscribe-to API.
  (defun candera/claude-code-ide--find-session-buffer (cwd)
    "Return the claude-code-ide session buffer covering CWD.
Matches the session whose `project-dir' is CWD itself or an ancestor
of it -- not only an exact match. The hook payload's CWD is the CLI
process's actual working directory, which isn't reliably the project
root: a claude-code-ide terminal can end up with its shell CWD at
whatever subdirectory was current when the session was created or
resumed, and every hook fired from that process then reports CWD as
that subdirectory for the session's whole lifetime. An exact-match
lookup against `project-dir' silently returns nil in that case --
no error, just no buffer and so no notification, which is how this
went unnoticed: see `claude-code-ide-mcp--sessions-for-project',
which this deliberately doesn't call. When more than one session's
`project-dir' matches (nested projects, or several live instances of
the same project), prefers the longest (most specific) matching
directory, then the most recently used -- same ambiguity
`claude-code-ide--resolve-session' falls back on.

Was originally written against `claude-code-ide--processes', a flat
dir->process hash table that the package has since replaced with a
session-struct registry (`claude-code-ide-mcp--sessions') supporting
multiple named instances per project; the old variable no longer
exists, which silently broke this (see `with-demoted-errors' below)."
    (let* ((target (file-name-as-directory (expand-file-name cwd)))
           (best nil)
           (best-dir nil))
      (maphash
       (lambda (_id session)
         (let ((dir (file-name-as-directory
                     (expand-file-name (claude-code-ide-mcp-session-project-dir session)))))
           (when (and (string-prefix-p dir target)
                      (or (null best-dir)
                          (> (length dir) (length best-dir))
                          (and (= (length dir) (length best-dir))
                               (> (or (claude-code-ide-mcp-session-last-used session) 0)
                                  (or (claude-code-ide-mcp-session-last-used best) 0)))))
             (setq best session
                   best-dir dir))))
       claude-code-ide-mcp--sessions)
      (when best
        (let ((buffer (claude-code-ide-mcp-session-buffer best)))
          (and (buffer-live-p buffer) buffer)))))
  (defvar candera/claude-code-ide-notify-focus-delay 2
    "Seconds to wait before rechecking focus for a `Stop' notification.
Checking `candera/agent-shell--buffer-focused-p' synchronously, right when
the hook fires, races a user who glances at the claude-code-ide window to
check progress: caught \"focused\" in that instant, the notification gets
suppressed even though they've looked away again a moment later. Waiting
this long and rechecking avoids that -- see
`candera/claude-code-ide-handle-hook'.")

  ;; Called from the Claude Code Notification/Stop hooks in
  ;; ~/.claude/settings.json via emacsclient. The hook's JSON payload is
  ;; passed as an extra positional arg after the --eval form, which
  ;; Emacs's server protocol makes available here via
  ;; `server-eval-args-left' -- same trick the old claude-code.el hook
  ;; wiring used (see `claude-code-handle-hook'). HOOK-TYPE is "Stop" or
  ;; the Notification hook's "permission_prompt" matcher value -- see
  ;; settings.json, which routes each matcher to its own emacsclient
  ;; call so we don't have to sniff the JSON payload to tell them
  ;; apart. The "idle_prompt" matcher (fires periodically -- interval
  ;; undocumented -- while a turn has ended and nothing new has
  ;; happened) is deliberately NOT wired here: notifying on it turned
  ;; out to be pure noise, since a finished/blocked task is exactly
  ;; what `Stop'/`permission_prompt' already cover.
  (defvar candera/claude-code-ide-hook-log-buffer "*claude-code-ide-hook-log*"
    "Name of the buffer `candera/claude-code-ide--hook-log' appends to.")
  (defvar candera/claude-code-ide-hook-log-max-lines 500
    "Trim `candera/claude-code-ide-hook-log-buffer' to roughly this many lines.")
  (defun candera/claude-code-ide--hook-log (format-string &rest args)
    "Append a timestamped line to `candera/claude-code-ide-hook-log-buffer'.
This exists so a notification that never shows up can be diagnosed after
the fact: each hook invocation logs what it received and what it decided
(notified / suppressed because focused / no matching session), which
`*Messages*' alone never recorded."
    (with-current-buffer (get-buffer-create candera/claude-code-ide-hook-log-buffer)
      (goto-char (point-max))
      (insert (format-time-string "%F %T ") (apply #'format format-string args) "\n")
      (when (> (count-lines (point-min) (point-max))
               candera/claude-code-ide-hook-log-max-lines)
        (delete-region (point-min)
                       (save-excursion
                         (goto-char (point-min))
                         (forward-line (/ candera/claude-code-ide-hook-log-max-lines 5))
                         (point))))))
  (defmacro candera/claude-code-ide--logged (label &rest body)
    "Run BODY; on error, log it and raise a visible warning instead of staying silent.
LABEL names the operation in the log and the warning. Replaces
`with-demoted-errors' here, which only wrote one easily-missed line to
`*Messages*' -- that's how a `void-function' error went unnoticed."
    (declare (indent 1))
    `(condition-case err
         (progn ,@body)
       (error
        (candera/claude-code-ide--hook-log "ERROR in %s: %S" ,label err)
        (display-warning
         'claude-code-ide-hook
         (format "%s failed: %S (see %s)" ,label err candera/claude-code-ide-hook-log-buffer)
         :error))))
  (defun candera/claude-code-ide-handle-hook (hook-type)
    "Handle a Claude Code CLI hook of HOOK-TYPE for a claude-code-ide session."
    (candera/claude-code-ide--logged (format "%s hook handler" hook-type)
      (let* ((json-text (when server-eval-args-left (pop server-eval-args-left)))
             (data (and json-text (ignore-errors (json-parse-string json-text))))
             (cwd (and data (gethash "cwd" data)))
             (hook-message (and data (gethash "message" data)))
             (buffer (and cwd (candera/claude-code-ide--find-session-buffer cwd)))
             ;; `candera/agent-shell-notify' already prefixes the
             ;; buffer/frame onto the message, so keep this to the event
             ;; itself -- appending Claude's own hook message (e.g. "Bash
             ;; command needs approval") as detail rather than letting it
             ;; replace the event text, which is what made earlier
             ;; notifications here look generic.
             (event-message
              (format "%s%s"
                      (pcase hook-type
                        ("Stop" "finished")
                        ("permission_prompt" "needs your permission")
                        (_ hook-type))
                      (if hook-message (format " (%s)" hook-message) ""))))
        (setq server-eval-args-left nil)
        (candera/claude-code-ide--hook-log "%s cwd=%s buffer=%s" hook-type cwd buffer)
        (cond
         ((null buffer)
          (candera/claude-code-ide--hook-log
           "  no session matches cwd %s; not notifying" cwd))
         ((string= hook-type "permission_prompt")
          ;; A permission prompt blocks the CLI right now and needs an
          ;; answer before the turn can continue, so -- like
          ;; `candera/agent-shell--on-permission-request' -- always
          ;; notify immediately, even if the session buffer's frame
          ;; happens to be focused.
          (candera/agent-shell-notify "Claude Code" event-message buffer)
          (candera/claude-code-ide--hook-log "  notified (permission prompt)"))
         (t
          ;; Checking focus synchronously here races a user who glances
          ;; at the window to check progress right as the turn finishes:
          ;; caught "focused" in that instant, the notification is
          ;; suppressed even though they've looked away again a moment
          ;; later. Recheck after a short delay instead. The lambda
          ;; closes over BUFFER/EVENT-MESSAGE via this file's
          ;; `lexical-binding: t'. Don't use `lexical-let*' here: it
          ;; lives in the obsolete `cl' library, which isn't loaded, so
          ;; it was void-function and silently killed every Stop
          ;; notification. The timer runs outside this handler's
          ;; `candera/claude-code-ide--logged', hence its own wrapper.
          (run-at-time
           candera/claude-code-ide-notify-focus-delay nil
           (lambda ()
             (candera/claude-code-ide--logged (format "%s focus recheck" hook-type)
               (cond
                ((not (buffer-live-p buffer))
                 (candera/claude-code-ide--hook-log "  %s: buffer gone; not notifying" hook-type))
                ((candera/agent-shell--buffer-focused-p buffer)
                 (candera/claude-code-ide--hook-log "  %s: buffer focused; suppressed" hook-type))
                (t
                 (candera/agent-shell-notify "Claude Code" event-message buffer)
                 (candera/claude-code-ide--hook-log "  %s: notified" hook-type))))))))))))

  ;; `claude-code-ide-stop' only tears down the Emacs-side terminal
  ;; buffer/instance. It has no effect on a session the CLI itself tracks
  ;; as a background session (started with `claude --bg', or promoted to
  ;; one) -- that bookkeeping persists even after the buffer that started
  ;; it is gone. When such a session happens to be the most recent
  ;; conversation for a directory, `claude -c' (what
  ;; `claude-code-ide-continue' runs under the hood) refuses to resume it
  ;; in a new foreground terminal, printing something like:
  ;;   Session <id> is running as a background session (<id>). Run
  ;;   claude attach <id> to open it, or claude stop <id> first to
  ;;   resume it here.
  ;; so clear any such claims for DIR before continuing.
  (defun candera/claude-code-ide--background-session-ids-for-cwd (dir)
    "Return CLI-tracked background-session ids whose cwd is DIR."
    (let* ((expanded (expand-file-name dir))
           (output (with-temp-buffer
                     (call-process claude-code-ide-cli-path nil t nil "agents" "--json")
                     (buffer-string)))
           (sessions (ignore-errors
                       (let ((json-object-type 'alist)
                             (json-array-type 'list))
                         (json-read-from-string output)))))
      (delq nil
            (mapcar (lambda (s)
                      (when (and (equal (alist-get 'kind s) "background")
                                 (alist-get 'cwd s)
                                 (equal (expand-file-name (alist-get 'cwd s)) expanded))
                        (alist-get 'id s)))
                    sessions))))

  (defun candera/claude-code-ide--stop-background-sessions-for-cwd (dir)
    "Stop any CLI-tracked background Claude sessions rooted at DIR."
    (dolist (id (candera/claude-code-ide--background-session-ids-for-cwd dir))
      (call-process claude-code-ide-cli-path nil nil nil "stop" id)))

  ;; Bound as "u" in `claude-code-ide-menu' below. Use this when Claude
  ;; reports a CLI update is available: it swaps the current session onto a
  ;; fresh CLI process without losing the conversation. Also fixes the
  ;; "running as a background session" resume failure above, since it
  ;; clears any such claim before continuing.
  (defun candera/claude-code-ide-continue-and-stop ()
    "Restart the current Claude Code session onto a fresh CLI process.
Stops the current instance and immediately starts a new one that
continues the same conversation (like `claude-code-ide-continue'),
landing back in the project's default (unnamed) instance slot instead
of being prompted for an instance name -- stopping first deregisters
the old session, so by the time the new one is created
`claude-code-ide--start-session' finds none left for the project and
skips the prompt. The project directory is captured up front and re-bound
after the stop, because `claude-code-ide-stop' kills the current
(terminal) buffer, which would otherwise leave the following
`claude-code-ide-continue' call to resolve whatever buffer the window
falls back to, rather than this session's actual project. Also releases any CLI-level background
session claimed for the same directory, which would otherwise cause
the following continue to fail (see
`candera/claude-code-ide--stop-background-sessions-for-cwd')."
    (interactive)
    (let ((dir (claude-code-ide--get-working-directory))
          (current-prefix-arg nil))
      (claude-code-ide-stop)
      ;; Bind after the stop: `default-directory' is buffer-local, so a
      ;; binding made before killing the terminal buffer would be unwound
      ;; in the dead buffer rather than the one the window falls back to.
      (let ((default-directory dir))
        (candera/claude-code-ide--stop-background-sessions-for-cwd dir)
        (claude-code-ide-continue))))

  ;; Bound as "f" in `claude-code-ide-menu' below. Use this to abandon the
  ;; current conversation and start over with a clean slate -- e.g. moving
  ;; on to a new task within the same project. Same effect as `q' (stop)
  ;; followed by `s' (start), but as one command, and it also clears any
  ;; CLI-tracked background session for DIR so the fresh start can't be
  ;; blocked the way `candera/claude-code-ide-continue-and-stop' guards
  ;; against for `continue'.
  (defun candera/claude-code-ide-restart-fresh ()
    "Stop the current Claude Code session and start a brand new one.
Unlike `candera/claude-code-ide-continue-and-stop', the new session
does not continue the old conversation -- it starts fresh, for
beginning a new task in the same project with a clean context."
    (interactive)
    (let ((dir (claude-code-ide--get-working-directory))
          (current-prefix-arg nil))
      (claude-code-ide-stop)
      ;; Bind after the stop: `default-directory' is buffer-local, so a
      ;; binding made before killing the terminal buffer would be unwound
      ;; in the dead buffer rather than the one the window falls back to.
      (let ((default-directory dir))
        (candera/claude-code-ide--stop-background-sessions-for-cwd dir)
        (claude-code-ide))))

  ;; Bound as "o" (only) in `claude-code-ide-menu' below. The package has
  ;; no "make this the one visible session" command: `claude-code-ide-toggle'
  ;; hides or restores the whole panel, and `claude-code-ide-switch-to-buffer'
  ;; shows one without hiding the rest.
  (defun candera/claude-code-ide-solo ()
    "Show one of this project's Claude Code sessions and hide the others.
Keeps the session in the selected window when it is a Claude terminal,
otherwise the most recently used one; with a prefix argument, prompts.
Windows are deleted directly rather than through
`claude-code-ide--toggle-existing-window', which marks each hidden
session as most recently used and would leave a hidden session, not the
one chosen here, as the one `claude-code-ide-toggle' restores."
    (interactive)
    (let* ((project-dir (claude-code-ide--get-working-directory))
           ;; `auto' intent: prefix arg prompts, a Claude buffer targets
           ;; itself, else the MRU session (which is the last one selected).
           (session (claude-code-ide--resolve-session
                     'auto "Show only Claude instance: ")))
      (unless session
        (user-error "No Claude Code session for this project"))
      (dolist (other (claude-code-ide--visible-project-sessions project-dir))
        (unless (eq other session)
          (when-let* ((window (get-buffer-window
                               (claude-code-ide-mcp-session-buffer other))))
            (delete-window window))))
      ;; Any remembered hidden set is now stale: the panel is this one session.
      (claude-code-ide--hidden-panel-set project-dir nil)
      (let* ((buffer (claude-code-ide-mcp-session-buffer session))
             (window (get-buffer-window buffer)))
        (if window
            (progn (claude-code-ide--touch-session session)
                   (select-window window))
          ;; Marks the session most recently used itself.
          (when-let* ((window (claude-code-ide--display-buffer-in-side-window buffer)))
            (select-window window))))))

  ;; `claude-code-ide-menu' is defined in the autoloaded
  ;; claude-code-ide-transient.el, not loaded until first invoked, so defer
  ;; this append until then rather than forcing it to load early here.
  (with-eval-after-load 'claude-code-ide-transient
    (transient-append-suffix 'claude-code-ide-menu "q"
      '("u" "Continue + stop old (update)" candera/claude-code-ide-continue-and-stop))
    (transient-append-suffix 'claude-code-ide-menu "u"
      '("f" "Restart fresh (new task)" candera/claude-code-ide-restart-fresh))
    ;; "o" is unused in the stock menu (checked against
    ;; claude-code-ide-transient.el); sits in Navigation next to "a".
    (transient-append-suffix 'claude-code-ide-menu "a"
      '("o" "Show only one instance" candera/claude-code-ide-solo)))

;; ;; MELPA recipe specifies :branch "melpa" which no longer exists on GitHub
;; (straight-use-package
;;  '(transient :type git :host github :repo "magit/transient" :branch "main"))

;; (use-package claude-code-ide
;;   :straight (:type git :host github :repo "manzaltu/claude-code-ide.el")
;;   :bind ("C-c C-'" . claude-code-ide-menu) ; Set your favorite keybinding
;;   :config
;;   (claude-code-ide-emacs-tools-setup)) ; Optionally enable Emacs MCP tools

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; agent-shell
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package agent-shell
  :ensure t
  :init
  (setq agent-shell-header-style 'text
        agent-shell-tool-use-expand-by-default nil
        agent-shell-user-message-expand-by-default nil
        agent-shell-thought-process-expand-by-default nil
        ;; Cumulative session cost in the header (e.g. "$0.42"), the
        ;; agent-shell analogue of the cost in ~/.claude/statusline.sh.
        agent-shell-show-cost-indicator t)
  :config
  ;; `agent-shell-prompt-steer' is unbound upstream. Bind it to
  ;; s-RET (Cmd+Enter, since `ns-command-modifier' is 'super): S-RET is
  ;; already `newline' and M-RET is `agent-shell-submit-override' (which
  ;; already steers the prompt in this version via
  ;; `agent-shell-busy-submit-override-function'), so super is the free,
  ;; unambiguous "send this into the running turn" key.
  (define-key agent-shell-mode-map (kbd "s-RET") #'agent-shell-prompt-steer)
  (define-key agent-shell-mode-map (kbd "s-<return>") #'agent-shell-prompt-steer)
  (add-hook 'agent-shell-mode-hook
            (lambda ()
              (display-line-numbers-mode -1)
              ;; ultra-scroll sets this nil globally to dodge a
              ;; redisplay slowdown (ultra-scroll #32, Emacs bug#78766,
              ;; fixed in Emacs 31). Without it, point can sit on a
              ;; last line half-hidden behind the mode line.
              (when (>= emacs-major-version 31)
                (setq-local make-cursor-line-fully-visible t))))
  (defvar candera/agent-shell-notify-timeout 30
    "Seconds before an agent-shell notification auto-dismisses.
Nil keeps the notification until dismissed (manually or by returning
focus to its originating buffer).")
  (defun candera/agent-shell--notify-group (&optional buffer)
    "Return the terminal-notifier group id for BUFFER (default current)."
    (format "agent-shell:%s" (buffer-name (or buffer (current-buffer)))))
  (defun candera/agent-shell--dismiss-notification-banner (group)
    "Remove any pending terminal-notifier banner for GROUP.
Leaves the Dock badge alone -- this is what the notify timeout calls,
so the badge (and `candera/list-pending-notifications' entry) survives
the banner timing out and stays until focus returns to the buffer or
it's dismissed manually. See `candera/agent-shell--remove-notification'
for the version that clears both."
    ;; GROUP is a plain string, so this is safe to hand to a bare timer
    ;; under dynamic binding -- no closure needed.
    (call-process "terminal-notifier" nil nil nil "-remove" group))
  (defun candera/agent-shell--remove-notification (group)
    "Remove any pending terminal-notifier notification for GROUP and its
Dock badge entry. Called on manual dismissal and on focus returning to
the buffer -- see `candera/agent-shell--dismiss-notification-banner'
for the timeout-only version that leaves the badge up."
    (candera/agent-shell--dismiss-notification-banner group)
    (candera/dock-badge-remove group))
  (defun candera/agent-shell--frame-name-for-buffer (buffer)
    "Return the name of the frame currently showing BUFFER, or nil."
    (when-let* ((window (get-buffer-window buffer 'visible)))
      (frame-parameter (window-frame window) 'name)))
  (defun candera/agent-shell--os-frontmost-p ()
    "Return non-nil if this Emacs process is the frontmost macOS app.
`frame-focus-state' is unreliable for this: querying it across all
frames at once showed several simultaneously reporting focus, so it
does not track OS-level frontmost status cleanly. Shelling out to
System Events and comparing unix ids sidesteps that, and comparing by
pid (rather than app name) avoids any ambiguity between Emacs builds
or bundle names."
    (when-let* ((frontmost-pid
                 (ignore-errors
                   (string-to-number
                    (shell-command-to-string
                     "osascript -e 'tell application \"System Events\" to unix id of first application process whose frontmost is true'")))))
      (eql frontmost-pid (emacs-pid))))
  (defun candera/agent-shell--buffer-focused-p (buffer)
    "Return non-nil if BUFFER is showing in the currently focused frame
of the frontmost macOS application.
`get-buffer-window' with `visible' is the wrong test here: with
several frames open at once, nearly every buffer has a live window on
some frame nearly all the time, so that check almost never suppresses
a notification. What actually matters is whether the frame showing
BUFFER is the one with input focus right now -- approximated here by
`selected-frame', which tracks whichever frame most recently
processed a command (including a plain frame-switch click) -- AND
whether Emacs itself currently has OS input focus, so that a window
covering the Emacs frame (without switching away from it inside
Emacs) still counts as unfocused and triggers a notification."
    (when-let* ((window (get-buffer-window buffer 'visible)))
      (and (eq (window-frame window) (selected-frame))
           (candera/agent-shell--os-frontmost-p))))
  (defun candera/agent-shell-raise-buffer-frame (buffer-name)
    "Raise and focus whatever frame is currently showing BUFFER-NAME.
Meant to be invoked from a terminal-notifier click action via
emacsclient. Looks up the frame fresh at call time rather than
raising a frame snapshotted when the notification fired -- by the
time a notification is clicked the buffer may have moved to a
different frame, or (for a Stop/idle notification, which by design
only fires while the buffer has no window at all) may still have
none. Always going by the current state means this never raises a
frame the buffer isn't actually in anymore; it either goes to
wherever the buffer lives right now, or does nothing."
    (when-let* ((buffer (get-buffer buffer-name))
                (window (get-buffer-window buffer 'visible))
                (frame (window-frame window)))
      (raise-frame frame)
      (select-frame-set-input-focus frame)
      (select-window window)))
  (defun candera/agent-shell-notify (title message &optional buffer)
    "Show a macOS notification with TITLE and MESSAGE via terminal-notifier.
BUFFER (default `current-buffer') identifies the originating session:
its name, and the name of the frame currently showing it (if any),
are prefixed onto MESSAGE so the notification says where to look.
The notification is grouped per BUFFER so it can be dismissed
individually, and (per `candera/agent-shell-notify-timeout')
auto-removed after a delay. Clicking the notification calls
`candera/agent-shell-raise-buffer-frame' via emacsclient.

NOTE: terminal-notifier silently delivers an empty message body when
`-message' starts with `[' or `(' (confirmed via `terminal-notifier
-list' showing the stored notification's Message column empty) --
some quirk in its own argument parsing, since `-list' proves macOS
itself received whatever terminal-notifier handed it. So the buffer
name always leads and any bracketed frame name comes after it, never
first.

The `-execute' command also needs an explicit `--socket-name': it
runs in whatever environment terminal-notifier's own click handler
gets (confirmed via testing to have a different $TMPDIR than this
Emacs session), so a bare `emacsclient' there can't find the server
socket via its normal lookup and silently does nothing."
    (let* ((buffer (or buffer (current-buffer)))
           (group (candera/agent-shell--notify-group buffer))
           (frame-name (candera/agent-shell--frame-name-for-buffer buffer))
           (full-message (format "%s%s: %s"
                                  (buffer-name buffer)
                                  (if frame-name (format " [%s]" frame-name) "")
                                  message))
           (raise-command
            (format "%s%s --eval %s"
                    (or (executable-find "emacsclient") "emacsclient")
                    (if-let* ((socket (and (bound-and-true-p server-socket-dir)
                                            (bound-and-true-p server-name)
                                            (expand-file-name server-name server-socket-dir))))
                        (format " --socket-name=%s" (shell-quote-argument socket))
                      "")
                    (shell-quote-argument
                     (prin1-to-string
                      `(candera/agent-shell-raise-buffer-frame ,(buffer-name buffer)))))))
      (call-process "terminal-notifier" nil nil nil
                    "-title" title
                    "-message" full-message
                    "-sound" "Glass"
                    "-group" group
                    "-execute" raise-command)
      (candera/dock-badge-add group buffer title message)
      (when candera/agent-shell-notify-timeout
        (run-at-time candera/agent-shell-notify-timeout nil
                     #'candera/agent-shell--dismiss-notification-banner group))))
  (defun candera/agent-shell--dismiss-on-focus (&optional _frame)
    "Dismiss the notification for the selected window's Claude buffer.
Added to `window-selection-change-functions' so that returning focus to
an agent-shell or claude-code-ide window clears its pending notification."
    (let ((buffer (window-buffer (selected-window))))
      (when (and (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (or (derived-mode-p 'agent-shell-mode)
                       (string-prefix-p "*claude-code[" (buffer-name)))))
        (candera/agent-shell--remove-notification
         (candera/agent-shell--notify-group buffer)))))
  (add-hook 'window-selection-change-functions
            #'candera/agent-shell--dismiss-on-focus)
  (defvar candera/agent-shell--was-os-frontmost nil
    "Whether Emacs was the OS-frontmost app as of the last focus check.
Tracked so `candera/agent-shell--dismiss-on-os-focus' only reacts to the
transition into becoming frontmost, not every focus event fired by
`after-focus-change-function' (which also fires on losing focus).")
  (defun candera/agent-shell--dismiss-on-os-focus ()
    "Dismiss the selected buffer's pending notification on regaining OS focus.
`candera/agent-shell--dismiss-on-focus' only fires via
`window-selection-change-functions', which tracks Emacs's own selected
window -- if the notification's buffer was already selected before you
switched to another macOS application, its window never stops being
selected, so that hook doesn't fire when you switch back to Emacs and
the notification lingers even though you're looking right at it.
Bringing Emacs back to the OS foreground doesn't change Emacs's
selected window, but it does change `frame-focus-state', so react to
that instead."
    (let ((frontmost (candera/agent-shell--os-frontmost-p)))
      (when (and frontmost (not candera/agent-shell--was-os-frontmost))
        (candera/agent-shell--dismiss-on-focus))
      (setq candera/agent-shell--was-os-frontmost frontmost)))
  ;; `remove-function' first so re-evaluating this :config form (e.g. after
  ;; an edit-and-reload) doesn't stack duplicate advice -- unlike
  ;; `add-hook', `add-function' doesn't dedupe on its own.
  (remove-function after-focus-change-function
                    #'candera/agent-shell--dismiss-on-os-focus)
  (add-function :after after-focus-change-function
                #'candera/agent-shell--dismiss-on-os-focus)
  ;; NOTE: this file is loaded under dynamic binding (no lexical-binding
  ;; cookie), so a lexical-let/closure does NOT capture the shell buffer --
  ;; the handler then throws `void-variable', and because
  ;; `agent-shell--emit-event' funcalls subscribers with no error
  ;; isolation, that throw aborts agent-shell's entire event dispatch and
  ;; the turn hangs.  Instead we rely on agent-shell calling :on-event with
  ;; the shell buffer current, and read it via (current-buffer).
  ;;
  ;; Each handler body is wrapped in `with-demoted-errors' so that ANY
  ;; failure (e.g. terminal-notifier uninstalled, making `call-process'
  ;; signal) is demoted to a *Messages* log instead of propagating back
  ;; through emit-event and hanging the shell.  This is our own safety net
  ;; until agent-shell isolates subscribers (xenodium/agent-shell#663).
  (defun candera/agent-shell--on-turn-complete (_event)
    "Notify when a turn finishes, unless the shell buffer's frame is focused."
    (with-demoted-errors "agent-shell turn-complete handler error: %S"
      (let ((shell-buffer (current-buffer)))
        (unless (candera/agent-shell--buffer-focused-p shell-buffer)
          (candera/agent-shell-notify "Agent Shell" "finished" shell-buffer)))))
  (defun candera/agent-shell--on-permission-request (_event)
    "Notify when the agent is waiting on a permission prompt."
    (with-demoted-errors "agent-shell permission-request handler error: %S"
      (candera/agent-shell-notify "Agent Shell" "needs permission")))
  ;; Called from the Claude Code SubagentStop hook in
  ;; ~/.claude/settings.json via emacsclient.  ACP clients like
  ;; agent-shell are never re-prompted when a *background* subagent
  ;; finishes (the CLI does this itself; ACP sessions only get turns
  ;; when the client sends one), so without this the agent sits on
  ;; finished background work until asked.
  (defun candera/claude-code-ide-terminal-live-p (dir)
    "Return non-nil if a live `claude-code-ide' terminal is running in DIR.
That terminal runs the interactive CLI directly and already surfaces
background subagent completions in its own UI, so a SubagentStop event
attributable to it needs no nudge -- it only shares DIR by coincidence
with an unrelated agent-shell buffer."
    (seq-some (lambda (b)
                (and (string-prefix-p "*claude-code[" (buffer-name b))
                     (buffer-live-p b)
                     (with-current-buffer b
                       (string= (file-name-as-directory
                                 (expand-file-name default-directory))
                                dir))))
              (buffer-list)))
  (defun candera/agent-shell-notify-subagent-stop (cwd)
    "Notify the agent-shell session in CWD that a Claude Code subagent finished.
If that shell is idle, auto-submit a nudge so the agent reports the
subagent's results without being asked.  If it is busy (a foreground
subagent -- the main loop receives the result itself), just show a
message."
    (let* ((dir (file-name-as-directory (expand-file-name cwd)))
           (buffer (seq-find (lambda (b)
                               (with-current-buffer b
                                 (string= (file-name-as-directory
                                           (expand-file-name default-directory))
                                          dir)))
                             (agent-shell-buffers))))
      (cond
       ((candera/claude-code-ide-terminal-live-p dir)
        (message "Claude subagent finished in %s (claude-code-ide terminal owns it; not nudging agent-shell)" cwd))
       ((null buffer)
        (message "Claude subagent finished in %s (no agent-shell buffer)" cwd))
       ((eq (agent-shell-status :shell-buffer buffer) 'ready)
        (with-current-buffer buffer
          (agent-shell--send-command
           :prompt "[hook] A background subagent just finished. Check and report its results."
           :shell-buffer buffer))
        (message "Claude subagent finished — nudged %s" (buffer-name buffer)))
       (t
        (message "Claude subagent finished (%s is busy; it will pick up the result)"
                 (buffer-name buffer))))))
;; The OpenClaw ACP bridge (`openclaw acp') does not advertise a model
  ;; (no `models' in session/new, and no "model" config option -- see
  ;; docs/cli/acp.md "Known limitations"), so agent-shell's header has
  ;; nothing to show.  Work around it by asking the gateway: the ACP
  ;; session id is the suffix of the gateway session key
  ;; (agent:<agent>:acp-bridge:<id>), and `openclaw sessions --json' lists
  ;; the session's provider/model.  We stash the result buffer-locally and
  ;; feed it to `agent-shell--current-model-id' when ACP supplies none.
  (defvar-local candera/agent-shell-openclaw-model nil
    "Model (\"provider/model\") of this buffer's OpenClaw gateway session.")
  (defun candera/agent-shell-openclaw--refresh-model (&optional buffer)
    "Asynchronously look up the gateway model for OpenClaw shell BUFFER."
    (let* ((buffer (or buffer (current-buffer)))
           (session-id (with-current-buffer buffer
                         (and (derived-mode-p 'agent-shell-mode)
                              (eq (map-nested-elt (agent-shell--state)
                                                  '(:agent-config :identifier))
                                  'openclaw)
                              (map-nested-elt (agent-shell--state)
                                              '(:session :id))))))
      (when session-id
        (let ((out (generate-new-buffer " *openclaw-sessions*" t))
              (err (generate-new-buffer " *openclaw-sessions-err*" t)))
          (make-process
           :name "openclaw-sessions"
           :buffer out
           :command '("openclaw" "sessions" "--all-agents" "--limit" "all" "--json")
           :noquery t
           :stderr err
           :sentinel
           (lambda (proc _event)
             (when (memq (process-status proc) '(exit signal))
               (unwind-protect
                   (with-demoted-errors "openclaw model lookup error: %S"
                     (when (and (zerop (process-exit-status proc))
                                (buffer-live-p buffer))
                       (let* ((json (with-current-buffer out
                                      (goto-char (point-min))
                                      ;; Skip any banner before the JSON object.
                                      (when (search-forward "{" nil t)
                                        (backward-char)
                                        (json-parse-buffer :object-type 'alist
                                                           :array-type 'list))))
                              (row (seq-find
                                    (lambda (r)
                                      (string-suffix-p
                                       (concat ":" session-id)
                                       (or (alist-get 'key r) "")))
                                    (alist-get 'sessions json)))
                              (provider (alist-get 'modelProvider row))
                              (model (alist-get 'model row)))
                         (when model
                           (with-current-buffer buffer
                             (let ((new (if provider
                                            (concat provider "/" model)
                                          model)))
                               (unless (equal new candera/agent-shell-openclaw-model)
                                 (setq candera/agent-shell-openclaw-model new)
                                 (agent-shell--update-header-and-mode-line))))))))
                 (when (buffer-live-p out) (kill-buffer out))
                 (when (buffer-live-p err) (kill-buffer err))))))))))
  (advice-add
   'agent-shell--current-model-id :around
   (lambda (orig state)
     (or (funcall orig state)
         (and (eq (map-nested-elt state '(:agent-config :identifier)) 'openclaw)
              candera/agent-shell-openclaw-model))))
  (defun candera/agent-shell-openclaw--on-event (_event)
    (candera/agent-shell-openclaw--refresh-model (current-buffer)))
  ;; Subscribe each new agent-shell buffer to the events we care about.
  (add-hook 'agent-shell-mode-hook
            (lambda ()
              (agent-shell-subscribe-to
               :shell-buffer (current-buffer)
               :event 'turn-complete
               :on-event #'candera/agent-shell--on-turn-complete)
              (agent-shell-subscribe-to
               :shell-buffer (current-buffer)
               :event 'permission-request
               :on-event #'candera/agent-shell--on-permission-request)
              ;; OpenClaw's bridge doesn't report its model; look it up.
              (dolist (event '(init-finished turn-complete))
                (agent-shell-subscribe-to
                 :shell-buffer (current-buffer)
                 :event event
                 :on-event #'candera/agent-shell-openclaw--on-event)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; repeat-mode
;;
;; Allows repeating commands that have compound key sequences by
;; hitting only the final key again.
;;
;; Built-ins:
;; C-x o o o – keep cycling windows
;; C-x { { { / C-x } } } – shrink/grow window horizontally
;; C-x ^ ^ ^ – grow window vertically
;; C-x u u u – keep undoing
;; C-x <left> <left> / C-x <right> <right> – cycle through buffer history
;; M-g n n n / M-g p p p – jump through next-error results
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(repeat-mode 1)

(setq repeat-exit-timeout 3) ;; exit after 3 seconds of inactivity

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; desktop - manual save/restore of frame and window configuration
;;
;; desktop-save-mode is intentionally left off, so nothing happens
;; automatically on exit or startup. Use C-c w s / C-c w r to save
;; and restore explicitly.
;;
;; Separately, an idle timer autosaves to its own directory
;; (`candera/desktop-autosave-dir') so a crash doesn't lose the
;; arrangement; C-c w a restores from it.  It never touches the
;; explicit save.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun candera/claude-code-ide--session-frame-name (session)
  "Return the name of the frame displaying SESSION's buffer, or nil."
  (when-let* ((buffer (claude-code-ide-mcp-session-buffer session))
              (window (get-buffer-window buffer t)))
    (frame-parameter (window-frame window) 'name)))

(defun candera/claude-code-ide--live-sessions ()
  "Return a plist (:dir DIR :frame FRAME-NAME) per live claude-code-ide session.
FRAME-NAME is the name of the frame whose window shows the session, or
nil when it isn't displayed anywhere -- frame names survive a restart
now that `frameset-filter-alist' keeps them (see the `desktop' block
below), which makes them a usable key for putting a session back where
it was.

One entry per project directory, preferring that directory's most
recently used session.  Nil when claude-code-ide has not been loaded --
`use-package' defers it, so a session that never touched it has no
sessions to report either."
  (let (sessions entries seen)
    (when (boundp 'claude-code-ide-mcp--sessions)
      (maphash
       (lambda (_id session)
         (when (buffer-live-p (claude-code-ide-mcp-session-buffer session))
           (push session sessions)))
       claude-code-ide-mcp--sessions))
    (dolist (session (sort sessions
                           (lambda (a b)
                             (> (or (claude-code-ide-mcp-session-last-used a) 0)
                                (or (claude-code-ide-mcp-session-last-used b) 0)))))
      (let ((dir (claude-code-ide-mcp-session-project-dir session)))
        (unless (member dir seen)
          (push dir seen)
          (push (list :dir dir
                      :frame (candera/claude-code-ide--session-frame-name session))
                entries))))
    (nreverse entries)))

(defun candera/claude-code-ide-save-sessions (&optional dir)
  "Persist live claude-code-ide sessions, and their frames, to disk.
Written to DIR, default `desktop-dirname'.
Restored by `candera/claude-code-ide-restore-sessions', which continues
one instance per directory -- if a project had several concurrent named
instances open, they collapse to a single continued instance on restore."
  (let ((file (expand-file-name "claude-code-ide-sessions.el" (or dir desktop-dirname)))
        (sessions (candera/claude-code-ide--live-sessions)))
    (with-temp-file file
      (prin1 sessions (current-buffer)))))

(defun candera/claude-code-ide--frame-named (name)
  "Return the live frame named NAME, or nil."
  (when name
    (seq-find (lambda (frame) (equal name (frame-parameter frame 'name)))
              (frame-list))))

(defun candera/claude-code-ide-restore-sessions (&optional dir)
  "Continue a claude-code-ide session in each directory that
`candera/claude-code-ide-save-sessions' recorded in DIR (default
`desktop-dirname').

Starting each session spawns a CLI process and runs a multi-second
stabilization delay (see `claude-code-ide--start-session'), so this is
run from an idle timer rather than inline in the command that
restores the desktop -- otherwise that command appears to hang with
no feedback, inviting a `keyboard-quit' that silently aborts the
restore before it logs anything or shows a window.

`claude-code-ide--start-session' prompts in the minibuffer for an
instance name whenever a live session already exists for the target
directory (e.g. one restored earlier in this same loop, or one left
over from before the restart) -- an unattended restore must never
block on that, so `claude-code-ide--read-instance-name' is shadowed
to always decline and accept the plain, uniquified instance name
instead (see the buffer-name uniquification `claude-code-ide--start-session'
already does for exactly this case).

`use-package' defers claude-code-ide (it declares `:bind' and no
`:demand'), so on a freshly started Emacs the package is not loaded
when the desktop is restored: this must `require' it rather than test
`featurep', which silently restores nothing at all.

Each session is created with its recorded frame selected, because
`claude-code-ide--display-buffer-in-side-window' puts the terminal in a
side window of whichever frame is selected at the time.

Returns the number of sessions actually started, which
`candera/desktop--finish-restore' reports."
  (interactive)
  (let ((file (expand-file-name "claude-code-ide-sessions.el" (or dir desktop-dirname)))
        (started 0))
    (if (not (file-exists-p file))
        (progn (message "claude-code-ide: nothing to restore, no %s" file) 0)
      (let ((sessions (with-temp-buffer
                        (insert-file-contents file)
                        (read (current-buffer)))))
        (if (not sessions)
            (progn (message "claude-code-ide: nothing to restore, no sessions were saved") 0)
          (message "claude-code-ide: restoring %d session(s)..." (length sessions))
          (require 'claude-code-ide)
          (dolist (entry sessions)
            (let* ((dir (and (consp entry) (plist-get entry :dir)))
                   (frame-name (and (consp entry) (plist-get entry :frame)))
                   (frame (candera/claude-code-ide--frame-named frame-name)))
              (cond
               ((null dir)
                (message "claude-code-ide: ignoring unrecognized saved entry %S" entry))
               ((not (file-directory-p dir))
                (message "claude-code-ide: skipping restore, directory %s is gone" dir))
               (t
                (when (and frame-name (not frame))
                  (message "claude-code-ide: frame %S is gone, restoring %s into the current frame"
                           frame-name dir))
                (condition-case err
                    ;; `default-directory' is bound inside the frame
                    ;; switch, not outside it: selecting a frame makes
                    ;; that frame's buffer current, and a `let' on a
                    ;; buffer-local binds it only in the buffer that was
                    ;; current when the `let' ran.
                    (progn
                      (with-selected-frame (or frame (selected-frame))
                        (let ((default-directory dir))
                          (cl-letf (((symbol-function 'claude-code-ide--read-instance-name)
                                     (lambda (&rest _) nil)))
                            (claude-code-ide-continue))))
                      (setq started (1+ started)))
                  ((error quit)
                   (message "claude-code-ide: failed to restore session in %s: %S" dir err)))))))
          started)))))

(defun candera/desktop--finish-restore (&optional dir)
  "Restore claude-code-ide sessions, then announce the restore is complete.
Sessions are read from DIR, default `desktop-dirname'.
This is the last step of `candera/desktop-restore-window-config', which
schedules it on a timer: spawning each session takes a couple of
seconds, so until this message appears the arrangement is still
settling and interrupting will leave it half-restored."
  (let ((started 'aborted))
    (unwind-protect
        (setq started (candera/claude-code-ide-restore-sessions dir))
      ;; agent-shell sessions were already started by `desktop-read' (see
      ;; `candera/agent-shell-desktop-restore-buffer'); only the count is
      ;; left to report.
      (let ((agent-shells (prog1 candera/agent-shell--desktop-restored
                            (setq candera/agent-shell--desktop-restored 0))))
        (message "Desktop restore complete -- %s; %s"
                 (cond
                  ((eq started 'aborted) "claude-code-ide sessions did not finish restoring")
                  ((or (null started) (zerop started)) "no claude-code-ide sessions to restore")
                  (t (format "%d claude-code-ide session%s restored"
                             started (if (= started 1) "" "s"))))
                 (if (zerop agent-shells)
                     "no agent-shell sessions to restore"
                   (format "%d agent-shell session%s restored"
                           agent-shells (if (= agent-shells 1) "" "s"))))))))

(defun candera/org-agenda-desktop-save-buffer (_desktop-dirname)
  "Return this org agenda buffer's desktop data: the command that rebuilds it."
  org-agenda-redo-command)

(defun candera/org-agenda-desktop-restore-buffer (_file-name buffer-name misc)
  "Rebuild org agenda buffer BUFFER-NAME by re-running MISC.
MISC is the `org-agenda-redo-command' recorded by
`candera/org-agenda-desktop-save-buffer'.  Agenda buffers visit no
file, so desktop.el saves them only via this handler pair.

The agenda is built with its window handling neutralized:
`org-agenda-window-setup' is `reorganize-frame' here, which would tear
up the very window arrangement `desktop-read' is in the middle of
restoring.  Producing only the buffer is enough -- buffers are created
before `desktop-restore-frameset' runs, so the restored frameset is
what puts this one back in its window."
  (when misc
    (require 'org-agenda)
    (save-window-excursion
      (let ((org-agenda-window-setup 'current-window)
            ;; `org-agenda--get-buffer-name' consults this first.
            ;; Binding `org-agenda-buffer-name' instead does nothing,
            ;; because `org-agenda-prepare' overwrites that one.
            (org-agenda-buffer-tmp-name buffer-name)
            ;; The saved command consults `current-prefix-arg'; a stray
            ;; prefix arg must not change which agenda gets rebuilt.
            (current-prefix-arg nil))
        (eval misc t)))
    (get-buffer buffer-name)))

(add-hook 'org-agenda-mode-hook
          (lambda ()
            (setq-local desktop-save-buffer #'candera/org-agenda-desktop-save-buffer)))

;; agent-shell sessions ride on desktop.el's own per-buffer handlers
;; instead of the separate sidecar file claude-code-ide uses.  Buffers
;; are created before `desktop-restore-frameset' runs, so each shell
;; comes back in the very window it was saved in -- no frame-name
;; bookkeeping needed.

(defvar candera/agent-shell--desktop-restored 0
  "Count of agent-shell sessions started by the desktop restore in flight.
Read and reset by `candera/desktop--finish-restore', which reports it.")

(defun candera/agent-shell-desktop-save-buffer (_desktop-dirname)
  "Return this agent-shell buffer's desktop data, or nil to save nothing useful.
A plist of the agent's identifier, working directory and ACP session id.
Config alists hold functions, which don't survive `prin1', so the
identifier is saved and resolved again on restore.  Nil when no session
has been established yet (nothing to resume); the restore handler then
declines the buffer."
  (when-let* ((session-id (agent-shell-session-id))
              (agent (map-nested-elt agent-shell--state '(:agent-config :identifier))))
    (list :agent agent
          :dir default-directory
          :session-id session-id)))

(defun candera/agent-shell-desktop-restore-buffer (_file-name buffer-name misc)
  "Resume the agent-shell session recorded in MISC as buffer BUFFER-NAME.
MISC is the plist from `candera/agent-shell-desktop-save-buffer'.
Returns the shell buffer, or nil when it can't be restored (which
desktop.el counts as a failed buffer and drops from the frameset).

If a live shell already holds the session, that buffer is returned
instead of a second one: two clients driving one session would trample
each other.  Starting is asynchronous (the ACP process connects and
loads the session in the background), so this does not block
`desktop-read'.  `agent-shell-session-strategy' is forced to `new' --
as `agent-shell-restart' does when given a session id -- so nothing
prompts for a session to load."
  (let ((agent (plist-get misc :agent))
        (dir (plist-get misc :dir))
        (session-id (plist-get misc :session-id)))
    (when (and agent dir session-id)
      (require 'agent-shell)
      (let ((config (agent-shell--resolve-config-designator agent)))
        (cond
         ((null config)
          (message "agent-shell: no config for agent %S, skipping %s" agent buffer-name)
          nil)
         ((not (file-directory-p dir))
          (message "agent-shell: directory %s is gone, skipping %s" dir buffer-name)
          nil)
         ((seq-find (lambda (buffer)
                      (equal session-id (agent-shell-session-id :shell-buffer buffer)))
                    (agent-shell-buffers)))
         (t
          (let ((buffer (save-window-excursion
                          (agent-shell--start :config config
                                              :session-strategy 'new
                                              :session-id session-id
                                              :new-session t
                                              :no-focus t
                                              :cwd dir))))
            (shell-maker-set-buffer-name buffer buffer-name)
            (setq candera/agent-shell--desktop-restored
                  (1+ candera/agent-shell--desktop-restored))
            buffer)))))))

(add-hook 'agent-shell-mode-hook
          (lambda ()
            (setq-local desktop-save-buffer #'candera/agent-shell-desktop-save-buffer)))

(defun candera/desktop-save-window-config ()
  "Save frame/window configuration to desktop."
  (interactive)
  ;; Unconditional: with claude-code-ide unloaded there are no live
  ;; sessions, and this then records that fact rather than leaving a
  ;; stale list behind to resurrect sessions that are long gone.
  (candera/claude-code-ide-save-sessions)
  (desktop-save desktop-dirname t)
  (message "Window and frame arrangement saved to %s" desktop-dirname))

(defun candera/desktop-restore-window-config ()
  "Restore frame/window configuration from desktop."
  (interactive)
  ;; `unwind-protect', not a plain sequence: `desktop-read' restores
  ;; several frames and any TRAMP buffers synchronously, which is slow
  ;; enough to tempt an impatient `keyboard-quit' -- a quit (or any
  ;; other non-local exit) out of `desktop-read' must not skip
  ;; scheduling the claude-code-ide restore below.
  (unwind-protect
      (desktop-read desktop-dirname)
    ;; Deferred so this command returns (and frames are visible)
    ;; immediately, instead of blocking on claude-code-ide session
    ;; startup -- see `candera/claude-code-ide-restore-sessions'.
    ;; `candera/desktop--finish-restore' emits the "complete" message
    ;; once that finishes, which is the real end of the restore.
    (run-at-time 0 nil #'candera/desktop--finish-restore)))

;; Autosave.  This must not disturb the explicit save/restore state:
;; `desktop-save' and `desktop-read' both `setq' `desktop-dirname' (and
;; `desktop-file-modtime', `desktop-io-file-version') globally, which
;; would silently repoint C-c w s at the autosave directory.  So both
;; run with those rebound.

(defvar candera/desktop-autosave-dir
  (expand-file-name "desktop-autosave/" user-emacs-directory)
  "Directory holding the idle autosave, apart from `desktop-dirname'.")

(defvar candera/desktop-autosave-previous-dir
  (expand-file-name "desktop-autosave-previous/" user-emacs-directory)
  "The autosave that was current when this Emacs started.
A fresh Emacs that sits idle for a minute autosaves its own (nearly
empty) arrangement over the one a crash just left behind; the first
autosave of a session moves that one here first.")

(defvar candera/desktop-autosave-idle-seconds 60
  "Idle time before `candera/desktop-autosave' runs.")

(defvar candera/desktop-autosave--rotated nil
  "Non-nil once this session has moved the old autosave aside.")

(defvar candera/desktop-autosave--timer nil)

(defun candera/desktop-autosave--trivial-p ()
  "Non-nil when this session has nothing worth autosaving.
That is: a single top-level frame and no buffer visiting a file, which
is what a freshly started Emacs looks like.  Saving that would replace
the arrangement a crash or reboot just left behind."
  (and (null (cdr (seq-remove #'frame-parent (frame-list))))
       (not (seq-some #'buffer-file-name (buffer-list)))))

(defun candera/desktop-autosave ()
  "Save the frame/window arrangement to `candera/desktop-autosave-dir'.
Silent, and never signals: this runs from an idle timer.  Does nothing
while `candera/desktop-autosave--trivial-p', so a fresh Emacs leaves the
previous session's autosave alone until there is something to replace it
with."
  (unless (candera/desktop-autosave--trivial-p)
    (condition-case err
        (let* ((_ (require 'desktop))
               (dir candera/desktop-autosave-dir)
               (inhibit-message t)
               (message-log-max nil)
               ;; Rebound, not just read: see the block comment above.
               (desktop-dirname dir)
               ;; Must equal the file's real modtime, or `desktop-save'
               ;; asks a `yes-or-no-p' -- fatal in an idle timer.
               (desktop-file-modtime
                (file-attribute-modification-time
                 (file-attributes (desktop-full-file-name dir))))
               (desktop-io-file-version nil))
          (unless candera/desktop-autosave--rotated
            (setq candera/desktop-autosave--rotated t)
            (when (file-exists-p (desktop-full-file-name dir))
              (when (file-directory-p candera/desktop-autosave-previous-dir)
                (delete-directory candera/desktop-autosave-previous-dir t))
              (copy-directory dir candera/desktop-autosave-previous-dir t t t)))
          (make-directory dir t)
          (candera/claude-code-ide-save-sessions dir)
          ;; RELEASE: the autosave is never a desktop this Emacs "owns",
          ;; so leave no lock file behind to trip the next restore.
          (desktop-save dir t t))
      (error (message "Desktop autosave failed: %S" err)))))

(when (timerp candera/desktop-autosave--timer)
  (cancel-timer candera/desktop-autosave--timer))
(setq candera/desktop-autosave--timer
      (run-with-idle-timer candera/desktop-autosave-idle-seconds t
                           #'candera/desktop-autosave))

(defun candera/desktop-restore-autosave (&optional previous)
  "Restore the arrangement from the idle autosave, e.g. after a crash.
With prefix arg PREVIOUS, restore the autosave that was current when
this Emacs started instead -- for when the fresh session has already
autosaved over the one from before the crash.  Does not change where
`candera/desktop-save-window-config' saves."
  (interactive "P")
  (let ((dir (if previous
                 candera/desktop-autosave-previous-dir
               candera/desktop-autosave-dir)))
    (require 'desktop)
    (unless (file-exists-p (desktop-full-file-name dir))
      (user-error "No autosaved desktop in %s" dir))
    (unwind-protect
        (let ((desktop-dirname dir)
              (desktop-file-modtime desktop-file-modtime))
          (desktop-read dir))
      (run-at-time 0 nil #'candera/desktop--finish-restore dir))))

(use-package desktop
  :ensure nil
  :init
  (setq desktop-dirname (expand-file-name "desktop/" user-emacs-directory)
        desktop-restore-frames t
        desktop-load-locked-desktop t
        ;; Default excludes TRAMP (and ange-ftp) buffers from being
        ;; saved at all, so they can never come back on restore either.
        ;; Craig wants remote files persisted too.
        desktop-files-not-to-save nil)
  :config
  ;; `name' is filtered out of saved/restored frame parameters by
  ;; default (see `frameset-filter-alist' in frameset.el) because frame
  ;; names are normally auto-generated. Craig assigns them explicitly
  ;; for navigation, so keep the parameter in both directions.
  (push '(name . nil) frameset-filter-alist)
  (add-to-list 'desktop-buffer-mode-handlers
               '(org-agenda-mode . candera/org-agenda-desktop-restore-buffer))
  (add-to-list 'desktop-buffer-mode-handlers
               '(agent-shell-mode . candera/agent-shell-desktop-restore-buffer))
  :bind
  (("C-c w s" . candera/desktop-save-window-config)
   ("C-c w r" . candera/desktop-restore-window-config)
   ("C-c w a" . candera/desktop-restore-autosave)))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;;
;; ;; Difftron
;; ;;
;; ;; Better diffing in magit. https://github.com/lynaghk/difftron/
;; ;;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Disabled 2026-Jun after some difficulties running it. Seems like it only supports a limited number of languages at the moment.

;; (load "~/projects/difftron/emacs/difftron.el")
;; (setq difftron-executable "~/projects/difftron/scripts/difftron_dev")
;; (difftron-bindings-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; vulpea - index and access to org files as a database
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package vulpea
  :ensure t

  :config
  (setq vulpea-db-sync-directories '("~/Sync/default/org/"
				     "~/projects/planning")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; grip-mode
;;
;; Instant GitHub-flavored Markdown/Org preview using a grip subprocess.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package markdown-mode
  :bind
  (:map markdown-mode-map
	("s-p" . grip-browse-preview)))

(use-package grip-mode
  :ensure t
  ;; If you enable it, it launches immediately on opening a file, which is annoying. Just use M-x grip-browse-preview if
  ;; you want to look at a better rendering.
  ;; :hook (markdown-mode . grip-mode)
  :custom
  ;; Local renderer, avoiding the GitHub API:
  (grip-command 'go-grip))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; eww - emacs browser
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Add borders around tables and table cells. Note: creates a weird double border. I looked into fixing it, but I think
;; it's kind of a hack, and it's pretty readable the way it is.
(setq shr-table-horizontal-line ?-
      shr-table-vertical-line   ?|
      shr-table-corner          ?+)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; mermaid - draw graphs from text
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package mermaid-mode
  :ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; iTerm ssh setup - fix the way emacs works remotely
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq xterm-extra-capabilities '(modifyOtherKeys setSelection))

;; Shift-Tab reaches Emacs three different ways depending on what the terminal
;; negotiates: ESC [ Z (terminfo kcbt) decodes to [backtab], while the
;; modifyOtherKeys and CSI u forms -- ESC [ 27;2;9 ~ and ESC [ 9;2 u -- both
;; decode to [S-tab] in term/xterm.el. Every mode that implements shift-Tab
;; binds [backtab], so translate the other spelling onto it.
(define-key function-key-map [S-tab] [backtab])
(define-key function-key-map [C-S-tab] [C-backtab])

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; pilish - integration with pi agent harness
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package pilish
  :ensure t
  :init (defalias 'pi 'pilish))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Run deferred setup
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(when (fboundp 'deferred-local-setup)
  (deferred-local-setup))

;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ;
;; ; Varibles set by "customize" wind up here
;; ;
;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (if (functionp 'custom-set-variables-local)
;;     (custom-set-variables-local))
