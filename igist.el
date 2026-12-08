;;; igist.el --- Manage snippets on GitHub and GitLab -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2025 Karim Aziiev <karim.aziiev@gmail.com>

;; Author: Karim Aziiev <karim.aziiev@gmail.com>
;; URL: https://github.com/KarimAziev/igist
;; Version: 1.8.2
;; Keywords: tools
;; Package-Requires: ((emacs "29.1") (ghub "4.2.2") (transient "0.8.5"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Edit, create and view GitHub gists and GitLab snippets.

;; Usage

;;  `igist-dispatch' - Invoke transient menu with the list of available
;;   commands.

;; Tabulated display:

;; M-x `igist-list-gists' - Display your gists as table.
;; M-x `igist-list-other-user-gists' - Display public gists of any user.
;; M-x `igist-explore-public-gists' - List public gists sorted.

;; Completions display:

;; M-x `igist-edit-list' Read Gist to edit from the minibuffer.

;;; Create commands:

;; M-x `igist-create-new-gist'
;;      Create the editable gist buffer with the content of the current buffer.

;; M-x `igist-new-gist-from-buffer'
;;      Setup new gist buffer whole buffer contents.

;; M-x `igist-list-add-file'
;;      Add new file name to gist at point.

;; M-x `igist-fork-gist'
;;      Fork gist at point in `igist-list-mode' or currently opened.

;; M-x `igist-post-files' Post multiple files to Gist. If
;;      there are marked files in the Dired buffer, use them; otherwise, read
;;      the directory in the minibuffer with completions and then read multiple
;;      files.


;; Delete commands:

;; M-x `igist-delete-current-gist'
;;      Delete current gist with all files.

;; M-x `igist-delete-current-filename'
;;      Delete current file from gist.

;; M-x `igist-delete-other-gist-or-file' (gist)
;;      Delete GIST with id.

;; M-x `igist-kill-all-gists-buffers'
;;      Delete all gists buffers.

;;; Edit commands:

;; M-x `igist-list-view-current'
;;      Fetch tabulated gist entry at point.

;; M-x `igist-list-edit-gist-at-point-async' (&optional _entry)
;;      Open tabulated GIST-ITEM at point in edit buffer.

;; M-x `igist-browse-gist'
;;      Browse gist at point or currently open.

;; M-x `igist-save-current-gist-and-exit'
;;      Save current gist.

;; M-x `igist-save-current-gist'
;;      Save current gist.

;; M-x `igist-read-filename' (&rest _args)
;;      Update filename for current gist without saving.

;; M-x `igist-read-description' (&rest _args)
;;      Update description for current gist without saving.

;; M-x `igist-add-file-to-gist'
;;      Add new file to existing gist.

;; M-x `igist-toggle-public' (&rest _)
;;      Toggle value of variable `igist-current-public'.

;; M-x `igist-list-edit-description' (&rest _)
;;      Edit description for current gist at point in tabulated list mode.

;; Comments commands:

;; M-x `igist-post-comment'
;;      Post current comment.

;; M-x `igist-delete-comment-at-point' (&rest _)
;;      Add or edit comment for gist at point or edit buffer.

;; M-x `igist-add-or-edit-comment' (&rest _)
;;      Add or edit comment for gist at point or edit buffer.

;; M-x `igist-add-comment' (&rest _)
;;      Add new comment for gist.

;; M-x `igist-load-comments' (&rest _)
;;      Load comments for gist at point or edit buffer.

;; User commands:

;; M-x `igist-change-user' (&rest _)
;;      Change user for retrieving gist.

;;; Customization

;; - `igist-current-user-name': This variable should be set to a string
;;   that contains your GitHub username.

;; - `igist-auth-marker': This variable can either be a string that
;;   contains the OAuth token or a symbol indicating where to retrieve
;;   the OAuth token.

;; - `igist-message-function': A custom function for displaying messages.
;;   Should accept the same arguments as the `message' function.

;; - `igist-per-page-limit': The number of results displayed per page
;;   should be a value ranging between 30 to 100. The default value is 30.

;; - `igist-ask-for-description': Determines when to prompt for a
;;   description before posting new gists. The default setting prompts
;;   for a description before saving a new gist.

;; - `igist-enable-copy-gist-url-p': Specifies whether and when to add
;;   the URL of a new or updated gist to the kill ring. The default
;;   setting is after the creation of new gists.

;; - `igist-list-format': Specifies the format of the user's Tabulated
;;   Gists buffers.

;; - `igist-explore-format': Specifies the format of the Explore Public
;;   Gists tabulated buffers.


;;; Keymaps

;; `igist-comments-list-mode-map'
;;      A keymap used for displaying comments.

;; `igist-list-mode-map'
;;      Keymap used in tabulated gists views.

;; `igist-comments-edit-mode-map'
;;      Keymap for posting and editing comments.

;; `igist-edit-mode-map'
;;      Keymap used in edit gist buffers.


;;; Code:

(eval-when-compile
  (require 'subr-x))

(require 'transient)
(require 'parse-time)
(require 'ghub)
(require 'url-util)

(defvar url-http-end-of-headers)

(declare-function text-property-search-backward "text-property-search")

(defvar-local igist-list-hidden-ids nil)
(defvar-local igist-list-response nil)
(defvar-local igist--list-scope nil
  "List scope and user associated with the current list request.
The value is a cons cell (SCOPE . USER).")
(defvar-local igist-table-list-format nil)
(defvar-local igist-render-timer nil)
(defvar-local igist-sync-timer nil)
(defvar-local igist-languages-filters nil)
(defvar-local igist-files-filter nil)
(defvar-local igist-description-filter nil)
(defvar-local igist-filters nil)
(defvar-local igist-rendered-hash nil)
(defvar-local igist-default-collapsed nil)



(defvar igist-tabulated-list--original-order nil)

(defcustom igist-tabulated-list-gui-sort-indicator-asc ?▼
  "Indicator for columns sorted in ascending order, for GUI frames.
See `igist-tabulated-list-tty-sort-indicator-asc' for the indicator used on
`text-mode' frames."
  :group 'igist
  :type 'character)

(defcustom igist-tabulated-list-gui-sort-indicator-desc ?▲
  "Indicator for columns sorted in descending order, for GUI frames.
See `igist-tabulated-list-tty-sort-indicator-desc' for the indicator used on
`text-mode' frames."
  :group 'igist
  :type 'character)

(defcustom igist-tabulated-list-tty-sort-indicator-asc ?v
  "Indicator for columns sorted in ascending order, for `text-mode' frames.
See `igist-tabulated-list-gui-sort-indicator-asc' for the indicator used on GUI
frames."
  :group 'igist
  :type 'character)

(defcustom igist-tabulated-list-tty-sort-indicator-desc ?^
  "Indicator for columns sorted in descending order, for `text-mode' frames.
See `igist-tabulated-list-gui-sort-indicator-desc' for the indicator used on GUI
frames."
  :group 'igist
  :type 'character)

(defcustom igist-tabulated-list-padding 2
  "Number of characters preceding each IGist List mode entry."
  :group 'igist
  :type 'integer)

(defcustom igist-debug nil
  "Whether to allow debug logging.

Debug messages are logged to the *IGIST-DEBUG* buffer.

If t, all messages will be logged.
If a number, all messages will be logged, as well shown via `message'.
If a list, it is a list of the types of messages to be logged."
  :group 'igist
  :type '(radio
          (const :tag "none" nil)
          (const :tag "all" t)
          (checklist :tag "custom"
                     (integer :tag "Allow echo message buffer")
                     (const :tag "Loaded list callback" list-callback)
                     (const :tag "Update rerender" list-update)
                     (const :tag "Print list" list-print)
                     (symbol :tag "Other"))))

(defcustom igist-use-header-line t
  "Whether the Igist List buffer should use a header line.
If nil, an overlay will be used."
  :type 'boolean
  :group 'igist)

(defcustom igist-immediate-resize-strategy 20
  "Strategy for resizing tabulated entries.

This variable is used in the `igist-tabulated-list-widen-current-column' to
prevent performance issues. According to it's value, some entries may be updated
to this new width immediately, while others - after a slight delay.

- If the value is an integer (e.g. 20), then that many entries near the current
entry will be adjusted immediately. The remaining entries are re-rendered with
the updated new width after a debounced delay of 0.5 seconds.

- If the value is t, all entries in the list will have their column width
changed immediately.

- If the value is `visible', only the on-screen entries in the list will have
their column width changed immediately. Off-screen entries will be updated after
a debounced delay of 1 second.

- If the value is nil or have any other value, only the entry pointed by the
cursor will be altered immediately. The remaining entries are re-rendered with
the updated new width after a debounced delay of 0.5 seconds.

The debouncing mechanism prevents multiple rapid call executions in quick
succession, thereby improving the overall performance while providing immediate
visual feedback for the resizing operation."
  :type '(radio
          (const :tag "Resize only current entry" nil)
          (integer :tag "Maxiumum number of entries" 20)
          (const :tag "All visible entries within the window" visible)
          (const :tag "All entries" t))
  :group 'igist)

(defvar-local igist-tabulated-list-entries nil
  "Entries displayed in the current IGist Buffer.")
(put 'igist-tabulated-list-entries 'permanent-local t)


(defvar-local igist-tabulated-list-sort-key nil
  "Sort key for the current Igist List mode buffer.
If nil, no additional sorting is performed.
Otherwise, this should be a cons cell (NAME . FLIP).
NAME is a string matching one of the column names in
`igist-list-format' (the corresponding SORT entry in
`igist-list-format' then specifies how to sort).  FLIP, if
non-nil, means to invert the resulting sort.")
(put 'igist-tabulated-list-sort-key 'permanent-local t)

(defsubst igist-alist-get-symb (key alist)
  "Find the first element of ALIST whose car is eq KEY and return its cdr."
  (cdr (assq key alist)))

(defsubst igist-alist-get (key alist)
  "Find the first element of ALIST whose car equals KEY and return its cdr."
  (cdr (assoc key alist)))

(defsubst igist-tabulated-list-get-id (&optional pos)
  "Return the entry ID of the IGist entry at POS.
POS, if omitted or nil, defaults to point."
  (get-text-property (or pos (point)) 'igist-tabulated-list-id))

(defun igist-debug (tag &rest args)
  "Log debug messages based on the variable `igist-debug'.

Argument TAG is a symbol or string used to identify the debug message.

Remaining arguments ARGS are format string followed by objects to format,
similar to `format' function arguments."
  (when (and igist-debug
             (or (eq igist-debug t)
                 (numberp igist-debug)
                 (and (listp igist-debug)
                      (memq tag igist-debug))))
    (with-current-buffer (get-buffer-create "*IGIST-DEBUG*")
      (goto-char (point-max))
      (insert (format "%s" tag) " -> " (apply #'format args) "\n")
      (when (numberp igist-debug)
        (apply #'message args)))))

(defun igist-find-entry-bounds (id)
  "Find and return the boundaries of a specific entry in a tabulated list.

Argument ID is a value that is used to find the entry bounds in the igist
tabulated list."
  (require 'text-property-search)
  (pcase-let ((`(,beg . ,end)
               (cond ((equal (igist-tabulated-list-get-id) id)
                      (igist-property-boundaries 'igist-tabulated-list-id))
                     ((text-property-search-forward
                       'igist-tabulated-list-id
                       id
                       t)
                      (forward-char -1)
                      (igist-property-boundaries 'igist-tabulated-list-id))
                     ((text-property-search-backward 'igist-tabulated-list-id
                                                     id
                                                     t)
                      (igist-property-boundaries 'igist-tabulated-list-id)))))
    (when beg
      (cons beg end))))

(defun igist-update-entry (data)
  "Update a specific row in the tabulated list with new DATA.

Argument DATA is a list that contains the DATA to be updated in the row."
  (pcase-let* ((col (current-column))
               (`(,beg . ,end)
                (save-excursion
                  (igist-find-entry-bounds (cdr (assq 'id data))))))
    (when (and beg end)
      (goto-char beg)
      (let ((inhibit-read-only t))
        (delete-region beg (1+ end))
        (igist-render-entry data)
        (goto-char beg)
        (move-to-column col)))))

(defun igist-remove-entry (id)
  "Remove a specific entry identified by its ID from the igist tabulated list.

Argument ID is a value that identifies the entry to be removed from the list."
  (pcase-let* ((col (current-column))
               (`(,beg . ,end)
                (save-excursion
                  (igist-find-entry-bounds id))))
    (when (and beg end)
      (goto-char beg)
      (let ((inhibit-read-only t))
        (delete-region beg (1+ end))
        (goto-char beg)
        (move-to-column col)))))

(defun igist-collapse-row-children ()
  "Collapse the children of a row in a tabulated list."
  (when-let* ((id (igist-tabulated-list-get-id)))
    (setq igist-list-hidden-ids (push id igist-list-hidden-ids))
    (igist-update-entry (gethash id igist-rendered-hash))))

(defun igist-expand-row-children ()
  "Expand the row children in a tabulated list.

Argument VALUE is an optional parameter that represents the entries of
subcolumns if provided, otherwise it get the entries from the
`igist-list-response'."
  (when-let* ((id (igist-tabulated-list-get-id)))
    (setq igist-list-hidden-ids (delete id igist-list-hidden-ids))
    (igist-update-entry (gethash id igist-rendered-hash))))

(defun igist-entry-expanded-p (id)
  "Check if ID is a member of `igist-list-hidden-ids''.

Argument ID is the identifier that will be checked for membership in the list
`igist-list-hidden-ids'."
  (not (member id igist-list-hidden-ids)))

(defun igist-toggle-children-row (&optional _subentries)
  "Toggle visibility of row's children in igist mode.

Argument SUBENTRIES is an optional argument that specifies the subentries to be
expanded when toggling the children row."
  (when-let* ((id (igist-tabulated-list-get-id)))
    (if (igist-entry-expanded-p id)
        (igist-collapse-row-children)
      (igist-expand-row-children))))

(defun igist-toggle-all-children ()
  "Toggle the visibility of all children in the igist tabulated list."
  (interactive)
  (setq igist-default-collapsed (not igist-list-hidden-ids))
  (setq igist-list-hidden-ids (if igist-list-hidden-ids
                                  nil
                                (mapcar (apply-partially
                                         #'igist-alist-get-symb 'id)
                                        igist-tabulated-list-entries)))
  (igist-tabulated-list-print t))

(defun igist-toggle-row-children-at-point ()
  "Toggle visibility of current row's children at point."
  (interactive)
  (igist-toggle-children-row))

(defun igist--format-plural (count singular-str)
  "Format COUNT with SINGULAR-STR, adding \"s\" for plural.

Argument COUNT is an integer representing the quantity to consider for
pluralization.

Argument SINGULAR-STR is a string representing the singular form of the word to
be potentially pluralized."
  (concat (format "%d " count)
          (concat singular-str
                  (if (= count 1) "" "s"))))

(defun igist-format-time-diff (time)
  "Format a human-readable string representing TIME difference.

Argument TIME is a time value representing the number of seconds since the epoch
\\=(January 1, 1970, 00:00:00 GMT)."
  (let ((diff-secs
         (- (float-time (encode-time (append (list 0)
                                             (cdr (decode-time
                                                   (current-time))))))
            (float-time
             (encode-time (append (list 0)
                                  (cdr (decode-time time))))))))
    (if (zerop (round diff-secs))
        "Now"
      (let* ((past (> diff-secs 0))
             (diff-secs-int (if past diff-secs (- diff-secs)))
             (suffix (if past "ago" "from now"))
             (minutes-secs 60)
             (hours-secs (* 60 minutes-secs))
             (day-secs (* 24 hours-secs))
             (month-secs (* 30 day-secs))
             (year-secs (* 365 day-secs))
             (res
              (cond ((< diff-secs-int minutes-secs)
                     (igist--format-plural (truncate diff-secs-int) "second"))
                    ((< diff-secs-int hours-secs)
                     (igist--format-plural (truncate (/ diff-secs-int
                                                        minutes-secs))
                                           "minute"))
                    ((< diff-secs-int day-secs)
                     (igist--format-plural (truncate
                                            (/ diff-secs-int hours-secs))
                                           "hour"))
                    ((< diff-secs-int month-secs)
                     (igist--format-plural (truncate (/ diff-secs-int day-secs))
                                           "day"))
                    ((< diff-secs-int year-secs)
                     (igist--format-plural (truncate
                                            (/ diff-secs-int month-secs))
                                           "month"))
                    (t
                     (let* ((months (truncate (/ diff-secs-int month-secs)))
                            (years (/ months 12))
                            (remaining-months (% months 12)))
                       (string-join
                        (delq nil
                              (list
                               (when (> years 0)
                                 (igist--format-plural years "year"))
                               (when (> remaining-months 0)
                                 (igist--format-plural remaining-months "month"))))
                        " "))))))
        (concat res " " suffix)))))


(defun igist-render-time (value)
  "Format a given VALUE as a date and time.

Argument VALUE is the input value that will be used to calculate the rendered
time."
  (if value
      (igist-format-time-diff
       (parse-iso8601-time-string value))
    ""))

(defun igist-render-comments (comments)
  "Default renderer for COMMENTS column."
  (if (igist--current-provider-capable-p 'comments)
      (list (format "%s" (or comments 0))
            'action #'igist-load-comments)
    "—"))

(defun igist-render-user (owner)
  "Default renderer for OWNER column."
  (let ((user (igist-alist-get-symb
               'login owner)))
    (list (or (igist-alist-get-symb
               'login owner)
              "")
          'button-data user
          'action #'igist-explore-load-other-user-gists)))

(defun igist-render-public (public)
  "Default renderer for PUBLIC column."
  (if public "Public" "Secret"))

(defun igist-render-visibility (visibility)
  "Render a provider VISIBILITY value."
  (if (stringp visibility)
      (capitalize visibility)
    ""))

(defun igist--display-description (item)
  "Return ITEM's description or title for display."
  (let ((description (igist-alist-get-symb 'description item)))
    (if (and (stringp description) (not (string-empty-p description)))
        description
      (or (igist-alist-get-symb 'title item) ""))))

(defun igist-render-url (url)
  "Render URL as a browseable button.

Render the URL for browsing."
  (if (stringp url)
      (list url 'action #'browse-url 'button-data url)
    ""))

(defun igist-render-api-url (url)
  "Render API URL and download it.

Render the API URL for the given URL."
  (if (stringp url)
      (list url 'action (lambda (it)
                          (kill-new it)
                          (igist-message "Copied %s" it))
            'button-data url)
    ""))

(defun igist-render-language (language)
  "Default renderer for LANGUAGE column."
  (list
   (or language "None")
   'action #'igist-toggle-language-filter
   'button-data (or language "None")))

(defvar igist-default-formats
  '((id "ID" 9 nil "%s" :pad-right 4)
    (description "Description" 50 igist-sort-pred-string "%s")
    (created_at "Created" 15 igist-sort-pred-date igist-render-time)
    (updated_at "Updated" 15 igist-sort-pred-date igist-render-time)
    (owner "User" 10 t igist-render-user)
    (comments "Comments" 9 igist-sort-pred-integer igist-render-comments
              :center-align t)
    (public "Public" 8 igist-sort-pred-boolean igist-render-public)
    (visibility "Visibility" 10 igist-sort-pred-string
                igist-render-visibility)
    (files "Files" 10 igist-sort-pred-list "%s"
           :children ((filename "File" 90 nil "%s")
                      (language "Language" 8
                                nil igist-render-language :right-align t))
           :align-to-column 1)
    (comments_url "Comment URL" 8 igist-sort-pred-string "%s")
    (html_url "URL" 20 igist-sort-pred-string igist-render-url)
    (forks_url "Forks" 20 igist-sort-pred-string igist-render-api-url)
    (truncated "Trunc." 4 t "%s" :center-align t)
    (git_push_url "Push URL" 20 igist-sort-pred-string igist-render-api-url)
    (git_pull_url "Pull URL" 20 igist-sort-pred-string igist-render-api-url)))

(defvar igist-sort-pred-alist
  '((id . igist-sort-pred-string)
    (url . igist-sort-pred-string)
    (forks_url . igist-sort-pred-string)
    (commits_url . igist-sort-pred-string)
    (node_id . igist-sort-pred-string)
    (git_pull_url . igist-sort-pred-string)
    (git_push_url . igist-sort-pred-string)
    (html_url . igist-sort-pred-string)
    (public . igist-sort-pred-boolean)
    (visibility . igist-sort-pred-string)
    (created_at . igist-sort-pred-date)
    (updated_at . igist-sort-pred-date)
    (description . igist-sort-pred-string)
    (comments . igist-sort-pred-integer)
    (comments_url . igist-sort-pred-string)
    (owner . igist-sort-pred-owner-login)
    (files . igist-sort-pred-list)))

(defvar igist-explore-buffer-name "*igist-explore*"
  "Buffer name for tabulated gists display of multiple owners.")

(defcustom igist-explore-gists-init-collapsed t
  "Whether the gists should be collapsed by default in explore buffers."
  :type 'boolean
  :group 'igist)

(defcustom igist-user-gists-init-collapsed nil
  "Whether the gists should be collapsed by default in user buffers."
  :type 'boolean
  :group 'igist)

(defun igist-make-column-custom-type (field-name &optional width)
  "Create a custom column type for the igist interface.

Argument FIELD-NAME is the name of the field for which a custom column type is
being created.
Argument WIDTH is an optional argument that specifies the WIDTH of the column;
if not provided, the length of the field name is used as the WIDTH."
  (let ((title (capitalize (car
                            (split-string
                             (symbol-name field-name) "[^a-z]" t))))
        (default-sorter (cdr (assq field-name igist-sort-pred-alist)))
        (default-formatter (or
                            (car (nthcdr 4 (assq field-name
                                                 igist-default-formats)))
                            "%s"))
        (props `(set
                 :inline t
                 (list
                  :inline t
                  (radio :value :center-align
                         (const
                          :tag "Right"
                          :right-align)
                         (const
                          :tag "Center"
                          :center-align))
                  (const :format "" t))
                 (list
                  :format "%v"
                  :inline t
                  (const
                   :format ""
                   :pad-right)
                  (integer :tag ":pad-right" 1)))))
    (when (eq field-name 'files)
      (setq props (append props '((list
                                   :format "%v"
                                   :inline t
                                   (const
                                    :format ""
                                    :align-to-column)
                                   (integer :tag ":align-to-column" 1))
                                  (list
                                   :format "%v"
                                   :inline t
                                   (const
                                    :format ""
                                    :children)
                                   (alist
                                    :tag "Subrow"
                                    :key-type (choice
                                               (const :tag "Filename" filename)
                                               (const :tag "Language" language)
                                               (const :tag "Raw_url" raw_url)
                                               (const :tag "Size" size))
                                    :value-type
                                    (list
                                     (string :tag "Column Name")
                                     (integer :tag "Column Width" 10)
                                     (choice
                                      (boolean :tag "Sortable")
                                      (function :tag "Sort function"))
                                     (choice :value "%s"
                                             (string
                                              :tag "Format")
                                             (function :tag "Formatter"))
                                     (set
                                      :inline t
                                      (list
                                       :inline t
                                       (radio :value :center-align
                                              (const
                                               :tag "Right"
                                               :right-align)
                                              (const
                                               :tag "Left"
                                               :center-align))
                                       (const :format "" t))
                                      (list
                                       :format "%v"
                                       :inline t
                                       (const
                                        :format ""
                                        :pad-right)
                                       (integer :tag ":pad-right" 1))))))))))
    `(list
      :tag ,(symbol-name field-name)
      (const ,field-name)
      (string
       :tag "Column Name"
       :completions
       (lambda
         (string pred action)
         (let ((completion-ignore-case t))
           (complete-with-action action (list ,title) string pred)))
       :value ,title)
      (integer :tag "Column Width" ,(or width
                                        (length title)))
      (choice
       :tag "Sortable"
       :value ,default-sorter
       (boolean :tag "Sortable" t)
       (function :tag "Sort function" ,default-sorter))
      ,(if (stringp default-formatter)
           `(radio :value ,default-formatter
                   (string :tag "Format" "%s")
                   (function :tag "Formatter"))
         `(radio :value ,default-formatter
                 (string :tag "Format" "%s")
                 (function :tag "Formatter" ,default-formatter)))
      ,props)))


(defcustom igist-explore-format '((id "ID" 10 nil "%s" :pad-right 4)
                                  (description "Description" 50
                                               igist-sort-pred-string "%s")
                                  (updated_at "Updated" 15 igist-sort-pred-date
                                              igist-render-time)
                                  (owner "User" 10 t igist-render-user
                                         :center-align t
                                         :pad-right 4)
                                  (comments "Comments" 9 igist-sort-pred-integer
                                            igist-render-comments
                                            :center-align t)
                                  (files "Files" 10 igist-sort-pred-list "%s"
                                         :children
                                         ((filename "File" 90 nil "%s")
                                          (language "Language" 8 nil
                                                    igist-render-language
                                                    :right-align t))
                                         :align-to-column 1))
  "The format of the Explore Public Gists tabulated buffers.

Each element in the alist represents a column and has the following structure:

\(FIELD COLUMN-NAME WIDTH SORTABLE FORMAT-FUNCTION/FORMAT-STRING PROPS)

- FIELD: Specifies the field name or key for the column.
- COLUMN-NAME: Specifies the name or label for the column.
- WIDTH: Specifies the width of the column.
- SORTABLE: Indicates whether the column is sortable. Can be t, nil or
a function.
- FORMAT-FUNCTION/FORMAT-STRING: Specifies the function or format string
 used to format the data. A function will be called with the value of
the corresponding field name.
- PROPS is a plist of additional column properties.

Currently supported properties are:
   - :center-align or :right-align:
If non-nil, align the column should be center or right-aligned.
   - :pad-right: Number of additional padding spaces to theright of the column,
   - :children - Specification expandable row values in the same format,
      but without PROPS:
\(FIELD COLUMN-NAME WIDTH SORTABLE FORMAT-FUNCTION/FORMAT-STRING)
   - :align-to-column - index of parent column to align children.

User can interactively add or remove columns, edit them adjusts the
width of the columns with transient inferface:

- `igist-table-menu'

and save the result with command `igist-save-column-settings'."
  :type `(repeat
          (choice
           :tag "Column"
           :value ,(car (last igist-default-formats))
           ,@(mapcar (lambda (it)
                       (igist-make-column-custom-type it))
                     '(id description comments owner
                          user
                          files
                          node_id git_pull_url
                          url forks_url commits_url
                          git_push_url
                          html_url public visibility created_at
                          updated_at
                          comments_url truncated))))
  :group 'igist)

(defcustom igist-list-format '((id "ID" 9 nil "%s" :pad-right 4)
                               (description "Description" 50
                                            igist-sort-pred-string "%s")
                               (public "Public" 8 igist-sort-pred-boolean
                                       igist-render-public)
                               (updated_at "Updated" 15 igist-sort-pred-date
                                           igist-render-time)
                               (comments "Comments" 9 igist-sort-pred-integer
                                         igist-render-comments
                                         :center-align t)
                               (files "Files" 10 igist-sort-pred-list "%s"
                                      :children
                                      ((filename "File" 90 nil "%s")
                                       (language "Language" 8 nil
                                                 igist-render-language
                                                 :right-align t))
                                      :align-to-column 1))
  "The format of the Gists to display in users buffers.

Each element in the alist represents a column and has the following structure:

\(FIELD COLUMN-NAME WIDTH SORTABLE FORMAT-FUNCTION/FORMAT-STRING PROPS)

- FIELD: Specifies the field name or key for the column.
- COLUMN-NAME: Specifies the name or label for the column.
- WIDTH: Specifies the width of the column.
- SORTABLE: Indicates whether the column is sortable. Can be t, nil or
a function.
- FORMAT-FUNCTION/FORMAT-STRING: Specifies the function or format string
 used to format the data. A function will be called with the value of
the corresponding field name.
- PROPS is a plist of additional column properties.

Currently supported properties are:
   - :center-align or :right-align:
If non-nil, align the column should be center or right-aligned.
   - :pad-right: Number of additional padding spaces to theright of the column,
   - :children - Specification expandable row values in the same format,
      but without PROPS:
\(FIELD COLUMN-NAME WIDTH SORTABLE FORMAT-FUNCTION/FORMAT-STRING)
   - :align-to-column - index of parent column to align children.

User can interactively add or remove columns, edit them adjusts the
width of the columns with transient inferface:

- `igist-table-menu'

and save the result with command `igist-save-column-settings'."
  :type `(repeat
          (choice
           :tag "Column"
           :value ,(car (last igist-default-formats))
           ,@(mapcar (lambda (it)
                       (igist-make-column-custom-type it))
                     '(id description comments owner
                          user
                          files
                          node_id git_pull_url
                          url forks_url commits_url
                          git_push_url
                          html_url public visibility created_at
                          updated_at
                          comments_url truncated))))
  :group 'igist)

(defcustom igist-provider-table-formats nil
  "Provider-specific saved table format overrides.

Each alist entry has the form (FORGE . PLIST), where PLIST may contain
`:list' and `:explore' formats.  When an override is absent, igist derives
the provider view from `igist-list-format' or `igist-explore-format' and
the provider's supported column fields.  This preserves the historical
GitHub options while allowing other forges to save independent layouts."
  :group 'igist
  :type '(alist :key-type symbol :value-type sexp))

(defcustom igist-enable-copy-gist-url-p 'after-new
  "Whether and when to add new or updated gist's URL to kill ring."
  :group 'igist
  :type '(radio
          (const :tag "After creating new and saving existing gists" t)
          (const :tag "After saving existing gists" after-update)
          (const :tag "After creating new gist" after-new)
          (const :tag "Never" nil)))

(defcustom igist-mode-for-comments 'markdown-mode
  "Major mode when editing and viewing comments.
Program `pandoc' should be installed for `org-mode'."
  :type '(radio
          (const :tag "Org mode" org-mode)
          (const :tag "Markdown" markdown-mode)
          (function :tag "Other"))
  :group 'igist)

(defcustom igist-ask-for-description 'before-save
  "When to prompt for description before posting new gists."
  :type '(radio
          (const :tag "Never" nil)
          (const :tag "Immediately" immediately)
          (const :tag "Auto" auto)
          (const :tag "Before posting" before-save))
  :group 'igist)

(defun igist-check-per-page-range (n)
  "Validate per page N."
  (and (numberp n)
       (>= n 1)
       (<= n 100)))

(defcustom igist-per-page-limit 30
  "The number of results per page. It should be the value between 30 to 100."
  :type '(restricted-sexp
          :tag "Per page"
          :value 30
          :match-alternatives (igist-check-per-page-range))
  :group 'igist)

(defcustom igist-message-function 'minibuffer-message
  "Function to show messages.
Should accept the same arguments as `message'."
  :type '(choice
          (const :tag "None" nil)
          (function :tag "Function"))
  :group 'igist)

(defvar igist-before-save-hook '()
  "A list of hooks run before posting gist.")

(defcustom igist-forge 'github
  "Forge used for new igist operations.

Existing list, edit and comment buffers may retain a buffer-local forge,
which takes precedence over this option.  GitHub is the default provider;
GitLab supports listing, reading, creating, updating and deleting snippets."
  :group 'igist
  :type '(choice
          (const :tag "GitHub" github)
          (const :tag "GitLab" gitlab)))

(defcustom igist-current-user-name ""
  "The GitHub username for the current user.

This is the username used by the `igist' for interactions
with the GitHub service. Setting this variable allows the
package to make requests on behalf of the user for actions such
as listing or creating gists."
  :group 'igist
  :type 'string)

(defcustom igist-auth-marker 'igist
  "GitHub OAuth token or suffix added to the USERNAME^MARKER in auth sources.

This variable can either hold an explicit OAuth token as a string,
in which case igist will use this token for authentication, or a
symbol that is used as a suffix for the `login' field in `auth-sources'.

For example, if you set this to the symbol `igist' (the default setting),
you would add an entry like this to your auth-sources:

\"machine api.github.com login GITHUB_USERNAME^igist password GITHUB_TOKEN\".

Igist will then use the GITHUB_TOKEN from this entry when authenticating
with the GitHub API."
  :group 'igist
  :type '(radio
          (string :tag "OAuth Token")
          (symbol :tag "Suffix" igist)))

(defcustom igist-gitlab-host "gitlab.com/api/v4"
  "GitLab REST API host used for snippet operations.

The value includes GitLab's API prefix because `ghub-request' appends
provider resources directly to this host.  For a self-managed instance,
use a value such as \"gitlab.example.com/api/v4\".  The value may also
be a function of no arguments which returns such a string."
  :group 'igist
  :type '(choice
          (string :tag "Host")
          (function :tag "Host function")))

(defcustom igist-gitlab-current-user-name ""
  "The GitLab username used for authenticated snippet operations."
  :group 'igist
  :type 'string)

(defcustom igist-gitlab-auth-marker 'igist
  "GitLab token or auth-source login suffix used by igist.

When this is a symbol, an auth-source entry has the form
\"machine HOST login GITLAB_USERNAME^MARKER password GITLAB_TOKEN\".
When this is a string, use it directly as the token."
  :group 'igist
  :type '(radio
          (string :tag "Private token")
          (symbol :tag "Suffix" igist)))

(defcustom igist-clone-default-directory 'igist-clone-get-default-directory
  "Default directory to use when `igist-clone-gist' reads destination.
If nil or symbol `default-directory' then use the value of `default-directory'.
If a directory, then use that.  If a function, then call that
with the gist id as only argument and use the returned value."
  :group 'igist
  :type '(radio (const     :tag "value of default-directory" default-directory)
                (directory :tag "constant directory")
                (function  :tag "function's value")))

(defvar igist-github-token-scopes '(gist)
  "The required GitHub API scopes.

You need the gist OAuth scope and a token.

You have to manually create or update the token at
https://github.com/settings/tokens.  This variable
only serves as documentation.")

(defvar-local igist-current-gist-error nil
  "Current gist error in the edit buffer.")

(put 'igist-current-gist-error 'permanent-local t)

(defvar-local igist-current-gist-loading nil
  "Current gist status in the edit buffer.")

(put 'igist-current-gist-loading 'permanent-local t)

(defvar-local igist-current-gist nil
  "Current gist in the edit buffer.")

(put 'igist-current-gist 'permanent-local t)

(defvar-local igist-current-description nil
  "Current gist description in the edit buffer.")

(put 'igist-current-description 'permanent-local t)

(defvar-local igist-current-public nil
  "Whether the current gist in the edit buffer is public or private.")

(put 'igist-current-public 'permanent-local t)

(defvar-local igist-current-filename nil
  "Current gist filename.")

(put 'igist-current-filename 'permanent-local t)

(defvar-local igist-comment-gist-id nil
  "Current gist's id in the comment buffer.")

(put 'igist-comment-gist-id 'permanent-local t)

(defvar-local igist-comment-id nil
  "Current comment id.")

(put 'igist-comment-id 'permanent-local t)

(defvar-local igist-list-loading nil)
(defvar-local igist-list-page 0)
(defvar-local igist-list-cancelled nil)

(defvar igist-normalized-gists nil)

(defvar-local igist--context nil
  "Provider context associated with the current igist buffer.

The value is an internal plist containing at least `:forge' and
`:host'.")

(put 'igist--context 'permanent-local t)

(defconst igist--providers
  '((github
     :label "GitHub"
     :item-singular "gist"
     :item-plural "gists"
     :host "api.github.com"
     :user-name-function igist-get-current-user-name
     :column-fields (id description created_at updated_at owner comments
                        public files comments_url html_url forks_url truncated
                        git_push_url git_pull_url url commits_url node_id user)
     :file-column-fields (filename language raw_url size type)
     :operations (:create igist--github-create-request
                  :delete-file igist--github-delete-file-request
                  :delete-item igist--github-delete-item-request
                  :get-item igist--github-get-item-request
                  :list igist--github-list-request
                  :read-content igist--github-read-content
                  :update igist--github-update-request
                  :update-description igist--github-update-description-request)
     :capabilities (clone comments create delete edit fork list multi-file
                          other-users public-list read star))
    (gitlab
     :label "GitLab"
     :item-singular "snippet"
     :item-plural "snippets"
     :host-function igist--gitlab-host
     :user-name-function igist-get-current-gitlab-user-name
     :public-list-authenticated t
     :column-fields (id description created_at updated_at owner visibility
                        files html_url git_push_url git_pull_url)
     :column-aliases ((public . visibility))
     :file-column-fields (filename language raw_url)
     :operations (:create igist--gitlab-create-request
                  :delete-file igist--gitlab-delete-file-request
                  :delete-item igist--gitlab-delete-item-request
                  :get-item igist--gitlab-get-item-request
                  :list igist--gitlab-list-request
                  :read-content igist--gitlab-read-content
                  :update igist--gitlab-update-request
                  :update-description igist--gitlab-update-description-request)
     :capabilities (create delete edit list multi-file public-list read)))
  "Internal descriptors for forge providers supported by igist.

This is not yet a public provider extension API.  Provider-specific
operations remain internal while the shared contract is exercised by
additional forges.")

(defvar igist-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'igist-save-current-gist-and-exit)
    (define-key map (kbd "C-c '") #'igist-save-current-gist-and-exit)
    (define-key map (kbd "C-c C-k") #'kill-current-buffer)
    (define-key map (kbd "M-o") #'igist-dispatch)
    (define-key map [remap save-buffer] #'igist-save-current-gist)
    map)
  "Keymap used in edit gist buffers.")

(defvar igist-comments-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'igist-post-comment)
    (define-key map (kbd "C-c C-k") #'kill-current-buffer)
    (define-key map (kbd "M-o") #'igist-dispatch)
    map)
  "Keymap for posting and editing comments.")

(defvar igist-list-mode-map
  (let ((map (make-sparse-keymap)))
    ;; gist actions
    (define-key map (kbd "RET") #'igist-list-edit-gist-at-point-async)
    (define-key map (kbd "v") #'igist-list-view-current)
    (define-key map (kbd "C-j") #'igist-list-view-current)
    (define-key map (kbd "+") #'igist-list-add-file)
    (define-key map (kbd "-") #'igist-delete-current-filename)
    (define-key map (kbd "D") #'igist-delete-current-gist)
    (define-key map (kbd "S") #'igist-star-gist)
    (define-key map (kbd "U") #'igist-unstar-gist)
    (define-key map (kbd "a") #'igist-add-comment)
    (define-key map (kbd "c") #'igist-load-comments)
    (define-key map (kbd "d") #'igist-list-edit-description)
    (define-key map (kbd "f") #'igist-fork-gist)
    (define-key map (kbd "w") #'igist-copy-gist-url)
    (define-key map (kbd "r") #'igist-browse-gist)
    (define-key map (kbd "L") #'igist-clone-gist)
    ;; list UI
    (define-key map (kbd "C") #'igist-table-menu)
    (define-key map (kbd "/") #'igist-filters-menu)
    (define-key map (kbd "?") #'igist-dispatch)
    (define-key map (kbd "K") #'igist-list-cancel-load)
    (define-key map (kbd "g") #'igist-list-refresh)
    (define-key map (kbd "s") #'igist-tabulated-list-sort)
    (define-key map (kbd "G") #'igist-tabulated-list-revert)
    (define-key map (kbd "}") #'igist-tabulated-list-widen-current-column)
    (define-key map (kbd "{") #'igist-tabulated-list-narrow-current-column)
    (define-key map (kbd "<backtab>") #'igist-toggle-all-children)
    (define-key map (kbd "<tab>") #'igist-toggle-row-children-at-point)
    (define-key map (kbd "M-[") #'igist-swap-current-column-backward)
    (define-key map (kbd "M-]") #'igist-swap-current-column)
    (define-key map (kbd "M-{") #'igist-swap-current-column-backward)
    (define-key map (kbd "M-}") #'igist-swap-current-column)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "C-M-f") #'igist-tabulated-forward-column)
    (define-key map (kbd "C-M-b") #'igist-tabulated-backward-column)
    (define-key map (kbd "C-M-n") #'igist-list-forward-row-and-preview)
    (define-key map (kbd "C-M-p") #'igist-list-backward-row-and-preview)
    ;; loading gists
    (set-keymap-parent map (make-composed-keymap button-buffer-map
                                                 special-mode-map))
    map)
  "Keymap used in tabulated gists views.")

(defvar igist-comments-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'igist-load-comments)
    (define-key map (kbd "D") #'igist-delete-comment-at-point)
    (define-key map (kbd "e") #'igist-add-or-edit-comment)
    (define-key map (kbd "+") #'igist-add-comment)
    (define-key map (kbd "-") #'igist-delete-comment-at-point)
    (define-key map (kbd "q") #'kill-current-buffer)
    map)
  "A keymap used for displaying comments.")

(defvar igist-tabulated-list-sort-button-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "<header-line> <mouse-1>")
                #'igist-tabulated-list-col-sort)
    (define-key map (kbd "<header-line> <mouse-2>")
                #'igist-tabulated-list-col-sort)
    (define-key map (kbd "<mouse-1>") #'igist-tabulated-list-col-sort)
    (define-key map (kbd "<mouse-2>") #'igist-tabulated-list-col-sort)
    "RET"                     #'igist-tabulated-list-sort
    map))

;; Macros
(defmacro igist-or (&rest functions)
  "Return an unary function which invoke FUNCTIONS until first non-nil result."
  (declare (debug t)
           (pure t)
           (side-effect-free t))
  `(lambda (it)
     (or
      ,@(mapcar (lambda (v)
                  (if (symbolp v)
                      `(,v it)
                    `(funcall ,v it)))
                functions))))

(defmacro igist-and (&rest functions)
  "Return an unary function which invoke FUNCTIONS until first nil result."
  (declare (debug t)
           (pure t)
           (side-effect-free t))
  `(lambda (it)
     (and
      ,@(mapcar (lambda (v)
                  (if (symbolp v)
                      `(,v it)
                    `(funcall ,v it)))
                functions))))

(defmacro igist-rpartial (fn &rest args)
  "Return a partial application of FN to right-hand ARGS.

ARGS is a list of the last N arguments to pass to FN. The result is a new
function which does the same as FN, except that the last N arguments are fixed
at the values with which this function was called."
  (declare (side-effect-free t))
  `(lambda (&rest pre-args)
     ,(car (list (if (symbolp fn)
                     `(apply #',fn (append pre-args (list ,@args)))
                   `(apply ,fn (append pre-args (list ,@args))))))))

(defmacro igist-pipe (&rest functions)
  "Return left-to-right composition from FUNCTIONS."
  (declare (debug t)
           (pure t)
           (side-effect-free t))
  `(lambda (&rest args)
     ,@(let ((init-fn (pop functions)))
         (list
          (seq-reduce
           (lambda (acc fn)
             (if (symbolp fn)
                 `(funcall #',fn ,acc)
               `(funcall ,fn ,acc)))
           functions
           (if (symbolp init-fn)
               `(apply #',init-fn args)
             `(apply ,init-fn args)))))))

(defmacro igist-compose (&rest functions)
  "Return right-to-left composition from FUNCTIONS."
  (declare (debug t)
           (pure t)
           (side-effect-free t))
  `(igist-pipe ,@(reverse functions)))

(defmacro igist-with-exisiting-buffer (buffer-or-name &rest body)
  "Expand BODY in buffer BUFFER-OR-NAME if it exists and visible."
  (declare (indent 1))
  (let ((buffname-var (make-symbol "buffname-var"))
        (buff-var (make-symbol "buff-var")))
    `(let* ((,buffname-var ,buffer-or-name)
            (,buff-var (and ,buffname-var
                            (get-buffer ,buffname-var))))
       (when (buffer-live-p ,buff-var)
         (with-current-buffer ,buff-var
           (progn ,@body))))))

(defun igist-get-current-user-name ()
  "Return the current user's name if it's a non-empty string."
  (when (and igist-current-user-name
             (stringp igist-current-user-name)
             (not (string-empty-p igist-current-user-name)))
    igist-current-user-name))

(defun igist--current-forge (&optional object)
  "Return the forge for OBJECT or the current igist context.

OBJECT is a normalized igist alist.  Its `forge' property takes
precedence over the buffer-local provider context, which in turn takes
precedence over the user option `igist-forge'."
  (plist-get (igist--current-context object) :forge))

(defun igist--provider (&optional forge)
  "Return the internal descriptor for FORGE.

When FORGE is nil, use `igist--current-forge'.  Signal an error when
the selected forge has no registered provider."
  (let ((forge (or forge (igist--current-forge))))
    (or (alist-get forge igist--providers)
        (error "No igist provider is registered for %S" forge))))

(defun igist--provider-get (property &optional forge)
  "Return PROPERTY from the descriptor for FORGE.

When FORGE is nil, use `igist--current-forge'."
  (plist-get (igist--provider forge) property))

(defun igist--provider-host (&optional forge)
  "Return the configured API host for FORGE."
  (let ((provider (igist--provider forge)))
    (or (plist-get provider :host)
        (when-let* ((function (plist-get provider :host-function)))
          (funcall function))
        (error "Igist provider %S does not define an API host"
               (or forge (igist--current-forge))))))

(defun igist--provider-capable-p (capability &optional forge)
  "Return non-nil when FORGE supports CAPABILITY.

When FORGE is nil, use `igist--current-forge'."
  (and (memq capability
             (igist--provider-get :capabilities forge))
       t))

(defun igist--provider-column-fields (&optional forge child)
  "Return FORGE's supported column fields.

When CHILD is non-nil, return supported file-subrow fields."
  (igist--provider-get (if child
                           :file-column-fields
                         :column-fields)
                       forge))

(defun igist--provider-column-field (field forge)
  "Return the provider column field corresponding to FIELD on FORGE."
  (or (alist-get field
                 (igist--provider-get :column-aliases forge)
                 nil nil #'eq)
      field))

(defun igist--default-column-spec (field)
  "Return the default column specification for FIELD."
  (assq field igist-default-formats))

(defun igist--provider-filter-column-spec (spec forge &optional child)
  "Return provider-compatible copy of column SPEC for FORGE.

Return nil when the field is unsupported.  When CHILD is non-nil,
interpret SPEC as a file-subrow column."
  (let* ((field (car spec))
         (provider-field (if child
                             field
                           (igist--provider-column-field field forge)))
         (supported (igist--provider-column-fields forge child)))
    (when (or (null supported)
              (memq provider-field supported))
      (when-let* ((result
                   (copy-tree
                    (if (eq field provider-field)
                        spec
                      (igist--default-column-spec provider-field)))))
        (when-let* ((props (nthcdr 5 result))
                    (children (plist-get props :children)))
          (setf (plist-get props :children)
                (delq nil
                      (mapcar
                       (lambda (column)
                         (igist--provider-filter-column-spec
                          column forge t))
                       children))))
        result))))

(defun igist--provider-filter-column-format (format &optional forge)
  "Return FORMAT filtered and adapted for FORGE."
  (let ((forge (or forge (igist--current-forge))))
    (delq nil
          (mapcar
           (lambda (spec)
             (igist--provider-filter-column-spec spec forge))
           format))))

(defun igist--table-format-kind (&optional mode)
  "Return the table format kind for MODE or the current major mode."
  (if (eq (or mode major-mode) 'igist-explore-mode)
      :explore
    :list))

(defun igist--provider-table-format-override (forge kind &optional formats)
  "Return FORGE's KIND override from FORMATS or saved provider formats."
  (plist-get (alist-get forge (or formats igist-provider-table-formats))
             kind))

(defun igist--provider-table-format (kind &optional forge fallback formats)
  "Return the active KIND table format for FORGE.

FALLBACK, when non-nil, replaces the corresponding historical format.
FORMATS, when non-nil, replaces `igist-provider-table-formats' while
looking up an override."
  (let* ((forge (or forge (igist--current-forge)))
         (override (igist--provider-table-format-override
                    forge kind formats))
         (base (or override
                   fallback
                   (symbol-value (if (eq kind :explore)
                                     'igist-explore-format
                                   'igist-list-format)))))
    (igist--provider-filter-column-format base forge)))

(defun igist--provider-column-catalog (&optional forge)
  "Return the column catalog available for FORGE."
  (igist--provider-filter-column-format igist-default-formats forge))

(defun igist--provider-operation (operation &optional forge)
  "Return the function implementing OPERATION for FORGE.

Signal an error when the provider does not implement OPERATION.  The
operation table is an internal plist stored in the provider descriptor."
  (let* ((forge (or forge (igist--current-forge)))
         (function (plist-get (igist--provider-get :operations forge)
                              operation)))
    (or function
        (error "Igist provider %S does not implement %S"
               forge operation))))

(defun igist--provider-call (operation forge &rest arguments)
  "Call FORGE's OPERATION with ARGUMENTS."
  (apply (igist--provider-operation operation forge) arguments))

(defun igist--require-provider-capability (capability &optional forge)
  "Require CAPABILITY from FORGE and return non-nil.

Signal a `user-error' naming the provider when it is unsupported."
  (let ((forge (or forge (igist--current-forge))))
    (unless (igist--provider-capable-p capability forge)
      (user-error "%s does not support this %s operation"
                  (igist--provider-get :label forge)
                  capability))
    t))

(defun igist--provider-read-content (object &optional callback errorback)
  "Read provider OBJECT content, optionally asynchronously.

When CALLBACK is non-nil, call it with the content string.  On an
asynchronous failure call ERRORBACK with the provider error."
  (let ((forge (igist--current-forge object)))
    (igist--require-provider-capability 'read forge)
    (igist--provider-call :read-content forge object callback errorback)))

(defun igist--provider-create-item (forge files description public
                                          &optional buffer callback context)
  "Create an item on FORGE from FILES.

FILES is a list of alists containing `filename' and `content'.
DESCRIPTION and PUBLIC describe the new item.  BUFFER owns request
status, and CALLBACK receives the provider-normalized response.
CONTEXT identifies the destination; it defaults to BUFFER's context
or FORGE's configured host."
  (igist--require-provider-capability 'create forge)
  (unless (and files
               (seq-every-p
                (lambda (file)
                  (and (stringp (igist-alist-get-symb 'filename file))
                       (stringp (igist-alist-get-symb 'content file))))
                files))
    (user-error "Creating an igist item requires named file content"))
  (igist--provider-call
   :create forge files description public buffer callback
   (or context
       (and (buffer-live-p buffer)
            (buffer-local-value 'igist--context buffer))
       (igist--make-context forge))))

(defun igist--provider-update-item (forge object original-filename filename
                                          description content public buffer
                                          callback)
  "Update provider OBJECT on FORGE.

ORIGINAL-FILENAME identifies an existing file when present; FILENAME
is its desired name.  DESCRIPTION, CONTENT and PUBLIC contain the
desired item state.  BUFFER owns request status, and CALLBACK receives
the provider-normalized response."
  (igist--require-provider-capability 'edit forge)
  (unless (and (igist-alist-get-symb 'id object)
               (stringp filename)
               (stringp content))
    (user-error "Updating an igist item requires an id and named content"))
  (igist--provider-call :update forge object original-filename filename
                        description content public buffer callback))

(defun igist--provider-delete-file (forge object filename &optional buffer
                                          callback)
  "Delete FILENAME from provider OBJECT on FORGE.

BUFFER owns request status, and CALLBACK receives the updated item."
  (igist--require-provider-capability 'edit forge)
  (unless (and (igist-alist-get-symb 'id object) (stringp filename))
    (user-error "Deleting an igist file requires an item id and filename"))
  (igist--provider-call :delete-file forge object filename buffer callback))

(defun igist--provider-delete-item (forge object &optional buffer callback)
  "Delete provider OBJECT on FORGE.

BUFFER owns request status, and CALLBACK is called after deletion."
  (igist--require-provider-capability 'delete forge)
  (unless (igist-alist-get-symb 'id object)
    (user-error "Deleting an igist item requires an id"))
  (igist--provider-call :delete-item forge object buffer callback))

(defun igist--provider-get-item (forge id &optional host)
  "Return the provider item identified by ID on FORGE and optional HOST."
  (igist--require-provider-capability 'read forge)
  (igist--provider-call :get-item forge id host))

(defun igist--provider-update-description (forge object description
                                                 &optional buffer callback)
  "Set provider OBJECT's DESCRIPTION on FORGE.

BUFFER owns request status, and CALLBACK receives the updated item."
  (igist--require-provider-capability 'edit forge)
  (unless (igist-alist-get-symb 'id object)
    (user-error "Updating an igist description requires an item id"))
  (igist--provider-call :update-description forge object description
                        buffer callback))

(defun igist--selected-provider-capable-p (capability)
  "Return non-nil when the selected provider supports CAPABILITY."
  (igist--provider-capable-p capability igist-forge))

(defun igist--current-provider-capable-p (capability)
  "Return non-nil when the current buffer provider supports CAPABILITY."
  (igist--provider-capable-p capability (igist--current-forge)))

(defun igist--selected-provider-user-name ()
  "Return the configured user name for the selected provider."
  (igist--provider-user-name igist-forge))

(defun igist--set-provider-user-name (forge user-name)
  "Set FORGE's configured USER-NAME and return it."
  (pcase forge
    ('github (setq-default igist-current-user-name user-name))
    ('gitlab (setq-default igist-gitlab-current-user-name user-name))
    (_ (error "Igist does not know how to configure user name for %S"
              forge)))
  user-name)

(defun igist--read-provider-user-name (forge &optional initial-input)
  "Read a user name for FORGE, offering INITIAL-INPUT."
  (pcase forge
    ('github (igist-change-user "GitHub user name: " initial-input))
    ('gitlab (read-string "GitLab user name: " initial-input))
    (_ (error "Igist does not know how to read a user name for %S" forge))))

(defun igist--ensure-provider-user-name (&optional forge)
  "Return FORGE's user name, prompting and saving it when necessary."
  (let* ((forge (or forge igist-forge))
         (user-name (igist--provider-user-name forge)))
    (or user-name
        (igist--set-provider-user-name
         forge (igist--read-provider-user-name forge)))))

(defun igist--provider-user-name (&optional forge)
  "Return the configured user name for FORGE, or nil.

When FORGE is nil, use `igist--current-forge'."
  (when-let* ((function (igist--provider-get :user-name-function forge)))
    (funcall function)))

(defun igist--gitlab-host ()
  "Return the configured GitLab API host."
  (let ((host (if (functionp igist-gitlab-host)
                  (funcall igist-gitlab-host)
                igist-gitlab-host)))
    (unless (and (stringp host)
                 (not (string-empty-p host)))
      (error "`igist-gitlab-host' must resolve to a non-empty string"))
    host))

(defun igist-get-current-gitlab-user-name ()
  "Return the configured GitLab user name, or nil when it is empty."
  (when (and (stringp igist-gitlab-current-user-name)
             (not (string-empty-p igist-gitlab-current-user-name)))
    igist-gitlab-current-user-name))

(defun igist--make-context (&optional forge host)
  "Return an internal provider context for FORGE and HOST.

When FORGE is nil, use `igist-forge'.  When HOST is nil, obtain it
from the registered provider descriptor."
  (let ((forge (or forge igist-forge 'github)))
    (list :forge forge
          :host (or host (igist--provider-host forge)))))

(defun igist--current-context (&optional object)
  "Return the provider context for OBJECT or the current buffer.

OBJECT is a normalized igist alist which may contain `forge' and
`host' properties.  Object properties take precedence over
`igist--context'.  Missing values are obtained from the selected
provider descriptor."
  (let* ((object-forge (igist-alist-get-symb 'forge object))
         (object-host (igist-alist-get-symb 'host object))
         (buffer-forge (plist-get igist--context :forge))
         (forge (or object-forge buffer-forge igist-forge 'github))
         (host (or object-host
                   (and (or (not object-forge)
                            (eq object-forge buffer-forge))
                        (plist-get igist--context :host))
                   (igist--provider-host forge))))
    (list :forge forge :host host)))

(defun igist--set-buffer-context (&optional context)
  "Associate the current buffer with provider CONTEXT.

When CONTEXT is nil, derive it from the current igist context."
  (setq-local igist--context (or context (igist--current-context))))

(defun igist--current-host (&optional object)
  "Return the provider host for OBJECT or the current igist context."
  (plist-get (igist--current-context object) :host))

(defun igist-get-user-buffer-name (user)
  "Return the GitHub USER's list-buffer name when USER is non-empty."
  (when user
    (concat "*igist-" user "*")))

(defun igist-get-logged-user-buffer ()
  "Retrieve buffer for the logged GitHub user."
  (let ((buff-name (igist-get-user-buffer-name
                    igist-current-user-name)))
    (and buff-name
         (get-buffer buff-name))))


(defun igist-get-gist-buffer (id filename &optional context)
  "Return gist's FILENAME buffer with ID.

Optional CONTEXT is an internal provider context plist.  Omitting it
preserves the historical GitHub naming behavior."
  (get-buffer
   (if context
       (igist--make-object-key
        `((id . ,id) (filename . ,filename))
        context)
     (concat id "-" filename))))

(defun igist-comments-list-mode-p ()
  "Return non nil if `igist-comments-list-mode' is active."
  (and (boundp 'igist-comments-list-mode)
       (symbol-value 'igist-comments-list-mode)))

(defun igist-edit-mode-p ()
  "Return non nil if `igist-edit-mode' is active."
  (and (boundp 'igist-edit-mode)
       (symbol-value 'igist-edit-mode)))

(defun igist-edit-ensure-edit-mode ()
  "Turn on `igist-edit-mode' if it is not active."
  (unless (igist-edit-mode-p)
    (igist-edit-mode)))

(defun igist-message (&rest args)
  "Apply `igist-message-function' with ARGS."
  (when igist-message-function
    (apply igist-message-function args)))


(defun igist--all-pass (item filters)
  "Apply all FILTERS to an ITEM and return t if it passes all.

Argument ITEM is the object that will be evaluated by the function or macro.
Argument FILTERS is a list of functions that will be applied to the item in
order."
  (not (catch 'found
         (dolist (filter filters)
           (unless (funcall filter item)
             (throw 'found t))))))

(defun igist-get-current-list-format-sym ()
  "Determine the current list format symbol based on the buffer type."
  (if (eq major-mode 'igist-explore-mode)
      'igist-explore-format
    'igist-list-format))

(defun igist-editable-p (&optional gist)
  "Check whether the current provider user can edit GIST."
  (let* ((item (or gist
                   (and (derived-mode-p 'igist-list-mode)
                        (igist-tabulated-gist-at-point))
                   (and (igist-edit-mode-p) igist-current-gist)))
         (forge (igist--current-forge item))
         (user-name (igist--provider-user-name forge)))
    (and user-name
         (cond (item
                (if-let* ((owner (igist-get-owner item)))
                    (equal user-name owner)
                  t))
               ((igist-edit-mode-p) t)))))

(defun igist-not-editable-p (&optional gist)
  "Return t if user `igist-current-user-name' cannot edit GIST."
  (not (igist-editable-p gist)))

(defun igist-forkable (&optional gist)
  "Return t if user `igist-current-user-name' can fork GIST."
  (and
   (igist-get-current-user-name)
   (when-let* ((owner (igist-get-owner (or
                                       gist
                                       (igist-tabulated-gist-at-point)
                                       igist-current-gist))))
     (not (equal (igist-get-current-user-name) owner)))))

(defun igist-get-current-gist-url ()
  "Return HTML URL from `igist-current-gist'."
  (igist-alist-get-symb 'html_url igist-current-gist))

(defun igist-get-current-gist-id ()
  "Return id from `igist-current-gist'."
  (igist-alist-get-symb 'id igist-current-gist))

(defun igist-get-comment-id-at-point ()
  "Return the value of `igist-comment-id' text property at point."
  (get-text-property (point) 'igist-comment-id))

(defun igist--request-format-error (err-status)
  "Format and return an igist error message from ERR-STATUS.

Argument ERR-STATUS is the value of `:error' property,
provided by `url-retrieve'."
  (concat (propertize
           "iGist error: "
           'face
           'error)
          (mapconcat
           (apply-partially
            #'format
            "%s")
           (delq nil
                 (list (or
                        (when-let* ((type
                                    (ignore-errors
                                      (cadr
                                       err-status))))
                          type)
                        err-status)
                       (ignore-errors
                         (caddr
                          err-status))
                       (ignore-errors
                         (alist-get
                          'message
                          (car-safe
                           (last
                            err-status))))
                       (ignore-errors
                         (alist-get
                          'documentation_url
                          (car-safe
                           (last
                            err-status))))))
           " ")))

;; Request api
(cl-defun igist-request (method resource &optional params &key query payload
                                headers silent unpaginate noerror reader auth
                                username host forge callback errorback value
                                buffer extra)
  "Make a METHOD request for RESOURCE with `ghub-request'.

If BUFFER is non-nil, it should be a buffer to show the spinner in the
mode line.

Arguments PARAMS, QUERY, PAYLOAD, HEADERS, SILENT, UNPAGINATE, NOERROR, READER,
USERNAME, AUTH, HOST, FORGE, CALLBACK, ERRORBACK, VALUE and EXTRA have the same
 meaning, as in `ghub-request'."
  (let ((edit-mode-p (and (buffer-live-p buffer)
                          (buffer-local-value
                           'igist-edit-mode buffer))))
    (when buffer
      (igist-set-loading t buffer))
    (igist--request method
                    resource
                    params
                    :username (or username (igist-get-current-user-name))
                    :query query
                    :auth (or auth
                              (when (igist-get-current-user-name)
                                igist-auth-marker)
                              'none)
                    :forge (or forge 'github)
                    :host (or host "api.github.com")
                    :callback
                    (lambda (value headers status req)
                      (unless (ghub-continue req)
                        (when buffer
                          (igist-set-loading nil buffer))
                        (when callback
                          (funcall callback value headers status
                                   req))))
                    :payload payload
                    :headers headers
                    :silent silent
                    :unpaginate unpaginate
                    :noerror noerror
                    :reader reader
                    :errorback
                    (lambda (err &rest args)
                      (igist-show-request-error err)
                      (when buffer
                        (igist-set-loading nil buffer))
                      (when edit-mode-p
                        (igist-with-exisiting-buffer buffer
                          (setq igist-current-gist-loading nil
                                igist-current-gist-error (or (igist--request-format-error err)
                                                             "IGist error while formating error status"))
                          (igist-update-gist-header-line)))
                      (when errorback
                        (apply errorback args)))
                    :value value
                    :extra extra)))

(cl-defun igist-get (resource &optional params &key buffer query payload headers
                              silent unpaginate noerror reader username auth
                              host callback errorback extra)
  "Make a `GET' request for RESOURCE, with optional query PARAMS.

With argument BUFFER show spinner in those buffer.

Arguments PARAMS, QUERY, PAYLOAD, HEADERS, SILENT, UNPAGINATE, NOERROR, READER,
USERNAME, AUTH, HOST, FORGE, CALLBACK, ERRORBACK, VALUE and EXTRA have the same
 meaning, as in `ghub-request'."
  (igist-request "GET" resource params
                 :buffer buffer
                 :query query
                 :payload payload
                 :headers headers
                 :silent silent
                 :unpaginate unpaginate
                 :noerror noerror
                 :reader reader
                 :username username
                 :auth auth
                 :host host
                 :callback callback
                 :errorback errorback
                 :extra extra))

(cl-defun igist-post (resource &optional params &key query payload headers
                               buffer silent unpaginate noerror reader username
                               auth host callback errorback extra)
  "Make a `POST' request for RESOURCE, with optional payload PARAMS.

If BUFFER is non-nil, it should be a buffer to show the spinner in the
mode line.

Arguments PARAMS, QUERY, PAYLOAD, HEADERS, SILENT, UNPAGINATE, NOERROR, READER,
USERNAME, AUTH, HOST, FORGE, CALLBACK, ERRORBACK, VALUE and EXTRA have the same
 meaning, as in `ghub-request'."
  (igist-request "POST" resource params
                 :query query
                 :buffer buffer
                 :payload payload
                 :headers headers
                 :silent silent
                 :unpaginate unpaginate
                 :noerror noerror
                 :reader reader
                 :username username
                 :auth auth
                 :host host
                 :callback callback
                 :errorback errorback
                 :extra extra))

(cl-defun igist-patch (resource &optional params &key buffer query payload
                                headers silent unpaginate noerror reader
                                username auth host callback errorback extra)
  "Make a `PATCH' request for RESOURCE, with optional payload PARAMS.

If BUFFER is non-nil, it should be a buffer to show the spinner in the mode
 line.

Arguments PARAMS, QUERY, PAYLOAD, HEADERS, SILENT, UNPAGINATE, NOERROR, READER,
USERNAME, AUTH, HOST, FORGE, CALLBACK, ERRORBACK, VALUE and EXTRA have the same
 meaning, as in `ghub-request'."
  (igist-request "PATCH" resource params
                 :query query
                 :payload payload
                 :headers headers
                 :silent silent
                 :buffer buffer
                 :unpaginate unpaginate
                 :noerror noerror
                 :reader reader
                 :username username
                 :auth auth
                 :host host
                 :callback callback
                 :errorback errorback
                 :extra extra))

(cl-defun igist-delete (resource &optional params &key buffer query payload
                                 headers silent unpaginate noerror reader
                                 username auth host callback errorback extra)
  "Make a `DELETE' request for RESOURCE, with optional payload PARAMS.

If BUFFER is non-nil, it should be a buffer to show the spinner in
the mode line.

Arguments PARAMS, QUERY, PAYLOAD, HEADERS, SILENT, UNPAGINATE, NOERROR, READER,
USERNAME, AUTH, HOST, FORGE, CALLBACK, ERRORBACK, VALUE and EXTRA
have the same meaning, as in `ghub-request'."
  (igist-request "DELETE" resource params
                 :buffer buffer
                 :query query
                 :payload payload
                 :headers headers
                 :silent silent
                 :unpaginate unpaginate
                 :noerror noerror
                 :reader reader
                 :username username
                 :auth auth
                 :host host
                 :callback callback
                 :errorback errorback
                 :extra extra))

;; Common utils

(defun igist-take-last (n lst)
  "Return the last N elements from a list.

Argument N is an integer that specifies the number of elements to take from the
end of the list.
Argument LST is a list from which the last N elements will be taken."
  (let ((len (length lst)))
    (if (> n len)
        lst
      (nthcdr (- len n) lst))))

(defun igist-insert-at (list elem index)
  "Insert ELEM at INDEX in LIST."
  (if (zerop index)
      (cons elem list)
    (let ((prev (nthcdr (1- index) list)))
      (setcdr prev (cons elem (cdr prev)))
      list)))

(defun igist-swap (i j lst)
  "Swap the elements at positions I and J in a given list LST.

Argument I is the index of the first element in the list that you want to swap.
Argument J is the index of the second element in the list that you want to swap
with the first element.
Argument LST is the list in which the swapping of elements will take place."
  (let ((elem (nth i lst)))
    (setf (nth i lst)
          (nth j lst))
    (setf (nth j lst) elem))
  lst)

(defun igist-seq-split (sequence length)
  "Split SEQUENCE into a list of sub-sequences of at most LENGTH elements.
All the sub-sequences will be LENGTH long, except the last one,
which may be shorter."
  (when (< length 1)
    (error "Sub-sequence length must be larger than zero"))
  (let ((result nil)
        (seq-length (length sequence))
        (start 0))
    (while (< start seq-length)
      (push (seq-subseq sequence start
                        (setq start (min seq-length (+ start length))))
            result))
    (nreverse result)))

(defun igist-pick-from-alist (keys alist)
  "Filter ALIST by KEYS.

Argument ALIST is a list of key-value pairs.
Argument KEYS is a list of KEYS to filter the alist by."
  (let ((filtered-alist '()))
    (dolist (key keys)
      (when-let* ((cell (assq key alist)))
        (setq filtered-alist (cons cell filtered-alist))))
    (nreverse filtered-alist)))

(defun igist-download-url (url)
  "Download URL and return string."
  (let ((download-buffer (url-retrieve-synchronously url)))
    (prog1
        (with-current-buffer download-buffer
          (set-buffer download-buffer)
          (goto-char (point-min))
          (re-search-forward "^$" nil 'move)
          (forward-char)
          (delete-region (point-min)
                         (point))
          (buffer-string))
      (kill-buffer download-buffer))))

(defun igist--github-read-content (object &optional callback errorback)
  "Read GitHub gist file OBJECT.

When CALLBACK is non-nil, read asynchronously and call it with the
content string.  Call ERRORBACK with the retrieval error when it is
non-nil."
  (let ((url (igist-alist-get-symb 'raw_url object)))
    (unless url
      (user-error "GitHub gist file has no raw URL"))
    (if (not callback)
        (igist-download-url url)
      (url-retrieve
       url
       (lambda (status)
         (let ((response-buffer (current-buffer))
               (error-status (plist-get status :error)))
           (unwind-protect
               (if error-status
                   (when errorback
                     (funcall errorback error-status))
                 (goto-char (point-min))
                 (when (re-search-forward "^$" nil 'move)
                   (forward-char 1))
                 (funcall callback
                          (buffer-substring-no-properties
                           (point) (point-max))))
             (when (buffer-live-p response-buffer)
               (kill-buffer response-buffer)))))))))

(defun igist-find-by-id-and-file (id filename response &optional context)
  "Return the item with ID and FILENAME in RESPONSE.
When CONTEXT is non-nil, require the same forge and host.  Items
without provider properties are GitHub gists."
  (let ((gist (seq-find (lambda (cell)
                          (and (equal id (igist-alist-get-symb 'id cell))
                               (or (not context)
                                   (equal context
                                          (if (assq 'forge cell)
                                              (igist--current-context cell)
                                            (igist--make-context 'github))))))
                        response)))
    (igist-normalize-gist-file gist filename)))

(defun igist-set-major-mode (filename)
  "Guess major mode for FILENAME."
  (let ((buffer-file-name (if (file-name-absolute-p filename)
                              filename
                            (expand-file-name filename default-directory))))
    (ignore-errors
      (let ((inhibit-message t)
            (message-log-max nil))
        (set-auto-mode t)))))

(defun igist-alist-find-by-prop (prop value alist)
  "Return first element in ALIST which property PROP equals VALUE."
  (seq-find (lambda (cell)
              (and (equal value
                          (igist-alist-get prop cell))))
            alist))

(defun igist-tabulated-gist-at-point ()
  "Get tabulated gist at point."
  (when-let* ((id (igist-tabulated-list-get-id)))
    (and igist-rendered-hash
         (gethash id igist-rendered-hash))))

(defun igist-gist-filename-at-point ()
  "Search for the closest text property filename on the current line."
  (or (get-text-property (point) 'filename)
      (save-excursion
        (skip-chars-forward "\s\t")
        (get-text-property (point) 'filename))))

(defun igist-tabulated-gist-file-at-point ()
  "Retrieve normalized file data at cursor."
  (when-let* ((parent (igist-tabulated-gist-at-point))
             (filename (igist-gist-filename-at-point)))
    (cdr (igist-normalize-gist-file parent filename))))

(defun igist-read-gist-file (prompt gist)
  "Read file in GIST with PROMPT in mini-buffer.
GIST should be raw GitHub item."
  (let ((filename (completing-read
                   prompt
                   (igist-alist-get-symb 'files gist))))
    (cdr (igist-normalize-gist-file gist filename))))

(defun igist-copy-gist-url ()
  "Copy URL of gist at point or currently open."
  (interactive)
  (when-let* ((gist-url
              (igist-alist-get-symb 'html_url
                               (or (igist-tabulated-gist-at-point)
                                   igist-current-gist))))
    (kill-new gist-url)
    (igist-message "Copied %s" gist-url)))

(defun igist-copy-gist-raw-url ()
  "Copy the raw URL of a selected gist file to the clipboard."
  (interactive)
  (let ((tabulated-gist))
    (cond ((setq tabulated-gist (igist-tabulated-gist-at-point))
           (let* ((files (igist-alist-get-symb 'files tabulated-gist))
                  (url
                   (igist-alist-get-symb
                    'raw_url (if (= (length files) 1)
                                 (car files)
                               (igist-read-gist-file
                                "Filename: "
                                tabulated-gist)))))
             (kill-new url)
             (igist-message "Copied %s" url)))
          (igist-current-gist
           (let ((gist-url
                  (igist-alist-get-symb 'raw_url igist-current-gist)))
             (if (not gist-url)
                 (user-error "Gist doesn't have a raw URL")
               (kill-new gist-url)
               (igist-message "Copied %s" gist-url))))
          (t (user-error "No gist")))))

(defun igist-browse-gist ()
  "Browse gist at point or currently open."
  (interactive)
  (when-let* ((gist-url
              (igist-alist-get-symb 'html_url
                               (or (igist-tabulated-gist-at-point)
                                   igist-current-gist))))
    (browse-url gist-url)))

(defun igist-list-gist-to-fetch ()
  "Get gist's file at point or the first file of current gist."
  (or (igist-tabulated-gist-file-at-point)
      (when-let* ((parent (igist-tabulated-gist-at-point)))
        (if (= 1 (length (igist-alist-get-symb 'files parent)))
            (cdr (igist-normalize-gist-file parent
                                            (igist-alist-get-symb
                                             'filename
                                             (cdar
                                              (igist-alist-get-symb
                                               'files
                                               parent)))))
          (igist-read-gist-file "Filename: " parent)))))

(defun igist-list-edit-gist-at-point-async (&optional _entry)
  "Edit a selected gist in a new buffer asynchronously."
  (interactive)
  (igist--require-provider-capability 'read)
  (when-let* ((gist (igist-list-gist-to-fetch)))
    (let ((buff (igist-setup-async-edit-buffer gist)))
      (switch-to-buffer-other-window buff))))

(defun igist-list-edit-gist-at-point (&optional _entry)
  "Edit the gist at the current point in a new window."
  (interactive)
  (igist--require-provider-capability 'read)
  (when-let* ((gist (igist-list-gist-to-fetch)))
    (let ((buff (igist-setup-edit-buffer gist)))
      (switch-to-buffer-other-window buff))))

(defun igist-list-view-current (&optional gist)
  "Display GIST in other window, without selecting it."
  (interactive (list (igist-list-gist-to-fetch)))
  (igist--require-provider-capability 'read)
  (unless gist (setq gist (igist-list-gist-to-fetch)))
  (when gist
    (let ((current-window (selected-window)))
      (with-selected-window current-window
        (when-let* ((wnd (or (window-right current-window)
                            (window-left current-window)
                            (split-window-right nil current-window))))
          (with-selected-window wnd
            (let ((buff (igist-setup-async-edit-buffer gist)))
              (pop-to-buffer-same-window buff))))))))

(defun igist-list-forward-row-and-preview (&optional n)
  "Move N lines forward and preview gist."
  (interactive)
  (when (zerop (forward-line n))
    (if-let* ((file (igist-tabulated-gist-file-at-point)))
        (igist-list-view-current file)
      (when-let* ((parent (igist-tabulated-gist-at-point))
                  (file
                   (cdr
                    (igist-normalize-gist-file
                     parent
                     (igist-alist-get-symb 'filename
                                           (cdar
                                            (igist-alist-get-symb
                                             'files
                                             parent)))))))
        (let ((buff (igist-setup-async-edit-buffer file)))
          (unless (get-buffer-window buff)
            (let ((current-window (selected-window)))
              (with-selected-window current-window
                (when-let* ((wnd (or (window-right current-window)
                                    (window-left current-window)
                                    (split-window-right nil current-window))))
                  (with-selected-window wnd
                    (pop-to-buffer-same-window buff)))))))))))

(defun igist-list-backward-row-and-preview (&optional n)
  "Move N lines backward and preview gist."
  (interactive)
  (igist-list-forward-row-and-preview (or
                                       (and n (- n))
                                       -1)))

(defun igist-explore-load-other-user-gists (user)
  "Load gists from another USER.

Argument USER is the username of the user whose gists will be loaded."
  (interactive
   (list
    (or (igist-get-owner (igist-tabulated-gist-at-point))
        (read-string "User: "))))
  (igist-list-load-gists user))

(defun igist--generate-description (input)
  "Generate a human-readable description from a given INPUT string."
  (let* ((case-fold-search nil)
         (sans-ext (file-name-sans-extension input))
         (ext (file-name-extension input))
         (split-regex "\\([a-z0-9]\\)\\([A-Z]\\)")
         (words (split-string
                 (replace-regexp-in-string split-regex "\\1 \\2" sans-ext)
                 "[^A-Za-z0-9]+"))
         (formatted-words (mapconcat #'capitalize words " ")))
    (string-trim
     (if ext
         (concat formatted-words " #" ext)
       formatted-words))))

(defun igist--generate-description-from-files (filenames &optional primary-file)
  "Generate description from files with tags for their extensions.

Argument FILENAMES is a list of strings representing file names.

Optional argument PRIMARY-FILE is a string representing the primary file name;
it defaults to the first element of FILENAMES."
  (let* ((tags (mapcar (apply-partially #'concat "#")
                       (delete-dups (delq nil (mapcar #'file-name-extension
                                                      (if primary-file
                                                          (append (list
                                                                   primary-file)
                                                                  filenames)
                                                        filenames))))))
         (file (or primary-file (car filenames) ""))
         (descr (igist--generate-description (file-name-base file))))
    (push descr tags)
    (string-join (delq nil tags) " ")))

(defun igist-list-edit-description (&optional id)
  "Edit the description of a specified item in an igist list.

Optional argument ID is a string that represents the identifier of a gist.
It has no default value."
  (interactive
   (list
    (or (igist-tabulated-list-get-id)
        (cdr (assq 'id (cdr (igist-completing-read-gists "Gist Id: ")))))))
  (let* ((context (igist--current-context))
         (forge (plist-get context :forge))
         (_ (igist--require-provider-capability 'edit forge))
         (gist (or (and igist-rendered-hash
                        (gethash id igist-rendered-hash))
                   (igist-alist-find-by-prop 'id id igist-list-response)
                   (igist--provider-get-item
                    forge id (plist-get context :host))))
         (description (igist-alist-get-symb
                       'description gist)))
    (cond ((igist-editable-p gist)
           (let* ((input
                   (if (and description (not (string-empty-p description)))
                       description
                     (igist--generate-description-from-files
                      (mapcar (apply-partially
                               #'igist-alist-get-symb
                               'filename)
                              (igist-alist-get-symb 'files
                                                    gist)))))
                  (new-description (read-string "Description: " input)))
             (igist--provider-update-description
              forge gist new-description (current-buffer)
              (lambda (value)
                (when value
                  (igist--load-provider-user-items forge context))))))
          (t (if description
                 (igist-message "igist: %s" description)
               (igist-message "igist: No description"))))))

(defun igist-read-filename-new (gist)
  "Prompt for a new filename for a GIST, ensuring it doesn't already exist.

Argument GIST is an associative list (alist) representing a GitHub gist, which
includes information such as the gist's ID and files."
  (let* ((filenames (mapcar (apply-partially #'igist-alist-get-symb 'filename)
                            (igist-alist-get-symb 'files gist)))
         (id (igist-alist-get-symb 'id gist))
         (file
          (read-string (concat "New file in " (if id (format "%s " id) "")))))
    (while (member file filenames)
      (setq file
            (read-string
             (concat (format "File %s already exists in %s. Type new filename: "
                             id
                             file)
                     (or
                      id
                      "")))))
    file))

(defun igist-sort-pred-string (a b)
  "The default function to sort strings in ascending order.

Arguments A and B are the strings to be sorted."
  (string< (or a "")
           (or b "")))


(defun igist-sort-pred-list (a b)
  "The default function to sort lists in ascending order.

A and B are the lists to be sorted."
  (< (length a)
     (length b)))

(defun igist-sort-pred-integer (a b)
  "The default function to sort integers in ascending order.

A and B are the lists to be sorted."
  (< (or a 0)
     (or b 0)))

(defun igist-sort-pred-date (a b)
  "The default function to sort date strings in ascending order.

A and B are the dates to be sorted."
  (time-less-p (or (and a (parse-iso8601-time-string a))
                   0)
               (or (and b (parse-iso8601-time-string b))
                   0)))

(defun igist-sort-pred-boolean (a b)
  "The default function to sort boolean values in ascending order.

A and B are t or nil."
  (< (if a 1 -1)
     (if b 1 -1)))

(defun igist-sort-pred-owner-login (a b)
  "The default function to sort by login name in ascending order.

Arguments A and B are the alists of owner's fields, including login."
  (igist-sort-pred-string
   (igist-alist-get-symb 'login a)
   (igist-alist-get-symb 'login b)))

(defun igist-list--get-sorter ()
  "Return a sorting predicate for the current tabulated-list.
Return nil if `igist-tabulated-list-sort-key' specifies an unsortable
column.  Negate the predicate that would be returned if
`igist-tabulated-list-sort-key' has a non-nil cdr."
  (when (and igist-tabulated-list-sort-key
             (car igist-tabulated-list-sort-key))
    (let* ((spec (igist-find-column-spec
                  (car igist-tabulated-list-sort-key)))
           (field (car spec))
           (sort-spec (nth 3 spec))
           (sort-fn (if (eq sort-spec t)
                        (cdr (assq field igist-sort-pred-alist))
                      sort-spec)))
      (if (cdr igist-tabulated-list-sort-key)
          (lambda (a b)
            (funcall sort-fn
                     (igist-alist-get field b)
                     (igist-alist-get field a)))
        (lambda (a b)
          (funcall sort-fn
                   (igist-alist-get field a)
                   (igist-alist-get field b)))))))

(defun igist-tabulated-list-col-sort (&optional e)
  "Sort Igist Tabulated List entries by the column of the mouse click E."
  (interactive "e")
  (let* ((pos (event-start e))
         (obj (posn-object pos)))
    (with-current-buffer (window-buffer (posn-window pos))
      (igist-tabulated-list--sort-by-column-name
       (get-text-property (if obj (cdr obj)
                            (posn-point pos))
                          'igist-tabulated-list-column-name
                          (car obj))))))


(defun igist-render-overlay-header ()
  "Render the header overlay for the Igist table list."
  (when header-line-format
    (setq-local header-line-format nil))
  (let* ((pos (point-min))
         (end pos))
    (dolist (ov (overlays-in pos end))
      (when (overlay-get ov 'igist-header)
        (delete-overlay ov)))
    (let ((str (concat (igist-render-header
                        igist-table-list-format
                        t)
                       "\n")))
      (add-text-properties 0 (length str)
                           `(face
                             (:weight bold))
                           str)
      (igist-overlay-make pos
                          end
                          nil
                          nil
                          nil
                          'after-string
                          str
                          'igist-header
                          t))))

(defun igist-overlay-make (start end &optional buffer front-advance rear-advance
                                 &rest props)
  "Create a new overlay with range BEG to END in BUFFER and return it.
If omitted, BUFFER defaults to the current buffer.
START and END may be integers or markers.
The fourth arg FRONT-ADVANCE, if non-nil, makes the marker
for the front of the overlay advance when text is inserted there
\(which means the text *is not* included in the overlay).
The fifth arg REAR-ADVANCE, if non-nil, makes the marker
for the rear of the overlay advance when text is inserted there
\(which means the text *is* included in the overlay).
PROPS is a plist to put on overlay."
  (let ((overlay (make-overlay start end buffer front-advance
                               rear-advance)))
    (dotimes (idx (length props))
      (when (eq (logand idx 1) 0)
        (let* ((prop-name (nth idx props))
               (val (plist-get props prop-name)))
          (overlay-put overlay prop-name val))))
    overlay))


(defun igist-render-header (list-format &optional allow-children)
  "Render the header for a tabulated list.

Argument LIST-FORMAT is a list that defines the format of the table.

Optional argument ALLOW-CHILDREN is a boolean value.
If it is non-nil, the function will allow nested tables.
Its default value is nil."
  (let* ((x (max igist-tabulated-list-padding 0))
         (button-props `(help-echo "Click to sort by column"
                                   mouse-face header-line-highlight
                                   keymap
                                   ,igist-tabulated-list-sort-button-map))
         (last-col (car (last list-format)))
         (cols nil)
         (children)
         (children-indent)
         (widths))
    (push (propertize " " 'display
                      `(space :align-to (+ header-line-indent-width ,x)))
          cols)
    (pcase-dolist (`(,field-name ,col-name ,width ,sortable ,_format-spec .
                                 ,props)
                   list-format)
      (let* ((not-last-col (not (eq field-name (car last-col))))
             (label col-name)
             (lablen (string-width label))
             (pname label)
             (pad-right (or (plist-get props :pad-right) 1))
             (right-align (plist-get props :right-align))
             (center-align (plist-get props :center-align))
             (next-x (+ x pad-right width))
             (available-space
              (and not-last-col
                   width)))
        (when (and allow-children)
          (push next-x widths)
          (when (plist-get props :children)
            (setq children (plist-get props :children))
            (setq children-indent (plist-get props :align-to-column))))
        (when (and label (string-match-p "[\n\r\f]" label))
          (setq label (string-join (split-string label "[\n\r\f]" t) " "))
          (setq lablen (string-width label)))
        (when (and (>= lablen 3)
                   not-last-col
                   (> lablen available-space))
          (setq label
                (truncate-string-to-width label (max 1 available-space) nil nil t t)))
        (push
         (cond ((not sortable)
                (propertize label 'igist-tabulated-list-column-name
                            pname
                            'field-name field-name))
               ((equal col-name
                       (car igist-tabulated-list-sort-key))
                (let ((suffix
                       (cond ((and (< lablen 3) not-last-col) "")
                             ((cdr igist-tabulated-list-sort-key)
                              (format
                               " %c"
                               igist-tabulated-list-gui-sort-indicator-desc))
                             (t
                              (format
                               " %c"
                               igist-tabulated-list-gui-sort-indicator-asc)))))
                  (apply #'propertize
                         (concat label
                                 suffix)
                         'face 'bold
                         'igist-tabulated-list-column-name pname
                         button-props)))
               (t (apply #'propertize label
                         'igist-tabulated-list-column-name pname
                         button-props)))
         cols)
        (when-let* ((label-width (string-width (car cols)))
                    (shift
                     (cond (center-align
                            (/ (- width label-width) 2))
                           (right-align (- width label-width)))))
          (when (> shift 0)
            (setq cols
                  (cons (car cols)
                        (cons
                         (propertize
                          (make-string shift ?\s)
                          'display
                          `(space :align-to
                                  (+ header-line-indent-width ,(+ x shift))))
                         (cdr cols))))
            (setq x (+ x shift))))
        (if (>= pad-right 0)
            (push (propertize
                   " "
                   'display `(space :align-to
                                    (+ header-line-indent-width ,next-x))
                   'face 'fixed-pitch)
                  cols))
        (setq x next-x)))
    (if children
        (let* ((igist-tabulated-list-padding
                (car
                 (seq-take (reverse widths)
                           children-indent)))
               (child-cols (igist-render-header children))
               (parcols (apply #'concat (nreverse cols))))
          (concat parcols "\n" child-cols))
      (apply #'concat (nreverse cols)))))


(defun igist-tabulated-list-init-header ()
  "Set up header line for the Igist Tabulated List buffer."
  (if (not igist-use-header-line)
      (igist-render-overlay-header)
    (setq header-line-format (list "" 'header-line-indent
                                   (igist-render-header
                                    igist-table-list-format)))))




(defun igist-tabulated-list-render-col (spec data used-width not-last-col)
  "Render a column in a tabulated list with specified properties and format.

Argument SPEC is a list that specifies the column specification.
Argument DATA is an association list that represents the values to be rendered.
Argument USED-WIDTH is an integer that represents the width used so far.
Argument NOT-LAST-COL is a boolean value that indicates whether the current
column is the last one or not."
  (pcase-let ((`(,field-name ,column-name ,width ,_sortable ,format-val .
                             ,props)
               spec))
    (let ((value (if (eq field-name 'description)
                     (igist--display-description data)
                   (cdr (assq field-name data))))
          (opoint (point))
          (pad-right (or (plist-get props :pad-right) 1)))
      (let* ((col-desc
              (cond ((and (plist-get props :children))
                     (if value
                         (list
                          (format "%s" (length value))
                          'action
                          #'igist-toggle-children-row 'button-data value)
                       (format "%s" (length value))))
                    ((functionp format-val)
                     (or (funcall format-val value) ""))
                    (t (format
                        (or format-val "%s")
                        (or value "")))))
             (label
              (let ((d
                     (cond ((stringp col-desc) col-desc)
                           ((eq (car col-desc) 'image) " ")
                           (t (car col-desc)))))
                (if (and d (string-match-p "[\n\r\f]" d))
                    (string-join (split-string d "[\n\r\f]" t) " ")
                  d)))
             (label-width (string-width label))
             (help-echo (concat column-name ": " label)))
        (when (and not-last-col
                   (>= label-width width))
          (setq label (truncate-string-to-width
                       label (max 1 width) nil nil t t)
                label-width width))
        (setq label (bidi-string-mark-left-to-right label))
        (when-let* ((shift
                    (cond ((not (> width label-width))
                           nil)
                          ((plist-get props :center-align)
                           (/ (- width label-width) 2))
                          ((plist-get props :right-align)
                           (- width label-width)))))
          (insert (propertize (make-string shift ?\s)
                              'display
                              `(space :align-to ,(+ used-width
                                                    shift))))
          (setq width (- width shift))
          (setq used-width (+ used-width shift)))
        (cond ((stringp col-desc)
               (insert (if (get-text-property 0 'help-echo label)
                           label
                         (propertize label 'help-echo help-echo))))
              ((eq (car col-desc) 'image)
               (insert (propertize " "
                                   'display col-desc
                                   'help-echo help-echo)))
              (t (apply #'insert-text-button label (cdr col-desc))))
        (let ((next-x (+ used-width pad-right width)))
          (when not-last-col
            (when (> pad-right 0)
              (insert (make-string pad-right ?\s)))
            (insert (propertize
                     (make-string (- width (min width label-width)) ?\s)
                     'display `(space :align-to ,next-x))))
          (add-text-properties opoint (point)
                               (list 'igist-tabulated-list-column-name
                                     column-name
                                     'field-name
                                     field-name
                                     field-name
                                     value))
          next-x)))))


(defun igist-list-render-list-format (list-format data &optional padding props)
  "Render a DATA list format with optional PADDING and properties.

Argument LIST-FORMAT is a list that specifies the format of the list to be
rendered.
Argument DATA is an alist of the first spec.
Optional argument PADDING is an integer that specifies the total width of
previous columns in the row.
If not provided, its default value is 0.
Optional argument PROPS is a list of properties to be added to the text.
If not provided, its default value is nil."
  (let ((beg (point))
        (children-spec)
        (widths)
        (last-col-spec (car (last list-format)))
        (used-width (or padding 0))
        (col-names))
    (when (and padding (> padding 0))
      (insert (make-string padding ?\s)))
    (dolist (spec list-format)
      (let ((col-name (cadr spec)))
        (when-let* ((pl (nthcdr 5 spec))
                   (children (plist-get pl :children))
                   (value (cdr (assq (car spec) data))))
          (setq children-spec (list children
                                    value
                                    (car spec)
                                    (plist-get pl :align-to-column))))
        (push col-name col-names)
        (let ((w (igist-tabulated-list-render-col
                  spec
                  data
                  used-width
                  (not (eq (car spec)
                           (car last-col-spec))))))
          (push w widths)
          (setq used-width w))))
    (add-text-properties
     beg (point)
     (if props
         (append `(columns ,(nreverse col-names)) props)
       `(columns ,(nreverse col-names))))
    (append children-spec (list (reverse widths)))))

(defun igist-render-entry (data)
  "Render a single entry of DATA in the Igist list table."
  (let* ((id (cdr (assq 'id data)))
         (hash (gethash id igist-rendered-hash)))
    (unless (assq 'deleted hash)
      (let ((inhibit-read-only t)
            (beg (point)))
        (pcase-let
            ((`(,children ,child-data ,parent-field ,align-to-col ,widths)
              (igist-list-render-list-format igist-table-list-format
                                             data
                                             igist-tabulated-list-padding)))
          (when (and igist-default-collapsed (not hash))
            (push id igist-list-hidden-ids))
          (when (and child-data
                     (igist-entry-expanded-p id))
            (pcase-dolist (`(,key . ,subdata) child-data)
              (insert ?\n)
              (igist-list-render-list-format children
                                             subdata
                                             (when (and align-to-col widths)
                                               (apply #'+
                                                      (seq-take
                                                       widths
                                                       align-to-col)))
                                             `(subrow ,key parent-field
                                                      ,parent-field))))
          (puthash id data igist-rendered-hash))
        (insert ?\n)
        (add-text-properties
         beg (point)
         `(igist-tabulated-list-id ,id))))))

(defmacro igist-with-position (&rest body)
  "Save and restore cursor position while executing provided code BODY."
  (let ((saved-pt (make-symbol "saved-pt"))
        (saved-col (make-symbol "saved-col"))
        (saved-wind-start (make-symbol "saved-wind-start"))
        (saved-buff (make-symbol "saved-buff")))
    `(let ((,saved-pt (point))
           (,saved-col (current-column))
           (,saved-buff (current-buffer))
           (,saved-wind-start))
       (when (get-buffer-window ,saved-buff)
         (setq ,saved-wind-start (window-start
                                  (get-buffer-window ,saved-buff))))
       (unwind-protect
           (progn ,@body)
         (when (buffer-live-p ,saved-buff)
           (with-current-buffer ,saved-buff
             (goto-char ,saved-pt)
             (move-to-column ,saved-col t)
             (setq ,saved-pt (point)))
           (dolist (wnd (get-buffer-window-list ,saved-buff nil t))
             (set-window-point wnd ,saved-pt)
             (when ,saved-wind-start
               (set-window-start wnd ,saved-wind-start))))))))

(defmacro igist-remember-pos (remember-pos &rest body)
  "Save and restore cursor position and column in a buffer after executing BODY.

Argument REMEMBER-POS is a boolean value that determines whether the position
should be remembered or not.


Argument BODY is a list of expressions that will be evaluated in the context of
the macro."
  (declare (indent 1))
  (let ((saved-pt (make-symbol "saved-pt"))
        (saved-col (make-symbol "saved-col"))
        (saved-buff (make-symbol "saved-buff"))
        (entry-id (make-symbol "entry-id"))
        (saved-offset (make-symbol "saved-offset"))
        (saved-wind-start (make-symbol "saved-wind-start")))
    `(let ((,saved-pt)
           (,saved-col)
           (,saved-offset)
           (,entry-id)
           (,saved-buff)
           (,saved-wind-start))
       (when ,remember-pos
         (setq ,entry-id (igist-tabulated-list-get-id))
         (when ,entry-id
           (setq ,saved-buff (current-buffer))
           (when (get-buffer-window ,saved-buff)
             (setq ,saved-wind-start (window-start
                                      (get-buffer-window ,saved-buff))))
           (setq ,saved-col (current-column))
           (while (get-text-property (point)
                                     'subrow)
             (forward-line -1)
             (setq ,saved-offset (1+ (or ,saved-offset 0))))
           (setq ,saved-pt (point))))
       (unwind-protect
           (progn ,@body)
         (if (not ,remember-pos)
             (goto-char (point-min))
           (when (and ,entry-id
                      (buffer-live-p ,saved-buff))
             (with-current-buffer ,saved-buff
               (goto-char ,saved-pt)
               (let ((bounds (igist-find-entry-bounds ,entry-id)))
                 (when bounds
                   (goto-char (car bounds))
                   (when ,saved-offset
                     (forward-line ,saved-offset)
                     (when (> (point)
                              (cdr bounds))
                       (goto-char (cdr bounds))))
                   (when ,saved-col
                     (move-to-column ,saved-col t))))
               (setq ,saved-pt (point)))
             (dolist (wnd (get-buffer-window-list ,saved-buff nil t))
               (set-window-point wnd ,saved-pt)
               (when ,saved-wind-start
                 (set-window-start wnd ,saved-wind-start)))))))))

(defun igist-tabulated-list-print (&optional remember-pos)
  "Prints a tabulated list with optional sorting.

Argument UPDATE is an optional boolean flag that determines whether the
tabulated list should be updated or not.
Argument REMEMBER-POS is an optional boolean flag that determines whether the
current position in the tabulated list should be remembered or not."
  (when igist-debug
    (igist-debug 'list-print "Printing %d entries"
                 (length igist-tabulated-list-entries)))
  (igist-remember-pos remember-pos
    (let ((inhibit-read-only t)
          (entries igist-tabulated-list-entries)
          (sorter (igist-list--get-sorter)))
      (when sorter
        (setq entries (sort entries sorter)))
      (delete-region (point-min)
                     (point-max))
      (while entries
        (when (or (not igist-filters)
                  (igist--all-pass (car entries) igist-filters))
          (igist-render-entry (car entries)))
        (setq entries (cdr entries)))
      (set-buffer-modified-p nil)
      (setq-local mode-name
                  (format "%s[%d]"
                          (capitalize (igist--current-item-name t))
                          (length igist-tabulated-list-entries))))))

(defun igist-tabulated-list-update-entries (entries)
  "Update ENTRIES in the `igist-rendered-hash' if they exist.

Argument ENTRIES is a list that contains the ENTRIES to be updated in the
tabulated list.

REQ is a `ghub--req' struct, used for loading next page."
  (when igist-rendered-hash
    (when igist-debug
      (igist-debug 'list-update "Update rerender of %d entries" (length entries)))
    (igist-with-position
     (dolist (entry entries)
       (when-let* ((data (gethash (cdr (assq 'id entry))
                                 igist-rendered-hash)))
         (unless (equal data entry)
           (igist-update-entry entry))))
     (set-buffer-modified-p nil))))

(defun igist-tabulated-list-sort (&optional n)
  "Sort Tabulated List entries by the column at point.
With a numeric prefix argument N, sort the Nth column.

If the numeric prefix is -1, restore order the list was
originally displayed in."
  (interactive "P")
  (when (and n
             (or (>= n (length igist-table-list-format))
                 (< n -1)))
    (user-error "Invalid column number"))
  (if (equal n -1)
  ;; Restore original order.
      (progn
        (unless igist-tabulated-list--original-order
          (error "Order is already in original order"))
        (setq igist-tabulated-list-entries
              (sort igist-tabulated-list-entries
                    (lambda (e1 e2)
                      (< (gethash e1 igist-tabulated-list--original-order)
                         (gethash e2 igist-tabulated-list--original-order)))))
        (setq igist-tabulated-list-sort-key nil)
        (igist-tabulated-list-init-header)
        (igist-tabulated-list-print t))
    (let ((spec (if n
                    (nth n igist-table-list-format)
                  (igist-find-column-spec
                   (igist-closest-column)))))
      (if (nth 3 spec)
          (igist-tabulated-list--sort-by-column-name (cadr spec))
        (user-error "Cannot sort by %s" (cadr spec))))))

(defun igist-tabulated-list--sort-by-column-name (name)
  "Sort the tabulated list by the specified column NAME.
Argument NAME is the name of the column to sort by."
  (when (and name (derived-mode-p 'igist-list-mode))
    (unless igist-tabulated-list--original-order
    ;; Store the original order so that we can restore it later.
      (setq igist-tabulated-list--original-order (make-hash-table))
      (cl-loop for elem in igist-tabulated-list-entries
               for i from 0
               do (setf (gethash elem igist-tabulated-list--original-order) i)))
               ;; Flip the sort order on a second click.
    (if (equal name (car igist-tabulated-list-sort-key))
        (setcdr igist-tabulated-list-sort-key
                (not (cdr igist-tabulated-list-sort-key)))
      (setq igist-tabulated-list-sort-key (cons name nil)))
    (igist-tabulated-list-init-header)
    (igist-with-position
     (igist-tabulated-list-print t))))

(defun igist-tabulated-column-at-point (&optional pos)
  "Get tabulated column name at position POS or current point."
  (get-text-property (or pos (point)) 'igist-tabulated-list-column-name))

(defun igist-closest-column ()
  "Determine the closest column to the current point in a tabulated list."
  (let ((pos (point)))
    (or (igist-tabulated-column-at-point pos)
        (let ((line-beg (line-beginning-position))
              (line-end (line-end-position)))
          (or
           (if-let* ((closest-pos
                     (cond ((= line-beg pos)
                            (next-single-property-change
                             pos
                             'igist-tabulated-list-column-name
                             nil
                             line-end))
                           ((= line-end pos)
                            (previous-single-property-change
                             pos
                             'igist-tabulated-list-column-name
                             nil
                             line-beg)))))
               (igist-tabulated-column-at-point closest-pos))
           (let ((positions
                  (seq-filter
                   #'cdr
                   (mapcar
                    (lambda (prop-pos)
                      (and prop-pos
                           (cons
                            prop-pos
                            (igist-tabulated-column-at-point
                             prop-pos))))
                    (list
                     (previous-single-property-change
                      pos
                      'igist-tabulated-list-column-name
                      nil
                      line-beg)
                     (next-single-property-change
                      pos
                      'igist-tabulated-list-column-name
                      nil
                      line-end))))))
             (cdar (seq-sort-by (lambda (p)
                                  (let ((delta (- pos
                                                  (car p))))
                                    (if (< delta 0)
                                        (- delta)
                                      delta)))
                                #'< positions))))))))

(defun igist-tabulated-list-goto-column (column-name)
  "Go to specified column in tabulated list.

Argument COLUMN-NAME is the name of the column to which the function will
navigate in a tabulated list."
  (unless (equal column-name
                 (igist-tabulated-column-at-point))
    (pcase-let ((`(,beg . ,end)
                 (igist-property-boundaries 'igist-tabulated-list-id
                                            (point))))
      (when beg
        (goto-char beg))
      (while (and beg end
                  (not (equal column-name
                              (igist-tabulated-column-at-point)))
                  (let ((pos (point)))
                    (and (>= pos beg)
                         (> end pos))))
        (when-let* ((next (next-single-property-change
                          (point) 'igist-tabulated-list-column-name
                          nil
                          end)))
          (when (<= next end)
            (goto-char next)))))))

(defun igist-goto-column (column-name)
  "Jump to specified column COLUMN-NAME in tabulated list.

Argument COLUMN-NAME is the name of the column to which the function will
navigate in a tabulated list."
  (interactive
   (list (completing-read "Column: "
                          (mapcar #'cadr
                                  igist-table-list-format))))
  (igist-tabulated-list-goto-column column-name))

(defvar-local igist-table-current-column nil
  "Name of the column to edit in `igist-table-menu'.")

(defun igist-table-init-current-column ()
  "Initialize and set value for `igist-table-current-column'."
  (setq igist-table-current-column
        (igist-closest-column)))

(defun igist-tabulated-forward--column (&optional arg)
  "Move to the start of the column forward or backad ARG times."
  (unless arg (setq arg 1))
  (pcase-let* ((`(,beg . ,end)
                (igist-property-boundaries 'igist-tabulated-list-id
                                           (point)))
               (fn (if (> arg 0)
                       #'next-single-property-change
                     #'previous-single-property-change))
               (limit (if (> arg 0)
                          end
                        beg)))
    (dotimes (_ (if (> arg 0)
                    arg
                  (- arg)))
      (let ((next
             (funcall fn
                      (point) 'igist-tabulated-list-column-name
                      nil limit)))
        (when next
          (goto-char next))))))

(defun igist-tabulated-forward-column (&optional arg)
  "Go to the start of the next column after point on the current line.
If ARG is provided, move that many columns."
  (interactive "p")
  (igist-tabulated-forward--column (or arg 1)))

(defun igist-tabulated-backward-column (&optional arg)
  "Go to the start of the current or previous column at point.
If point is inside column, go to the start of current, otherwise,
go to the previous one.
If ARG is provided, move that many columns."
  (interactive "P")
  (igist-tabulated-forward--column (or arg -1)))

(defun igist-get-all-cols ()
  "Extract all column names from a tabulated list format."
  (let* ((child-cols (mapcar #'cadr
                             (plist-get
                              (nthcdr 5
                                      (seq-find
                                       (lambda (it)
                                         (plist-get (nthcdr 5 it)
                                                    :children))
                                       igist-table-list-format))
                              :children))))
    (append (mapcar #'cadr igist-table-list-format)
            child-cols)))


(defun igist-list-render (&optional _req)
  "Render list of GISTS."
  (if igist-tabulated-list-entries
      (progn (setq igist-tabulated-list-entries igist-list-response)
             (igist-tabulated-list-print t))
    (setq igist-tabulated-list-entries igist-list-response)
    (igist-tabulated-list-print)))

(defun igist--run-in-buffer (buffer timer-sym fn &rest args)
  "Run a function FN in a BUFFER and cancel timer TIMER-SYM.

Argument TIMER-SYM is a symbol that represents a timer.
Argument BUFFER is the buffer in which the function/macro will be executed.
Argument FN is the function or macro that will be executed.
Argument ARGS is a list of additional arguments that will be passed to the FN."
  (when (and buffer (buffer-live-p buffer))
    (with-current-buffer buffer
      (igist-cancel-timer timer-sym)
      (let ((wnd (get-buffer-window buffer)))
        (if wnd
            (with-selected-window wnd
              (apply fn args))
          (apply fn args))))))

(defun igist-cancel-timer (timer-sym)
  "Cancel a timer if it exists and set the value of TIMER-SYM to nil.

Argument TIMER-SYM is a symbol that represents the timer to be canceled."
  (when-let* ((timer-value (symbol-value timer-sym)))
    (when (timerp timer-value)
      (cancel-timer timer-value)
      (set timer-sym nil))))

(defun igist-debounce (timer-sym delay fn &rest args)
  "Debounce execution FN with ARGS for DELAY.
TIMER-SYM is a symbol to use as a timer."
  (igist-cancel-timer timer-sym)
  (set timer-sym (apply #'run-with-idle-timer delay nil
                        #'igist--run-in-buffer
                        (current-buffer)
                        timer-sym
                        fn
                        args)))


(defun igist-ensure-buffer-visible (buffer &optional select)
  "Ensure the specified BUFFER is visible, optionally selecting it.

Argument BUFFER is a buffer object or a string that is the name of a buffer.

Optional argument SELECT is a boolean value.
If `non-nil', the function will SELECT the window displaying the BUFFER."
  (let ((buff-wind (get-buffer-window buffer)))
    (cond ((and select
                buff-wind
                (not (eq (selected-window) buff-wind)))
           (select-window buff-wind))
          ((and (not buff-wind)
                (minibuffer-window-active-p (selected-window)))
           (with-minibuffer-selected-window
             (pop-to-buffer-same-window buffer)))
          ((not buff-wind)
           (pop-to-buffer buffer)))))

(defun igist-spinner-show ()
  "Show spinner."
  (require 'spinner nil t)
  (when (fboundp 'spinner-start)
    (spinner-start)))

(defun igist-spinner-stop ()
  "Stop spinner."
  (require 'spinner nil t)
  (when (fboundp 'spinner-stop)
    (spinner-stop)))

(defun igist-set-loading (loading &optional buffer)
  "Update LOADING status in BUFFER.
IF BUFFER is nil use current buffer.
If LOADING is non nil show spinner, otherwise hide."
  (when-let* ((fn
              (when (or (not buffer)
                        (and (bufferp buffer)
                             (buffer-live-p buffer)))
                (if loading
                    #'igist-spinner-show
                  #'igist-spinner-stop))))
    (if (or
         (not buffer)
         (eq buffer (current-buffer)))
        (funcall fn)
      (with-current-buffer buffer (funcall fn)))))

(defun igist-normalize-gist (gist)
  "Return alist of files in GIST where car is key and cdr is merged gist."
  (let ((filtered-cell (remove (assq 'files gist) gist))
        (files (mapcar #'cdr (cdr (assq 'files gist))))
        (len))
    (setq len (length files))
    (seq-map-indexed
     (lambda (it idx)
       (let* ((value (append filtered-cell
                             it
                             `((idx . ,idx)
                               (total . ,len)
                               (files . ,files)))))
         (cons (igist--make-object-key value)
               value)))
     files)))

(defun igist-normalize-gist-file (gist filename)
  "Return normalized GIST with FILENAME."
  (seq-find
   (igist-compose
    (apply-partially #'equal filename)
    (apply-partially #'igist-alist-get-symb 'filename))
   (igist-normalize-gist gist)))

(defun igist-normalize-gists (gists)
  "Normalize GISTS."
  (seq-reduce
   (lambda (acc cell)
     (setq acc (append acc (igist-normalize-gist cell))))
   gists '()))

(defun igist-make-file-counter (gist-alist)
  "Format GIST-ALIST props idx and total."
  (if-let* ((idx (igist-alist-get-symb 'idx gist-alist)))
      (format "(%s/%s)" (1+ idx)
              (igist-alist-get-symb 'total gist-alist))
    "New"))

(defun igist-make-gist-key (gist)
  "Create KEY from GIST's props."
  (let ((vals
         (seq-remove (igist-or null string-empty-p)
                     (mapcar (igist-rpartial
                              igist-alist-get gist)
                             '(id
                               filename)))))
    (string-join (list (car vals)
                       (car (reverse vals)))
                 "-")))

(defun igist--default-github-context-p (context)
  "Return non-nil when CONTEXT is the historical GitHub context."
  (and (eq (plist-get context :forge) 'github)
       (equal (plist-get context :host) "api.github.com")))

(defun igist--contextual-key (key context)
  "Qualify KEY with provider CONTEXT when necessary.

Keys belonging to the default GitHub service are returned unchanged,
preserving existing completion keys and buffer names.  Other contexts
include both forge and host so equal remote identifiers cannot collide."
  (if (igist--default-github-context-p context)
      key
    (format "%s@%s:%s"
            (plist-get context :forge)
            (url-hexify-string (plist-get context :host))
            key)))

(defun igist--make-object-key (object &optional context)
  "Create an internal identity key for OBJECT in CONTEXT.

OBJECT is a normalized igist alist.  CONTEXT defaults to the provider
context derived from OBJECT and the current buffer.  The public
`igist-make-gist-key' remains the legacy, provider-agnostic operation."
  (igist--contextual-key (igist-make-gist-key object)
                         (or context (igist--current-context object))))

(defun igist--contextual-buffer-name (name context)
  "Qualify buffer NAME with provider CONTEXT when necessary.

The default GitHub name is preserved exactly, including user
customizations.  For other contexts, surrounding stars remain around
the qualified identity."
  (if (igist--default-github-context-p context)
      name
    (if (and (string-prefix-p "*" name)
             (string-suffix-p "*" name))
        (format "*%s*"
                (igist--contextual-key (substring name 1 -1) context))
      (igist--contextual-key name context))))

(defun igist-get-region-content ()
  "Return string without props with active region in current buffer or nil."
  (when (and
         (region-active-p)
         (use-region-p))
    (buffer-substring-no-properties (region-beginning)
                                    (region-end))))

(defun igist-refresh-buffer-vars (gist)
  "Setup buffer gist variables from GIST."
  (igist--set-buffer-context (igist--current-context gist))
  (setq-local igist-current-filename (igist-alist-get-symb 'filename gist))
  (setq-local igist-current-gist gist)
  (setq-local igist-current-description
              (igist-alist-get-symb
               'description
               gist))
  (setq-local igist-current-public
              (igist-alist-get-symb
               'public
               gist))
  (igist-update-gist-header-line))

(defun igist--sync-gists-edit-buffers (response)
  "Synchronize gists buffers with RESPONSE."
  (dolist (buff (buffer-list))
    (when (buffer-local-value 'igist-current-gist buff)
      (with-current-buffer buff
        (when-let* ((gist
                    (and
                     (cdr (assq 'created_at igist-current-gist))
                     (igist-find-by-id-and-file
                      (cdr (assq 'id igist-current-gist))
                      (cdr (assq 'filename igist-current-gist))
                      response (igist--current-context igist-current-gist)))))
          (igist-refresh-buffer-vars gist))))))

(defun igist-sync-gists-lists (response)
  "Synchronize gists buffers with the provided RESPONSE after a delay.

Argument RESPONSE is a variable that holds the response from the API call to
synchronize the gists."
  (igist-debounce 'igist-sync-timer
                  1
                  #'igist--sync-gists-edit-buffers
                  response))

(defun igist-get-gist-buffers-by-id (id &optional context)
  "Return all live gist buffers with ID in optional provider CONTEXT."
  (seq-filter (lambda (b)
                (and (buffer-live-p b)
                     (buffer-local-value 'igist-current-gist
                                         b)
                     (equal
                      id
                      (igist-alist-get-symb 'id (buffer-local-value
                                            'igist-current-gist
                                            b)))
                     (or (not context)
                         (equal context
                                (buffer-local-value 'igist--context b)))))
              (buffer-list)))

(defun igist-request-delete-filename (gist)
  "Remove filename in GIST."
  (let* ((filename (igist-alist-get-symb 'filename gist))
         (id (igist-alist-get-symb 'id gist))
         (context (igist--current-context gist))
         (forge (plist-get context :forge))
         (list-buffer (igist--provider-user-buffer forge context)))
    (when-let* ((buff (igist-get-gist-buffer id filename context)))
      (when (buffer-live-p buff)
        (with-current-buffer buff
          (set-buffer-modified-p nil))
        (kill-buffer buff)))
    (igist--provider-delete-file
     forge gist filename list-buffer
     (lambda (_value)
       (igist--load-provider-user-items forge context)))))

(defun igist-delete-gists-buffers-by-id (id &optional context)
  "Delete all gist buffers with ID in optional provider CONTEXT."
  (let ((buffers (igist-get-gist-buffers-by-id id context)))
    (dolist (buff buffers)
      (when (buffer-live-p buff)
        (with-current-buffer buff
          (set-buffer-modified-p nil))
        (kill-buffer buff)))))

(defun igist-request-delete (item)
  "Delete provider ITEM, or an item identified by its ID."
  (let* ((context (igist--current-context (and (listp item) item)))
         (forge (plist-get context :forge))
         (object
          (if (listp item)
              item
            `((forge . ,forge)
              (host . ,(plist-get context :host))
              (id . ,item))))
         (id (igist-alist-get-symb 'id object))
         (list-buffer (igist--provider-user-buffer forge context)))
    (igist--provider-delete-item
     forge object list-buffer
     (lambda ()
       (when (buffer-live-p list-buffer)
         (with-current-buffer list-buffer
           (when-let* ((data (and igist-rendered-hash
                                  (gethash id igist-rendered-hash))))
             (unless (assq 'deleted data)
               (setq data (push '(deleted . t) data))
               (puthash id data igist-rendered-hash)
               (save-excursion
                 (igist-remove-entry id))))))))))

(defun igist-get-github-users ()
  "Return list of users in auth sources with host `api.github.com'."
  (let
      ((all-users (delq nil (mapcar (igist-rpartial plist-get :user)
                                    (auth-source-search
                                     :host "api.github.com"
                                     :require
                                     '(:user :secret)
                                     :max
                                     most-positive-fixnum))))
       (suffix
        (when (symbolp igist-auth-marker)
          (regexp-quote (concat "^" (symbol-name igist-auth-marker))))))
    (or (and suffix
             (seq-filter (apply-partially #'string-match-p suffix) all-users))
        all-users)))

(defun igist-popup-minibuffer-select-window ()
  "Select mini buffer window if it is active."
  (when-let* ((wind (active-minibuffer-window)))
    (select-window wind)))

(defun igist-make-gist-payload (filename new-filename description content)
  "Make payload from FILENAME, NEW-FILENAME, DESCRIPTION and CONTENT."
  (let ((data `((files
                 (,(intern filename) .
                  ((filename . ,(or new-filename filename))
                   (content . ,content)))))))
    (if description
        (push `(description . ,description) data)
      data)))

(defun igist--create-file (filename content)
  "Return a provider-neutral create file for FILENAME and CONTENT."
  `((filename . ,filename)
    (content . ,content)))

(defun igist--github-create-payload (files description public)
  "Return a GitHub create payload from FILES, DESCRIPTION and PUBLIC."
  `((description . ,(or description ""))
    (public . ,public)
    (files
     . ,(mapcar
         (lambda (file)
           (let ((filename (igist-alist-get-symb 'filename file)))
             `(,(intern filename)
               . ((content . ,(igist-alist-get-symb 'content file))))))
         files))))

(defun igist--gitlab-create-payload (files description public)
  "Return a GitLab create payload from FILES, DESCRIPTION and PUBLIC."
  (let ((title (or (and (stringp description)
                        (not (string-empty-p description))
                        description)
                   (igist-alist-get-symb 'filename (car files))
                   "Snippet")))
    `((title . ,title)
      (description . ,(or description ""))
      (visibility . ,(if public "public" "private"))
      (files
       . ,(vconcat
           (mapcar
            (lambda (file)
              `((file_path . ,(igist-alist-get-symb 'filename file))
                (content . ,(igist-alist-get-symb 'content file))))
            files))))))

(defun igist--object-has-file-p (object filename)
  "Return non-nil when OBJECT contains FILENAME."
  (seq-some
   (lambda (file)
     (equal filename (igist-alist-get-symb 'filename file)))
   (igist-alist-get-symb 'files object)))

(defun igist--github-update-payload (original-filename filename description
                                                       content)
  "Return a GitHub update payload for one file and DESCRIPTION.

Argument ORIGINAL-FILENAME is the string name of the existing gist file.

Argument FILENAME is the new file name string, or nil to keep the
original name.

Argument DESCRIPTION is the gist description string, or nil to omit it.

Argument CONTENT is the string content stored for FILENAME."
  (igist-make-gist-payload original-filename filename description content))

(defun igist--gitlab-update-payload (object original-filename filename
                                            description content public)
  "Build a GitLab update payload for creating, updating, or moving a file.

OBJECT contains the stored item metadata.  ORIGINAL-FILENAME identifies
an existing file, or is nil for a new file.  FILENAME and CONTENT are
the desired file path and text.  DESCRIPTION and PUBLIC describe the
desired metadata; unchanged description and visibility are omitted."
  (let* ((existing-p (and original-filename
                          (igist--object-has-file-p object original-filename)))
         (renamed-p (and existing-p
                         (not (equal original-filename filename))))
         (action
          (cond (renamed-p "move")
                (existing-p "update")
                (t "create")))
         (file-action
          `((action . ,action)
            ,@(when renamed-p
                `((previous_path . ,original-filename)))
            (file_path . ,filename)
            (content . ,content)))
         (visibility
          (if public
              "public"
            (if (equal (igist-alist-get-symb 'visibility object) "internal")
                "internal"
              "private"))))
    `(,@(unless (equal (or description "")
                        (or (igist-alist-get-symb 'description object) ""))
          `((description . ,(or description ""))))
      ,@(unless (equal visibility (igist-alist-get-symb 'visibility object))
          `((visibility . ,visibility)))
      (files . [,file-action]))))

(defun igist--github-delete-file-payload (filename)
  "Return the historical GitHub payload for deleting FILENAME."
  `((files (,(intern filename) . ((content . ""))))))

(defun igist--gitlab-delete-file-payload (filename)
  "Return a GitLab payload for deleting FILENAME."
  `((files . [((action . "delete") (file_path . ,filename))])))

(defun igist-show-request-error (value)
  "Pluck error `igist-message' and status from VALUE and display it."
  (let ((str
         (or (igist--request-format-error value)
             (format "Igist error while formating error status: %s" value))))
    (if igist-message-function
        (igist-message (or str))
      (message str))))

(defun igist-star-gist ()
  "Star currently viewing gist or gist at point."
  (interactive)
  (igist--require-provider-capability 'star)
  (if-let* ((id (or (igist-alist-get-symb 'id igist-current-gist)
                   (igist-tabulated-list-get-id))))
      (igist-request "PUT"
                     (concat "/gists/" id "/star")
                     nil
                     :buffer (current-buffer)
                     :callback
                     (lambda (&rest _)
                       (igist-message "Gist starred")))
    (user-error "No gist")))

(defun igist-unstar-gist ()
  "Unstar currently viewing gist or gist at point."
  (interactive)
  (igist--require-provider-capability 'star)
  (if-let* ((id (or (igist-alist-get-symb 'id igist-current-gist)
                   (igist-tabulated-list-get-id))))
      (igist-request "DELETE"
                     (concat "/gists/" id "/star")
                     nil
                     :buffer (current-buffer)
                     :callback
                     (lambda (&rest _)
                       (igist-message "Gist unstarred")))
    (user-error "No gist")))

(defun igist-fork-gist ()
  "Fork the current gist."
  (interactive)
  (igist--require-provider-capability 'fork)
  (if-let* ((id (or (igist-alist-get-symb 'id igist-current-gist)
                   (igist-tabulated-list-get-id))))
      (igist-post (concat "/gists/" id
                          "/forks")
                  nil
                  :buffer (current-buffer)
                  :callback
                  (lambda (&rest _)
                    (when (igist-get-current-user-name)
                      (igist-load-logged-user-gists)
                      (igist-message "Gist forked"))))
    (user-error "No gist for forking")))


(defun igist-save-existing-gist (buffer &optional callback)
  "Save the existing provider item in BUFFER.

If CALLBACK is non-nil, call it without arguments."
  (let* ((gist (buffer-local-value 'igist-current-gist buffer))
         (orig-filename (igist-alist-get-symb 'filename gist))
         (new-filename
          (buffer-local-value 'igist-current-filename buffer))
         (context (buffer-local-value 'igist--context buffer))
         (forge (or (plist-get context :forge) igist-forge))
         (description
          (or (buffer-local-value 'igist-current-description buffer)
              (igist-alist-get-symb 'description gist)))
         (public (buffer-local-value 'igist-current-public buffer))
         (content
          (with-current-buffer buffer
            (save-excursion
              (save-restriction
                (widen)
                (buffer-substring-no-properties (point-min) (point-max)))))))
    (igist--provider-update-item
     forge gist (or orig-filename new-filename) new-filename
     description content public buffer
     (lambda (value)
       (if-let* ((id (igist-alist-get-symb 'id value)))
           (igist-with-exisiting-buffer buffer
             (let ((new-gist
                    (igist-normalize-gist-file value new-filename)))
               (unless (equal orig-filename new-filename)
                 (rename-buffer
                  (igist--make-object-key
                   `((id . ,id) (filename . ,new-filename))
                   igist--context))
                 (setq buffer-file-name
                       (concat (temporary-file-directory) (buffer-name)))
                 (set-auto-mode t)
                 (igist-edit-mode))
               (igist-setup-local-vars new-gist new-filename)
               (setq igist-current-gist-loading nil
                     igist-current-gist-error nil)
               (igist-update-gist-header-line)
               (set-buffer-modified-p nil)
               (when (memq igist-enable-copy-gist-url-p '(t after-update))
                 (when-let* ((url (igist-get-current-gist-url)))
                   (kill-new url)
                   (igist-message "Copied %s" url)))
               (when callback
                 (funcall callback))))
         (igist-message "igist: Couldn't save %s."
                        (igist--provider-get :item-singular forge)))
       (when (igist--provider-user-buffer forge context)
         (igist--load-provider-user-items forge context))))))

(defun igist-files-to-gist-alist (files)
  "Convert a list of FILES into an association list for creating GitHub gists.

Argument FILES is a list of file paths that the function will use to create a
list of alists, where each alist represents a file and its content."
  (let ((gist-files))
    (dolist (file files)
      (let ((obj `(,(intern (file-name-nondirectory file)) .
                   ((content .
                             ,(with-temp-buffer
                                (insert-file-contents file)
                                (buffer-string)))))))
        (push obj gist-files)))
    (nreverse gist-files)))

(defun igist--files-to-create-files (files)
  "Read FILES into provider-neutral create file alists."
  (mapcar
   (lambda (file)
     (igist--create-file
      (file-name-nondirectory file)
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string))))
   files))

(defun igist--provider-user-buffer (&optional forge context)
  "Return the list buffer for FORGE's configured user in CONTEXT.
CONTEXT defaults to FORGE's configured host."
  (let* ((forge (or forge igist-forge))
         (user (igist--provider-user-name forge)))
    (when user
      (get-buffer
       (igist--contextual-buffer-name
        (igist-get-user-buffer-name user)
        (or context (igist--make-context forge)))))))

(defun igist--load-provider-user-items (&optional forge context)
  "Load FORGE's configured user's items in CONTEXT in the background.
CONTEXT defaults to FORGE's configured host."
  (let* ((forge (or forge igist-forge))
         (user (igist--ensure-provider-user-name forge)))
    (igist--list-items 'user user t nil nil forge context)))

(defun igist-post-files-request (files &optional description public)
  "Post FILES to a gist with optional DESCRIPTION and PUBLIC visibility.

Argument FILES is a list of files that will be posted to the gist.
Argument DESCRIPTION is an optional parameter that provides a DESCRIPTION for
the gist.
Argument PUBLIC is an optional boolean parameter that determines whether the
gist is PUBLIC or not."
  (let* ((forge igist-forge)
         (context (igist--make-context forge))
         (create-files (igist--files-to-create-files files))
         (buffer (igist--provider-user-buffer forge context)))
    (igist--provider-create-item
     forge create-files description public buffer
     (lambda (value)
       (when value
         (when (memq igist-enable-copy-gist-url-p '(t after-new))
           (when-let* ((url (igist-alist-get-symb 'html_url value)))
             (kill-new url)
             (igist-message "Copied %s" url)))
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (if igist-list-loading
                 (igist--load-provider-user-items forge context)
               (setq igist-list-response (push value igist-list-response))
               (igist-list-render))))))
     context)))

;;;###autoload
(defun igist-post-files (files &optional public)
  "Post FILES to Gist with an optional PUBLIC visibility and description.

The argument FILES is a list of files that the user wants to post on Gist. If
there are marked files in the Dired buffer, use them; otherwise, read the
directory in the minibuffer with completions and then read multiple files.

The argument PUBLIC is an optional boolean value that determines whether the
posted Gist should be PUBLIC or not.

The Gist will be created without editing."
  (interactive
   (list
    (or
     (when (fboundp 'dired-get-marked-files)
       (when-let* ((dired-files (dired-get-marked-files)))
         (when (or (derived-mode-p 'dired-mode)
                   (yes-or-no-p (format "Post %d files?" (length dired-files))))
           dired-files)))
     (let ((dir (read-directory-name "Directory")))
       (mapcar (igist-rpartial expand-file-name dir)
               (completing-read-multiple
                "Files: "
                (seq-remove
                 #'file-directory-p
                 (directory-files
                  dir nil
                  directory-files-no-dot-files-regexp))))))
    (yes-or-no-p "Public?")))
  (igist--require-provider-capability 'create igist-forge)
  (igist--ensure-provider-user-name igist-forge)
  (let ((description (if igist-ask-for-description
                         (read-string "Description: ")
                       "")))
    (igist-post-files-request files description public)))

(defun igist-save-new-gist (buffer &optional callback)
  "Save new gist in BUFFER, refresh gists and execute CALLBACK without args."
  (let* ((file (buffer-local-value 'igist-current-filename buffer))
         (context (buffer-local-value 'igist--context buffer))
         (forge (or (plist-get context :forge) igist-forge))
         (description
          (or (buffer-local-value 'igist-current-description buffer)
              (when (eq igist-ask-for-description 'before-save)
                (read-string
                 "Description: "
                 (and file (igist--generate-description file))))
              ""))
         (public (buffer-local-value 'igist-current-public buffer))
         (content
          (with-current-buffer buffer
            (save-excursion
              (save-restriction
                (widen)
                (buffer-substring-no-properties (point-min) (point-max)))))))
    (igist--provider-create-item
     forge (list (igist--create-file file content)) description public buffer
     (lambda (value)
       (when value
         (igist-with-exisiting-buffer buffer
           (set-buffer-modified-p nil)
           (let ((new-gist (igist-normalize-gist-file value file)))
             (rename-buffer
              (igist--make-object-key
               `((id . ,(igist-alist-get-symb 'id value))
                 (filename . ,file))
               igist--context))
             (igist-setup-local-vars new-gist file)
             (setq igist-current-gist-loading nil
                   igist-current-gist-error nil)
             (igist-update-gist-header-line))
           (when (memq igist-enable-copy-gist-url-p '(t after-new))
             (when-let* ((url (igist-get-current-gist-url)))
               (kill-new url)
               (igist-message "Copied %s" url)))
           (when callback
             (funcall callback)))
         (igist--load-provider-user-items forge context)))
     context)))

(defun igist-update-gist-header-line ()
  "Set up the header line for an igist edit buffer with status indicators.

Argument GIST is an alist representing the gist data.

Argument FILENAME is a string representing the name of the file in the gist.

Optional argument LOADING is a string or nil indicating the loading status.

Optional argument ERROR-MESSAGE is a string or nil indicating an error message."
  (setq-local header-line-format
              (list "" 'header-line-indent
                    (format
                     "%s %s %s"
                     (capitalize (igist--current-item-name))
                     igist-current-filename
                     (if igist-current-gist
                         (igist-make-file-counter
                          igist-current-gist)
                       "(New)"))
                    " "
                    (cond ((stringp igist-current-gist-loading)
                           (propertize
                            (format "%s" igist-current-gist-loading)
                            'face 'warning))
                          (igist-current-gist-loading
                           (propertize
                            "Loading"
                            'face 'warning)))
                    " "

                    (cond ((stringp igist-current-gist-error)
                           (propertize
                            (format "%s" igist-current-gist-error)
                            'face 'error))
                          (igist-current-gist-error
                           (propertize
                            "Error"
                            'face 'error))))))

(defun igist-setup-local-vars (gist filename)
  "Set up local variables with given GIST and FILENAME.

Argument FILENAME is a string that represents the name of a file.

Optional argument LOADING is a string or nil indicating the loading status.

Optional argument ERROR-MESSAGE is a string or nil indicating an error message."
  (let ((gist-id (cdr (assq 'id gist))))
    (igist--set-buffer-context (igist--current-context gist))
    (setq-local igist-current-gist gist)
    (setq-local igist-current-filename (if gist-id
                                           (or igist-current-filename
                                               filename)
                                         filename))
    (setq-local igist-current-description (or igist-current-description
                                              (cdr (assq
                                                    'description
                                                    gist))
                                              ""))
    (setq-local igist-current-public (if gist-id
                                         (or igist-current-public
                                             (cdr (assq
                                                   'public
                                                   gist)))
                                       (yes-or-no-p "Public?")))))

(defun igist-get-owner (gist)
  "Get the owner of a given GIST.

Argument GIST is a variable representing a gist object."
  (igist-alist-get-symb 'login (igist-alist-get-symb 'owner gist)))


(defun igist-setup-edit-buffer (gist &optional setup-fn)
  "Set up a buffer for editing a specified GIST in Emacs.

Argument GIST is a data structure that contains information about a specific
gist, such as its ID and filename.
Argument SETUP-FN is an optional function that is called to perform additional
setup on the buffer after it has been created and filled with the gist's
content."
  (let* ((filename (or (igist-alist-get-symb 'filename gist)
                       (read-string "Filename: ")))
         (gist-id (igist-alist-get-symb 'id gist))
         (context (igist--current-context gist))
         (buffer (and filename
                      gist-id
                      (igist-get-gist-buffer gist-id filename context)))
         (name))
    (setq name (igist--make-object-key
                `((id . ,(or gist-id "newgist"))
                  (filename . ,filename))
                context))
    (if (and buffer
             (buffer-live-p buffer)
             (buffer-modified-p buffer))
        (with-current-buffer buffer
          (igist--set-buffer-context context)
          (setq buffer-read-only nil)
          (setq buffer-file-name (concat (temporary-file-directory)
                                         name))
          (igist-set-major-mode buffer-file-name)
          (igist-setup-local-vars gist filename)
          (igist-update-gist-header-line)
          (igist-edit-ensure-edit-mode)
          (current-buffer))
      (setq buffer (get-buffer-create name))
      (let ((content
             (if (igist-alist-get-symb 'raw_url gist)
                 (igist--provider-read-content gist)
               "")))
        (with-current-buffer buffer
          (igist--set-buffer-context context)
          (erase-buffer)
          (setq buffer-read-only nil)
          (progn
            (save-excursion
              (insert content))
            (decode-coding-region (point-min)
                                  (point-max) 'dos)
            (setq buffer-file-name (concat (temporary-file-directory)
                                           name))
            (igist-set-major-mode buffer-file-name)
            (when setup-fn
              (funcall setup-fn)))
          (igist-setup-local-vars gist filename)
          (igist-edit-ensure-edit-mode)
          (setq buffer-undo-list nil)
          (set-buffer-modified-p nil))
        buffer))))

(defun igist--finish-edit-buffer-load (buffer-name gist filename setup-fn
                                                   content)
  "Finish loading CONTENT into edit BUFFER-NAME for GIST and FILENAME.

Call SETUP-FN after selecting the major mode when it is non-nil."
  (igist-with-exisiting-buffer (get-buffer buffer-name)
    (setq igist-current-gist-error nil
          igist-current-gist-loading nil
          buffer-read-only (not (igist-editable-p gist)))
    (let ((inhibit-read-only t))
      (save-excursion
        (delete-region (point-min) (point-max))
        (insert content))
      (decode-coding-region (point-min) (point-max) 'dos)
      (setq buffer-file-name (concat (temporary-file-directory)
                                     buffer-name))
      (igist-set-major-mode buffer-file-name)
      (when setup-fn
        (funcall setup-fn)))
    (igist-setup-local-vars gist filename)
    (igist-edit-ensure-edit-mode)
    (setq buffer-undo-list nil)
    (set-buffer-modified-p nil)
    (igist-update-gist-header-line)))

(defun igist--fail-edit-buffer-load (buffer-name error)
  "Record provider ERROR while loading edit BUFFER-NAME."
  (let ((message-text
         (or (and (stringp error) error)
             (ignore-errors (igist--request-format-error error))
             (format "%s" error))))
    (igist-with-exisiting-buffer (get-buffer buffer-name)
      (setq igist-current-gist-error message-text
            igist-current-gist-loading nil)
      (igist-update-gist-header-line))
    (igist-message "%s" message-text)))

(defun igist-setup-async-edit-buffer (gist &optional setup-fn)
  "Set up a buffer async for editing a specified GIST in Emacs.

Argument GIST is a data structure that contains information about a specific
gist, such as its ID and filename.
Argument SETUP-FN is an optional function that is called to perform additional
setup on the buffer after it has been created and filled with the gist's
content."
  (let* ((filename (or (igist-alist-get-symb 'filename gist)
                       (read-string "Filename: ")))
         (gist-id (igist-alist-get-symb 'id gist))
         (context (igist--current-context gist))
         (buff-name (igist--make-object-key
                     `((id . ,(or gist-id "newgist"))
                       (filename . ,filename))
                     context)))
    (or
     (when-let* ((buff (get-buffer buff-name)))
       (when (or
              (buffer-local-value 'igist-current-gist-loading buff)
              (and (buffer-modified-p buff)
                   (not (buffer-local-value 'igist-current-gist-error buff)))
              (not (buffer-local-value 'igist-edit-mode buff)))
         (with-current-buffer buff
           (igist--set-buffer-context context)
           (igist-setup-local-vars gist filename)
           (igist-edit-ensure-edit-mode))
         buff))
     (let ((content-available (igist-alist-get-symb 'raw_url gist)))
       (with-current-buffer (get-buffer-create buff-name)
         (igist--set-buffer-context context)
         (setq igist-current-gist-error nil
               igist-current-gist-loading (and content-available t))
         (unless buffer-file-name
           (setq buffer-file-name (concat (temporary-file-directory)
                                          buff-name)))
         (igist-set-major-mode buffer-file-name)
         (igist-setup-local-vars gist filename)
         (igist-edit-ensure-edit-mode)
         (igist-update-gist-header-line))
       (when content-available
         (condition-case error
             (igist--provider-read-content
              gist
              (lambda (content)
                (igist--finish-edit-buffer-load
                 buff-name gist filename setup-fn content))
              (lambda (provider-error)
                (igist--fail-edit-buffer-load buff-name provider-error)))
           (error
            (igist--fail-edit-buffer-load buff-name error))))
       (get-buffer buff-name)))))

(defun igist-setup-new-gist-buffer (filename content)
  "Create a new buffer for a gist with a specified FILENAME and CONTENT.

Argument FILENAME is the name of the file that will be created in the new gist
buffer.
Argument CONTENT is the text or code that will be inserted into the newly
created file."
  (let* ((context (igist--make-context))
         (buffer (get-buffer-create
                  (igist--make-object-key
                   `((id . ,"newgist")
                     (filename . ,filename))
                   context))))
    (with-current-buffer buffer
      (igist--set-buffer-context context)
      (erase-buffer)
      (setq buffer-read-only nil)
      (progn
        (set-buffer-modified-p nil)
        (setq buffer-undo-list nil)
        (setq buffer-file-name (concat (temporary-file-directory)
                                       (buffer-name)))
        (igist-set-major-mode filename)
        (save-excursion
          (when content
            (insert content))
          (set-buffer-modified-p nil))
        (igist-edit-mode))
      (setq-local igist-current-gist nil)
      (setq-local igist-current-filename filename)
      (setq-local igist-current-description
                  (pcase igist-ask-for-description
                    ('auto (igist--generate-description
                            filename))
                    ('immediately (read-string "Description: "
                                               (igist--generate-description
                                                filename)))))
      (setq-local igist-current-public (yes-or-no-p "Public?"))
      (igist-update-gist-header-line))
    buffer))

(defun igist--comments-buffer-name (gist-id &optional context)
  "Return the comments-list buffer name for GIST-ID in CONTEXT."
  (format "*%s*"
          (igist--contextual-key
           (concat gist-id "-comments")
           (or context (igist--current-context)))))

(defun igist--comment-buffer-name (gist-id comment-id &optional context)
  "Return an edit buffer name for COMMENT-ID on GIST-ID in CONTEXT."
  (format "*%s*"
          (igist--contextual-key
           (if comment-id
               (format "%s-%s-comment" gist-id comment-id)
             (format "%s-comment" gist-id))
           (or context (igist--current-context)))))

(defun igist-setup-comment-buffer (gist-id &optional comment-id comment-body
                                           context)
  "Set up a buffer for editing a comment on a specific gist.

Argument GIST-ID is the unique identifier of the Gist for which the comment
buffer is being set up.
Argument COMMENT-ID is the optional unique identifier of the comment in the
Gist.
Argument COMMENT-BODY is the optional text content of the comment in the Gist.
Argument CONTEXT is the optional internal provider context."
  (let* ((context (or context (igist--current-context)))
         (buffer-name (igist--comment-buffer-name gist-id comment-id context))
         (buffer (and gist-id
                      (get-buffer buffer-name))))
    (if (and buffer
             (buffer-live-p buffer)
             (buffer-modified-p buffer))
        (with-current-buffer buffer
          (igist--set-buffer-context context)
          (igist-comments-edit-mode)
          (setq-local igist-comment-gist-id gist-id)
          (setq-local igist-comment-id comment-id)
          (current-buffer))
      (setq buffer (get-buffer-create buffer-name))
      (with-current-buffer buffer
        (igist--set-buffer-context context)
        (erase-buffer)
        (when comment-body
          (insert comment-body))
        (igist-comments-edit-mode)
        (setq buffer-undo-list nil)
        (set-buffer-modified-p nil)
        (setq-local igist-comment-gist-id gist-id)
        (setq-local igist-comment-id comment-id))
      buffer)))

(defun igist--remove-filter (fn)
  "Remove FN from list of filters `igist-filters'."
  (setq igist-filters
        (if (memq fn igist-filters)
            (delq fn igist-filters)
          igist-filters)))

(defun igist--add-filter (fn)
  "Add FN from list of filters `igist-filters'."
  (setq igist-filters
        (if (memq fn igist-filters)
            igist-filters
          (push fn igist-filters))))

(defun igist-get-languages (gists)
  "Get languages used in GISTS and their corresponding gist IDs.

Argument GISTS is a list of gists."
  (seq-reduce
   (lambda (acc gist)
     (let ((id (cdr (assq 'id gist))))
       (pcase-dolist (`(,_file . ,props)
                      (cdr (assq 'files gist)))
         (let* ((lang (or (cdr (assq 'language props))
                          "None"))
                (cell (assoc-string lang acc)))
           (if (not cell)
               (setq acc (push (list lang id) acc))
             (unless (member id (cdr cell))
               (setcdr cell (append (cdr cell)
                                    (list id)))))))
       acc))
   gists
   '()))

(defun igist-read-language (&optional prompt)
  "Sort and display programming languages based on their usage in gists.

Optional argument PROMPT is a string that is used to PROMPT the user for input.
If not provided, the default value is \"Language: \"."
  (let* ((langs (igist-get-languages igist-list-response))
         (active-langs (mapcar (igist-rpartial assoc-string langs)
                               igist-languages-filters))
         (sorter (apply-partially #'seq-sort-by
                                  (igist-compose length cdr)
                                  #'>))
         (alist
          (if active-langs (append
                            (funcall sorter
                                     active-langs)
                            (funcall sorter
                                     (seq-remove
                                      (igist-compose
                                       (igist-rpartial
                                        member
                                        igist-languages-filters)
                                       car)
                                      langs)))
            (funcall sorter langs)))
         (annotf (lambda (str)
                   (if (assoc-string str igist-languages-filters)
                       (format " %d (Active)"
                               (length (cdr (assoc-string str
                                                          alist))))
                     (format " %d " (length (cdr (assoc-string str alist))))))))
    (completing-read (or prompt "Language: ")
                     (lambda (str pred action)
                       (if (eq action 'metadata)
                           `(metadata
                             (annotation-function . ,annotf))
                         (complete-with-action action alist str pred))))))

(defun igist--has-language-pred (gist)
  "Check whether GIST has language specified in `igist-languages-filters'."
  (seq-find
   (pcase-lambda (`(,_file . ,props))
     (member (or (cdr (assq 'language props)) "None")
             igist-languages-filters))
   (cdr (assq 'files gist))))


(defun igist-toggle-language-filter (lang)
  "Toggle the language filter by adding or removing a language LANG."
  (interactive (list
                (igist-read-language "Add or remove filter by language: ")))
  (setq igist-languages-filters
        (if (or (not lang)
                (string-empty-p lang)
                (member lang igist-languages-filters))
            nil
          (list lang)))
  (if igist-languages-filters
      (igist--add-filter #'igist--has-language-pred)
    (igist--remove-filter
     #'igist--has-language-pred))
  (igist-tabulated-list-print t))

(defun igist--file-match-p-pred (gist)
  "Check whether GIST has file that match `igist-files-filter'."
  (or (not igist-files-filter)
      (seq-find
       (pcase-lambda (`(,file . ,_props))
         (string-match-p igist-files-filter (symbol-name file)))
       (cdr (assq 'files gist)))))

(defun igist--description-match-p-pred (gist)
  "Match GIST's displayed description against `igist-description-filter'."
  (or (not igist-description-filter)
      (string-match-p igist-description-filter
                      (igist--display-description gist))))



(defun igist-set-filter (value-sym value pred)
  "Set, add or remove a filter in igist based on the provided VALUE and predicate.

Argument VALUE-SYM is a symbol where the VALUE will be set.
Argument VALUE is the actual VALUE to be set to the symbol VALUE-SYM.
Argument PRED is a predicate function used to add or remove filters."
  (cond ((or (not value)
             (string-empty-p value))
         (set value-sym nil)
         (igist--remove-filter pred))
        (t (set value-sym (regexp-quote value))
           (igist--add-filter pred))))


(defun igist-search-by-regex (prompt value-sym pred)
  "Search IGist files by regex and update the list incrementally.

Argument PROMPT is a string that is used as a PROMPT in the minibuffer.

Argument VALUE-SYM is a symbol that is used to store the value of the minibuffer
content.

Argument PRED is a function that is used as a predicate to filter the list of
gists."
  (let ((buff (current-buffer)))
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (let ((map (make-sparse-keymap)))
                (define-key map [remap scroll-up-command] #'scroll-other-window)
                (define-key map [remap scroll-down-command]
                            #'scroll-other-window-down)
                (use-local-map (make-composed-keymap map (current-local-map))))
              (add-hook 'after-change-functions
                        (lambda (&rest _)
                          (when-let* ((wnd
                                       (active-minibuffer-window))
                                      (value
                                       (with-selected-window
                                           wnd
                                         (minibuffer-contents-no-properties))))
                            (when (buffer-live-p buff)
                              (with-current-buffer buff
                                (igist-set-filter
                                 value-sym
                                 value
                                 pred)
                                (igist-schedule-render)))))
                        nil t))
          (read-string prompt))
      (igist-transient-setup-current-command))))

(defun igist-combine-filters (gist)
  "Combine filters to match GIST descriptions or files.

Argument GIST is an alist representing a GIST."
  (or (igist--description-match-p-pred gist)
      (igist--file-match-p-pred gist)))


(defun igist-search-by-files-and-description-regex ()
  "Search IGipst files by regex and update the list in `real-time'."
  (interactive)
  (let ((buff (current-buffer)))
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (let ((map (make-sparse-keymap)))
                (define-key map [remap scroll-up-command] #'scroll-other-window)
                (define-key map [remap scroll-down-command]
                            #'scroll-other-window-down)
                (use-local-map (make-composed-keymap map (current-local-map))))
              (add-hook 'after-change-functions
                        (lambda (&rest _)
                          (when-let* ((wnd
                                       (active-minibuffer-window))
                                      (value
                                       (with-selected-window
                                           wnd
                                         (minibuffer-contents-no-properties))))
                            (when (buffer-live-p buff)
                              (with-current-buffer buff
                                (igist-set-filter
                                 'igist-files-filter
                                 value
                                 #'igist--file-match-p-pred)
                                (igist-set-filter
                                 'igist-description-filter
                                 value
                                 #'igist--description-match-p-pred)
                                (igist--remove-filter
                                 #'igist--file-match-p-pred)
                                (igist--remove-filter
                                 #'igist--description-match-p-pred)
                                (setq igist-filters (igist--add-filter
                                                     'igist-combine-filters))
                                (igist-debounce
                                 'igist-render-timer
                                 0.5
                                 #'igist-tabulated-list-print
                                 t)))))
                        nil t))
          (read-string "Search: "))
      (igist-transient-setup-current-command))))

(defun igist-search-by-descriptions ()
  "Filter gists incrementally by description regex."
  (interactive nil igist-list-mode)
  (igist-search-by-regex "Description: "
                         'igist-description-filter
                         #'igist--description-match-p-pred))


(defun igist-search-files ()
  "Filter gists incrementally by files regex."
  (interactive nil igist-list-mode)
  (setq igist-list-hidden-ids nil)
  (igist-search-by-regex "File: "
                         'igist-files-filter
                         #'igist--file-match-p-pred))



(defun igist-reset-all-filters ()
  "Reset all filters and refresh the list."
  (interactive nil igist-list-mode)
  (setq igist-filters nil)
  (igist-tabulated-list-print t))

(transient-define-prefix igist-filters-menu ()
  "A menu for filtering tabulated Gist's views."
  ["Filters"
   ("l" igist-toggle-language-filter
    :description (lambda ()
                   (concat "Languages "
                           (if (and igist-filters
                                    igist-languages-filters)
                               (propertize
                                (string-join
                                 igist-languages-filters " ")
                                'face
                                'transient-value)
                             ""))))
   ("f" igist-search-files
    :description (lambda ()
                   (concat "Files "
                           (if (and igist-filters
                                    igist-files-filter)
                               (propertize
                                (substring-no-properties
                                 igist-files-filter)
                                'face
                                'transient-value)
                             ""))))
   ("d" igist-search-by-descriptions
    :description (lambda ()
                   (concat "Description "
                           (if (and igist-filters
                                    igist-description-filter)
                               (propertize
                                (substring-no-properties
                                 igist-description-filter)
                                'face
                                'transient-value)
                             ""))))
   ("/" igist-search-by-files-and-description-regex
    :description (lambda ()
                   (concat "Description and files "
                           (if (and igist-filters
                                    igist-description-filter
                                    igist-files-filter
                                    (string= igist-files-filter
                                             igist-description-filter))
                               igist-files-filter
                             ""))))
   ("r" igist-reset-all-filters
    :description (lambda ()
                   (concat "Reset "
                           (propertize (format "(%d)" (length
                                                       igist-filters))
                                       'face
                                       (if igist-filters
                                           'transient-value
                                         'transient-inactive-value))
                           " filters"
                           " "))
    :inapt-if-nil igist-filters)
   ("RET" "Done" ignore)]
  (interactive)
  (transient-setup #'igist-filters-menu))

(defun igist-print-languages-chart ()
  "Show a chart showing the occurrence of languages in a tabulated buffer."
  (interactive)
  (require 'chart)
  (let ((alist (mapcar
                (lambda (it)
                  (setcdr it (length (cdr it)))
                  it)
                (igist-get-languages igist-list-response))))
    (when (fboundp 'chart-bar-quickie)
      (chart-bar-quickie 'horizontal "Gists"
                         (mapcar #'car alist) "Language"
                         (mapcar #'cdr alist) "# of occurrences"
                         20
                         (lambda (a b)
                           (> (cdr a)
                              (cdr b)))))))

(defun igist-edit-buffer (gist &optional setup-fn)
  "Display GIST in popup window.
If SETUP-FN is a non nil, it will be called without args."
  (pop-to-buffer (apply #'igist-setup-async-edit-buffer (list gist setup-fn)))
  (igist-popup-minibuffer-select-window))

(defun igist-edit-gist (gist-cell)
  "Edit a gist in an edit buffer.

Argument GIST-CELL is the cell containing the gist to be edited."
  (igist-edit-buffer
   (if (stringp gist-cell)
       (cdr (assoc gist-cell igist-normalized-gists))
     (cdr gist-cell))))

(defun igist-display-to-real (gist-cell)
  "Transform GIST-CELL to gist alist."
  (if (stringp gist-cell)
      (cdr (assoc gist-cell igist-normalized-gists))
    (cdr gist-cell)))

(defun igist-annotate-transformer (gist-key &optional max)
  "A function for annotating GIST-KEY in mini buffer completions.
MAX is length of most longest key."
  (let* ((cell (cdr (assoc gist-key igist-normalized-gists)))
         (extra (format "(%s/%s)" (1+ (igist-alist-get-symb 'idx cell))
                        (igist-alist-get-symb 'total cell)))
         (description (truncate-string-to-width
                       (igist--display-description cell) 50))
         (len (- (1+ max)
                 (length gist-key)))
         (annotation (string-join (list
                                   description
                                   extra
                                   (if
                                       (igist-alist-get-symb 'public cell)
                                       "Public"
                                     "Private"))
                                  ": ")))
    (concat (make-string len ?\ )
            (if (igist-alist-get-symb 'public cell)
                (propertize annotation 'face 'success)
              annotation))))

(defun igist-suggest-filename ()
  "Suggest filename for current buffer."
  (if-let* ((ext
            (when buffer-file-name (file-name-extension
                                    buffer-file-name))))
      (concat (file-name-base buffer-file-name) "." ext)
    (let ((case-fold-search t))
      (string-join (split-string (buffer-name) "[^-a-z0-9_.]" t) ""))))

(defun igist-imenu-prev-index-position ()
  "Move point to previous line in current buffer."
  (unless (bobp)
    (forward-line -1)))

(defun igist-imenu-extract-index-name ()
  "Return the name of entity at point for `imenu'."
  (string-trim (buffer-substring (line-beginning-position)
                                 (line-end-position))))

(defun igist--apply-tabulated-buffer-format (format)
  "Apply FORMAT to the current igist table buffer."
  (let ((loading igist-list-loading))
    (when loading
      (igist-list-cancel-load))
    (setq igist-table-list-format (copy-tree format))
    (setq igist-table-current-column nil)
    (igist-tabulated-list-init-header)
    (igist-tabulated-list-print t)
    (when loading
      (igist-list-refresh))))

(defun igist--revert-tabulated-buffers (sym newval &rest _)
  "Update the format of tabulated buffers based on the new value provided.

Argument SYM is a symbol that determines the type of buffer to revert,
specifically whether it's an `igist-explore-format' buffer or a buffer in
`igist-list-mode'.
Argument NEWVAL is the new value to be set for `igist-table-list-format'."
  (let ((mode-sym (if (eq sym 'igist-explore-format)
                      'igist-explore-mode
                    'igist-list-mode)))
    (dolist (buff (buffer-list))
      (when (eq (buffer-local-value 'major-mode buff)
                mode-sym)
        (with-current-buffer buff
          (igist--apply-tabulated-buffer-format
           (igist--provider-table-format
            (igist--table-format-kind)
            (igist--current-forge)
            newval)))))))

(defun igist--revert-provider-table-formats (_sym newval &rest _)
  "Apply provider table format NEWVAL to existing igist buffers."
  (dolist (buff (buffer-list))
    (when (with-current-buffer buff
            (derived-mode-p 'igist-list-mode))
      (with-current-buffer buff
        (let* ((kind (igist--table-format-kind))
               (forge (igist--current-forge))
               (override (plist-get (alist-get forge newval) kind))
               (fallback (symbol-value
                          (if (eq kind :explore)
                              'igist-explore-format
                            'igist-list-format))))
          (igist--apply-tabulated-buffer-format
           (igist--provider-filter-column-format
            (or override fallback) forge)))))))

(defun igist--tabulated-list-revert ()
  "Revert the tabulated list to its original format in Igist."
  (setq igist-table-list-format
        (igist--provider-filter-column-format igist-table-list-format))
  (igist-tabulated-list-init-header)
  (igist-tabulated-list-print t))

(add-variable-watcher 'igist-list-format #'igist--revert-tabulated-buffers)
(add-variable-watcher 'igist-explore-format #'igist--revert-tabulated-buffers)
(add-variable-watcher 'igist-provider-table-formats
                      #'igist--revert-provider-table-formats)

(defun igist-tabulated-list-revert (&rest _ignored)
  "The `revert-buffer-function' for `igist-list-mode'."
  (interactive)
  (unless (derived-mode-p 'igist-list-mode)
    (error "The current buffer is not in Igist-list-mode"))
  (igist--tabulated-list-revert))

(define-derived-mode igist-list-mode special-mode "Gists"
  "Major mode for displaying Gists in a table view.

In this major mode, each gist is displayed as an table entry with nested
row entries - gist's files. Users can configure whether the gists should be
collapsed by default in user buffers initial view by editing the custom variable
`igist-user-gists-init-collapsed'.

The exact format of an entry, as well as the addition, editing, reordering,
or removal of columns, can be configured by either editing interactively
via `igist-table-menu' or the custom variable `igist-list-format'.

The mode also provides incremental filtering via the `igist-filters-menu'
command.

The following commands are available (most mode commands can be accessed via
the `igist-dispatch' menu command):

\\<igist-list-mode-map>
\\{igist-list-mode-map}."
  (setq-local truncate-lines t)
  (setq-local buffer-undo-list t)
  (setq-local glyphless-char-display
              (let ((table
                     (make-char-table
                      'glyphless-char-display nil)))
                (set-char-table-parent table glyphless-char-display)
                (aset table
                      igist-tabulated-list-gui-sort-indicator-desc
                      (cons nil
                            (char-to-string
                             igist-tabulated-list-tty-sort-indicator-desc)))
                (aset table
                      igist-tabulated-list-gui-sort-indicator-asc
                      (cons nil
                            (char-to-string
                             igist-tabulated-list-tty-sort-indicator-asc)))
                table))
  (setq-local text-scale-remap-header-line t)
  (setq-local igist-rendered-hash (make-hash-table :test #'equal))
  (setq-local igist-tabulated-list--original-order nil)
  (setq bidi-paragraph-direction 'left-to-right)
  (when (fboundp 'header-line-indent-mode)
    (header-line-indent-mode))
  (setq igist-table-list-format
        (igist--provider-table-format :list))
  (setq igist-default-collapsed igist-user-gists-init-collapsed)
  (setq-local revert-buffer-function #'igist-tabulated-list-revert)
  (setq-local imenu-prev-index-position-function
              #'igist-imenu-prev-index-position)
  (setq-local imenu-extract-index-name-function
              #'igist-imenu-extract-index-name)
  (when (bound-and-true-p visual-line-mode)
    (visual-line-mode -1))
  (when (and (bound-and-true-p visual-fill-column-mode)
             (fboundp 'visual-fill-column-mode))
    (visual-fill-column-mode -1))
  (font-lock-add-keywords nil '(("#[^[:space:]]*" . 'font-lock-keyword-face)))
  (use-local-map igist-list-mode-map))

(put 'igist-list-mode 'mode-class 'special)

(define-derived-mode igist-explore-mode igist-list-mode "Gists-Explore"
  "Major mode for exploring public Gists in a table view.

In this major mode, each gist is displayed as an table entry with nested
row entries - gist's files. Users can configure whether the gists should be
collapsed by default in user buffers initial view by editing the custom variable
`igist-user-gists-init-collapsed'.

The exact format of an entry, as well as the addition, editing, reordering,
or removal of columns, can be configured by either editing interactively
via `igist-table-menu' or the custom variable `igist-explore-format'.

The mode also provides incremental filtering via the `igist-filters-menu'
command.

The following commands are available (most mode commands can be accessed via
the `igist-dispatch' menu command):

\\<igist-list-mode-map>
\\{igist-list-mode-map}."
  (setq igist-default-collapsed igist-explore-gists-init-collapsed)
  (setq igist-table-list-format
        (igist--provider-table-format :explore)))

(defun igist-render-comment-to-md (gist-id comment-alist)
  "Render and comment COMMENT-ALIST for gist with GIST-ID in markdown format."
  (let ((comment (alist-get 'body comment-alist))
        (comment-id (alist-get 'id comment-alist))
        (updated
         (format-time-string "%D %R"
                             (parse-iso8601-time-string
                              (igist-alist-get-symb 'updated_at
                                               comment-alist))))
        (author (alist-get 'login (alist-get 'user comment-alist))))
    (propertize
     (format "## **%s** commented on %s\n\n%s" author updated comment)
     'igist-comment-id comment-id
     'igist-comment-gist-id gist-id
     'igist-gist-author author)))

(defun igist-render-comment-to-org (gist-id comment-alist)
  "Convert a GitHub Gist comment into an `Org-mode' entry.

Argument GIST-ID is a string that represents the unique identifier of the gist.

Argument COMMENT-ALIST is an association list that contains the details of the
comment."
  (let ((comment (alist-get 'body comment-alist))
        (comment-id (alist-get 'id comment-alist))
        (updated
         (format-time-string "%D %R"
                             (parse-iso8601-time-string (igist-alist-get-symb
                                                         'updated_at
                                                         comment-alist))))
        (author (alist-get 'login (alist-get 'user comment-alist))))
    (propertize
     (format "** %s:\n%s\n\s\s%s" author
             (string-join (list ":PROPERTIES:" (format ":UPDATED: %s" updated)
                                ":END:")
                          "\n")
             comment)
     'igist-comment-id comment-id
     'igist-comment-gist-id gist-id
     'igist-gist-author author)))

;;;###autoload
(define-minor-mode igist-comments-list-mode
  "Minor mode for viewing and rendering gists comments.

This minor mode is turned on after command `igist-load-comments'.

\\<igist-comments-list-mode-map>
\\{igist-comments-list-mode-map}."
  :lighter " igists"
  :keymap igist-comments-list-mode-map
  :global nil
  (when igist-comments-list-mode
    (use-local-map
     (let ((map (copy-keymap
                 igist-comments-list-mode-map)))
       (set-keymap-parent map (current-local-map))
       map))))

(defun igist-render-comments-list (comments gist-id &optional context)
  "Render COMMENTS for gist with GIST-ID.
GIST-ID is used to create comments buffer.
Optional CONTEXT is the internal provider context for that buffer."
  (if (not comments)
      (igist-message "No comments in gist %s." gist-id)
    (let ((context (or context (igist--current-context))))
      (when-let* ((md-comments (mapconcat (apply-partially
                                         (pcase igist-mode-for-comments
                                           ('org-mode
                                            #'igist-render-comment-to-org)
                                           (_ #'igist-render-comment-to-md))
                                         gist-id)
                                        comments
                                        "\n\n"))
                  (buffer (get-buffer-create
                           (igist--comments-buffer-name gist-id context))))
        (with-current-buffer buffer
          (igist--set-buffer-context context)
          (setq buffer-read-only nil)
          (erase-buffer)
          (progn
            (save-excursion
              (insert md-comments))
            (funcall igist-mode-for-comments))
          (setq buffer-undo-list nil)
          (igist-comments-list-mode)
          (set-buffer-modified-p nil)
          (setq buffer-read-only t)
          (setq igist-comment-gist-id gist-id)
          (pop-to-buffer (current-buffer)))))))

(defun igist-load-comments (&rest _)
  "Load comments for gist at point or edit buffer."
  (interactive)
  (igist--require-provider-capability 'comments)
  (when-let* ((gist-id
              (or
               igist-comment-gist-id
               (igist-alist-get-symb 'id igist-current-gist)
               (when (derived-mode-p 'igist-list-mode)
                 (igist-tabulated-list-get-id))))
             (buff (current-buffer)))
    (let* ((context (igist--current-context))
           (comments-buffer-name
            (igist--comments-buffer-name gist-id context)))
      (igist-with-exisiting-buffer
          (get-buffer-create comments-buffer-name)
        (igist--set-buffer-context context)
        (igist-spinner-show))
      (igist-get (concat "/gists/" gist-id "/comments") nil
                 :buffer buff
                 :callback
                 (lambda (val &rest _)
                   (igist-render-comments-list val gist-id context)
                   (igist-with-exisiting-buffer comments-buffer-name
                     (igist-spinner-stop)))))))

(defun igist-property-boundaries (prop &optional pos)
  "Return property boundaries for PROP at POS."
  (if pos
      (goto-char pos)
    (setq pos (point)))
  (let ((position
         (cond ((and (bolp)
                     (not (eobp)))
                (1+ (line-beginning-position)))
               ((and (eolp)
                     (not (bobp)))
                (1- (line-end-position)))
               (t (point)))))
    (when-let* ((value (get-text-property position prop)))
      (when-let* ((beg (or (previous-single-property-change position prop)
                          (point-min)))
                 (end (or (next-single-property-change position prop)
                          (point-max))))
        (cons beg (if (equal value (get-text-property end prop))
                      end
                    (1- end)))))))

(defun igist-get-comment-bounds (&optional with-heading)
  "Return substring with comment at point.
If WITH-HEADING is non nil, include also heading, otherwise only body."
  (when-let* ((body-bounds
              (igist-property-boundaries 'igist-comment-id
                                         (point))))
    (if with-heading
        (cons (car body-bounds)
              (cdr body-bounds))
      (goto-char (car body-bounds))
      (forward-line 1)
      (cons (point)
            (cdr body-bounds)))))

(defun igist-get-comment-body ()
  "Return substring with comment body at point."
  (if-let* ((bounds (igist-get-comment-bounds)))
      (buffer-substring-no-properties (car bounds)
                                      (cdr bounds))
    (user-error "Not on gist comment")))

(defun igist-overlay-prompt-region (begin end fn &rest args)
  "Darken the background color of a specified region and apply a function to it.

Argument BEGIN is the starting point of the region in the buffer.

Argument END is the ending point of the region in the buffer.

Argument FN is the function to be applied to the region.

Optional argument ARGS is a list of additional arguments that will be passed to
the function FN."
  (let* ((buffer (current-buffer))
         (ov (make-overlay begin end buffer)))
    (unwind-protect
        (progn (overlay-put ov 'face `(:inverse-video t))
               (apply fn args))
      (delete-overlay ov))))

(defun igist-add-comment ()
  "Add a new comment for the current gist."
  (interactive)
  (igist--require-provider-capability 'comments)
  (when-let* ((gist-id (igist-get-gist-id)))
    (pop-to-buffer-same-window (igist-setup-comment-buffer
                                gist-id)
                               t)))

(defun igist-get-gist-id ()
  "Return id for gist from all sources."
  (or
   (when (derived-mode-p 'igist-list-mode)
     (igist-tabulated-list-get-id))
   igist-comment-gist-id
   (get-text-property (point) 'igist-comment-gist-id)
   (igist-alist-get-symb 'id igist-current-gist)))

(defun igist-add-or-edit-comment (&rest _)
  "Add or edit comment for gist at point or edit buffer."
  (interactive)
  (igist--require-provider-capability 'comments)
  (if-let* ((comment-id (get-text-property
                         (point)
                         'igist-comment-id))
            (comment-body (igist-get-comment-body)))
      (pop-to-buffer (igist-setup-comment-buffer
                      (get-text-property (point)
                                         'igist-comment-gist-id)
                      comment-id
                      comment-body))
    (when-let* ((gist-id
                (igist-get-gist-id)))
      (pop-to-buffer-same-window (igist-setup-comment-buffer
                                  gist-id)))))

(defun igist-delete-comment-at-point (&rest _)
  "Add or edit a comment for gist at point or edit buffer."
  (interactive)
  (igist--require-provider-capability 'comments)
  (if-let* ((comment-id (or
                        igist-comment-id
                        (get-text-property
                         (point)
                         'igist-comment-id)))
           (gist-id (or igist-comment-gist-id
                        (get-text-property
                         (point) 'igist-comment-gist-id))))
      (when
          (if-let* ((bounds (igist-get-comment-bounds t)))
              (igist-overlay-prompt-region (car bounds)
                                           (cdr bounds)
                                           'yes-or-no-p "Delete comment?")
            (yes-or-no-p "Delete comment?"))
        (igist-delete (format "/gists/%s/comments/%s" gist-id comment-id)
                      nil
                      :callback (lambda (&rest _)
                                  (let ((buff-name (concat "*" gist-id
                                                           "-comments*")))
                                    (igist-with-exisiting-buffer
                                        buff-name
                                      (setq igist-comment-gist-id gist-id)
                                      (igist-load-comments)))
                                  (igist-load-logged-user-gists))))
    (user-error "Not in gist comment")))

(defun igist-post-comment ()
  "Save the currently edited or created comment."
  (interactive)
  (igist--require-provider-capability 'comments)
  (when-let* ((buffer (current-buffer))
              (gist-id (buffer-local-value 'igist-comment-gist-id buffer))
              (content (with-current-buffer buffer
                         (buffer-substring-no-properties
                          (point-min)
                          (point-max))))
              (callback-fn (lambda (&rest _)
                             (when (buffer-live-p buffer)
                               (with-current-buffer buffer
                                 (set-buffer-modified-p nil))
                               (kill-buffer buffer))
                             (igist-load-logged-user-gists
                              (lambda ()
                                (let ((buff-name (concat "*" gist-id
                                                         "-comments*")))
                                  (igist-with-exisiting-buffer buff-name
                                    (setq igist-comment-gist-id gist-id)
                                    (igist-load-comments))))))))
    (if-let* ((comment-id (buffer-local-value 'igist-comment-id buffer)))
        (igist-patch  (format "/gists/%s/comments/%s" gist-id comment-id)
                      nil
                      :payload `((body . ,content))
                      :buffer buffer
                      :callback callback-fn)
      (igist-post (format "/gists/%s/comments" gist-id)  nil
                  :callback callback-fn
                  :payload `((body . ,content))))))

(defun igist--new-file-object (item filename)
  "Return metadata for a new FILENAME belonging to normalized ITEM."
  (let ((context (igist--current-context item)))
    (append `((forge . ,(plist-get context :forge))
              (host . ,(plist-get context :host))
              (filename . ,filename))
            (igist-pick-from-alist
             '(owner id files title description public visibility
                     created_at updated_at html_url git_pull_url git_push_url)
             item))))

(defun igist-list-add-file ()
  "Add a new file name to current gist at the point."
  (interactive)
  (igist--require-provider-capability 'edit)
  (when-let* ((current-window (selected-window))
              (gist (or (cdar (igist-normalize-gist
                               (igist-tabulated-gist-at-point)))
                        igist-current-gist))
              (filename
               (when (igist-alist-get-symb 'id gist)
                 (igist-read-filename-new gist))))
    (let ((buff (igist-setup-async-edit-buffer
                 (igist--new-file-object gist filename))))
      (switch-to-buffer-other-window buff))))

(defun igist-kill-all-gists-buffers ()
  "Kill all editable Gists buffers."
  (interactive)
  (dolist (buff (buffer-list))
    (when (buffer-local-value 'igist-current-gist buff)
      (with-current-buffer buff
        (set-buffer-modified-p nil))
      (kill-buffer buff))))

(defun igist-list-get-per-page-query (buffer)
  "Return estimed gists count for BUFFER."
  (let ((estimed-gists-count
         (if-let* ((prev-response (and (bufferp buffer)
                                      (buffer-live-p buffer)
                                      (buffer-local-value
                                       'igist-list-response
                                       buffer))))
             (length prev-response)
           (or igist-per-page-limit 30))))
    (min estimed-gists-count 100)))

(defun igist-list-cancel-load ()
  "Cancel loading of gists list."
  (interactive)
  (setq igist-list-cancelled (lambda ()
                               (igist-cancel-timer 'igist-render-timer)
                               (igist-list-render)
                               (igist-spinner-stop))))

(defun igist-list-refresh ()
  "Refresh gists in the current `igist-list-mode' buffer."
  (interactive)
  (let* ((context (igist--current-context))
         (forge (plist-get context :forge)))
    (if igist--list-scope
        (igist--list-items (car igist--list-scope) (cdr igist--list-scope)
                           nil nil nil forge context)
      (if (string= (igist--contextual-buffer-name
                    igist-explore-buffer-name context)
                   (buffer-name (current-buffer)))
          (igist--list-items 'public nil nil nil nil forge context)
        (when-let* ((owner (igist-get-owner
                            (car igist-list-response))))
          (igist--list-items 'user owner nil nil nil forge context)))))
  (igist-transient-setup-current-command))

(defun igist-schedule-render (&optional delay)
  "Schedule the rendering of the gists with an optional DELAY.

Optional argument DELAY is a number, with a default value of 0.5."
  (igist-debounce 'igist-render-timer (or delay 0.5)
                  #'igist-list-render))


(defun igist-list-loaded-callback (buffer value req callback callback-args)
  "Update the BUFFER with the loaded VALUE and trigger the CALLBACK.

REQ is a `ghub--req' struct, used for loading next page.

Argument CALLBACK-ARGS is a variable that holds the arguments to be passed to
the CALLBACK function."
  (let ((cancel-fn))
    (cond ((not (buffer-live-p buffer))
           (when igist-debug
             (igist-debug 'list-callback "buffer %s is not live" buffer))
           nil)
          ((setq cancel-fn (buffer-local-value 'igist-list-cancelled buffer))
           (with-current-buffer buffer
             (when igist-debug
               (igist-debug 'list-callback
                            "buffer %S cancelled: setting igist-list-response from %d to %d items"
                            buffer
                            (length
                             igist-list-response)
                            (length
                             value)))
             (setq igist-list-response value
                   igist-list-cancelled nil
                   igist-list-loading nil)
             (when (functionp cancel-fn)
               (when igist-debug
                 (igist-debug 'list-callback
                              "cancelled %S: executing cancel callback"
                              buffer))
               (funcall cancel-fn))))
          ((not (bufferp (ghub-continue req)))
           (with-current-buffer buffer
             (when igist-debug
               (igist-debug 'list-callback
                            "loading ended: setting igist-list-response from %d to %d items"
                            (length
                             igist-list-response)
                            (length
                             value)))
             (setq igist-list-response value
                   igist-list-loading nil
                   igist-list-cancelled nil)
             (igist-cancel-timer 'igist-render-timer)
             (igist-list-render)
             (when callback callback-args
                   (apply callback callback-args))
             (igist-spinner-stop)
             (when value
               (igist-sync-gists-lists
                value))))
          ((>= (length value)
               (1- (length
                    (buffer-local-value 'igist-tabulated-list-entries buffer))))
           (with-current-buffer buffer
             (when igist-debug
               (igist-debug 'list-callback
                            "%S page %d fetched: igist-list-response %d => %d"
                            buffer
                            igist-list-page
                            (length igist-list-response)
                            (length value)))
             (setq igist-list-response value
                   igist-list-loading t
                   igist-list-page (1+ (or igist-list-page 0)))
             (when (get-buffer-window buffer)
               (if (or (not igist-rendered-hash)
                       (hash-table-empty-p igist-rendered-hash))
                   (igist-list-render)
                 (igist-schedule-render)))
             (when value
               (igist-sync-gists-lists
                value))))
          (t
           (with-current-buffer buffer
             (when igist-debug
               (igist-debug 'list-callback
                            "%S updating page %d: igist-list-response (%d) => (%d)"
                            buffer
                            igist-list-page
                            (length igist-list-response)
                            (length value)))
             (setq igist-list-response value
                   igist-list-loading t
                   igist-list-page (1+ (or igist-list-page 0)))
             (let* ((per-page (and (get-buffer-window buffer)
                                   (ghub-req-extra req)))
                    (items (and per-page
                                (igist-take-last per-page value))))
               (and igist-debug
                    (igist-debug 'list-callback
                                 "%S per-page %d, updating %d items"
                                 buffer
                                 per-page (length items)))
               (when per-page
                 (igist-debounce 'igist-render-timer 0.5
                                 #'igist-tabulated-list-update-entries
                                 items)))
             (when value
               (igist-sync-gists-lists
                value)))))))


(defun igist-list-load-gists (user &optional background callback callback-args)
  "List USER's items from the current provider asynchronously.

Next, execute the function CALLBACK with the arguments CALLBACK-ARGS.

If optional argument BACKGROUND is non-nil, the buffer will not be shown.

Loading of subsequent pages may be halted by the command
`igist-list-cancel-load'."
  (let ((context (igist--current-context)))
    (igist--list-items 'user user background callback callback-args
                       (plist-get context :forge) context)))

(defun igist-load-logged-user-gists (&optional cb &rest args)
  "Load the authenticated GitHub user's gists, then call CB with ARGS."
  (igist--list-items 'user (igist--ensure-provider-user-name 'github)
                     t cb args 'github))



(defun igist-json-parse-string (str &optional object-type array-type null-object
                                    false-object)
  "Parse STR with natively compiled function or with json library.

The argument OBJECT-TYPE specifies which Lisp type is used
to represent objects; it can be `hash-table', `alist' or `plist'.  It
defaults to `alist'.

The argument ARRAY-TYPE specifies which Lisp type is used
to represent arrays; `array'`vector' and `list'.

The argument NULL-OBJECT specifies which object to use
to represent a JSON null value.  It defaults to `:null'.

The argument FALSE-OBJECT specifies which object to use to
represent a JSON false value.  It defaults to `:false'."
  (if (and (fboundp 'json-parse-string)
           (fboundp 'json-available-p)
           (json-available-p))
      (json-parse-string str
                         :object-type (or object-type 'alist)
                         :array-type
                         (pcase array-type
                           ('list 'list)
                           ('vector 'array)
                           (_ 'list))
                         :null-object null-object
                         :false-object false-object)
    (require 'json)
    (let ((json-object-type (or object-type 'alist))
          (json-array-type
           (pcase array-type
             ('list 'list)
             ('array 'vector)
             (_ 'list)))
          (json-null nil)
          (json-false nil))
      (json-read-from-string str))))

(defun igist--read-json-payload (_status)
  "Parse and handle JSON payload from GitHub API response."
  (let ((raw (ghub--decode-payload)))
    (and raw
         (condition-case nil
             (igist-json-parse-string raw)
           ((json-parse-error json-readtable-error)
            `((message
               . ,(if (looking-at "<!DOCTYPE html>")
                      (if (re-search-forward
                           "<p>\\(?:<strong>\\)?\\([^<]+\\)" nil t)
                          (match-string 1)
                        "error description missing")
                    (string-trim (buffer-substring (point)
                                                   (point-max)))))
              (documentation_url . "https://github.com/magit/ghub/wiki/Github-Errors")))))))



(defun igist--handle-response (status req)
  "Handle the response from a request, processing errors and pagination.

Argument STATUS is a plist representing what happened during the request,
with the most recent events first, or an empty list if no events have
occurred.

Each pair is one of:

\(:redirect REDIRECTED-TO) - The request was redirected to this URL.

\(:error (error type . DATA)) - An error occurred.

Argument REQ is the instance of `ghub--req'.

This function is intended to be a replacement for `ghub--handle-response',
which may not always invoke an error handler in case of an error. See the
discussion in issue #166 (https://github.com/magit/ghub/issues/166)."
  (let
      ((buffer (current-buffer))
       (err       (plist-get status :error))
       (prev       (ghub--req-url req))
       (errorback (ghub--req-errorback req))
       (header-err
        (when (memq url-http-end-of-headers '(nil 0))
          (list 'error 'http
                "missing headers; but there's a patch for that see https://github.com/magit/ghub/wiki/Known-Issues"))))
    (unwind-protect
        (progn
          (set-buffer-multibyte t)
          (cond ((and (or err header-err) errorback)
                 (setf (ghub--req-url req) prev)
                 (funcall (if (eq errorback t)
                              'ghub--errorback
                            errorback)
                          (or err header-err)
                          (unless header-err
                            (ignore-errors
                              (ghub--handle-response-headers status req)))
                          status req))
                (t
                 (let* ((unpaginate (ghub--req-unpaginate req))
                        (headers
                         (unless header-err
                           (ignore-errors
                             (ghub--handle-response-headers status req))))
                        (payload    (ghub--handle-response-payload req))
                        (payload    (ghub--handle-response-error status payload
                                                                 req))
                        (value      (ghub--handle-response-value payload req))
                        (next       (cdr (assq 'next (ghub-response-link-relations
                                                      req headers payload)))))
                   (when (numberp unpaginate)
                     (cl-decf unpaginate))
                   (setf (ghub--req-url req)
                         (url-generic-parse-url next))
                   (setf (ghub--req-unpaginate req) unpaginate)
                   (or (and next
                            unpaginate
                            (or (eq unpaginate t)
                                (>  unpaginate 0))
                            (ghub-continue req))
                       (let ((callback  (ghub--req-callback req))
                             (errorback (ghub--req-errorback req)))
                         (cond ((and err errorback)
                                (setf (ghub--req-url req) prev)
                                (funcall (if (eq errorback t)
                                             'ghub--errorback
                                           errorback)
                                         err headers status req))
                               (callback
                                (funcall callback value headers status req))
                               (t value))))))))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))


(defun igist--request (&rest args)
  "Make a request in Ghub, using `igist--handle-response' to process the response.

This function temporarily overrides the `ghub--make-req' function to use
`igist--handle-response' as the :handler in the request parameters. This enables
custom handling of the response, particularly for dealing with errors and
pagination.

Other arguments ARGS are passed directly to the `ghub-request' function.

This function is intended to address issues discussed in issue #166
\(https://github.com/magit/ghub/issues/166) by ensuring that a custom error
handler is always invoked when an error occurs."
  (let ((orig-fn (symbol-function 'ghub--make-req)))
    (cl-letf
        (((symbol-function 'ghub--make-req)
          (lambda
            (&rest ghub-args)
            (apply orig-fn
                   (plist-put ghub-args :handler #'igist--handle-response)))))
      (apply #'ghub-request args))))


(defun igist--github-create-request (files description public buffer callback
                                         &optional _context)
  "Create a GitHub gist from FILES, DESCRIPTION and PUBLIC.

BUFFER owns request status.  CALLBACK receives the created gist."
  (igist-request
   "POST" "/gists" nil
   :payload (igist--github-create-payload files description public)
   :buffer buffer
   :auth igist-auth-marker
   :username (igist-get-current-user-name)
   :host "api.github.com"
   :forge 'github
   :reader #'igist--read-json-payload
   :callback
   (when callback
     (lambda (value &rest _)
       (funcall callback value)))))

(defun igist--gitlab-create-request (files description public buffer callback
                                         &optional context)
  "Create a GitLab snippet from FILES, DESCRIPTION and PUBLIC.

BUFFER owns request status.  CALLBACK receives the converted snippet.
CONTEXT identifies the destination host."
  (let ((host (plist-get (or context (igist--make-context 'gitlab)) :host)))
    (igist-request
     "POST" "/snippets" nil
     :payload (igist--gitlab-create-payload files description public)
     :buffer buffer
     :auth igist-gitlab-auth-marker
     :username (igist-get-current-gitlab-user-name)
     :host host
     :forge 'gitlab
     :reader #'igist--read-json-payload
     :callback
     (when callback
       (lambda (value &rest _)
         (funcall callback (igist--gitlab-convert-snippet value host)))))))

(defun igist--github-update-request (object original-filename filename
                                            description content _public buffer
                                            callback)
  "Update one file in GitHub gist OBJECT and call CALLBACK.

ORIGINAL-FILENAME, FILENAME, DESCRIPTION and CONTENT describe the
change.  BUFFER owns request status."
  (igist-request
   "PATCH" (format "/gists/%s" (igist-alist-get-symb 'id object)) nil
   :payload (igist--github-update-payload
             original-filename filename description content)
   :buffer buffer
   :auth igist-auth-marker
   :username (igist-get-current-user-name)
   :host "api.github.com"
   :forge 'github
   :reader #'igist--read-json-payload
   :callback
   (when callback
     (lambda (value &rest _)
       (funcall callback value)))))

(defun igist--gitlab-update-request (object original-filename filename
                                            description content public buffer
                                            callback)
  "Update one file in GitLab snippet OBJECT and call CALLBACK.

ORIGINAL-FILENAME, FILENAME, DESCRIPTION, CONTENT and PUBLIC describe
the desired state.  BUFFER owns request status."
  (let ((host (igist--current-host object)))
    (igist-request
     "PUT" (format "/snippets/%s" (igist-alist-get-symb 'id object)) nil
     :payload (igist--gitlab-update-payload
               object original-filename filename description content public)
     :buffer buffer
     :auth igist-gitlab-auth-marker
     :username (igist-get-current-gitlab-user-name)
     :host host
     :forge 'gitlab
     :reader #'igist--read-json-payload
     :callback
     (when callback
       (lambda (value &rest _)
         (funcall callback (igist--gitlab-convert-snippet value host)))))))

(defun igist--github-delete-file-request (object filename buffer callback)
  "Delete FILENAME from GitHub gist OBJECT and call CALLBACK.

BUFFER owns request status."
  (igist-request
   "PATCH" (format "/gists/%s" (igist-alist-get-symb 'id object)) nil
   :payload (igist--github-delete-file-payload filename)
   :buffer buffer
   :auth igist-auth-marker
   :username (igist-get-current-user-name)
   :host "api.github.com"
   :forge 'github
   :reader #'igist--read-json-payload
   :callback
   (when callback
     (lambda (value &rest _)
       (funcall callback value)))))

(defun igist--gitlab-delete-file-request (object filename buffer callback)
  "Delete FILENAME from GitLab snippet OBJECT and call CALLBACK.

BUFFER owns request status."
  (let ((host (igist--current-host object)))
    (igist-request
     "PUT" (format "/snippets/%s" (igist-alist-get-symb 'id object)) nil
     :payload (igist--gitlab-delete-file-payload filename)
     :buffer buffer
     :auth igist-gitlab-auth-marker
     :username (igist-get-current-gitlab-user-name)
     :host host
     :forge 'gitlab
     :reader #'igist--read-json-payload
     :callback
     (when callback
       (lambda (value &rest _)
         (funcall callback (igist--gitlab-convert-snippet value host)))))))

(defun igist--github-delete-item-request (object buffer callback)
  "Delete GitHub gist OBJECT and call CALLBACK.

BUFFER owns request status."
  (igist-request
   "DELETE" (format "/gists/%s" (igist-alist-get-symb 'id object)) nil
   :buffer buffer
   :auth igist-auth-marker
   :username (igist-get-current-user-name)
   :host "api.github.com"
   :forge 'github
   :callback
   (when callback
     (lambda (&rest _)
       (funcall callback)))))

(defun igist--gitlab-delete-item-request (object buffer callback)
  "Delete GitLab snippet OBJECT and call CALLBACK.

BUFFER owns request status."
  (igist-request
   "DELETE" (format "/snippets/%s" (igist-alist-get-symb 'id object)) nil
   :buffer buffer
   :auth igist-gitlab-auth-marker
   :username (igist-get-current-gitlab-user-name)
   :host (igist--current-host object)
   :forge 'gitlab
   :callback
   (when callback
     (lambda (&rest _)
       (funcall callback)))))

(defun igist--github-get-item-request (id &optional _host)
  "Return the GitHub gist identified by ID."
  (igist--request
   "GET" (format "/gists/%s" id) nil
   :auth igist-auth-marker
   :username (igist-get-current-user-name)
   :host "api.github.com"
   :forge 'github
   :reader #'igist--read-json-payload))

(defun igist--gitlab-get-item-request (id &optional host)
  "Fetch and convert a GitLab snippet by ID.

Argument ID is a string or number identifying the GitLab snippet.

Optional argument HOST is the GitLab API host string; it defaults to
the configured GitLab provider host."
  (let ((host (or host (igist--provider-host 'gitlab))))
    (igist--gitlab-convert-snippet
     (igist--request
      "GET" (format "/snippets/%s" id) nil
      :auth igist-gitlab-auth-marker
      :username (igist-get-current-gitlab-user-name)
      :host host
      :forge 'gitlab
      :reader #'igist--read-json-payload)
     host)))

(defun igist--github-update-description-request (object description buffer
                                                        callback)
  "Set GitHub gist OBJECT's DESCRIPTION and call CALLBACK.

BUFFER owns request status."
  (igist-request
   "PATCH" (format "/gists/%s" (igist-alist-get-symb 'id object)) nil
   :payload `((description . ,description))
   :buffer buffer
   :auth igist-auth-marker
   :username (igist-get-current-user-name)
   :host "api.github.com"
   :forge 'github
   :reader #'igist--read-json-payload
   :callback
   (when callback
     (lambda (value &rest _)
       (funcall callback value)))))

(defun igist--gitlab-update-description-request (object description buffer
                                                        callback)
  "Set GitLab snippet OBJECT's DESCRIPTION and call CALLBACK.

BUFFER owns request status."
  (let ((host (igist--current-host object)))
    (igist-request
     "PUT" (format "/snippets/%s" (igist-alist-get-symb 'id object)) nil
     :payload `((description . ,description))
     :buffer buffer
     :auth igist-gitlab-auth-marker
     :username (igist-get-current-gitlab-user-name)
     :host host
     :forge 'gitlab
     :reader #'igist--read-json-payload
     :callback
     (when callback
       (lambda (value &rest _)
         (funcall callback (igist--gitlab-convert-snippet value host)))))))


(defun igist--github-list-resource (scope user)
  "Return the GitHub resource for list SCOPE and USER."
  (pcase scope
    ('public "/gists/public")
    ('starred "/gists/starred")
    ('user
     (unless user
       (error "GitHub user list scope requires a user name"))
     (concat "/users/" user "/gists"))
    ((pred listp)
     (or (plist-get scope :resource)
         (error "Invalid GitHub list scope: %S" scope)))
    (_ (error "Unknown GitHub list scope: %S" scope))))

(defun igist--github-list-request (scope user buffer per-page callback
                                         callback-args)
  "Request a GitHub gist list for SCOPE and USER.

BUFFER owns the request state.  PER-PAGE is the requested page size.
CALLBACK and CALLBACK-ARGS are forwarded after the list has loaded."
  (igist--request
   "GET" (igist--github-list-resource scope user)
   nil
   :auth (if (igist-get-current-user-name)
             igist-auth-marker
           'none)
   :username (igist-get-current-user-name)
   :host "api.github.com"
   :reader #'igist--read-json-payload
   :query `((per_page . ,per-page))
   :forge 'github
   :errorback
   (lambda (err &rest _args)
     (igist-show-request-error err)
     (when buffer
       (igist-with-exisiting-buffer buffer
         (setq igist-list-loading nil)
         (setq igist-list-cancelled nil)
         (igist-spinner-stop))))
   :callback
   (lambda (value _headers _status req)
     (condition-case nil
         (progn
           (setf (ghub-req-extra req) per-page)
           (igist-list-loaded-callback buffer value req
                                       callback callback-args))
       (error
        (igist-with-exisiting-buffer buffer
          (setq igist-list-cancelled nil)
          (setq igist-list-loading nil)
          (igist-spinner-stop)))))))

(defun igist--gitlab-list-resource (scope user)
  "Return the GitLab resource for list SCOPE and USER."
  (pcase scope
    ('public "/snippets/public")
    ('user
     (let ((current-user (igist-get-current-gitlab-user-name)))
       (unless current-user
         (user-error "Set `igist-gitlab-current-user-name' first"))
       (unless (equal user current-user)
         (user-error "GitLab cannot list another user's personal snippets")))
     "/snippets")
    (_ (user-error "GitLab does not support the %S list scope" scope))))

(defun igist--gitlab-file-name (snippet file)
  "Return the normalized file name from GitLab SNIPPET and FILE."
  (or (igist-alist-get-symb 'path file)
      (igist-alist-get-symb 'file_path file)
      (igist-alist-get-symb 'file_name snippet)
      (igist-alist-get-symb 'title snippet)
      "snippet.txt"))

(defun igist--language-from-filename (filename)
  "Infer a display language for FILENAME using `auto-mode-alist'."
  (when-let* ((mode (assoc-default filename auto-mode-alist #'string-match))
              (mode (if (consp mode) (car mode) mode))
              ((symbolp mode)))
    (mapconcat #'capitalize
               (split-string
                (string-remove-suffix "-mode" (symbol-name mode))
                "-" t)
               " ")))

(defun igist--gitlab-file-ref (url filename)
  "Return the GitLab ref in raw URL for FILENAME, or nil."
  (when (stringp url)
    (let* ((path (car (url-path-and-query (url-generic-parse-url url))))
           (path (decode-coding-string (url-unhex-string path) 'utf-8)))
      (save-match-data
        (when (string-match (concat "/snippets/[0-9]+/raw/\\(.+\\)/"
                                    (regexp-quote filename) "\\'")
                            path)
          (match-string 1 path))))))

(defun igist--gitlab-snippet-files (snippet)
  "Convert GitLab SNIPPET files to GitHub-shaped file cells."
  (let ((snippet-files (igist-alist-get-symb 'files snippet)))
    (if (seq-empty-p snippet-files)
        (let ((filename (igist--gitlab-file-name snippet nil)))
          `((,(intern filename)
             (filename . ,filename)
             (language . ,(igist--language-from-filename filename))
             (ref . ,(igist--gitlab-file-ref
                      (igist-alist-get-symb 'raw_url snippet) filename))
             (single_file . t)
             (raw_url . ,(igist-alist-get-symb 'raw_url snippet)))))
      (mapcar
       (lambda (file)
         (let* ((filename (igist--gitlab-file-name snippet file))
                (url (or (igist-alist-get-symb 'raw_url file)
                         (igist-alist-get-symb 'raw_url snippet))))
           `(,(intern filename)
             (filename . ,filename)
             (language . ,(igist--language-from-filename filename))
             (ref . ,(igist--gitlab-file-ref url filename))
             (raw_url . ,url))))
       snippet-files))))

(defun igist--gitlab-snippet-owner (author)
  "Convert GitLab snippet AUTHOR to igist's normalized owner shape."
  `((login . ,(igist-alist-get-symb 'username author))
    (id . ,(igist-alist-get-symb 'id author))
    (avatar_url . ,(igist-alist-get-symb 'avatar_url author))
    (html_url . ,(igist-alist-get-symb 'web_url author))))

(defun igist--gitlab-convert-snippet (snippet &optional host)
  "Convert GitLab SNIPPET to the raw shape consumed by igist.

Optional HOST records the originating GitLab instance."
  (let* ((id (igist-alist-get-symb 'id snippet))
         (id (if (stringp id) id (number-to-string id)))
         (visibility (igist-alist-get-symb 'visibility snippet))
         (author (igist-alist-get-symb 'author snippet)))
    `((forge . gitlab)
      (host . ,(or host (igist--provider-host 'gitlab)))
      (id . ,id)
      (title . ,(igist-alist-get-symb 'title snippet))
      (description . ,(or (igist-alist-get-symb 'description snippet) ""))
      (public . ,(equal visibility "public"))
      (visibility . ,visibility)
      (created_at . ,(igist-alist-get-symb 'created_at snippet))
      (updated_at . ,(igist-alist-get-symb 'updated_at snippet))
      (html_url . ,(igist-alist-get-symb 'web_url snippet))
      (git_pull_url . ,(igist-alist-get-symb 'http_url_to_repo snippet))
      (git_push_url . ,(igist-alist-get-symb 'http_url_to_repo snippet))
      (owner . ,(igist--gitlab-snippet-owner author))
      (files . ,(igist--gitlab-snippet-files snippet)))))

(defun igist--gitlab-content-resource (object)
  "Return the GitLab raw-file resource for normalized OBJECT.
Use the stored ref, or repository HEAD when it is unavailable.
Compact single-file entries without a ref use the snippet raw endpoint."
  (let ((id (igist-alist-get-symb 'id object))
        (filename (igist-alist-get-symb 'filename object))
        (ref (igist-alist-get-symb 'ref object)))
    (unless (and id filename)
      (user-error "GitLab snippet content requires an id and filename"))
    (if (and (not ref) (igist-alist-get-symb 'single_file object))
        (format "/snippets/%s/raw" id)
      (format "/snippets/%s/files/%s/%s/raw"
              id
              (url-hexify-string (or ref "HEAD"))
              (url-hexify-string filename)))))

(defun igist--gitlab-read-content (object &optional callback errorback)
  "Read normalized GitLab snippet file OBJECT.

When CALLBACK is non-nil, request asynchronously and call it with the
content string.  Call ERRORBACK on failure when it is non-nil."
  (let ((arguments
         (list "GET" (igist--gitlab-content-resource object) nil
               :auth igist-gitlab-auth-marker
               :username (igist-get-current-gitlab-user-name)
               :host (igist--current-host object)
               :forge 'gitlab
               :reader #'ghub--decode-payload)))
    (if callback
        (apply #'igist--request
               (append
                arguments
                (list
                 :callback
                 (lambda (content &rest _)
                   (funcall callback content))
                 :errorback
                 (lambda (error &rest _)
                   (when errorback
                     (funcall errorback error))))))
      (apply #'igist--request arguments))))

(defun igist--gitlab-list-request (scope user buffer per-page callback
                                         callback-args)
  "Request a GitLab snippet list for SCOPE and USER.

BUFFER owns the request state.  PER-PAGE is the requested page size.
CALLBACK and CALLBACK-ARGS are forwarded after the list has loaded."
  (let* ((host (or (plist-get (buffer-local-value 'igist--context buffer) :host)
                   (igist--provider-host 'gitlab)))
         (username (igist-get-current-gitlab-user-name))
         (resource (igist--gitlab-list-resource scope user)))
    (igist--request
     "GET" resource nil
     :auth (if username igist-gitlab-auth-marker 'none)
     :username username
     :host host
     :reader #'igist--read-json-payload
     :query `((per_page . ,per-page))
     :forge 'gitlab
     :errorback
     (lambda (err &rest _args)
       (igist-show-request-error err)
       (igist-with-exisiting-buffer buffer
         (setq igist-list-loading nil)
         (setq igist-list-cancelled nil)
         (igist-spinner-stop)))
     :callback
     (lambda (value _headers _status req)
       (condition-case nil
           (progn
             (setf (ghub-req-extra req) per-page)
             (igist-list-loaded-callback
              buffer
              (mapcar (lambda (snippet)
                        (igist--gitlab-convert-snippet snippet host))
                      value)
              req callback callback-args))
         (error
          (igist-with-exisiting-buffer buffer
            (setq igist-list-cancelled nil)
            (setq igist-list-loading nil)
            (igist-spinner-stop))))))))

(defun igist--list-items (scope user &optional background callback callback-args
                                forge context)
  "Fetch and possibly display provider items in SCOPE for USER.

SCOPE is a provider-independent list scope such as `user', `public' or
`starred'.  Optional FORGE defaults to the selected `igist-forge'.  BACKGROUND,
CALLBACK and CALLBACK-ARGS have the same meaning as in
`igist-list-request'.  CONTEXT identifies the destination and defaults
to FORGE's configured host."
  (let* ((forge (or forge igist-forge))
         (context (or context (igist--make-context forge)))
         (provider-user (igist--provider-user-name forge)))
    (pcase-let ((`(,buffer . ,mode)
                 (if user
                     (cons
                      (get-buffer-create
                       (igist--contextual-buffer-name
                        (igist-get-user-buffer-name user) context))
                      (if (and provider-user (string= user provider-user))
                          'igist-list-mode
                        'igist-explore-mode))
                   (cons (get-buffer-create
                          (igist--contextual-buffer-name
                           igist-explore-buffer-name context))
                         'igist-explore-mode))))
      (with-current-buffer buffer
        (igist--set-buffer-context context)
        (unless (derived-mode-p 'igist-list-mode)
          (funcall mode)
          (igist-tabulated-list-init-header))
        (setq igist--list-scope (cons scope user))
        (if igist-list-loading
            (progn
              (setq igist-list-loading nil)
              (igist-spinner-stop)
              (setq igist-list-cancelled
                    (lambda ()
                      (igist--list-items scope user background callback
                                         callback-args forge context))))
          (setq igist-list-loading t)
          (setq igist-list-page 1)
          (igist-spinner-show)
          (igist--provider-call
           :list forge scope user buffer
           (igist-list-get-per-page-query buffer)
           callback callback-args)))
      (unless background
        (igist-ensure-buffer-visible buffer))
      buffer)))

(defun igist-list-request (url user &optional background callback callback-args)
  "Fetch and possibly display GitHub gists from URL for USER.

This compatibility entry point accepts a GitHub resource URL.  New
internal code should call `igist--list-items' with a semantic scope.
If optional argument BACKGROUND is non-nil, do not display the buffer.
Optional CALLBACK is called with CALLBACK-ARGS after loading.
Loading next pages can be stopped with `igist-list-cancel-load'."
  (igist--list-items (list :resource url) user background callback
                     callback-args 'github))



(defun igist-delete-other-gist-or-file (gist)
  "Delete a GIST or file based on the user input.

Argument GIST is the gist that the user wants to delete."
  (interactive
   (list
    (or
     igist-current-gist
     (igist-completing-read-gists "Delete gist: "))))
  (let* ((id (igist-alist-get-symb
              'id
              gist))
         (context (igist--current-context gist))
         (filename (igist-alist-get-symb 'filename gist))
         (saved (seq-find
                 (lambda (it)
                   (equal
                    filename
                    (igist-alist-get-symb 'filename it)))
                 (igist-alist-get-symb 'files
                                  gist)))
         (actions `((?y
                     ,(if saved
                          (format "only current file: %s" filename)
                        (format "only current buffer: %s" (or filename ""))))
                    (?Y
                     ,(if-let* ((files (igist-alist-get-symb 'files gist)))
                          (format "gist with all (%s) files"
                                  (length
                                   files))
                        "whole gist"))
                    (?n "no")
                    (?q "cancel")))
         (answer (read-multiple-choice "Delete"
                                       actions)))
    (pcase (car answer)
      (?y
       (if saved
           (igist-request-delete-filename gist)
         (set-buffer-modified-p nil)
         (kill-buffer (current-buffer))))
      (?Y
       (igist-delete-gists-buffers-by-id id context)
       (igist-request-delete gist)))))

(defun igist-delete-current-filename ()
  "Delete the current filename from a gist."
  (interactive)
  (igist--require-provider-capability 'edit)
  (when-let* ((confirmed-gist
              (if-let* ((file (if (derived-mode-p 'igist-list-mode)
                                  (igist-tabulated-gist-file-at-point)
                                igist-current-gist))
                        (filename (igist-alist-get-symb
                                   'filename
                                   file)))
                  (when
                      (cond ((and igist-current-gist
                                  (not (seq-find
                                        (lambda (it)
                                          (equal
                                           filename
                                           (igist-alist-get-symb 'filename it)))
                                        (igist-alist-get-symb 'files file))))
                             (kill-current-buffer)
                             nil)
                            ((derived-mode-p 'igist-list-mode)
                             (igist-overlay-prompt-region
                              (line-beginning-position)
                              (line-end-position)
                              'yes-or-no-p
                              (format "Delete file %s from gist?" filename)))
                            (t (yes-or-no-p (format "Delete file %s from gist?"
                                                    filename))))
                    file)
                (when-let* ((parent (igist-tabulated-gist-at-point)))
                  (igist-read-gist-file "Delete file from gist: "
                                        parent)))))
    (igist-request-delete-filename confirmed-gist)))

(defun igist-delete-current-gist ()
  "Delete the current gist with all files."
  (interactive)
  (igist--require-provider-capability 'delete)
  (cond ((igist-alist-get-symb 'id igist-current-gist)
         (igist-delete-other-gist-or-file
          igist-current-gist))
        ((and igist-current-gist)
         (set-buffer-modified-p nil)
         (kill-buffer (current-buffer)))
        ((derived-mode-p 'igist-list-mode)
         (when-let* ((gist (igist-tabulated-gist-at-point))
                    (id (igist-alist-get-symb 'id gist))
                    (context (igist--current-context gist))
                    (bounds (igist-property-boundaries
                             'igist-tabulated-list-id
                             (point))))
           (when (igist-overlay-prompt-region (car bounds)
                                              (cdr bounds)
                                              'yes-or-no-p
                                              "Delete gist?")
             (igist-delete-gists-buffers-by-id id context)
             (igist-request-delete gist))))))

(defun igist-toggle-public (&rest _)
  "Toggle value of variable `igist-current-public'."
  (interactive)
  (setq igist-current-public (not igist-current-public)))

(defun igist-add-file-to-gist ()
  "Add a new file to the existing gist."
  (interactive)
  (igist--require-provider-capability 'edit)
  (cond ((and igist-current-filename
              (not (igist-alist-get-symb 'id igist-current-gist)))
         (let ((gist (igist-completing-read-gists
                      "Add file to gist: ")))
           (igist-refresh-buffer-vars
            (igist--new-file-object gist igist-current-filename))))
        ((eq major-mode 'igist-list-mode)
         (igist-list-add-file))
        (t
         (let* ((gist (or igist-current-gist
                          (igist-completing-read-gists "Add file to gist: ")))
                (data (igist--new-file-object
                       gist (igist-read-filename-new gist))))
           (pop-to-buffer
            (igist-setup-async-edit-buffer data))))))

(defun igist-read-description (&rest _args)
  "Update description for current gist without saving."
  (interactive)
  (if (igist-not-editable-p)
      (setq igist-current-description
            (or igist-current-description
                (igist-alist-get-symb 'description
                                      igist-current-gist)))
    (let ((descr
           (read-string "Description: "
                        (or (and igist-current-description
                                 (not (string-empty-p
                                       igist-current-description))
                                 igist-current-description)
                            (if-let*
                                ((files
                                  (mapcar (apply-partially
                                           #'igist-alist-get-symb
                                           'filename)
                                          (igist-alist-get-symb 'files
                                                                igist-current-gist))))
                                (igist--generate-description-from-files
                                 files igist-current-filename)
                              (and igist-current-filename
                                   (igist--generate-description
                                    igist-current-filename)))
                            (igist-alist-get-symb 'description
                                                  igist-current-gist)))))
      (setq igist-current-description descr))))

(defun igist-read-filename (&rest _args)
  "Update the filename for the current gist without saving."
  (interactive)
  (let ((file (read-string
               (format "Rename (%s) to "
                       (or igist-current-filename
                           (igist-alist-get-symb 'filename
                                            igist-current-gist)))
               (or igist-current-filename
                   (igist-alist-get-symb 'filename
                                    igist-current-gist)))))
    (setq igist-current-filename file)))

(defun igist-gist-modified-p (buffer)
  "Return t current gist's BUFFER is modified."
  (or (buffer-modified-p buffer)
      (let ((gist (buffer-local-value 'igist-current-gist buffer))
            (description (buffer-local-value 'igist-current-description buffer))
            (filename (buffer-local-value 'igist-current-filename buffer)))
        (or (not (equal filename (igist-alist-get-symb 'filename gist)))
            (not (equal description (igist-alist-get-symb
                                     'description gist)))))))

(defun igist-save-gist-buffer (buffer &optional callback)
  "Save the gist BUFFER with optional CALLBACK.

Argument CALLBACK is an optional function or macro that will be called after the
gist BUFFER is saved.

Also run hooks from `igist-before-save-hook' and `before-save-hook'."
  (let* ((gist (buffer-local-value 'igist-current-gist buffer))
         (context (buffer-local-value 'igist--context buffer))
         (forge (or (plist-get context :forge) igist-forge)))
    (igist--require-provider-capability
     (if (igist-alist-get-symb 'id gist) 'edit 'create)
     forge))
  (if (not (with-current-buffer buffer (igist-editable-p)))
      (user-error "Igist: You can't edit this gist")
    (with-current-buffer buffer
      (setq igist-current-gist-loading "Saving"
            igist-current-gist-error nil)
      (igist-update-gist-header-line)
      (condition-case nil
          (progn (run-hooks 'igist-before-save-hook)
                 (run-hooks 'before-save-hook))
        (error
         (message
          "IGist: Error running igist-before-save-hook and before-save-hook"))))
    (cond ((not (igist-alist-get-symb 'id
                                      (buffer-local-value
                                       'igist-current-gist buffer)))
           (igist-save-new-gist buffer callback))
          (t
           (igist-save-existing-gist buffer callback)))))


(defun igist-save-current-gist ()
  "Post the current gist and stay in the buffer."
  (interactive)
  (igist-save-gist-buffer (current-buffer)
                          (lambda ()
                            (igist-message "%s saved"
                                           (capitalize
                                            (igist--current-item-name))))))

(defun igist-save-current-gist-and-exit ()
  "Save current gist and kill it's buffer."
  (interactive)
  (igist-save-gist-buffer (current-buffer)
                          (lambda ()
                            (let ((item-name
                                   (capitalize
                                    (igist--current-item-name))))
                              (kill-buffer (buffer-name))
                              (igist-message "%s saved" item-name)))))

(defun igist-kill-all-edit-buffers ()
  "Close all buffers where `igist-edit-mode' is active."
  (interactive)
  (dolist (buff (buffer-list))
    (when (buffer-local-value 'igist-edit-mode buff)
      (kill-buffer buff))))

(defun igist-ivy-read-gists (prompt url)
  "Read a gist in the minibuffer, with Ivy completion.

PROMPT is a string to prompt with; normally it ends in a colon and a space.

Argument URL is the url of a GitHub gist."
  (interactive)
  (when (and (fboundp 'ivy-update-candidates)
             (fboundp 'ivy--reset-state)
             (fboundp 'ivy--exhibit)
             (boundp 'ivy-text)
             (boundp 'ivy-exit)
             (boundp 'ivy-last)
             (boundp 'ivy--all-candidates)
             (boundp 'cl-struct-ivy-state-tags)
             (boundp 'ivy--index)
             (fboundp 'ivy-read)
             (fboundp 'ivy-recompute-index-swiper-async)
             (fboundp 'ivy-configure))
    (let ((caller this-command))
      (ivy-configure caller
        :index-fn #'ivy-recompute-index-swiper-async)
      (let* ((gists-alist)
             (gists-keys)
             (done)
             (buff (current-buffer))
             (output-buffer
              (igist--request url nil
                              :query `((per_page . ,igist-per-page-limit))
                              :auth (if (igist-get-current-user-name)
                                        igist-auth-marker
                                      'none)
                              :callback
                              (lambda (value _headers _status req)
                                (when (and (active-minibuffer-window)
                                           (buffer-live-p buff)
                                           (not done))
                                  (with-current-buffer buff
                                    (setq gists-alist
                                          (igist-normalize-gists value))
                                    (setq gists-keys
                                          (mapcar #'car gists-alist)))
                                  (ivy-update-candidates
                                   gists-keys)
                                  (let ((input ivy-text)
                                        (pos
                                         (when-let* ((wind
                                                     (active-minibuffer-window)))
                                           (with-selected-window
                                               wind
                                             (point)))))
                                    (when (active-minibuffer-window)
                                      (with-selected-window (active-minibuffer-window)
                                        (delete-minibuffer-contents)))
                                    (progn
                                      (or
                                       (progn
                                         (and
                                          (memq
                                           (type-of ivy-last)
                                           cl-struct-ivy-state-tags)
                                          t))
                                       (signal 'wrong-type-argument
                                               (list 'ivy-state ivy-last)))
                                      (let* ((v ivy-last))
                                        (aset v 2 ivy--all-candidates)))
                                    (when (fboundp 'ivy-state-preselect)
                                      (progn
                                        (or
                                         (progn
                                           (and
                                            (memq
                                             (type-of ivy-last)
                                             cl-struct-ivy-state-tags)
                                            t))
                                         (signal 'wrong-type-argument
                                                 (list 'ivy-state ivy-last)))
                                        (let* ((v ivy-last))
                                          (aset v 7 ivy--index))))
                                    (ivy--reset-state
                                     ivy-last)
                                    (when-let* ((wind
                                                (active-minibuffer-window)))
                                      (with-selected-window
                                          wind
                                        (insert input)
                                        (goto-char
                                         (when pos
                                           (if (> pos
                                                  (point-max))
                                               (point-max)
                                             pos)))
                                        (ivy--exhibit)))
                                    (ghub-continue req)))))))
        (unwind-protect
            (assoc (ivy-read prompt gists-keys
                             :action (lambda (gist)
                                       (if (not ivy-exit)
                                           (with-current-buffer buff
                                             (igist-edit-buffer
                                              (cdr (assoc gist gists-alist))))
                                         (setq done t)
                                         gist))
                             :caller caller)
                   gists-alist)
          (when (buffer-live-p output-buffer)
            (let ((message-log-max nil))
              (with-temp-message (or (current-message) "")
                (kill-buffer output-buffer)))))))))

;;;###autoload
(defun igist-ivy-read-user-gists (user)
  "Read and display gists for a specific USER.

Argument USER is the username of the user whose gists will be displayed."
  (interactive (read-string "User: "))
  (igist-ivy-read-gists "User gist: " (concat "/users/" user "/gists")))

(defun igist-ivy-read-user-logged-gists (&optional prompt)
  "Read a gist in the minibuffer with PROMPT, using Ivy completions."
  (while (not (igist-get-current-user-name))
    (setq igist-current-user-name (igist-change-user)))
  (igist-ivy-read-gists (or prompt
                            "Gists: ")
                        (concat "/users/" igist-current-user-name
                                "/gists")))

;;;###autoload
(defun igist-ivy-read-public-gists ()
  "Explore public gists in the minibuffer, using Ivy completions."
  (interactive)
  (igist-ivy-read-gists "Public gist: " "/gists/public"))

(defun igist-completing-read-gists (&optional prompt action initial-input)
  "Read gist in minibuffer with PROMPT and INITIAL-INPUT.
If ACTION is non nil, call it with gist."
  (interactive)
  (unless prompt (setq prompt "Gist: "))
  (cond ((and (not igist-list-response)
              (not igist--list-scope)
              (eq (igist--current-forge) 'github)
              (eq completing-read-function 'ivy-completing-read))
         (if action
             (funcall action (igist-ivy-read-user-logged-gists prompt))
           (igist-ivy-read-user-logged-gists prompt)))
        (t
         (setq igist-normalized-gists (igist-normalize-gists
                                       igist-list-response))
         (let* ((interactived (called-interactively-p
                               'any))
                (enhanced-action (lambda (g)
                                   (funcall
                                    (or action (if (or
                                                    (active-minibuffer-window)
                                                    interactived)
                                                   'igist-edit-buffer
                                                 'identity))
                                    (igist-display-to-real g))))
                (max-len (and igist-normalized-gists
                              (apply #'max (mapcar (igist-compose length car)
                                                   igist-normalized-gists))))
                (collection-fn (lambda (str pred action)
                                 (if
                                     (eq action 'metadata)
                                     `(metadata
                                       (annotation-function
                                        .
                                        (lambda (it)
                                          (igist-annotate-transformer
                                           it
                                           ,max-len))))
                                   (complete-with-action action
                                                         igist-normalized-gists
                                                         str
                                                         pred)))))
           (cond ((and (eq completing-read-function
                           'ivy-completing-read)
                       (fboundp 'ivy-read))
                  (ivy-read (or prompt "Gists: ") collection-fn
                            :initial-input (or initial-input "")
                            :preselect
                            (funcall
                             (igist-compose
                              (igist-and identity igist--make-object-key)
                              igist-tabulated-gist-at-point))
                            :caller 'igist-completing-read-gists
                            :action enhanced-action))
                 (t
                  (let ((key
                         (completing-read
                          (or prompt "Gists: ")
                          collection-fn
                          nil t
                          initial-input)))
                    (funcall enhanced-action key))))))))

;;;###autoload
(defun igist-edit-list ()
  "Read the selected provider's items in the minibuffer and open one."
  (interactive)
  (let* ((forge igist-forge)
         (context (igist--make-context forge))
         (prompt (format "Edit %s: " (igist--provider-get :item-singular forge))))
    (igist--list-items 'user (igist--ensure-provider-user-name forge)
                       t (lambda ()
                           (if igist-list-response
                               (igist-completing-read-gists
                                prompt #'igist-edit-buffer)
                             (igist-message "No %s found"
                                            (igist--provider-get
                                             :item-plural forge))))
                       nil forge context)))

(defun igist-parent-dir (filename)
  "Return the directory name of the parent directory of FILENAME.
If FILENAME is at the root of the filesystem, return nil.
If FILENAME is relative, it is interpreted to be relative
to `default-directory', and the result will also be relative."
  (let* ((expanded-filename (expand-file-name filename))
         (parent
          (file-name-directory
           (directory-file-name
            expanded-filename))))
    (cond ((or (null
                parent)
               (equal
                parent
                expanded-filename))
           nil)
          ((not (file-name-absolute-p
                 filename))
           (file-relative-name
            parent))
          (t
           parent))))

(defun igist--dir-empty-p (dir)
  "Check if a specified directory is empty.

Argument DIR is a string representing the directory path to be checked if it is
empty or not."
  (not (directory-files dir
                        nil
                        directory-files-no-dot-files-regexp
                        t 1)))

(defun igist-clone-get-default-directory (&optional _gist-id)
  "Return default directory for cloning gists."
  (or
   (when-let* ((proj
                (locate-dominating-file
                 default-directory
                 ".git")))
     (file-name-parent-directory proj))
   (if (igist--dir-empty-p default-directory)
       default-directory
     (igist-parent-dir default-directory))
   default-directory))

;;;###autoload
(defun igist-clone-gist (gist-id directory &optional protocol)
  "Clone a GitHub gist to a specified DIRECTORY using a chosen PROTOCOL.

Argument GIST-ID is a string that represents the ID of the gist to be cloned.

Argument DIRECTORY is a string that represents the DIRECTORY where the gist will
be cloned.

Optional argument PROTOCOL is a string prefix that represents the PROTOCOL
to be used for cloning the gist.
It can be either \"git@\" or \"https://\".
If not provided, the default PROTOCOL is \"git@\"."
  (interactive
   (let* ((gist-id (or (igist-tabulated-list-get-id)
                       (cdr
                        (assq 'id
                              (or igist-current-gist
                                  (cdr
                                   (igist-completing-read-gists
                                    "Gist to clone: "
                                    #'identity))))))))
     (list gist-id
           (read-directory-name
            "Clone to: "
            (pcase igist-clone-default-directory
              ('default-directory default-directory)
              ((pred functionp)
               (funcall igist-clone-default-directory gist-id))
              ((pred not))
              ((pred (not file-exists-p))
               (make-directory igist-clone-default-directory t)
               igist-clone-default-directory)
              (_ igist-clone-default-directory))
            nil
            nil
            gist-id)
           (pcase (car (read-multiple-choice "Protocol"
                                             '((?g "git@ (default)")
                                               (?h "https://"))))
             (?h "https://")
             (_ "git@")))))
  (igist--require-provider-capability 'clone)
  (require 'shell)
  (require 'comint)
  (let ((url (format (if (and protocol
                              (string-prefix-p "http" protocol))
                         "https://gist.github.com/%s.git"
                       "git@gist.github.com:%s.git")
                     gist-id)))
    (when (and (file-exists-p directory)
               (not (igist--dir-empty-p directory)))
      (user-error "Cannot clone to non-empty directory"))
    (message "running git clone %s" url)
    (let
        ((proc)
         (project-dir-exist-p (file-exists-p directory))
         (buffer (generate-new-buffer (format "igist-git-clone-%s" gist-id))))
      (progn (switch-to-buffer buffer)
             (with-current-buffer buffer
               (if project-dir-exist-p
                   (setq default-directory directory)
                 (mkdir directory t)
                 (setq default-directory directory))
               (setq proc (apply #'start-process
                                 "igist-git-clone"
                                 buffer "git" "clone"
                                 (list url
                                       directory)))
               (shell-command-save-pos-or-erase)
               (when (fboundp 'shell-mode)
                 (shell-mode))
               (view-mode +1))
             (set-process-sentinel
              proc
              (lambda (process _state)
                (cond ((zerop (process-exit-status process))
                       (dired directory)
                       (kill-buffer (process-buffer process)))
                      (t
                       (message (with-current-buffer (process-buffer process)
                                  (buffer-string)))
                       (kill-buffer (process-buffer process))
                       (when (and (not project-dir-exist-p)
                                  (file-exists-p directory))
                         (delete-directory directory))))))
             (when (fboundp 'comint-output-filter)
               (set-process-filter proc #'comint-output-filter))))))

;;;###autoload
(defun igist-explore-public-gists (&optional background)
  "List up to 3000 public gists, sorted by the most recent.

If BACKGROUND is non-nil, the user's buffer should not be displayed.

Loading of subsequent pages may be halted by the command
`igist-list-cancel-load'.

See also `igist-explore-mode'."
  (interactive)
  (let ((forge igist-forge))
    (igist--require-provider-capability 'public-list forge)
    (when (igist--provider-get :public-list-authenticated forge)
      (igist--ensure-provider-user-name forge))
    (igist--list-items 'public nil background nil nil forge)))

;;;###autoload
(defun igist-list-starred ()
  "List the authenticated user's starred gists.

Loading of subsequent pages may be stopped by the command
`igist-list-cancel-load'."
  (interactive)
  (let ((forge igist-forge))
    (igist--require-provider-capability 'star forge)
    (igist--list-items 'starred
                       (igist--ensure-provider-user-name forge)
                       nil nil nil forge)))

;;;###autoload
(defun igist-list-other-user-gists (user)
  "List public gists of a specified GitHub USER.

  Argument USER is a string representing the username of the other user whose
gists are to be listed."
  (interactive (list (read-string "User: ")))
  (let ((forge igist-forge))
    (igist--require-provider-capability 'other-users forge)
    (igist--list-items 'user user nil nil nil forge)))

;;;###autoload
(defun igist-list-gists ()
  "List the gists of `igist-current-user-name' and activate `igist-list-mode'.

  Loading of subsequent pages may be stopped by the command
`igist-list-cancel-load', executed in tabulated buffer."
  (interactive)
  (let ((forge igist-forge))
    (igist--require-provider-capability 'list forge)
    (igist--list-items 'user
                       (igist--ensure-provider-user-name forge)
                       nil nil nil forge)))

;;;###autoload
(defun igist-new-gist-from-buffer ()
  "Create a new gist from the current buffer."
  (interactive)
  (igist--require-provider-capability 'create igist-forge)
  (when-let* ((content (or (igist-get-region-content)
                          (buffer-substring-no-properties (point-min)
                                                          (point-max)))))
    (let ((filename (read-string "Filename: "
                                 (if buffer-file-name
                                     (file-name-nondirectory buffer-file-name)
                                   (buffer-name)))))
      (pop-to-buffer
       (igist-setup-new-gist-buffer filename content)
       nil
       t))))

;;;###autoload
(defun igist-create-new-gist ()
  "Set up and switch to the editable gist buffer.

If Transient Mark mode is enabled and the mark is active,
  insert it as initial content."
  (interactive)
  (igist--require-provider-capability 'create igist-forge)
  (let ((region-content (igist-get-region-content)))
    (let ((filename (read-string "Filename: "
                                 (when region-content
                                   (igist-suggest-filename)))))
      (pop-to-buffer (igist-setup-new-gist-buffer filename
                                                  (or region-content ""))))))

;;;###autoload
(defun igist-change-user (&optional prompt initial-input history)
  "Change the user for authentication prompting with string PROMPT.

Optional argument PROMPT is the initial value to be displayed in the prompt.

If non-nil, optional argument INITIAL-INPUT is a string to insert before
reading.

The third arg HISTORY, if non-nil, specifies a history list and optionally the
initial position in the list."
  (interactive)
  (if (and (stringp igist-auth-marker)
           (not current-prefix-arg))
      (read-string (or prompt "User: ") initial-input history)
    (let* ((alist (mapcar (lambda (it)
                            (let ((parts (split-string it "[\\^]" t)))
                              (cons (pop parts)
                                    (pop parts))))
                          (igist-get-github-users)))
           (annotf (lambda (str)
                     (format "^%s" (cdr (assoc str alist)))))
           (login-name (completing-read (or prompt
                                            "GitHub user name: ")
                                        (lambda (str pred action)
                                          (if (eq action 'metadata)
                                              `(metadata
                                                (annotation-function
                                                 . ,annotf))
                                            (complete-with-action
                                             action alist
                                             str
                                             pred)))
                                        nil
                                        nil
                                        initial-input
                                        history))
           (marker (igist-alist-get login-name alist)))
      (when-let* ((marker (and marker (intern marker))))
        (unless (eq marker igist-auth-marker)
          (setq igist-auth-marker marker)))
      login-name)))

(defun igist-set-current-user ()
  "Read and save the selected provider's current user name."
  (interactive)
  (let ((forge igist-forge))
    (igist--set-provider-user-name
     forge
     (igist--read-provider-user-name
      forge (igist--provider-user-name forge))))
  (igist-transient-setup-current-command))

(defun igist-select-forge (forge)
  "Select FORGE for new igist list and create operations."
  (interactive
   (list
    (let* ((selected igist-forge)
           (selected-label (igist--provider-get :label selected))
           (choices
            (mapcar (lambda (provider)
                      (cons (plist-get (cdr provider) :label)
                            (car provider)))
                    igist--providers))
           (idx
            (seq-position choices selected-label
                          (lambda (&rest args)
                            (apply #'equal
                                   (mapcar
                                    (lambda (it)
                                      (if
                                          (consp
                                           it)
                                          (car
                                           it)
                                        it))
                                    args)))))
           (next-idx (igist--adjust-next-pos idx (if idx (1+ idx) 0) choices))
           (value (cdr (nth next-idx choices))))
      value)))
  (unless (alist-get forge igist--providers)
    (user-error "Unknown igist provider: %S" forge))
  (setq-default igist-forge forge)
  (igist-transient-setup-current-command))

(defun igist--choices-description (choices current-choice &optional description)
  "Return DESCRIPTION followed by CHOICES, highlighting CURRENT-CHOICE.

Argument CHOICES is a sequence of strings to display as choices.

Argument CURRENT-CHOICE is the string in CHOICES to highlight as current.

Optional argument DESCRIPTION is a string prefix; it defaults to nil."
  (let ((separator (propertize "|" 'face 'transient-inactive-value)))
    (concat
     description
     (propertize "[" 'face 'transient-inactive-value)
     (mapconcat
      (lambda (item)
        (propertize item 'face
                    (if (equal current-choice item)
                        'transient-value
                      'transient-inactive-value)))
      choices separator)
     (propertize "]" 'face 'transient-inactive-value))))

(defun igist--forge-description ()
  "Describe the selected forge and, when different, buffer forge."
  (let* ((selected igist-forge)
         (selected-label (igist--provider-get :label selected))
         (buffer-forge (plist-get igist--context :forge))
         (choices (mapcar (lambda (provider)
                            (copy-sequence (plist-get (cdr provider) :label)))
                          igist--providers))
         (description (igist--choices-description choices
                                                  selected-label "Provider "))
         (buffer-label (copy-sequence
                        (or (igist--provider-get
                             :label
                             (plist-get igist--context :forge))
                            ""))))
    (if (and buffer-forge (not (eq buffer-forge selected)))
        (concat description
                (igist--choices-description (list buffer-label)
                                            buffer-label
                                            " in buffer "))
      description)))

(defun igist--selected-item-name (&optional plural)
  "Return the selected provider's item name, optionally PLURAL."
  (igist--provider-get (if plural :item-plural :item-singular)
                       igist-forge))

(defun igist--current-item-name (&optional plural)
  "Return the current buffer provider's item name, optionally PLURAL."
  (igist--provider-get (if plural :item-plural :item-singular)
                       (igist--current-forge)))

(defun igist--current-item-writable-p ()
  "Return non-nil when the current item may be created or edited."
  (if (igist-get-current-gist-id)
      (and (igist--current-provider-capable-p 'edit)
           (igist-editable-p))
    (igist--current-provider-capable-p 'create)))

(defun igist--my-items-description ()
  "Return the provider-aware description for listing owned items."
  (format "My %s" (igist--selected-item-name t)))

(defun igist--new-item-description ()
  "Return the provider-aware description for creating an item."
  (format "New %s" (igist--selected-item-name)))

;; Transient
(transient-define-argument igist-set-current-filename-variable ()
  "Define an argument to rename the current filename in igist."
  :description "Rename"
  :class 'transient-lisp-variable
  :if (lambda ()
        (and (or igist-current-filename
                 igist-current-gist)
             (igist--current-item-writable-p)))
  :shortarg "-f"
  :variable 'igist-current-filename
  :reader #'igist-read-filename
  :argument "--filename=")

(transient-define-argument igist-set-current-description-variable ()
  "Read description and assign it in the variable `igist-current-description'."
  :description "Description"
  :inapt-if-not (lambda ()
                  (and (or igist-current-filename
                           igist-current-gist)
                       (igist--current-item-writable-p)))
  :class 'transient-lisp-variable
  :always-read t
  :reader #'igist-read-description
  :argument "--description"
  :variable 'igist-current-description)

(transient-define-argument igist-transient-toggle-public ()
  "Toggle gist visibility and assign it in the variable `igist-current-public'."
  :description "Public"
  :if (lambda ()
        (and (not (igist-get-current-gist-id))
             (igist--current-provider-capable-p 'create)))
  :always-read t
  :class 'transient-lisp-variable
  :init-value (lambda (ob)
                (setf
                 (slot-value ob 'value)
                 igist-current-public))
  :shortarg "-P"
  :variable 'igist-current-public
  :reader #'igist-toggle-public
  :argument "affirmative")

(defun igist--transient-switch-column ()
  "Switch to the next column in a transient menu."
  (interactive)
  (let* ((choices (igist-get-all-cols))
         (current-idx (or (seq-position choices igist-table-current-column) -1))
         (next-idx (% (1+ current-idx)
                      (length choices)))
         (next-choice
          (if (> (length choices)
                 10)
              (let ((col (completing-read
                          "Column: "
                          choices
                          nil
                          t)))
                (unless (member col choices)
                  (user-error "Unexisting column `%s'" col))
                col)
            (nth next-idx choices))))
    (setq igist-table-current-column next-choice)
    (igist-tabulated-list-goto-column
     igist-table-current-column)
    (transient-setup transient-current-command)
    next-choice))

(defun igist-table-current-column-spec ()
  "Find the current column specification in the table."
  (igist-find-column-spec igist-table-current-column))

(defun igist-find-column-spec (column-name)
  "Find the column specification for a given COLUMN-NAME.

Argument COLUMN-NAME is the name of the column that the function/macro
`igist-find-column-spec' is searching for."
  (and column-name
       (or (seq-find (igist-compose
                      (apply-partially #'string=
                                       column-name)
                      cadr)
                     igist-table-list-format)
           (when-let* ((subcols
                       (plist-get
                        (nthcdr 5
                                (seq-find
                                 (igist-compose
                                  (apply-partially #'seq-find
                                                   (igist-compose
                                                    (apply-partially
                                                     #'string=
                                                     column-name)
                                                    cadr))
                                  (igist-rpartial plist-get :children)
                                  (apply-partially #'nthcdr 5))
                                 igist-table-list-format))
                        :children)))
             (seq-find (igist-compose
                        (apply-partially #'string=
                                         column-name)
                        cadr)
                       subcols)))))

(defun igist-get-prev-column-if-last (column-name)
  "Get previous column is COLUMN-NAME is last column.

Argument COLUMN-NAME is the name of the column for which the previous column is
to be retrieved."
  (let* ((rows (igist-seq-split (igist-get-all-cols)
                                (length igist-table-list-format)))
         (found (seq-find
                 (igist-compose (apply-partially #'string= column-name)
                                cadr last)
                 rows)))
    (cadr (reverse found))))

(defun igist-table-inc-column-width (step)
  "Set the column width of the current table.

Argument STEP is the amount by which the column width should be increased."
  (when-let* ((spec
              (if-let* ((prev-col-name (igist-get-prev-column-if-last
                                       igist-table-current-column)))
                  (igist-find-column-spec prev-col-name)
                (igist-table-current-column-spec))))
    (setf (caddr spec)
          (max 1 (+ (caddr spec) step)))))


(defun igist-tabulated-list-widen-current-column (&optional n)
  "Increase the width of the current column at point at N.

To prevent performance issues some entries may be updated to this new width
immediately, while others - after a slight delay. Custom variable
`igist-immediate-resize-strategy' controls this behaviour:

- If `igist-immediate-resize-strategy' is an integer (e.g. 20), then that many
entries near the current entry will be adjusted immediately. The remaining
entries are re-rendered with the updated new width after a debounced delay
of 0.5 seconds.

- If `igist-immediate-resize-strategy' is t, all entries in the list
 will have their column width changed immediately.

- If `igist-immediate-resize-strategy' is `visible', only the on-screen entries
in the list will have their column width changed immediately. Off-screen entries
will be updated after a debounced delay of 1 second.

- If `igist-immediate-resize-strategy' is nil or have any other value,
only the entry pointed by the cursor will be altered immediately. The remaining
entries are re-rendered with the updated new width after a debounced delay
of 0.5 seconds."
  (interactive "p")
  (unless n (setq n 1))
  (igist-cancel-timer 'igist-render-timer)
  (let ((col (igist-closest-column))
        (keep-old-col
         (memq last-command
               '(igist-tabulated-list-widen-current-column
                 igist-tabulated-list-narrow-current-column))))
    (cond ((and
            keep-old-col
            igist-table-current-column
            (not (equal col igist-table-current-column)))
           (let* ((cols (igist-get-all-cols))
                  (curr-idx (seq-position cols col))
                  (saved-idx (seq-position cols igist-table-current-column)))
             (if (and curr-idx saved-idx)
                 (igist-tabulated-forward--column (- saved-idx curr-idx))
               (igist-tabulated-list-goto-column igist-table-current-column))))
          (t (setq igist-table-current-column
                   (igist-closest-column))))
    (when igist-table-current-column
      (igist-table-inc-column-width n)
      (pcase igist-immediate-resize-strategy
        ('visible
         (let ((start (window-start))
               (end (window-end)))
           (igist-remember-pos t
             (goto-char start)
             (igist-update-forward-or-backward start
                                               end
                                               1))
           (igist-tabulated-list-init-header)
           (igist-debounce 'igist-render-timer 1
                           #'igist-tabulated-list-print t)))
        ((pred integerp)
         (let ((start (window-start))
               (end (window-end)))
           (let ((count (length
                         (igist-remember-pos t
                           (igist-update-forward-or-backward
                            start
                            end -1
                            (/ igist-immediate-resize-strategy 2))))))
             (igist-remember-pos t
               (igist-update-forward-or-backward
                start
                end 1 (- igist-immediate-resize-strategy count))))
           (igist-tabulated-list-init-header)
           (igist-debounce 'igist-render-timer 0.5
                           #'igist-tabulated-list-print t)))
        ('t (igist--tabulated-list-revert))
        (_
         (when igist-rendered-hash
           (igist-update-entry (gethash (igist-tabulated-list-get-id)
                                        igist-rendered-hash)))
         (igist-tabulated-list-init-header)
         (igist-debounce 'igist-render-timer 0.5
                         #'igist-tabulated-list-print t)))
      (igist-tabulated-list-goto-column igist-table-current-column)
      (igist-transient-setup-current-command))))

(defun igist-update-forward-or-backward (min-start min-end direction &optional
                                                   max-len)
  "Collect unique IDs from a specified region and update associated entries.

This function iterates over entries in the tabulated list, retrieves unique IDs,
and updates entries associated with these IDs. The iteration avoids entries
located before MIN-START or after MIN-END. The optional argument MAX-LEN limits
the number of IDs to be collected.

The DIRECTION argument controls the direction of iteration: a positive value
iterates forward and a negative value iterates backward. If the DIRECTION is
unevaluated or zero, the function iterates both ways.

After the IDs are collected and associated entries updated, the buffer is set to
unmodified by calling `set-buffer-modified-p' with nil as an argument.

The function returns a list of IDs that were collected and updated."
  (let ((ids))
    (while
        (when-let* ((id (and
                        (or (not max-len)
                            (> max-len (length ids)))
                        (igist-tabulated-list-get-id))))
          (unless (member id ids)
            (push id ids)
            (when-let* ((hash (gethash id
                                      igist-rendered-hash)))
              (igist-update-entry hash)))
          (when (zerop (forward-line direction))
            (< min-start (point) min-end))))
    (set-buffer-modified-p nil)
    ids))


(defun igist-tabulated-list-narrow-current-column (&optional n)
  "Narrow the current tabulated list column by N chars.
Interactively, N is the prefix numeric argument, and defaults to
1."
  (interactive "p")
  (igist-tabulated-list-widen-current-column (- n)))

(defun igist-transient-setup-current-command ()
  "Setup the transient specified by `transient-current-command' if it is non nil."
  (when transient-current-command
    (transient-setup transient-current-command)))

(defun igist-table-update-current-column-name ()
  "Read and set new name for current column."
  (interactive)
  (when-let* ((spec (igist-table-current-column-spec)))
    (let ((newval (read-string "Column name: " (cadr spec))))
      (setf (cadr spec)
            newval)
      (igist--tabulated-list-revert)
      (setq igist-table-current-column newval)
      (igist-transient-setup-current-command))))

(defun igist-table-update-current-column-width ()
  "Read and update the current column width value in the minibuffer."
  (interactive)
  (when-let* ((spec (igist-table-current-column-spec)))
    (setf (caddr spec)
          (max 1 (+ (caddr spec)
                    (read-number "Width: " (or (caddr spec) 1)))))
    (igist--tabulated-list-revert)))

(defun igist-table-update-current-column-sortable ()
  "Toggle whether the current column is sortable."
  (interactive)
  (when-let* ((spec (igist-table-current-column-spec)))
    (pcase-let ((`(,_key ,name ,old-width ,sortable ,format-val .
                         ,extra-props)
                 spec))
      (setf (cdr spec)
            (append (list name old-width (not sortable) format-val)
                    extra-props))
      (cond (sortable
             (when (equal (car igist-tabulated-list-sort-key)
                          name)
               (igist-tabulated-list-sort -1)))
            ((not sortable)
             (igist-tabulated-list--sort-by-column-name name))))
    (igist-transient-setup-current-command)))

(defun igist-table-update-current-column-pad-right ()
  "Update the right padding of the current column in the igist table."
  (interactive)
  (when-let* ((spec (igist-table-current-column-spec)))
    (setf (nthcdr 5 spec)
          (plist-put (nthcdr 5 spec) :pad-right
                     (read-number "Pad right: "
                                  (plist-get (nthcdr 5 spec) :pad-right))))
    (igist--tabulated-list-revert)
    (igist-transient-setup-current-command)))

(defun igist-table-update-current-column-align ()
  "Update the alignment of the current column in the igist table."
  (interactive)
  (when-let* ((spec (igist-table-current-column-spec)))
    (setf (nthcdr 5 spec)
          (cond ((plist-get (nthcdr 5 spec)
                            :center-align)
                 (plist-put (plist-put (nthcdr 5 spec)
                                       :right-align t)
                            :center-align nil))
                ((plist-get (nthcdr 5 spec)
                            :right-align)
                 (plist-put (plist-put (nthcdr 5 spec)
                                       :center-align nil)
                            :right-align nil))
                (t (plist-put (nthcdr 5 spec)
                              :center-align t))))
    (igist--tabulated-list-revert)
    (igist-transient-setup-current-command)))

(defun igist-save-column-settings ()
  "Save column settings for igist explore or igist list format."
  (interactive)
  (let* ((forge (igist--current-forge))
         (kind (igist--table-format-kind))
         (new-value (copy-tree igist-table-list-format)))
    (if (eq forge 'github)
        (customize-save-variable (igist-get-current-list-format-sym)
                                 new-value)
      (let* ((formats (copy-tree igist-provider-table-formats))
             (cell (assq forge formats)))
        (unless cell
          (setq cell (list forge))
          (push cell formats))
        (setcdr cell (plist-put (cdr cell) kind new-value))
        (customize-save-variable 'igist-provider-table-formats formats)))
    new-value))

(defun igist-reset-columns-settings ()
  "Reset the column settings of the current igist buffer."
  (interactive)
  (let ((forge (igist--current-forge)))
    (if (eq forge 'github)
        (let ((sym (igist-get-current-list-format-sym)))
          (set-default sym
                       (or (eval (car (get sym 'saved-value)))
                           (eval (car (get sym 'standard-value))))))
      (igist--apply-tabulated-buffer-format
       (igist--provider-table-format (igist--table-format-kind) forge)))))

(defun igist-list-add-column (column-name)
  "Add a new column to the igist table list format.

Argument COLUMN-NAME is a string that represents the name of the column to be
added."
  (interactive
   (list
    (let ((col-names
           (seq-difference
            (igist-pluck-columns-names-from-list-format
             (igist--provider-column-catalog))
            (igist-pluck-columns-names-from-list-format
             igist-table-list-format))))
      (completing-read
       "Add column: " col-names
       nil t))))
  (let* ((forge (igist--current-forge))
         (catalog (igist--provider-column-catalog forge))
         (spec
          (let ((igist-table-list-format catalog))
            (purecopy (igist-find-column-spec column-name)))))
    (unless spec
      (user-error "%s does not provide a %s column"
                  (igist--provider-get :label forge)
                  column-name))
    (let* ((closes-col (igist-find-column-spec (igist-closest-column)))
           (pos (or (seq-position igist-table-list-format closes-col))))
      (setq igist-table-list-format
            (if pos
                (igist-insert-at igist-table-list-format spec pos)
              (igist-insert-at igist-table-list-format spec
                               (max 0
                                    (1-
                                     (length
                                      igist-table-list-format))))))
      (igist--tabulated-list-revert))))

(defun igist-list-remove-column (column-name)
  "Hide a specified COLUMN-NAME in the current list or explore buffer."
  (interactive
   (list
    (let* ((col-at-point (igist-closest-column))
           (cols (igist-pluck-columns-names-from-list-format
                  igist-table-list-format)))
      (completing-read
       "Remove column: " cols
       nil t
       (and (member
             col-at-point cols)
            col-at-point)))))
  (setq igist-table-list-format
        (igist-remove-column-from-list-format
         column-name
         igist-table-list-format))
  (igist--tabulated-list-revert))

(defun igist-remove-column-from-list-format (column-name cols)
  "Remove a specified column from a list format COLS.

Argument COLUMN-NAME is the name of the column that the user wants to remove
from the list format.
Argument COLS is a list of columns from which the specified column will be
removed."
  (let ((col)
        (found)
        (processed))
    (while (and cols (not found))
      (setq col (pop cols))
      (if (equal (cadr col) column-name)
          (progn (setq found col)
                 (let ((width (caddr col))
                       (prev-col (car processed)))
                   (when prev-col
                     (setf (caddr prev-col)
                           (max 1 (+ width (caddr prev-col)))))))
        (when-let* ((pl (nthcdr 5 col))
                    (children (plist-get
                               pl
                               :children))
                    (item (seq-find
                           (lambda (s)
                             (string= column-name (cadr s)))
                           children)))
          (setq found t)
          (setq pl (plist-put pl :children (remove item children))))
        (push col processed)))
    (setq processed (nreverse processed))
    (setq cols (if (and cols processed)
                   (nconc processed cols)
                 (or processed cols)))
    cols))

(defun igist-pluck-columns-names-from-list-format (list-format)
  "Extract column names from a given list format.

Argument LIST-FORMAT is a list of lists, where each sub-list represents a column
and contains information such as key, name, old-width, sortable, format-val, and
extra-props."
  (let ((cols))
    (pcase-dolist (`(,_key ,name ,_old-width ,_sortable ,_format-val .
                           ,extra-props)
                   list-format)
      (setq cols (append cols
                         (if (plist-get extra-props :children)
                             (append (list name)
                                     (mapcar #'cadr
                                             (plist-get extra-props :children)))
                           (list name)))))
    cols))

(defun igist-swap-current-column-backward ()
  "Swap the current column at point backward with another column."
  (interactive)
  (igist-swap-current-column -1))

(defun igist--adjust-next-pos (pos next-pos cols)
  "Adjust the next position based on the length of the columns COLS.

Argument POS is the current position in the list of columns.
Argument NEXT-POS is the position to which we want to move in the list of
columns.
Argument COLS is the list of columns in which we are moving."
  (if (and pos next-pos
           (or (< next-pos 0)
               (> next-pos (1- (length cols)))))
      (if (< next-pos 0)
          (1- (length cols))
        0)
    next-pos))

(defun igist-swap-current-column (&optional n)
  "Swap the current column with another column in a tabulated list buffer.

Argument N is the number of columns to move forward or backward from the current
column position."
  (interactive "P")
  (unless n
    (setq n 1))
  (let* ((col-name (igist-closest-column))
         (cols (mapcar #'cadr igist-table-list-format))
         (pos (seq-position cols col-name))
         (next-pos
          (when pos
            (igist--adjust-next-pos pos (+ n pos)
                                    cols)))
         (next-value
          (if (and col-name (not pos))
              (mapcar
               (lambda (p)
                 (let* ((pl (nthcdr 5 p))
                        (children (plist-get pl :children)))
                   (if (not children)
                       p
                     (let* ((cols (mapcar #'cadr children))
                            (pos (seq-position cols col-name))
                            (next-pos
                             (when pos
                               (igist--adjust-next-pos pos
                                                       (+ n pos)
                                                       cols))))
                       (if (not next-pos)
                           p
                         (setq pl (plist-put pl :children
                                             (igist-swap pos next-pos
                                                         children)))
                         p)))))
               igist-table-list-format)
            (and pos next-pos
                 (igist-swap pos next-pos igist-table-list-format)))))
    (when next-value
      (setq igist-table-list-format
            next-value)
      (igist--tabulated-list-revert)
      (igist-goto-column col-name)
      (setq igist-table-current-column col-name)
      (igist-transient-setup-current-command))))

(defun igist-transient-render-cols (list-format)
  "Render columns for a transient description LIST-FORMAT.

Argument LIST-FORMAT is a list that defines the format of the table."
  (let* ((cols nil)
         (children))
    (pcase-dolist (`(,_field-name ,col-name ,_width ,_sortable ,_format-spec .
                                  ,props)
                   list-format)
      (setq cols (push
                  (propertize (substring-no-properties col-name)
                              'face (if
                                        (and
                                         igist-table-current-column
                                         (string=
                                          col-name
                                          igist-table-current-column))
                                        'transient-value
                                      'transient-inactive-value))
                  cols))
      (when (plist-get props :children)
        (setq children (plist-get props :children))))
    (if children
        (let* ((child-cols (igist-transient-render-cols children))
               (parcols (string-join (nreverse cols)
                                     (propertize "|"
                                                 'face
                                                 'transient-inactive-value))))
          (concat parcols "\n" child-cols))
      (string-join (nreverse cols)
                   (propertize "|"
                               'face
                               'transient-inactive-value)))))

(defun igist-transient-column-descriptions ()
  "Generate and format the column descriptions for the transient menu."
  (let ((label "Column: "))
    (concat
     "Column: "
     (propertize "[" 'face
                 'transient-inactive-value)
     (replace-regexp-in-string
      "\n"
      (concat "\n" (make-string (+ 3 (length label)) ?\ ))
      (igist-transient-render-cols igist-table-list-format))
     (propertize "]" 'face
                 'transient-inactive-value))))

(defun igist-add-transient-face (value &optional default)
  "Format VALUE as string with face property.

Optional argument DEFAULT is used if the VALUE argument is not
provided."
  (propertize (format "%s" (or value default ""))
              'face (if value 'transient-value 'transient-unreachable)))

(defun igist-current-column-width-description ()
  "Format and highlight the current column width."
  (let ((value (caddr
                (igist-table-current-column-spec))))
    (concat "width: " (igist-add-transient-face value))))

(defun igist-current-column-name-description ()
  "Format and highlight the current column name."
  (igist-add-transient-face
   igist-table-current-column "(No Column)"))

(defun igist-concat-descriptions (&rest args)
  "Concatenate all string or list arguments ARGS, ignoring nil values.

The arguments ARGS are expected to be strings or cons cells,
which are then processed and concatenated into a single string."
  (mapconcat
   (lambda (it)
     (cond ((stringp it) it)
           ((listp it)
            (mapconcat #'igist-concat-descriptions it ""))
           (t (format "%s" it))))
   (remove nil args)
   ""))

;;;###autoload (autoload 'igist-table-menu "igist" nil t)
(transient-define-prefix igist-table-menu ()
  "Invoke a transient prefix command to modify table columns in Igist list mode."
  ["Edit column"
   ("c" igist--transient-switch-column :description
    igist-transient-column-descriptions)]
  [:setup-children
   (lambda (&rest _argsn)
     (mapcar
      (apply-partially #'transient-parse-suffix
                       (oref transient--prefix command))
      (pcase-let ((`(,_field-name ,_col-name ,_width ,sortable ,format-spec .
                     ,props)
                   (igist-table-current-column-spec)))
        (list
         (list "n" #'igist-table-update-current-column-name
               :description
               (lambda ()
                 (igist-concat-descriptions
                  "Rename "
                  (igist-current-column-name-description))))
         (list "w" #'igist-table-update-current-column-width
               :description #'igist-current-column-width-description)
         (list "<right>" #'igist-tabulated-list-widen-current-column
               :description (lambda ()
                              (igist-concat-descriptions
                               "Increase "
                               (igist-current-column-width-description)))
               :transient t)
         (list "<left>" #'igist-tabulated-list-narrow-current-column
               :description (lambda ()
                              (igist-concat-descriptions
                               "Decrease "
                               (igist-current-column-width-description)))
               :transient t)
         ""
         (list "s" #'igist-table-update-current-column-sortable
               :description
               (lambda ()
                 (igist-concat-descriptions "Toggle sortable "
                                            (igist-add-transient-face sortable
                                                                      "nil"))))
         (list "f" 'ignore :description
               (lambda ()
                 (format "Format: %s " format-spec)))
         (list "a" #'igist-table-update-current-column-align
               :description
               (lambda ()
                 (igist-concat-descriptions
                  "Align: "
                  (propertize "[" 'face 'transient-inactive-value)
                  (mapconcat
                   (lambda (key)
                     (propertize (format "%s" key) 'face
                                 (if (plist-get props key)
                                     'transient-value
                                   'transient-inactive-value)))
                   '(:center-align :right-align)
                   (propertize "|" 'face 'transient-inactive-value))
                  (propertize "]" 'face 'transient-inactive-value))))
         (list "p" #'igist-table-update-current-column-pad-right
               :description
               (lambda ()
                 (format "Right padding %s"
                         (igist-add-transient-face
                          (plist-get props :pad-right)
                          1))))))))
   :class transient-column]
  [("M-<left>" "Move column backward" igist-swap-current-column-backward
    :transient nil)
   ("M-<right>" "Move column forward" igist-swap-current-column
    :transient nil)
   ("r" "Remove column" igist-list-remove-column)
   ("+" "Add column" igist-list-add-column)]
  ["Settings"
   ("R" "Reset" igist-reset-columns-settings)
   ("S" "Save"
    igist-save-column-settings
    :transient t)]
  (interactive)
  (igist-table-init-current-column)
  (transient-setup #'igist-table-menu))

;;;###autoload
(define-minor-mode igist-comments-edit-mode
  "Minor mode for editing and creating gists comments.

This minor mode is turned on after commands `igist-add-comment'
and `igist-edit-comment'.

\\<igist-comments-edit-mode-map>
\\{igist-comments-edit-mode-map}."
  :lighter " Igist"
  :keymap igist-comments-edit-mode-map
  :global nil
  (when igist-comments-edit-mode
    (pcase igist-mode-for-comments
      ('org-mode
       (when (not (executable-find "pandoc"))
         (error "You must install pandoc to use org-mode for gists")
         (org-mode)))
      ((pred functionp)
       (funcall igist-mode-for-comments)))
    (use-local-map
     (let ((map (copy-keymap
                 igist-comments-edit-mode-map)))
       (set-keymap-parent map (current-local-map))
       map))))

;;;###autoload
(define-minor-mode igist-edit-mode
  "Minor mode for language major mode buffers generated by `igist'.

This minor mode is turned on after command `igist-edit-gist'.

\\<igist-edit-mode-map>
\\{igist-edit-mode-map}

See also `igist-before-save-hook'."
  :lighter " Igst-ed"
  :keymap igist-edit-mode-map
  :global nil
  (when igist-edit-mode
    (set-buffer-modified-p nil)))

(put 'igist-edit-mode 'permanent-local t)

;;;###autoload (autoload 'igist-dispatch "igist" nil t)
(transient-define-prefix igist-dispatch ()
  "Invoke a transient menu to manage forge snippets through various actions.

The commands available in the menu vary based on the current major mode and
editing mode."
  :transient-non-suffix #'transient--do-stay
  [[:if-derived
    igist-list-mode
    "Gist at point"
    ("RET" "Edit" igist-list-edit-gist-at-point-async :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'read)
            (igist-tabulated-list-get-id))))
    ("v" "View" igist-list-view-current :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'read)
            (igist-tabulated-list-get-id))))
    ("f" "Fork" igist-fork-gist :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'fork)
            (igist-forkable))))
    ("w" "Copy Url" igist-copy-gist-url :inapt-if-not
     igist-tabulated-list-get-id)
    ("W" "Copy Raw Url" igist-copy-gist-raw-url :inapt-if-not
     igist-tabulated-list-get-id)
    ("r" "Browse" igist-browse-gist :inapt-if-not igist-tabulated-list-get-id)
    ("S" "Star" igist-star-gist :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'star)
            (igist-tabulated-list-get-id))))
    ("U" "Unstar" igist-unstar-gist :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'star)
            (igist-tabulated-list-get-id))))
    ("D" "Delete" igist-delete-current-gist :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'delete)
            (igist-editable-p))))
    ("d" "Description" igist-list-edit-description :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'edit)
            (igist-tabulated-list-get-id))))
    ("L" "Clone" igist-clone-gist :inapt-if-not
     (lambda ()
       (igist--current-provider-capable-p 'clone)))
    ("{" igist-tabulated-list-widen-current-column
     :description (lambda ()
                    (format "Increase %s width (%s)"
                            (or igist-table-current-column
                                (igist-tabulated-column-at-point) "")
                            (cadr
                             (igist-table-current-column-spec))))
     :transient nil)
    ("}" igist-tabulated-list-narrow-current-column
     :description (lambda ()
                    (format "Decrease %s width (%s)"
                            (or igist-table-current-column
                                (igist-tabulated-column-at-point)
                                "")
                            (cadr
                             (igist-table-current-column-spec))))
     :transient nil)
    ("<tab>" "Toggle visibility of row children"
     igist-toggle-row-children-at-point
     :inapt-if-not igist-tabulated-list-get-id
     :transient t)
    ("<backtab>" "Toggle visibility of subrows"
     igist-toggle-all-children
     :transient t)]
   [:if
    igist-edit-mode-p
    "Actions"
    ("RET" "Save" igist-save-current-gist :inapt-if-not
     igist--current-item-writable-p)
    ("f" "Fork" igist-fork-gist :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'fork)
            (igist-forkable))))
    ("w" "Copy URL" igist-copy-gist-url
     :inapt-if-not igist-get-current-gist-url)
    ("W" "Copy Raw Url" igist-copy-gist-raw-url :inapt-if-not
     (lambda ()
       (igist-alist-get-symb 'raw_url igist-current-gist)))
    ("r" "Browse" igist-browse-gist :inapt-if-not igist-get-current-gist-url)
    ("S" "Star" igist-star-gist :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'star)
            (igist-get-current-gist-id))))
    ("U" "Unstar" igist-unstar-gist :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'star)
            (igist-get-current-gist-id))))
    ("D" "Delete" igist-delete-current-gist :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'delete)
            (igist-editable-p))))
    ("L" "Clone" igist-clone-gist :inapt-if-not
     (lambda ()
       (igist--current-provider-capable-p 'clone)))
    ("P" igist-transient-toggle-public)
    ("R" igist-set-current-filename-variable)
    ("d" igist-set-current-description-variable)]
   ["List"
    ("l" igist-list-gists
     :description igist--my-items-description
     :inapt-if-not
     (lambda ()
       (and (igist--selected-provider-capable-p 'list)
            (igist--selected-provider-user-name))))
    ("m" "Starred" igist-list-starred
     :inapt-if-not
     (lambda ()
       (and (igist--selected-provider-capable-p 'star)
            (igist--selected-provider-user-name))))
    ("E" "Explore" igist-explore-public-gists
     :inapt-if-not
     (lambda ()
       (igist--selected-provider-capable-p 'public-list))
     :inapt-if-mode igist-explore-mode)
    ("o" "Other user" igist-list-other-user-gists
     :inapt-if-not
     (lambda ()
       (igist--selected-provider-capable-p 'other-users)))
    ("g" "Refresh" igist-list-refresh :inapt-if-not-derived igist-list-mode)
    ("K" "Cancel load" igist-list-cancel-load :inapt-if-not-derived
     igist-list-mode)
    ("x l" "Kill all list buffers" igist-kill-all-gists-buffers)
    ("x e" "Kill all edit buffers" igist-kill-all-edit-buffers)
    ("L" "Clone gist" igist-clone-gist
     :if (lambda ()
           (not (or (igist-edit-mode-p)
                    (derived-mode-p
                     'igist-list-mode))))
     :inapt-if-not
     (lambda ()
       (and (igist--selected-provider-capable-p 'clone)
            (igist--selected-provider-user-name))))]
   [:if-not-derived igist-list-mode
    "Create"
    ("n" igist-create-new-gist
     :description igist--new-item-description
     :inapt-if-not
     (lambda ()
       (and (igist--selected-provider-capable-p 'create)
            (igist--selected-provider-user-name))))
    ("b" "New from buffer" igist-new-gist-from-buffer
     :inapt-if-not
     (lambda ()
       (and (igist--selected-provider-capable-p 'create)
            (igist--selected-provider-user-name))))
    ("p" igist-post-files
     :description
     (lambda ()
       (if-let* ((marked-files
                  (and (fboundp
                        'dired-get-marked-files)
                       (dired-get-marked-files))))
           (format "Post %d marked files" (length marked-files))
         "Post files"))
     :inapt-if-not
     (lambda ()
       (and (igist--selected-provider-capable-p 'create)
            (igist--selected-provider-user-name))))]]
  [:if-non-nil
   igist-current-gist
   ["Files"
    ("-" "Delete" igist-delete-current-filename :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'edit)
            (igist-get-current-gist-url))))
    ("+" "Add" igist-add-file-to-gist :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'edit)
            (igist-get-current-gist-url))))]
   ["Comments"
    ("a" "Add" igist-add-comment :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'comments)
            (igist-get-current-gist-url))))
    ("c" "Show" igist-load-comments  :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'comments)
            (igist-get-current-gist-url))))
    ("e" "Edit" igist-add-or-edit-comment :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'comments)
            (igist-get-comment-id-at-point))))]]
  [:if-derived
   igist-list-mode
   ["Create"
    ("n" igist-create-new-gist
     :description igist--new-item-description
     :inapt-if-not
     (lambda ()
       (and (igist--selected-provider-capable-p 'create)
            (igist--selected-provider-user-name))))
    ("b" "New from buffer" igist-new-gist-from-buffer :inapt-if-not
     (lambda ()
       (and (igist--selected-provider-capable-p 'create)
            (igist--selected-provider-user-name))))]
   ["Files"
    ("+" "Add" igist-list-add-file :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'edit)
            (igist-editable-p))))
    ("-" "Delete" igist-delete-current-filename :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'edit)
            (igist-editable-p))))]
   ["Comments"
    ("a" "Add" igist-add-comment :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'comments)
            (igist-tabulated-list-get-id))))
    ("c" "Show" igist-load-comments :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'comments)
            (igist-tabulated-list-get-id))))]
   ["Settings"
    ("C" "Configure table view" igist-table-menu)
    ("/" igist-filters-menu
     :description (lambda ()
                    (concat "Filters "
                            (propertize (format "(%d)" (length igist-filters))
                                        'face (if igist-filters
                                                  'transient-value
                                                'transient-inactive-value))
                            " ")))
    ("s" "Show languages statistics" igist-print-languages-chart)]]
  [:if igist-comments-list-mode-p
   ["Comments"
    ("a" "Add" igist-add-comment :inapt-if-not
     (lambda ()
       (igist--current-provider-capable-p 'comments)))
    ("g" "Reload" igist-load-comments :inapt-if-not
     (lambda ()
       (igist--current-provider-capable-p 'comments)))
    ("e" "Edit" igist-add-or-edit-comment :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'comments)
            (igist-get-comment-id-at-point))))
    ("D" "Delete" igist-delete-comment-at-point :inapt-if-not
     (lambda ()
       (and (igist--current-provider-capable-p 'comments)
            (igist-get-comment-id-at-point))))]]
  ["Provider"
   ("F" igist-select-forge
    :description igist--forge-description
    :transient t)]
  ["User"
   ("u" igist-set-current-user
    :description (lambda ()
                   (concat (igist--provider-get :label igist-forge)
                           " Login Name "
                           (propertize
                            (substring-no-properties
                             (or
                              (igist--selected-provider-user-name)
                              ""))
                            'face 'transient-value)))
    :transient nil)
   ("q" "Quit" transient-quit-all)]
  (interactive)
  (when (derived-mode-p 'igist-list-mode)
    (igist-table-init-current-column))
  (transient-setup #'igist-dispatch))

(dolist (cmd '(igist-filters-menu
               igist-tabulated-list-revert
               igist-tabulated-list-sort
               igist-tabulated-list-narrow-current-column
               igist-tabulated-list-widen-current-column
               igist-tabulated-backward-column
               igist-tabulated-forward-column
               igist-list-cancel-load
               igist-list-refresh
               igist-list-view-current
               igist-list-edit-gist-at-point-async
               igist-list-forward-row-and-preview
               igist-list-backward-row-and-preview
               igist-list-edit-gist-at-point
               igist-list-add-column
               igist-swap-current-column-backward
               igist-swap-current-column
               igist-table-menu
               igist-table-update-current-column-align
               igist-table-update-current-column-pad-right
               igist-table-update-current-column-sortable
               igist-table-update-current-column-width
               igist-table-update-current-column-name
               igist-goto-column
               igist-search-by-files-and-description-regex
               igist-search-by-descriptions
               igist-search-files
               igist-reset-all-filters
               igist-reset-columns-settings
               igist-toggle-language-filter
               igist--transient-switch-column
               igist-save-column-settings
               igist-list-remove-column
               igist-toggle-row-children-at-point))
  (function-put cmd 'command-modes
                '(igist-list-mode
                  igist-explore-mode)))

(provide 'igist)
;;; igist.el ends here
