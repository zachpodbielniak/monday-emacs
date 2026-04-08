;;; monday.el --- monday.com client for Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Zach Podbielniak

;; Author: Zach Podbielniak
;; Version: 0.2.0
;; Package-Requires: ((emacs "28.1") (request "0.3.0") (transient "0.4.0"))
;; Keywords: tools, project
;; URL: https://git.podbielniak.com/zachpodbielniak/emacs-monday

;;; Commentary:

;; An Emacs client for monday.com using their GraphQL API.
;;
;; Setup:
;;   Add your monday.com API token to ~/.authinfo:
;;     machine api.monday.com password YOUR_TOKEN_HERE
;;
;;   Or set `monday-api-token' directly.
;;
;; Usage:
;;   M-x monday - Open workspace list
;;
;; Navigation:
;;   Workspaces -> Boards -> Items -> Item Detail
;;   RET or L (shift-l) to go deeper
;;   J (shift-j) to go back

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'auth-source)
(require 'request)
(require 'transient)

;;; ==========================================================================
;;; Customization
;;; ==========================================================================

(defgroup monday nil
  "monday.com client for Emacs."
  :group 'convenience
  :prefix "monday-")

(defcustom monday-api-url "https://api.monday.com/v2"
  "monday.com API endpoint URL."
  :type 'string
  :group 'monday)

(defcustom monday-api-version "2026-01"
  "monday.com API version to use."
  :type 'string
  :group 'monday)

(defcustom monday-auth-host "api.monday.com"
  "Host key used for auth-source lookup."
  :type 'string
  :group 'monday)

(defcustom monday-api-token ""
  "monday.com API token.
If empty, the token is retrieved from auth-source."
  :type 'string
  :group 'monday)

(defcustom monday-items-per-page 50
  "Number of items to fetch per page.  Maximum 500."
  :type 'integer
  :group 'monday)

(defcustom monday-board-visible-columns 8
  "Maximum number of board columns to display in the items view."
  :type 'integer
  :group 'monday)

(defcustom monday-debug nil
  "When non-nil, log API requests and responses to *Monday Debug*."
  :type 'boolean
  :group 'monday)

;;; ==========================================================================
;;; Faces
;;; ==========================================================================

(defface monday-board-name
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for board names."
  :group 'monday)

(defface monday-workspace-name
  '((t :inherit font-lock-type-face :weight bold))
  "Face for workspace names."
  :group 'monday)

(defface monday-group-header
  '((t :inherit font-lock-type-face :weight bold))
  "Face for group headers."
  :group 'monday)

(defface monday-status-done
  '((t :inherit success :weight bold))
  "Face for done status."
  :group 'monday)

(defface monday-status-working
  '((t :inherit warning :weight bold))
  "Face for working-on-it status."
  :group 'monday)

(defface monday-status-stuck
  '((t :inherit error :weight bold))
  "Face for stuck status."
  :group 'monday)

(defface monday-item-name
  '((t :inherit font-lock-function-name-face))
  "Face for item names."
  :group 'monday)

(defface monday-column-header
  '((t :inherit font-lock-comment-face :weight bold))
  "Face for column headers in item detail view."
  :group 'monday)

(defface monday-update-author
  '((t :inherit font-lock-constant-face :weight bold))
  "Face for update/comment authors."
  :group 'monday)

(defface monday-update-date
  '((t :inherit font-lock-comment-face))
  "Face for update/comment dates."
  :group 'monday)

;;; ==========================================================================
;;; Internal Variables
;;; ==========================================================================

(defvar monday--token-cache nil
  "Cached API token.")

(defvar monday--workspaces-cache nil
  "Cached workspace list data.")

(defvar monday--boards-cache nil
  "Cached board list data for current workspace.")

(defvar-local monday--current-workspace-id nil
  "Workspace ID for the current buffer.
The string \"main\" represents the Main Workspace (null id in API).")

(defvar-local monday--current-workspace-name nil
  "Workspace name for the current buffer.")

(defvar-local monday--current-board-id nil
  "Board ID for the current buffer.")

(defvar-local monday--current-board-name nil
  "Board name for the current buffer.")

(defvar-local monday--current-groups nil
  "Groups for the current board.")

(defvar-local monday--current-item-id nil
  "Item ID for the current buffer.")

(defvar-local monday--current-item-name nil
  "Item name for the current buffer.")

(defvar-local monday--items-cursor nil
  "Cursor for next page of items.")

(defvar-local monday--items-columns nil
  "Column definitions for the current board.")

(defvar-local monday--items-data nil
  "Raw items data for the current board view.")

(defvar-local monday--item-data nil
  "Raw item data for the current item view.")

;;; ==========================================================================
;;; Authentication
;;; ==========================================================================

(defun monday--token ()
  "Retrieve monday.com API token from auth-source or `monday-api-token'."
  (or monday--token-cache
      (setq monday--token-cache
            (if (not (string-empty-p monday-api-token))
                monday-api-token
              (let ((auth-info (car (auth-source-search
                                     :host monday-auth-host
                                     :require '(:secret)))))
                (if auth-info
                    (let ((secret (plist-get auth-info :secret)))
                      (if (functionp secret) (funcall secret) secret))
                  (user-error "No monday.com API token found.  Set `monday-api-token' or add to auth-source")))))))

(defun monday-clear-token-cache ()
  "Clear the cached API token."
  (interactive)
  (setq monday--token-cache nil)
  (message "monday.com token cache cleared"))

;;; ==========================================================================
;;; Debug Logging
;;; ==========================================================================

(defun monday--debug (format-string &rest args)
  "Log to *Monday Debug* when `monday-debug' is non-nil.
FORMAT-STRING and ARGS are passed to `format'."
  (when monday-debug
    (with-current-buffer (get-buffer-create "*Monday Debug*")
      (goto-char (point-max))
      (insert (format-time-string "[%Y-%m-%d %H:%M:%S] ")
              (apply #'format format-string args)
              "\n"))))

;;; ==========================================================================
;;; Core API Layer
;;; ==========================================================================

(defconst monday--query-workspaces
  "query ($limit: Int!, $page: Int!) {
  workspaces(limit: $limit, page: $page, state: active) {
    id
    name
    kind
    description
    is_default_workspace
  }
}"
  "GraphQL query to list workspaces.")

(defconst monday--query-workspace-boards
  "query ($wsIds: [ID!], $limit: Int!, $page: Int!) {
  boards(workspace_ids: $wsIds, limit: $limit, page: $page, state: active) {
    id
    name
    state
    board_kind
  }
}"
  "GraphQL query to list boards in a workspace.")

(defconst monday--query-all-boards
  "query ($limit: Int!, $page: Int!) {
  boards(limit: $limit, page: $page, state: active) {
    id
    name
    state
    board_kind
    workspace_id
  }
}"
  "GraphQL query to list all boards (for main workspace filtering).")

(defconst monday--query-board-items
  "query ($boardId: [ID!]!, $limit: Int!) {
  boards(ids: $boardId) {
    name
    columns { id title type settings_str }
    groups { id title }
    items_page(limit: $limit) {
      cursor
      items {
        id
        name
        group { id title }
        column_values { id value text type }
      }
    }
  }
}"
  "GraphQL query to fetch board items with columns.")

(defconst monday--query-next-items-page
  "query ($limit: Int!, $cursor: String!) {
  next_items_page(limit: $limit, cursor: $cursor) {
    cursor
    items {
      id
      name
      group { id title }
      column_values { id value text type }
    }
  }
}"
  "GraphQL query to fetch next page of items.")

(defconst monday--query-item-detail
  "query ($itemId: [ID!]!) {
  items(ids: $itemId) {
    id
    name
    board { id name }
    group { id title }
    column_values { id value text type }
    updates(limit: 25) {
      id
      body
      text_body
      created_at
      creator { id name }
      replies {
        id
        body
        text_body
        created_at
        creator { id name }
      }
    }
  }
}"
  "GraphQL query to fetch item detail with updates.")

(defconst monday--mutation-create-item
  "mutation ($boardId: ID!, $groupId: String!, $itemName: String!, $columnValues: JSON) {
  create_item(board_id: $boardId, group_id: $groupId, item_name: $itemName, column_values: $columnValues) {
    id
    name
  }
}"
  "GraphQL mutation to create an item.")

(defconst monday--mutation-change-column
  "mutation ($boardId: ID!, $itemId: ID!, $columnId: String!, $value: JSON!) {
  change_column_value(board_id: $boardId, item_id: $itemId, column_id: $columnId, value: $value) {
    id
  }
}"
  "GraphQL mutation to change a column value.")

(defconst monday--mutation-change-multiple-columns
  "mutation ($boardId: ID!, $itemId: ID!, $columnValues: JSON!) {
  change_multiple_column_values(board_id: $boardId, item_id: $itemId, column_values: $columnValues) {
    id
  }
}"
  "GraphQL mutation to change multiple column values.")

(defconst monday--mutation-create-update
  "mutation ($itemId: ID!, $body: String!) {
  create_update(item_id: $itemId, body: $body) {
    id
  }
}"
  "GraphQL mutation to add an update/comment.")

(defconst monday--mutation-delete-item
  "mutation ($itemId: ID!) {
  delete_item(item_id: $itemId) {
    id
  }
}"
  "GraphQL mutation to delete an item.")

(cl-defun monday-api (query &key variables callback errback)
  "Execute GraphQL QUERY against monday.com API.
VARIABLES is an alist of GraphQL variables.
CALLBACK is called with parsed response data on success.
ERRBACK is called with (error-msg status-code) on failure."
  (let ((token (monday--token))
        (payload (json-encode
                  (if variables
                      `(("query" . ,query) ("variables" . ,variables))
                    `(("query" . ,query))))))
    (monday--debug "Request: %s\nVariables: %S" query variables)
    (request monday-api-url
      :type "POST"
      :headers `(("Authorization" . ,token)
                 ("Content-Type" . "application/json")
                 ("API-Version" . ,monday-api-version))
      :data payload
      :parser 'json-read
      :success (cl-function
                (lambda (&key data &allow-other-keys)
                  (monday--debug "Response: %S" data)
                  (let ((errors (alist-get 'errors data)))
                    (if errors
                        (let ((msg (mapconcat
                                    (lambda (e) (alist-get 'message e))
                                    errors "; ")))
                          (if errback
                              (funcall errback msg nil)
                            (message "monday.com API error: %s" msg)))
                      (when callback
                        (funcall callback (alist-get 'data data)))))))
      :error (cl-function
              (lambda (&key error-thrown response &allow-other-keys)
                (let ((status (request-response-status-code response))
                      (msg (format "%S" error-thrown)))
                  (monday--debug "Error: %s (status %s)" msg status)
                  (if errback
                      (funcall errback msg status)
                    (message "monday.com request failed: %s" msg))))))))

(defun monday-api-sync (query &optional variables)
  "Execute GraphQL QUERY synchronously.  Return parsed data or signal error.
VARIABLES is an alist of GraphQL variables."
  (let* ((token (monday--token))
         (payload (json-encode
                   (if variables
                       `(("query" . ,query) ("variables" . ,variables))
                     `(("query" . ,query)))))
         (response (request monday-api-url
                     :type "POST"
                     :headers `(("Authorization" . ,token)
                                ("Content-Type" . "application/json")
                                ("API-Version" . ,monday-api-version))
                     :data payload
                     :parser 'json-read
                     :sync t)))
    (let* ((data (request-response-data response))
           (errors (alist-get 'errors data)))
      (when errors
        (user-error "monday.com API error: %s"
                    (mapconcat (lambda (e) (alist-get 'message e))
                               errors "; ")))
      (alist-get 'data data))))

;;; ==========================================================================
;;; Pagination Helper
;;; ==========================================================================

(defun monday--fetch-all-pages (query make-variables parse-results callback)
  "Fetch all pages of a paginated query, then call CALLBACK with results.
QUERY is the GraphQL query string.
MAKE-VARIABLES is a function (page) -> alist of variables.
PARSE-RESULTS is a function (data) -> list of results from one page.
CALLBACK is called with the accumulated list of all results."
  (let ((all-results nil))
    (cl-labels
        ((fetch-page (page)
           (monday-api query
             :variables (funcall make-variables page)
             :callback (lambda (data)
                         (let ((results (funcall parse-results data)))
                           (setq all-results (append all-results
                                                     (append results nil)))
                           (if (>= (length results) 200)
                               (fetch-page (1+ page))
                             (funcall callback all-results))))
             :errback (lambda (msg _status)
                        (message "Error fetching page %d: %s" page msg)
                        (funcall callback all-results)))))
      (fetch-page 1))))

;;; ==========================================================================
;;; Data Parsing Helpers
;;; ==========================================================================

(defun monday--parse-column-value (column-value)
  "Parse COLUMN-VALUE alist and return a display string."
  (let ((text (alist-get 'text column-value))
        (value (alist-get 'value column-value))
        (type (alist-get 'type column-value)))
    (cond
     ;; If text field is provided and non-null, use it
     ((and text (not (equal text :null)) (not (string-empty-p text)))
      text)
     ;; Empty or null value
     ((or (null value) (equal value :null) (string-empty-p value))
      "")
     ;; Try to parse JSON value for specific types
     (t
      (condition-case nil
          (let ((parsed (json-read-from-string value)))
            (cond
             ;; Status column: {"index":N,"label":"Done"}
             ((and (equal type "status")
                   (alist-get 'label parsed))
              (alist-get 'label parsed))
             ;; Date column: {"date":"2026-04-07"}
             ((and (equal type "date")
                   (alist-get 'date parsed))
              (alist-get 'date parsed))
             ;; Person column: {"personsAndTeams":[{"id":123,"kind":"person"}]}
             ((alist-get 'personsAndTeams parsed)
              (mapconcat (lambda (p)
                           (format "%s" (alist-get 'id p)))
                         (alist-get 'personsAndTeams parsed)
                         ", "))
             ;; Link column: {"url":"...","text":"..."}
             ((alist-get 'url parsed)
              (or (alist-get 'text parsed)
                  (alist-get 'url parsed)))
             ;; Fallback: return text representation
             (t (format "%s" parsed))))
        (error (or text "")))))))

(defun monday--status-face (label)
  "Return a face for status LABEL."
  (let ((lower (downcase (or label ""))))
    (cond
     ((string-match-p "done\\|complete" lower) 'monday-status-done)
     ((string-match-p "working\\|progress\\|active" lower) 'monday-status-working)
     ((string-match-p "stuck\\|block\\|critical" lower) 'monday-status-stuck)
     (t 'default))))

(defun monday--propertize-status (text type)
  "Propertize TEXT if TYPE is a status column."
  (if (equal type "status")
      (propertize text 'face (monday--status-face text))
    text))

;;; ==========================================================================
;;; Evil Integration
;;; ==========================================================================

(defun monday--setup-evil-keys (&rest bindings)
  "Set up Evil normal-state keybindings from BINDINGS pairs in current buffer.
BINDINGS is a sequence of KEY FUNCTION pairs.  Safely handles the
case where Evil hasn't fully initialized yet."
  (when (bound-and-true-p evil-mode)
    (ignore-errors (evil-normal-state))
    (while bindings
      (let ((key (pop bindings))
            (fn (pop bindings)))
        (evil-local-set-key 'normal key fn)))))

;;; ==========================================================================
;;; Workspace List Mode
;;; ==========================================================================

(define-derived-mode monday-workspaces-mode tabulated-list-mode "Monday:Workspaces"
  "Major mode for listing monday.com workspaces."
  (setq tabulated-list-format
        [("Name" 40 t)
         ("Kind" 12 t)
         ("Description" 60 t)])
  (setq tabulated-list-padding 2)
  (add-hook 'tabulated-list-revert-hook #'monday--workspaces-refresh nil t)
  (tabulated-list-init-header)
  (monday--setup-evil-keys
   (kbd "RET") #'monday-workspace-open-at-point
   (kbd "L")   #'monday-workspace-open-at-point
   (kbd "J")   #'quit-window
   (kbd "g r") #'revert-buffer
   (kbd "?")   #'monday-workspaces-menu
   (kbd "q")   #'quit-window))

(defun monday--workspaces-refresh ()
  "Fetch and display all workspaces."
  (let ((buf (current-buffer)))
    (monday--fetch-all-pages
     monday--query-workspaces
     (lambda (page) `(("limit" . 200) ("page" . ,page)))
     (lambda (data) (alist-get 'workspaces data))
     (lambda (workspaces)
       (with-current-buffer buf
         (setq monday--workspaces-cache workspaces)
         (setq tabulated-list-entries
               (mapcar #'monday--workspace-format-entry workspaces))
         (tabulated-list-print t)
         (message "Loaded %d workspaces" (length workspaces)))))))

(defun monday--workspace-format-entry (workspace)
  "Format WORKSPACE alist as a tabulated-list entry."
  (let* ((id (alist-get 'id workspace))
         (id-str (if (or (null id) (equal id :null)) "main" (format "%s" id)))
         (name (or (alist-get 'name workspace) "Main Workspace"))
         (kind (or (alist-get 'kind workspace) ""))
         (desc (or (alist-get 'description workspace) "")))
    (list id-str (vector (propertize name 'face 'monday-workspace-name)
                         kind
                         desc))))

(defun monday-workspace-open-at-point ()
  "Open the workspace at point to show its boards."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (unless id
      (user-error "No workspace at point"))
    (let ((ws (cl-find id monday--workspaces-cache
                       :key (lambda (w)
                              (let ((wid (alist-get 'id w)))
                                (if (or (null wid) (equal wid :null))
                                    "main"
                                  (format "%s" wid))))
                       :test #'equal)))
      (monday--boards-open id (or (alist-get 'name ws) "Main Workspace")))))

;;;###autoload
(defun monday ()
  "Open the monday.com client.  Shows workspace list."
  (interactive)
  (let ((buf (get-buffer-create "*Monday Workspaces*")))
    (switch-to-buffer buf)
    (monday-workspaces-mode)
    (revert-buffer)))

;;; ==========================================================================
;;; Board List Mode (scoped to workspace)
;;; ==========================================================================

(define-derived-mode monday-boards-mode tabulated-list-mode "Monday:Boards"
  "Major mode for listing monday.com boards in a workspace."
  (setq tabulated-list-format
        [("Name" 45 t)
         ("State" 10 t)
         ("Kind" 12 t)])
  (setq tabulated-list-padding 2)
  (add-hook 'tabulated-list-revert-hook #'monday--boards-refresh nil t)
  (tabulated-list-init-header)
  (monday--setup-evil-keys
   (kbd "RET") #'monday-board-open-at-point
   (kbd "L")   #'monday-board-open-at-point
   (kbd "J")   #'monday--back-to-workspaces
   (kbd "g r") #'revert-buffer
   (kbd "?")   #'monday-boards-menu
   (kbd "q")   #'quit-window))

(defun monday--boards-open (workspace-id workspace-name)
  "Open the boards list for WORKSPACE-ID.
WORKSPACE-NAME is used for the buffer title."
  (let ((buf (get-buffer-create (format "*Monday: %s*" workspace-name))))
    (switch-to-buffer buf)
    (monday-boards-mode)
    (setq monday--current-workspace-id workspace-id)
    (setq monday--current-workspace-name workspace-name)
    (revert-buffer)))

(defun monday--boards-refresh ()
  "Fetch and display boards for the current workspace."
  (let ((ws-id monday--current-workspace-id)
        (buf (current-buffer)))
    (if (equal ws-id "main")
        ;; Main workspace: fetch all boards and filter to those with null workspace_id
        (monday--fetch-all-pages
         monday--query-all-boards
         (lambda (page) `(("limit" . 200) ("page" . ,page)))
         (lambda (data) (alist-get 'boards data))
         (lambda (boards)
           (let ((main-boards (seq-filter
                               (lambda (b)
                                 (let ((wid (alist-get 'workspace_id b)))
                                   (or (null wid) (equal wid :null))))
                               boards)))
             (with-current-buffer buf
               (monday--boards-display main-boards)))))
      ;; Specific workspace
      (monday--fetch-all-pages
       monday--query-workspace-boards
       (lambda (page) `(("wsIds" . [,(string-to-number ws-id)])
                        ("limit" . 200)
                        ("page" . ,page)))
       (lambda (data) (alist-get 'boards data))
       (lambda (boards)
         (with-current-buffer buf
           (monday--boards-display boards)))))))

(defun monday--boards-display (boards)
  "Display BOARDS in the current buffer."
  (setq monday--boards-cache boards)
  (setq tabulated-list-entries
        (mapcar #'monday--boards-format-entry boards))
  (tabulated-list-print t)
  (message "Loaded %d boards" (length boards)))

(defun monday--boards-format-entry (board)
  "Format BOARD alist as a tabulated-list entry."
  (let ((id (format "%s" (alist-get 'id board)))
        (name (or (alist-get 'name board) ""))
        (state (or (alist-get 'state board) ""))
        (kind (or (alist-get 'board_kind board) "")))
    (list id (vector (propertize name 'face 'monday-board-name)
                     state
                     kind))))

(defun monday-board-open-at-point ()
  "Open the board at point."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (unless id
      (user-error "No board at point"))
    (let ((board (cl-find id monday--boards-cache
                          :key (lambda (b) (format "%s" (alist-get 'id b)))
                          :test #'equal)))
      (monday-board-open id (alist-get 'name board)))))

(defun monday--back-to-workspaces ()
  "Go back to the workspaces list."
  (interactive)
  (if (get-buffer "*Monday Workspaces*")
      (switch-to-buffer "*Monday Workspaces*")
    (monday)))

;;; ==========================================================================
;;; Board Detail / Items Mode
;;; ==========================================================================

(define-derived-mode monday-board-mode tabulated-list-mode "Monday:Board"
  "Major mode for viewing items in a monday.com board."
  (setq tabulated-list-padding 2)
  (add-hook 'tabulated-list-revert-hook #'monday--board-refresh nil t)
  (tabulated-list-init-header)
  (monday--setup-evil-keys
   (kbd "RET") #'monday-item-open-at-point
   (kbd "L")   #'monday-item-open-at-point
   (kbd "J")   #'monday--back-to-boards
   (kbd "g r") #'revert-buffer
   (kbd "n")   #'monday-board-next-page
   (kbd "c")   #'monday-create-item-interactive
   (kbd "s")   #'monday-update-status-interactive
   (kbd "e")   #'monday-edit-column-interactive
   (kbd "d")   #'monday-delete-item-interactive
   (kbd "?")   #'monday-board-menu
   (kbd "q")   #'quit-window))

(defun monday-board-open (board-id board-name)
  "Open board BOARD-ID in items view.
BOARD-NAME is used for the buffer name."
  (let ((ws-id monday--current-workspace-id)
        (ws-name monday--current-workspace-name)
        (buf (get-buffer-create (format "*Monday Board: %s*" board-name))))
    (switch-to-buffer buf)
    (monday-board-mode)
    (setq monday--current-board-id board-id)
    (setq monday--current-board-name board-name)
    (setq monday--current-workspace-id ws-id)
    (setq monday--current-workspace-name ws-name)
    (revert-buffer)))

(defun monday--board-refresh ()
  "Fetch and display items for the current board."
  (let ((board-id monday--current-board-id)
        (buf (current-buffer)))
    (monday-api monday--query-board-items
      :variables `(("boardId" . [,board-id])
                   ("limit" . ,monday-items-per-page))
      :callback (lambda (data)
                  (with-current-buffer buf
                    (monday--board-display-data data))))))

(defun monday--board-display-data (data)
  "Parse DATA and populate the board items view."
  (let* ((board (aref (alist-get 'boards data) 0))
         (columns (alist-get 'columns board))
         (groups (alist-get 'groups board))
         (items-page (alist-get 'items_page board))
         (cursor (alist-get 'cursor items-page))
         (items (alist-get 'items items-page)))
    ;; Store board metadata
    (setq monday--items-columns columns)
    (setq monday--current-groups groups)
    (setq monday--items-cursor (unless (equal cursor :null) cursor))
    (setq monday--items-data items)
    ;; Build dynamic column format
    (monday--build-table-format columns)
    (tabulated-list-init-header)
    ;; Build entries
    (setq tabulated-list-entries
          (mapcar (lambda (item)
                    (monday--item-format-entry item columns))
                  items))
    (tabulated-list-print t)
    (message "Loaded %d items%s"
             (length items)
             (if monday--items-cursor " (more available, press 'n')" ""))))

(defun monday--build-table-format (columns)
  "Build `tabulated-list-format' from COLUMNS definitions."
  (let* ((visible-cols (seq-take
                        (seq-remove
                         (lambda (c)
                           (member (alist-get 'type c)
                                   '("subtasks" "button" "formula"
                                     "dependency" "mirror")))
                         columns)
                        monday-board-visible-columns))
         (format-vec (vconcat
                      (list (list "Group" 15 t)
                            (list "Name" 30 t))
                      (mapcar (lambda (col)
                                (let ((title (alist-get 'title col)))
                                  (list title 18 t)))
                              visible-cols))))
    (setq tabulated-list-format format-vec)))

(defun monday--item-format-entry (item columns)
  "Format ITEM as tabulated-list entry using COLUMNS.
Returns (ID [GROUP NAME COL1 COL2 ...])."
  (let* ((id (format "%s" (alist-get 'id item)))
         (name (or (alist-get 'name item) ""))
         (group (alist-get 'group item))
         (group-title (or (alist-get 'title group) ""))
         (column-values (alist-get 'column_values item))
         (visible-cols (seq-take
                        (seq-remove
                         (lambda (c)
                           (member (alist-get 'type c)
                                   '("subtasks" "button" "formula"
                                     "dependency" "mirror")))
                         columns)
                        monday-board-visible-columns))
         (col-displays
          (mapcar (lambda (col-def)
                    (let* ((col-id (alist-get 'id col-def))
                           (col-type (alist-get 'type col-def))
                           (cv (cl-find col-id column-values
                                        :key (lambda (v) (alist-get 'id v))
                                        :test #'equal))
                           (display (if cv
                                        (monday--parse-column-value cv)
                                      "")))
                      (monday--propertize-status display col-type)))
                  visible-cols)))
    (list id (apply #'vector
                    (propertize group-title 'face 'monday-group-header)
                    (propertize name 'face 'monday-item-name)
                    col-displays))))

(defun monday-board-next-page ()
  "Fetch the next page of items."
  (interactive)
  (unless monday--items-cursor
    (user-error "No more pages"))
  (let ((cursor monday--items-cursor)
        (buf (current-buffer)))
    (monday-api monday--query-next-items-page
      :variables `(("limit" . ,monday-items-per-page)
                   ("cursor" . ,cursor))
      :callback (lambda (data)
                  (with-current-buffer buf
                    (let* ((page (alist-get 'next_items_page data))
                           (new-cursor (alist-get 'cursor page))
                           (new-items (alist-get 'items page)))
                      (setq monday--items-cursor
                            (unless (equal new-cursor :null) new-cursor))
                      ;; Append new items
                      (setq monday--items-data
                            (vconcat monday--items-data new-items))
                      (setq tabulated-list-entries
                            (append tabulated-list-entries
                                    (mapcar (lambda (item)
                                              (monday--item-format-entry
                                               item monday--items-columns))
                                            new-items)))
                      (tabulated-list-print t)
                      (message "Loaded %d more items%s"
                               (length new-items)
                               (if monday--items-cursor
                                   " (more available)" "")))))
      :errback (lambda (msg _status)
                 (if (string-match-p "cursor" msg)
                     (progn
                       (message "Cursor expired, refreshing from start...")
                       (with-current-buffer buf
                         (revert-buffer)))
                   (message "Error fetching next page: %s" msg))))))

(defun monday-item-open-at-point ()
  "Open the item at point in detail view."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (unless id
      (user-error "No item at point"))
    (let ((item (cl-find id monday--items-data
                         :key (lambda (i) (format "%s" (alist-get 'id i)))
                         :test #'equal)))
      (monday-item-open id (alist-get 'name item)))))

(defun monday--back-to-boards ()
  "Go back to the boards list for the current workspace."
  (interactive)
  (let ((ws-name monday--current-workspace-name))
    (if (and ws-name (get-buffer (format "*Monday: %s*" ws-name)))
        (switch-to-buffer (format "*Monday: %s*" ws-name))
      (monday--back-to-workspaces))))

;;; ==========================================================================
;;; Item Detail Mode
;;; ==========================================================================

(define-derived-mode monday-item-mode special-mode "Monday:Item"
  "Major mode for viewing a monday.com item."
  (setq truncate-lines nil)
  (setq word-wrap t)
  (monday--setup-evil-keys
   (kbd "J")   #'monday--back-to-board-items
   (kbd "e")   #'monday-edit-column-interactive
   (kbd "s")   #'monday-update-status-interactive
   (kbd "u")   #'monday-add-update-interactive
   (kbd "o")   #'monday-item-browse
   (kbd "g r") #'monday-item-refresh
   (kbd "?")   #'monday-item-menu
   (kbd "q")   #'quit-window))

(defun monday-item-open (item-id item-name)
  "Open item ITEM-ID in detail view.
ITEM-NAME is used for the buffer name."
  (let ((buf (get-buffer-create (format "*Monday Item: %s*" (or item-name item-id))))
        (board-id monday--current-board-id)
        (board-name monday--current-board-name)
        (ws-id monday--current-workspace-id)
        (ws-name monday--current-workspace-name))
    (switch-to-buffer buf)
    (monday-item-mode)
    (setq monday--current-item-id item-id)
    (setq monday--current-item-name item-name)
    (setq monday--current-board-id board-id)
    (setq monday--current-board-name board-name)
    (setq monday--current-workspace-id ws-id)
    (setq monday--current-workspace-name ws-name)
    (monday-item-refresh)))

(defun monday-item-refresh ()
  "Refresh the current item detail view."
  (interactive)
  (let ((item-id monday--current-item-id)
        (buf (current-buffer)))
    (monday-api monday--query-item-detail
      :variables `(("itemId" . [,item-id]))
      :callback (lambda (data)
                  (with-current-buffer buf
                    (let ((item (aref (alist-get 'items data) 0)))
                      (setq monday--item-data item)
                      (monday--item-render item)))))))

(defun monday--item-render (item)
  "Render ITEM data in the current buffer."
  (let ((inhibit-read-only t)
        (name (alist-get 'name item))
        (board (alist-get 'board item))
        (group (alist-get 'group item))
        (columns (alist-get 'column_values item))
        (updates (alist-get 'updates item)))
    (erase-buffer)
    ;; Header
    (insert (propertize name 'face '(:inherit monday-item-name :height 1.3))
            "\n")
    (insert (propertize (format "Board: %s" (alist-get 'name board))
                        'face 'font-lock-comment-face))
    (when group
      (insert "  |  "
              (propertize (format "Group: %s" (alist-get 'title group))
                          'face 'monday-group-header)))
    (insert "\n\n")
    ;; Column Values
    (insert (propertize "Column Values" 'face 'monday-column-header) "\n")
    (insert (make-string 40 ?─) "\n")
    (seq-doseq (cv columns)
      (let ((title (alist-get 'id cv))
            (display (monday--parse-column-value cv))
            (type (alist-get 'type cv)))
        (unless (string-empty-p display)
          (insert (propertize (format "%-20s" title)
                              'face 'font-lock-comment-face)
                  " "
                  (monday--propertize-status display type)
                  "\n"))))
    (insert "\n")
    ;; Updates
    (when (and updates (> (length updates) 0))
      (insert (propertize "Updates" 'face 'monday-column-header) "\n")
      (insert (make-string 40 ?─) "\n")
      (seq-doseq (update updates)
        (let ((creator (alist-get 'creator update))
              (created-at (alist-get 'created_at update))
              (text-body (alist-get 'text_body update))
              (replies (alist-get 'replies update)))
          (insert (propertize (or (alist-get 'name creator) "Unknown")
                              'face 'monday-update-author)
                  "  "
                  (propertize (or created-at "")
                              'face 'monday-update-date)
                  "\n")
          (when (and text-body (not (equal text-body :null)))
            (insert "  " text-body "\n"))
          ;; Replies
          (when (and replies (> (length replies) 0))
            (seq-doseq (reply replies)
              (let ((r-creator (alist-get 'creator reply))
                    (r-date (alist-get 'created_at reply))
                    (r-body (alist-get 'text_body reply)))
                (insert "    "
                        (propertize (format "↳ %s"
                                            (or (alist-get 'name r-creator) "Unknown"))
                                    'face 'monday-update-author)
                        "  "
                        (propertize (or r-date "") 'face 'monday-update-date)
                        "\n")
                (when (and r-body (not (equal r-body :null)))
                  (insert "      " r-body "\n")))))
          (insert "\n"))))
    (goto-char (point-min))))

(defun monday-item-browse ()
  "Open the current item in a web browser."
  (interactive)
  (browse-url (format "https://monday.com/boards/%s/pulses/%s"
                      monday--current-board-id
                      monday--current-item-id)))

(defun monday--back-to-board-items ()
  "Go back to the board items list."
  (interactive)
  (let ((board-name monday--current-board-name))
    (if (and board-name (get-buffer (format "*Monday Board: %s*" board-name)))
        (switch-to-buffer (format "*Monday Board: %s*" board-name))
      (monday--back-to-boards))))

;;; ==========================================================================
;;; CRUD Operations
;;; ==========================================================================

(defun monday-create-item (board-id group-id item-name &optional column-values callback)
  "Create item ITEM-NAME in BOARD-ID/GROUP-ID.
COLUMN-VALUES is a JSON string.  CALLBACK is called with the created item."
  (monday-api monday--mutation-create-item
    :variables `(("boardId" . ,board-id)
                 ("groupId" . ,group-id)
                 ("itemName" . ,item-name)
                 ,@(when column-values
                     `(("columnValues" . ,column-values))))
    :callback (lambda (data)
                (message "Created item: %s"
                         (alist-get 'name (alist-get 'create_item data)))
                (when callback (funcall callback data)))))

(defun monday-update-column (board-id item-id column-id value &optional callback)
  "Update COLUMN-ID on ITEM-ID in BOARD-ID to VALUE (JSON string).
CALLBACK is called on success."
  (monday-api monday--mutation-change-column
    :variables `(("boardId" . ,board-id)
                 ("itemId" . ,item-id)
                 ("columnId" . ,column-id)
                 ("value" . ,value))
    :callback (lambda (_data)
                (message "Column updated")
                (when callback (funcall callback _data)))))

(defun monday-update-multiple-columns (board-id item-id column-values &optional callback)
  "Update multiple columns on ITEM-ID in BOARD-ID.
COLUMN-VALUES is a JSON string.  CALLBACK is called on success."
  (monday-api monday--mutation-change-multiple-columns
    :variables `(("boardId" . ,board-id)
                 ("itemId" . ,item-id)
                 ("columnValues" . ,column-values))
    :callback (lambda (_data)
                (message "Columns updated")
                (when callback (funcall callback _data)))))

(defun monday-add-update (item-id body &optional callback)
  "Add update/comment BODY to ITEM-ID.
CALLBACK is called on success."
  (monday-api monday--mutation-create-update
    :variables `(("itemId" . ,item-id)
                 ("body" . ,body))
    :callback (lambda (_data)
                (message "Update added")
                (when callback (funcall callback _data)))))

(defun monday-delete-item (item-id &optional callback)
  "Delete ITEM-ID.  CALLBACK is called on success."
  (monday-api monday--mutation-delete-item
    :variables `(("itemId" . ,item-id))
    :callback (lambda (_data)
                (message "Item deleted")
                (when callback (funcall callback _data)))))

;;; ==========================================================================
;;; Interactive Wrappers
;;; ==========================================================================

(defun monday-create-item-interactive ()
  "Interactively create an item in the current board."
  (interactive)
  (unless monday--current-board-id
    (user-error "Not in a board view"))
  (let* ((groups monday--current-groups)
         (group-names (mapcar (lambda (g)
                                (cons (alist-get 'title g)
                                      (alist-get 'id g)))
                              groups))
         (group-choice (completing-read "Group: " group-names nil t))
         (group-id (cdr (assoc group-choice group-names)))
         (item-name (read-string "Item name: "))
         (board-id monday--current-board-id)
         (buf (current-buffer)))
    (monday-create-item board-id group-id item-name nil
                        (lambda (_data)
                          (with-current-buffer buf
                            (revert-buffer))))))

(defun monday-update-status-interactive ()
  "Change the status column of the item at point."
  (interactive)
  (let* ((item-id (or monday--current-item-id
                      (tabulated-list-get-id)))
         (board-id monday--current-board-id)
         (columns monday--items-columns)
         (status-cols (seq-filter (lambda (c)
                                    (equal (alist-get 'type c) "status"))
                                  columns)))
    (unless item-id (user-error "No item selected"))
    (unless status-cols (user-error "No status columns found"))
    (let* ((col (if (= (length status-cols) 1)
                    (aref status-cols 0)
                  (let* ((names (mapcar (lambda (c)
                                          (cons (alist-get 'title c) c))
                                        status-cols))
                         (choice (completing-read "Status column: " names nil t)))
                    (cdr (assoc choice names)))))
           (col-id (alist-get 'id col))
           (settings (condition-case nil
                         (json-read-from-string
                          (alist-get 'settings_str col))
                       (error nil)))
           (labels (when settings
                     (mapcar (lambda (pair)
                               (alist-get 'label (cdr pair)))
                             (alist-get 'labels settings))))
           (labels (or labels '("Working on it" "Done" "Stuck" "")))
           (new-status (completing-read "New status: " labels nil nil))
           (value (json-encode `(("label" . ,new-status))))
           (buf (current-buffer)))
      (monday-update-column board-id item-id col-id value
                            (lambda (_data)
                              (with-current-buffer buf
                                (if (derived-mode-p 'monday-item-mode)
                                    (monday-item-refresh)
                                  (revert-buffer))))))))

(defun monday-edit-column-interactive ()
  "Edit a column value of the item at point."
  (interactive)
  (let* ((item-id (or monday--current-item-id
                      (tabulated-list-get-id)))
         (board-id monday--current-board-id)
         (columns monday--items-columns))
    (unless item-id (user-error "No item selected"))
    (let* ((editable-types '("text" "long_text" "numbers" "date" "status"
                              "email" "phone" "link" "dropdown"))
           (editable-cols (seq-filter
                           (lambda (c)
                             (member (alist-get 'type c) editable-types))
                           columns))
           (col-names (mapcar (lambda (c)
                                (cons (alist-get 'title c) c))
                              editable-cols))
           (choice (completing-read "Column: " col-names nil t))
           (col (cdr (assoc choice col-names)))
           (col-id (alist-get 'id col))
           (col-type (alist-get 'type col))
           (new-value (monday--read-column-value col-type
                                                  (alist-get 'title col)))
           (buf (current-buffer)))
      (monday-update-column board-id item-id col-id new-value
                            (lambda (_data)
                              (with-current-buffer buf
                                (if (derived-mode-p 'monday-item-mode)
                                    (monday-item-refresh)
                                  (revert-buffer))))))))

(defun monday--read-column-value (type title)
  "Prompt for a new value for column TITLE of TYPE.
Returns a JSON-encoded string."
  (pcase type
    ("status"
     (let ((label (read-string (format "%s (label): " title))))
       (json-encode `(("label" . ,label)))))
    ("date"
     (let ((date (read-string (format "%s (YYYY-MM-DD): " title))))
       (json-encode `(("date" . ,date)))))
    ("numbers"
     (let ((num (read-string (format "%s (number): " title))))
       (json-encode num)))
    ("link"
     (let ((url (read-string (format "%s (URL): " title)))
           (text (read-string (format "%s (display text): " title))))
       (json-encode `(("url" . ,url) ("text" . ,text)))))
    (_
     (let ((val (read-string (format "%s: " title))))
       (json-encode val)))))

(defun monday-delete-item-interactive ()
  "Delete the item at point after confirmation."
  (interactive)
  (let ((item-id (or monday--current-item-id
                     (tabulated-list-get-id))))
    (unless item-id (user-error "No item selected"))
    (when (y-or-n-p (format "Delete item %s? " item-id))
      (let ((buf (current-buffer)))
        (monday-delete-item item-id
                            (lambda (_data)
                              (with-current-buffer buf
                                (if (derived-mode-p 'monday-item-mode)
                                    (quit-window t)
                                  (revert-buffer)))))))))

;;; ==========================================================================
;;; Update Composition
;;; ==========================================================================

(defvar monday-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'monday-compose-send)
    (define-key map (kbd "C-c C-k") #'monday-compose-cancel)
    map)
  "Keymap for `monday-compose-mode'.")

(define-derived-mode monday-compose-mode text-mode "Monday:Compose"
  "Major mode for composing monday.com updates.
\\<monday-compose-mode-map>
\\[monday-compose-send] to send, \\[monday-compose-cancel] to cancel."
  :interactive nil)

(defvar-local monday--compose-item-id nil
  "Item ID for the compose buffer.")

(defvar-local monday--compose-callback nil
  "Callback after sending the update.")

(defun monday-add-update-interactive ()
  "Add an update/comment to the current item."
  (interactive)
  (let ((item-id (or monday--current-item-id
                     (tabulated-list-get-id))))
    (unless item-id (user-error "No item selected"))
    (let ((buf (get-buffer-create "*Monday Compose*"))
          (parent-buf (current-buffer)))
      (switch-to-buffer-other-window buf)
      (monday-compose-mode)
      (setq monday--compose-item-id item-id)
      (setq monday--compose-callback
            (lambda ()
              (when (buffer-live-p parent-buf)
                (with-current-buffer parent-buf
                  (when (derived-mode-p 'monday-item-mode)
                    (monday-item-refresh))))))
      (erase-buffer)
      (message "Write your update.  C-c C-c to send, C-c C-k to cancel."))))

(defun monday-compose-send ()
  "Send the composed update."
  (interactive)
  (let ((body (string-trim (buffer-string)))
        (item-id monday--compose-item-id)
        (callback monday--compose-callback))
    (when (string-empty-p body)
      (user-error "Cannot send empty update"))
    (monday-add-update item-id body
                       (lambda (_data)
                         (when callback (funcall callback))))
    (quit-window t)))

(defun monday-compose-cancel ()
  "Cancel composing the update."
  (interactive)
  (quit-window t))

;;; ==========================================================================
;;; Transient Menus
;;; ==========================================================================

(transient-define-prefix monday-workspaces-menu ()
  "monday.com workspaces menu."
  ["Navigation"
   ("RET" "Open workspace" monday-workspace-open-at-point)
   ("L" "Open workspace" monday-workspace-open-at-point)
   ("g" "Refresh" revert-buffer)
   ("q" "Quit" quit-window)])

(transient-define-prefix monday-boards-menu ()
  "monday.com boards menu."
  ["Navigation"
   ("RET" "Open board" monday-board-open-at-point)
   ("L" "Open board" monday-board-open-at-point)
   ("J" "Back to workspaces" monday--back-to-workspaces)
   ("g" "Refresh" revert-buffer)
   ("q" "Quit" quit-window)])

(transient-define-prefix monday-board-menu ()
  "monday.com board actions."
  ["Navigation"
   ("g" "Refresh" revert-buffer)
   ("n" "Next page" monday-board-next-page)
   ("J" "Back to boards" monday--back-to-boards)
   ("q" "Quit" quit-window)]
  ["Item Actions"
   ("RET" "Open item" monday-item-open-at-point)
   ("L" "Open item" monday-item-open-at-point)
   ("c" "Create item" monday-create-item-interactive)
   ("s" "Change status" monday-update-status-interactive)
   ("e" "Edit column" monday-edit-column-interactive)
   ("d" "Delete item" monday-delete-item-interactive)])

(transient-define-prefix monday-item-menu ()
  "monday.com item actions."
  ["Navigation"
   ("J" "Back to board" monday--back-to-board-items)
   ("q" "Close" quit-window)]
  ["Actions"
   ("e" "Edit column" monday-edit-column-interactive)
   ("s" "Change status" monday-update-status-interactive)
   ("u" "Add update" monday-add-update-interactive)
   ("o" "Open in browser" monday-item-browse)
   ("g" "Refresh" monday-item-refresh)])

(provide 'monday)
;;; monday.el ends here
