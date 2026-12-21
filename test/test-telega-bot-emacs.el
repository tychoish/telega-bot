;;; test-telega-bot-emacs.el --- ERT tests for telega-bot-emacs.el -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'telega-bot-emacs)

(cl-defstruct (tb-test-repo (:constructor tb-test-repo--make))
  name path branch worktree auto-pull auto-fetch hooks)

(ert-deftest telega-bot-emacs/requires-non-empty-allowlist ()
  "Test route registration fails closed without `allowed-users' or `allowed-chats'."
  (let* ((telega-bot-registry nil)
         (open-bot (telega-bot-create :name "OpenBot" :active t))
         (auth-bot (telega-bot-create :name "AuthBot" :allowed-users '(1) :active t)))
    (should-error (telega-bot-emacs-register-routes open-bot))
    (should (eq (telega-bot-emacs-register-routes auth-bot) auth-bot))
    (should (telega-bot-require-auth auth-bot))))

(ert-deftest telega-bot-emacs/repo-listing-pagination-and-actions ()
  "Test `/repo' listing, selection context, pull confirm, and conflict reporting."
  (let* ((telega-bot-registry nil)
         (telega-bot--contexts (make-hash-table :test #'equal))
         (telega-bot--callback-tokens (make-hash-table :test #'equal))
         (tmp-dir (file-name-as-directory (make-temp-file "tb-repo-" t)))
         (repos (cl-loop for i from 1 to 10
                         collect (tb-test-repo--make
                                  :name (format "repo-%d" i)
                                  :path tmp-dir
                                  :branch (if (= i 1) "feat/topic" "main")
                                  :worktree (= i 1))))
         (bot (telega-bot-create :name "RepoBot" :allowed-users '(10) :active t))
         (sent nil)
         (pulled nil))
    (unwind-protect
        (progn
          (telega-bot-emacs-register-routes bot)
          (cl-letf (((symbol-function 'magit-dash--all-repos) (lambda () repos))
                    ((symbol-function 'magit-dash-repo-name) #'tb-test-repo-name)
                    ((symbol-function 'magit-dash-repo-path) #'tb-test-repo-path)
                    ((symbol-function 'magit-dash-repo-branch) #'tb-test-repo-branch)
                    ((symbol-function 'magit-dash-repo-worktree) #'tb-test-repo-worktree)
                    ((symbol-function 'magit-dash-repo-auto-pull) #'tb-test-repo-auto-pull)
                    ((symbol-function 'magit-dash-repo-auto-fetch) #'tb-test-repo-auto-fetch)
                    ((symbol-function 'magit-dash-repo-hooks) #'tb-test-repo-hooks)
                    ((symbol-function 'magit-dash--guarded-op-run)
                     (lambda (repo _label fn cb) (funcall fn repo cb)))
                    ((symbol-function 'magit-dash--pull-async)
                     (lambda (repo cb)
                       (push (tb-test-repo-name repo) pulled)
                       (funcall cb 'ok)))
                    ((symbol-function 'magit-dash-update-branch)
                     (lambda (_dir &rest _args)
                       '(:outcome conflict
                         :conflicts ((:file "README.org" :kind "both modified")))))
                    ((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
                    ((symbol-function 'telega-server--call)
                     (lambda (payload &optional cb _cmd)
                       (push payload sent)
                       (when cb (funcall cb '(:id 1)))))
                    ((symbol-function 'telega-server--send) #'ignore))
            ;; 1. /repo renders 8 items + pagination row
            (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                       :message (:id 1 :chat_id 20 :message_thread_id 5
                                                 :sender_id (:user_id 10)
                                                 :content (:@type "messageText" :text (:text "/repo")))))
            (let* ((kb (plist-get (car sent) :reply_markup))
                   (rows (plist-get kb :rows))
                   (first-btn (aref (aref rows 0) 0))
                   (first-data (decode-coding-string
                                (base64-decode-string
                                 (plist-get (plist-get first-btn :type) :data))
                                'utf-8)))
              (should (= (length rows) 9))
              (should (<= (string-bytes first-data) 64))

              ;; 2. Click first repo -> sets context & sends action buttons
              (setq sent nil)
              (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                         :id "q1" :chat_id 20 :message_id 10 :sender_user_id 10
                                         :payload (:@type "callbackQueryPayloadData"
                                                   :data ,(base64-encode-string first-data t))))
              (should (equal (telega-bot-context-repo (telega-bot-context-get 10 20))
                             (expand-file-name tmp-dir)))

              ;; 3. Click Pull / Sync -> requires confirmation, then runs pull
              (let* ((act-rows (plist-get (plist-get (car sent) :reply_markup) :rows))
                     (pull-btn (aref (aref act-rows 1) 0))
                     (pull-data (decode-coding-string
                                 (base64-decode-string
                                  (plist-get (plist-get pull-btn :type) :data))
                                 'utf-8))
                     (topic-btn (aref (aref act-rows 1) 1))
                     (topic-data (decode-coding-string
                                  (base64-decode-string
                                   (plist-get (plist-get topic-btn :type) :data))
                                  'utf-8)))
                (setq sent nil)
                (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                           :id "q2" :chat_id 20 :message_id 11 :sender_user_id 10
                                           :payload (:@type "callbackQueryPayloadData"
                                                     :data ,(base64-encode-string pull-data t))))
                (should (null pulled))
                (let* ((conf-rows (plist-get (plist-get (car sent) :reply_markup) :rows))
                       (yes-data (decode-coding-string
                                  (base64-decode-string
                                   (plist-get (plist-get (aref (aref conf-rows 0) 0) :type) :data))
                                  'utf-8)))
                  (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                             :id "q3" :chat_id 20 :message_id 12 :sender_user_id 10
                                             :payload (:@type "callbackQueryPayloadData"
                                                       :data ,(base64-encode-string yes-data t))))
                  (should (equal pulled '("repo-1"))))

                ;; 4. Click Topic Update -> confirm -> reports conflict summary
                (setq sent nil)
                (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                           :id "q4" :chat_id 20 :message_id 11 :sender_user_id 10
                                           :payload (:@type "callbackQueryPayloadData"
                                                     :data ,(base64-encode-string topic-data t))))
                (let* ((conf-rows (plist-get (plist-get (car sent) :reply_markup) :rows))
                       (yes-data (decode-coding-string
                                  (base64-decode-string
                                   (plist-get (plist-get (aref (aref conf-rows 0) 0) :type) :data))
                                  'utf-8)))
                  (setq sent nil)
                  (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                             :id "q5" :chat_id 20 :message_id 13 :sender_user_id 10
                                             :payload (:@type "callbackQueryPayloadData"
                                                       :data ,(base64-encode-string yes-data t))))
                  (let ((msg-text (plist-get (plist-get (plist-get (car sent) :input_message_content) :text) :text)))
                    (should (string-match-p "Merge conflict" msg-text))
                    (should (string-match-p "README.org" msg-text))))))))
      (delete-directory tmp-dir t))))

(ert-deftest telega-bot-emacs/safe-save-excludes-external-conflicts ()
  "Test `/save' summarizes and saves only clean buffers, skipping conflicts."
  (let* ((telega-bot-registry nil)
         (telega-bot--contexts (make-hash-table :test #'equal))
         (telega-bot--callback-tokens (make-hash-table :test #'equal))
         (tmp-dir (make-temp-file "tb-save-" t))
         (clean-file (expand-file-name "clean.txt" tmp-dir))
         (conflict-file (expand-file-name "conflict.txt" tmp-dir))
         (bot (telega-bot-create :name "SaveBot" :allowed-users '(10) :active t))
         clean-buf conflict-buf sent)
    (unwind-protect
        (progn
          (with-temp-file clean-file (insert "orig\n"))
          (with-temp-file conflict-file (insert "orig\n"))
          (setq clean-buf (find-file-noselect clean-file))
          (setq conflict-buf (find-file-noselect conflict-file))
          (with-current-buffer clean-buf
            (goto-char (point-max))
            (insert "clean edit\n"))
          (with-current-buffer conflict-buf
            (goto-char (point-max))
            (insert "buffer edit\n"))
          ;; Mock modtime check so conflict-buf appears externally modified
          (cl-letf (((symbol-function 'verify-visited-file-modtime)
                     (lambda (b) (not (eq b conflict-buf))))
                    ((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
                    ((symbol-function 'telega-server--call)
                     (lambda (payload &optional cb _cmd)
                       (push payload sent)
                       (when cb (funcall cb '(:id 1)))))
                    ((symbol-function 'telega-server--send) #'ignore))
            (telega-bot-emacs-register-routes bot)
            (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                       :message (:id 1 :chat_id 20 :sender_id (:user_id 10)
                                                 :content (:@type "messageText" :text (:text "/save")))))
            (let* ((summary (plist-get (plist-get (plist-get (car sent) :input_message_content) :text) :text))
                   (rows (plist-get (plist-get (car sent) :reply_markup) :rows))
                   (save-btn (aref (aref rows 0) 0))
                   (save-data (decode-coding-string
                               (base64-decode-string
                                (plist-get (plist-get save-btn :type) :data))
                               'utf-8)))
              (should (string-match-p "Clean-saveable (1)" summary))
              (should (string-match-p "External-conflict (1" summary))
              ;; Click Save Clean -> saves clean-buf, keeps conflict-buf untouched
              (setq sent nil)
              (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                         :id "q1" :chat_id 20 :message_id 2 :sender_user_id 10
                                         :payload (:@type "callbackQueryPayloadData"
                                                   :data ,(base64-encode-string save-data t))))
              (should-not (buffer-modified-p clean-buf))
              (should (buffer-modified-p conflict-buf))
              (let ((reply (plist-get (plist-get (plist-get (car sent) :input_message_content) :text) :text)))
                (should (string-match-p "Saved 1 clean buffer" reply))))))
      (when (buffer-live-p clean-buf)
        (with-current-buffer clean-buf (set-buffer-modified-p nil))
        (kill-buffer clean-buf))
      (when (buffer-live-p conflict-buf)
        (with-current-buffer conflict-buf (set-buffer-modified-p nil))
        (kill-buffer conflict-buf))
      (delete-directory tmp-dir t))))

(cl-defstruct (tb-test-cmdr-entry (:constructor tb-test-cmdr-entry--make))
  command description category)

(cl-defstruct (tb-test-cand (:constructor tb-test-cand--make))
  id action name command priority)

(defvar cmdr-command-table)
(defvar tb-test-cmd-ran nil)
(defun tb-test-cmd-safe () (interactive) (push 'safe tb-test-cmd-ran) "ok")
(defun tb-test-cmd-confirm () (interactive) (push 'danger tb-test-cmd-ran) "done")
(defun tb-test-cmd-ok () (interactive) (push 'cmdr-ok tb-test-cmd-ran) "cmdr")
(defun tb-test-cmd-bad () (interactive) (push 'cmdr-bad tb-test-cmd-ran) "bad")

(ert-deftest telega-bot-emacs/cmd-allowlist-pagination-and-confirm ()
  "Test `/cmd' allowlisting, unvetted cmdr exclusion, pagination, and `:confirm'."
  (let* ((telega-bot-registry nil)
         (telega-bot--contexts (make-hash-table :test #'equal))
         (telega-bot--callback-tokens (make-hash-table :test #'equal))
         (tb-test-cmd-ran nil)
         (telega-bot-emacs-command-alist
          '((:command tb-test-cmd-safe :category "ops" :description "Safe")
            (:command tb-test-cmd-confirm :category "ops" :description "Danger" :confirm t)))
         (telega-bot-emacs-allowed-cmdr-commands '(tb-test-cmd-ok))
         (cmdr-command-table
          `((ops ,(tb-test-cmdr-entry--make :command 'tb-test-cmd-ok :description "OK" :category 'ops)
                 ,(tb-test-cmdr-entry--make :command 'tb-test-cmd-bad :description "Blocked" :category 'ops))))
         (bot (telega-bot-create :name "CmdBot" :allowed-users '(10) :active t))
         sent)
    (ignore cmdr-command-table)
    (cl-letf (((symbol-function 'cmdr--entry-available-p) (lambda (_e _o) t))
              ((symbol-function 'cmdr-command-command) #'tb-test-cmdr-entry-command)
              ((symbol-function 'cmdr-command-description) #'tb-test-cmdr-entry-description)
              ((symbol-function 'cmdr-command-category) #'tb-test-cmdr-entry-category)
              ((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
              ((symbol-function 'telega-server--call)
               (lambda (payload &optional cb _cmd)
                 (push payload sent)
                 (when cb (funcall cb '(:id 1)))))
              ((symbol-function 'telega-server--send) #'ignore))
      (telega-bot-emacs-register-routes bot)
      (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                 :message (:id 1 :chat_id 20 :sender_id (:user_id 10)
                                           :content (:@type "messageText" :text (:text "/cmd")))))
      (let* ((rows (plist-get (plist-get (car sent) :reply_markup) :rows))
             (labels (cl-loop for r across rows
                              append (cl-loop for b across r collect (plist-get b :text))))
             (danger-btn (aref (aref rows 0) 1))
             (danger-data (decode-coding-string
                           (base64-decode-string
                            (plist-get (plist-get danger-btn :type) :data))
                           'utf-8)))
        ;; Unvetted tb-test-cmd-bad must NOT appear
        (should (= (length labels) 3))
        (should (seq-some (lambda (l) (string-suffix-p "*" l)) labels))
        ;; Clicking :confirm t command asks confirmation before running
        (setq sent nil)
        (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                   :id "q1" :chat_id 20 :message_id 2 :sender_user_id 10
                                   :payload (:@type "callbackQueryPayloadData"
                                             :data ,(base64-encode-string danger-data t))))
        (should (null tb-test-cmd-ran))
        (let* ((crows (plist-get (plist-get (car sent) :reply_markup) :rows))
               (yes-data (decode-coding-string
                          (base64-decode-string
                           (plist-get (plist-get (aref (aref crows 0) 0) :type) :data))
                          'utf-8)))
          (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                     :id "q2" :chat_id 20 :message_id 3 :sender_user_id 10
                                     :payload (:@type "callbackQueryPayloadData"
                                               :data ,(base64-encode-string yes-data t))))
          (should (equal tb-test-cmd-ran '(danger))))))))

(ert-deftest telega-bot-emacs/build-and-elpaish-routes ()
  "Test `/build' headless dispatch + finish tail and `/elpaish' operations."
  (let* ((telega-bot-registry nil)
         (telega-bot--contexts (make-hash-table :test #'equal))
         (telega-bot--callback-tokens (make-hash-table :test #'equal))
         (tmp-dir (file-name-as-directory (make-temp-file "tb-bld-" t)))
         (compile-buf (generate-new-buffer "*telega-builder:test:lint*"))
         (has-builder (fboundp 'make-builder-candidate))
         (cand (if has-builder
                   (make-builder-candidate :id 'elisp-lint :action 'lint
                                           :name "lint" :command "make lint" :priority 1)
                 (tb-test-cand--make :id 'elisp-lint :action 'lint
                                     :name "lint" :command "make lint" :priority 1)))
         (table (make-hash-table :test #'equal))
         (bot (telega-bot-create :name "BuildBot" :allowed-users '(10) :active t))
         select-calls
         sent)
    (setf (map-elt table "lint") cand)
    (unwind-protect
        (cl-letf (((symbol-function 'builder--get-candidates) (lambda (&rest _) table))
                  ((symbol-function 'builder-candidate-id)
                   (if has-builder (symbol-function 'builder-candidate-id) #'tb-test-cand-id))
                  ((symbol-function 'builder-candidate-action)
                   (if has-builder (symbol-function 'builder-candidate-action) #'tb-test-cand-action))
                  ((symbol-function 'builder-candidate-name)
                   (if has-builder (symbol-function 'builder-candidate-name) #'tb-test-cand-name))
                  ((symbol-function 'builder-candidate-command)
                   (if has-builder (symbol-function 'builder-candidate-command) #'tb-test-cand-command))
                  ((symbol-function 'builder-candidate-priority)
                   (if has-builder (symbol-function 'builder-candidate-priority) #'tb-test-cand-priority))
                  ((symbol-function 'builder-select)
                   (lambda (target &rest args)
                     (push (cons target args) select-calls)
                     compile-buf))
                  ((symbol-function 'elpaish-ops-status)
                   (lambda (&rest _)
                     '(:total_packages 5 :behind_count 1
                       :packages [(:package "telega-bot" :delta "2")])))
                  ((symbol-function 'elpaish-ops-workflow-run)
                   (lambda (&rest _) '(:status "ok" :workflow "ci.yml")))
                  ((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
                  ((symbol-function 'telega-server--call)
                   (lambda (payload &optional cb _cmd)
                     (push payload sent)
                     (when cb (funcall cb '(:id 1)))))
                  ((symbol-function 'telega-server--send) #'ignore))
          (telega-bot-emacs-register-routes bot)
          (telega-bot-context-set 10 20 :thread-id 7 :repo tmp-dir :project tmp-dir)

          ;; 1. /build lists tasks and runs builder-select :force t
          (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                     :message (:id 1 :chat_id 20 :message_thread_id 7
                                               :sender_id (:user_id 10)
                                               :content (:@type "messageText" :text (:text "/build")))))
          (let* ((rows (plist-get (plist-get (car sent) :reply_markup) :rows))
                 (btn-data (decode-coding-string
                            (base64-decode-string
                             (plist-get (plist-get (aref (aref rows 0) 0) :type) :data))
                            'utf-8)))
            (setq sent nil)
            (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                       :id "q1" :chat_id 20 :message_id 2 :sender_user_id 10
                                       :payload (:@type "callbackQueryPayloadData"
                                                 :data ,(base64-encode-string btn-data t))))
            (should (= (length select-calls) 1))
            (should (eq (car (car select-calls)) 'elisp-lint))
            (should (eq (plist-get (cdr (car select-calls)) :force) t))

            ;; Simulate compilation finish -> pushes tail to chat/thread 7
            (with-current-buffer compile-buf
              (insert "line 1\n0 errors\n"))
            (setq sent nil)
            (telega-bot-emacs--on-build-finish compile-buf "finished\n")
            (let ((msg-txt (plist-get (plist-get (plist-get (car sent) :input_message_content) :text) :text)))
              (should (string-match-p "finished" msg-txt))
              (should (string-match-p "0 errors" msg-txt))
              (should (equal (plist-get (plist-get (car sent) :topic_id) :message_thread_id) 7))))

          ;; 2. /elpaish status and workflow dispatch
          (setq sent nil)
          (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                     :message (:id 2 :chat_id 20 :message_thread_id 7
                                               :sender_id (:user_id 10)
                                               :content (:@type "messageText" :text (:text "/elpaish")))))
          (let* ((rows (plist-get (plist-get (car sent) :reply_markup) :rows))
                 (st-data (decode-coding-string
                           (base64-decode-string
                            (plist-get (plist-get (aref (aref rows 0) 0) :type) :data))
                           'utf-8))
                 (wf-data (decode-coding-string
                           (base64-decode-string
                            (plist-get (plist-get (aref (aref rows 1) 0) :type) :data))
                           'utf-8)))
            (setq sent nil)
            (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                       :id "q2" :chat_id 20 :message_id 3 :sender_user_id 10
                                       :payload (:@type "callbackQueryPayloadData"
                                                 :data ,(base64-encode-string st-data t))))
            (should (string-match-p "1/5 behind"
                                    (plist-get (plist-get (plist-get (car sent) :input_message_content) :text) :text)))

            (setq sent nil)
            (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                       :id "q3" :chat_id 20 :message_id 3 :sender_user_id 10
                                       :payload (:@type "callbackQueryPayloadData"
                                                 :data ,(base64-encode-string wf-data t))))
            (let* ((crows (plist-get (plist-get (car sent) :reply_markup) :rows))
                   (yes-data (decode-coding-string
                              (base64-decode-string
                               (plist-get (plist-get (aref (aref crows 0) 0) :type) :data))
                              'utf-8)))
              (setq sent nil)
              (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                         :id "q4" :chat_id 20 :message_id 4 :sender_user_id 10
                                         :payload (:@type "callbackQueryPayloadData"
                                                   :data ,(base64-encode-string yes-data t))))
              (should (string-match-p "ci.yml"
                                      (plist-get (plist-get (plist-get (car sent) :input_message_content) :text) :text))))))
      (when (buffer-live-p compile-buf) (kill-buffer compile-buf))
      (delete-directory tmp-dir t))))

(provide 'test-telega-bot-emacs)
;;; test-telega-bot-emacs.el ends here
