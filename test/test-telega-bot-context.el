;;; test-telega-bot-context.el --- ERT tests for telega-bot-context.el -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'telega-bot-context)

(ert-deftest telega-bot-context/ttl-and-liveness-pruning ()
  "Test context storage, TTL expiry, and dead buffer/directory pruning."
  (let* ((telega-bot--contexts (make-hash-table :test #'equal))
         (telega-bot-context-ttl 60)
         (tmp-dir (make-temp-file "tb-ctx-" t))
         (live-buf (generate-new-buffer " *tb-ctx-live*")))
    (unwind-protect
        (progn
          (let ((ctx (telega-bot-context-set
                      10 20
                      :thread-id 30
                      :repo tmp-dir
                      :project tmp-dir
                      :buffer live-buf
                      :shell live-buf)))
            (should (equal (telega-bot-context-repo ctx)
                           (expand-file-name tmp-dir)))
            (should (equal (telega-bot-context-buffer ctx)
                           (buffer-name live-buf)))
            (should (equal (telega-bot-context-thread-id ctx) 30)))

          ;; Kill buffer and delete directory -> slots lazily cleared
          (kill-buffer live-buf)
          (delete-directory tmp-dir t)
          (let ((ctx (telega-bot-context-get 10 20)))
            (should ctx)
            (should-not (telega-bot-context-repo ctx))
            (should-not (telega-bot-context-project ctx))
            (should-not (telega-bot-context-buffer ctx))
            (should-not (telega-bot-context-shell ctx))
            (should (equal (telega-bot-context-thread-id ctx) 30)))

          ;; Expired TTL evicts context completely
          (let ((ctx (telega-bot-context-get 10 20)))
            (setf (telega-bot-context-updated-at ctx) (- (float-time) 120))
            (should-not (telega-bot-context-get 10 20))))
      (when (buffer-live-p live-buf) (kill-buffer live-buf))
      (when (file-directory-p tmp-dir) (delete-directory tmp-dir t)))))

(ert-deftest telega-bot-context/callback-tokens-64b-owner-ttl-single-use ()
  "Test compact <= 64B callback tokens, ownership, TTL, single-use, and cap."
  (let* ((telega-bot-registry nil)
         (telega-bot--callback-tokens (make-hash-table :test #'equal))
         (telega-bot-callback-token-max 4)
         (bot (telega-bot-create :name "TokBot" :active t))
         (tok (telega-bot-callback-register
               bot "rp:s" '(:repo "/home/tychoish/src/agent-shell-queue")
               :user-id 101 :chat-id 500 :ttl 60 :single-use t)))
    (should (string-prefix-p "rp:s:" tok))
    (should (<= (string-bytes tok) 64))

    ;; Wrong user/chat rejected without consuming single-use token
    (should (equal (telega-bot-callback-resolve tok :user-id 999 :chat-id 500)
                   '(:error unauthorized)))
    (should (equal (telega-bot-callback-resolve tok :user-id 101 :chat-id 999)
                   '(:error unauthorized)))

    ;; Correct owner succeeds and consumes single-use token
    (let ((ok (telega-bot-callback-resolve tok :user-id 101 :chat-id 500)))
      (should (eq (car ok) :ok))
      (should (equal (plist-get (cadr ok) :payload)
                     '(:repo "/home/tychoish/src/agent-shell-queue"))))
    (should (equal (telega-bot-callback-resolve tok :user-id 101 :chat-id 500)
                   '(:error expired)))

    ;; Expired token evicted
    (let ((exp (telega-bot-callback-register
                bot "sv:a" '(:ok t) :user-id 101 :chat-id 500 :ttl -10)))
      (should (equal (telega-bot-callback-resolve exp :user-id 101 :chat-id 500)
                     '(:error expired))))

    ;; Bounded table size
    (dotimes (i 6)
      (telega-bot-callback-register bot "cm:r" i :ttl 60))
    (should (<= (hash-table-count telega-bot--callback-tokens) 4))))

(ert-deftest telega-bot-context/headless-guard-prevents-blocking ()
  "Test `telega-bot-with-headless-guard' catches `inhibit-interaction' and errors."
  (let* ((telega-bot-registry nil)
         (bot (telega-bot-create :name "GuardBot" :active t))
         (replies nil))
    (cl-letf (((symbol-function 'telega-bot-send-response)
               (lambda (text &rest args)
                 (push (list text (map-elt args :chat-id) (map-elt args :thread-id))
                       replies))))
      (should-not
       (telega-bot-with-headless-guard bot 42 7
         (completing-read "Blocked: " '("a" "b"))))
      (should (= (length replies) 1))
      (should (string-match-p "Blocked interactive prompt" (caar replies)))
      (should (equal (cdar replies) '(42 7)))

      (setq replies nil)
      (should-not
       (telega-bot-with-headless-guard bot 42 7
         (error "Boom")))
      (should (= (length replies) 1))
      (should (string-match-p "Command failed: Boom" (caar replies))))))

(ert-deftest telega-bot-context/pagination-and-prefix-dispatch ()
  "Test keyboard pagination and prefix callback token dispatch."
  (let* ((items (number-sequence 1 10))
         (rows (telega-bot-paginate-keyboard
                items :page 0 :page-size 4 :columns 2
                :item-fn (lambda (n) (cons (format "#%d" n) (format "it:%d" n)))
                :page-cb-fn (lambda (p) (format "pg:%d" p)))))
    (should (= (length rows) 3))
    (should (equal (car rows) '(("#1" . "it:1") ("#2" . "it:2"))))
    (should (equal (nth 2 rows) '(("1/3" . "pg:0") ("Next »" . "pg:1")))))

  (let* ((telega-bot-registry nil)
         (telega-bot--callback-tokens (make-hash-table :test #'equal))
         (bot (telega-bot-create :name "PrefBot" :active t))
         (handled nil)
         (replies nil))
    (telega-bot-callback-install-prefix bot "rp:s:")
    (let ((tok (telega-bot-callback-register
                bot "rp:s" '(:repo "/tmp/r")
                :user-id 1 :chat-id 2 :single-use t
                :fn (lambda (&rest args)
                      (setq handled (map-elt args :payload))))))
      (cl-letf (((symbol-function 'telega-server--send) #'ignore)
                ((symbol-function 'telega-bot-send-response)
                 (lambda (text &rest _) (push text replies))))
        (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                   :id "q1" :chat_id 2 :message_id 5 :sender_user_id 1
                                   :payload (:@type "callbackQueryPayloadData"
                                             :data ,(base64-encode-string tok t))))
        (should (equal handled '(:repo "/tmp/r")))
        ;; Re-clicking single-use token produces clean expired hint
        (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                   :id "q2" :chat_id 2 :message_id 5 :sender_user_id 1
                                   :payload (:@type "callbackQueryPayloadData"
                                             :data ,(base64-encode-string tok t))))
        (should (string-match-p "expired" (car replies)))))))

(provide 'test-telega-bot-context)
;;; test-telega-bot-context.el ends here
