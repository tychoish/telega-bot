;;; test-telega-bot-agent.el --- ERT tests for telega-bot-agent.el -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'telega-bot-agent)

(cl-defstruct (tb-test-asq-item (:constructor tb-test-asq-item--make))
  id status args response outcome directory)

(ert-deftest telega-bot-agent/shells-ask-and-immediate-dispatch ()
  "Test `/shells', `/ask' immediate dispatch, and done hook chunked pushback."
  (let* ((telega-bot-registry nil)
         (telega-bot--contexts (make-hash-table :test #'equal))
         (telega-bot--callback-tokens (make-hash-table :test #'equal))
         (telega-bot--asq-item-origins (make-hash-table :test #'equal))
         (telega-bot--shell-message-routes (make-hash-table :test #'equal))
         (telega-bot-agent--hooks-installed nil)
         (agent-shell-queue-item-done-hook nil)
         (telega-bot-message-interceptors nil)
         (shell-buf (generate-new-buffer "*agent-test-shell*"))
         (bot (telega-bot-create :name "AgentBot" :allowed-users '(10) :active t))
         (items nil)
         (dispatched-next nil)
         (sent nil)
         (next-msg-id 100))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers) (lambda () (list shell-buf)))
                  ((symbol-function 'agent-shell-queue--buffer-busy-p) (lambda (_b) nil))
                  ((symbol-function 'agent-shell-queue-session-paused-p) (lambda () nil))
                  ((symbol-function 'agent-shell-queue-list-items)
                   (lambda (&optional _b _st) items))
                  ((symbol-function 'agent-shell-queue-add)
                   (lambda (prompt buf &optional _bg _db _da from-id)
                     (let ((it (tb-test-asq-item--make
                                :id (format "it-%s" (or from-id "1"))
                                :status 'active
                                :args prompt
                                :directory (buffer-local-value 'default-directory buf))))
                       (push (cons (buffer-name buf) it) items)
                       it)))
                  ((symbol-function 'agent-shell-queue--send-next-for-buffer)
                   (lambda (buf) (push (buffer-name buf) dispatched-next)))
                  ((symbol-function 'agent-shell-queue-item-id) #'tb-test-asq-item-id)
                  ((symbol-function 'agent-shell-queue-item-status) #'tb-test-asq-item-status)
                  ((symbol-function 'agent-shell-queue-item-args) #'tb-test-asq-item-args)
                  ((symbol-function 'agent-shell-queue-item-response) #'tb-test-asq-item-response)
                  ((symbol-function 'agent-shell-queue-item-outcome) #'tb-test-asq-item-outcome)
                  ((symbol-function 'agent-shell-queue-item-directory) #'tb-test-asq-item-directory)
                  ((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
                  ((symbol-function 'telega-server--call)
                   (lambda (payload &optional cb _cmd)
                     (cl-incf next-msg-id)
                     (push payload sent)
                     (when cb (funcall cb (list :id next-msg-id)))))
                  ((symbol-function 'telega-server--send) #'ignore))
          (telega-bot-agent-register-routes bot)

          ;; 1. /shells lists and selects shell
          (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                     :message (:id 1 :chat_id 20 :message_thread_id 9
                                               :sender_id (:user_id 10)
                                               :content (:@type "messageText" :text (:text "/shells")))))
          (let* ((rows (plist-get (plist-get (car sent) :reply_markup) :rows))
                 (sel-data (decode-coding-string
                            (base64-decode-string
                             (plist-get (plist-get (aref (aref rows 0) 0) :type) :data))
                            'utf-8)))
            (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                       :id "q1" :chat_id 20 :message_id 10 :sender_user_id 10
                                       :payload (:@type "callbackQueryPayloadData"
                                                 :data ,(base64-encode-string sel-data t))))
            (should (equal (telega-bot-context-shell (telega-bot-context-get 10 20))
                           (buffer-name shell-buf))))

          ;; 2. /ask enqueues and immediately calls send-next-for-buffer
          (setq sent nil)
          (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                     :message (:id 2 :chat_id 20 :message_thread_id 9
                                               :sender_id (:user_id 10)
                                               :content (:@type "messageText"
                                                         :text (:text "/ask run tests")))))
          (should (equal dispatched-next (list (buffer-name shell-buf))))
          (should (= (length items) 1))

          ;; 3. Item completion delivers chunked (>4096) response to origin chat/thread
          (setq sent nil)
          (let ((done-item (cdr (car items))))
            (setf (tb-test-asq-item-status done-item) 'done
                  (tb-test-asq-item-outcome done-item) 'success
                  (tb-test-asq-item-response done-item) (make-string 5000 ?x))
            (run-hook-with-args 'agent-shell-queue-item-done-hook
                                (buffer-name shell-buf) done-item)
            (should (= (length sent) 2))
            (let* ((last-payload (car sent))
                   (topic (plist-get last-payload :topic_id)))
              (should (equal (plist-get topic :message_thread_id) 9))
              ;; 4. Replying to delivered output message queues follow-up with :from-id
              (let ((delivered-msg-id next-msg-id))
                (setq sent nil)
                (telega-bot-dispatch
                 bot `(:@type "updateNewMessage"
                       :message (:id 3 :chat_id 20 :message_thread_id 9
                                 :sender_id (:user_id 10)
                                 :reply_to (:@type "messageReplyToMessage"
                                            :message_id ,delivered-msg-id)
                                 :content (:@type "messageText"
                                           :text (:text "follow up")))))
                (should (= (length items) 2))
                (should (equal (tb-test-asq-item-args (cdr (car items))) "follow up"))
                (should (equal (tb-test-asq-item-id (cdr (car items))) "it-it-1"))))))
      (when (buffer-live-p shell-buf) (kill-buffer shell-buf)))))

(ert-deftest telega-bot-agent/steer-pipe-and-resurrection ()
  "Test `/steer', `/pipe' mode pass-through + `/done', and dead shell resurrection."
  (let* ((telega-bot-registry nil)
         (telega-bot--contexts (make-hash-table :test #'equal))
         (telega-bot--callback-tokens (make-hash-table :test #'equal))
         (telega-bot--asq-item-origins (make-hash-table :test #'equal))
         (telega-bot--shell-message-routes (make-hash-table :test #'equal))
         (telega-bot-agent--hooks-installed nil)
         (agent-shell-queue-item-done-hook nil)
         (telega-bot-message-interceptors nil)
         (shell-buf (generate-new-buffer "*agent-steer*"))
         (resurrected-buf (generate-new-buffer "*agent-resurrected*"))
         (running-item (tb-test-asq-item--make :id "run-1" :status 'running :args "work"))
         (bot (telega-bot-create :name "SteerBot" :allowed-users '(10) :active t))
         interjected
         queued)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-queue--buffer-busy-p) (lambda (_b) nil))
                  ((symbol-function 'agent-shell-queue-session-paused-p) (lambda () nil))
                  ((symbol-function 'agent-shell-queue-list-items)
                   (lambda (&optional _b st)
                     (when (eq st 'running)
                       (list (cons (buffer-name shell-buf) running-item)))))
                  ((symbol-function 'agent-shell-queue-interjection-begin)
                   (lambda (id force) (push (list 'begin id force) interjected)))
                  ((symbol-function 'agent-shell-queue-interjection-submit)
                   (lambda (id txt) (push (list 'submit id txt) interjected)))
                  ((symbol-function 'agent-shell-queue-add)
                   (lambda (prompt buf &rest _)
                     (let ((it (tb-test-asq-item--make :id "p-1" :args prompt)))
                       (push (cons (buffer-name buf) it) queued)
                       it)))
                  ((symbol-function 'agent-shell-queue--send-next-for-buffer) #'ignore)
                  ((symbol-function 'agent-shell-queue--resurrect-shell)
                   (lambda (_name _dir) resurrected-buf))
                  ((symbol-function 'agent-shell-queue-item-id) #'tb-test-asq-item-id)
                  ((symbol-function 'agent-shell-queue-item-status) #'tb-test-asq-item-status)
                  ((symbol-function 'agent-shell-queue-item-args) #'tb-test-asq-item-args)
                  ((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
                  ((symbol-function 'telega-server--call)
                   (lambda (_p &optional cb _c) (when cb (funcall cb '(:id 50)))))
                  ((symbol-function 'telega-server--send) #'ignore))
          (telega-bot-agent-register-routes bot)
          (telega-bot-context-set 10 20 :shell shell-buf)

          ;; /steer forces interjection begin + submit
          (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                     :message (:id 1 :chat_id 20 :sender_id (:user_id 10)
                                               :content (:@type "messageText" :text (:text "/steer focus")))))
          (should (equal (reverse interjected)
                         '((begin "run-1" t) (submit "run-1" "focus"))))

          ;; /pipe forwards non-slash text, passes slash commands, exits on /done
          (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                     :message (:id 2 :chat_id 20 :sender_id (:user_id 10)
                                               :content (:@type "messageText" :text (:text "/pipe")))))
          (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                     :message (:id 3 :chat_id 20 :sender_id (:user_id 10)
                                               :content (:@type "messageText" :text (:text "piped prompt")))))
          (should (equal (tb-test-asq-item-args (cdr (car queued))) "piped prompt"))
          (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                     :message (:id 4 :chat_id 20 :sender_id (:user_id 10)
                                               :content (:@type "messageText" :text (:text "/done")))))
          (should-not (telega-bot-get-state bot 10 20))

          ;; Dead shell reply resurrection
          (telega-bot-agent--record-route
           20 999 '(:type shell :shell "*dead-shell*" :item-id "old-1" :directory "/tmp"))
          (telega-bot-dispatch bot '(:@type "updateNewMessage"
                                     :message (:id 5 :chat_id 20 :sender_id (:user_id 10)
                                               :reply_to (:@type "messageReplyToMessage" :message_id 999)
                                               :content (:@type "messageText" :text (:text "revive")))))
          (should (equal (car (car queued)) (buffer-name resurrected-buf))))
      (when (buffer-live-p shell-buf) (kill-buffer shell-buf))
      (when (buffer-live-p resurrected-buf) (kill-buffer resurrected-buf)))))

(cl-defstruct (tb-test-hitl-q (:constructor tb-test-hitl-q--make))
  id prompt kind options default-value status target)

(ert-deftest telega-bot-agent/hitl-bridge-all-kinds-and-sync ()
  "Test HITL single-choice <= 64B tokens, multi-choice, text reply, and sync cleanup."
  (let* ((telega-bot-registry nil)
         (telega-bot--contexts (make-hash-table :test #'equal))
         (telega-bot--callback-tokens (make-hash-table :test #'equal))
         (telega-bot--asq-item-origins (make-hash-table :test #'equal))
         (telega-bot--shell-message-routes (make-hash-table :test #'equal))
         (telega-bot--hitl-messages (make-hash-table :test #'equal))
         (telega-bot--hitl-multi-state (make-hash-table :test #'equal))
         (telega-bot-agent-hitl-targets nil)
         (telega-bot-agent--hooks-installed nil)
         (hitl-on-question-created-functions nil)
         (hitl-on-question-answered-functions nil)
         (hitl-on-question-cancelled-functions nil)
         (agent-shell-queue-item-done-hook nil)
         (telega-bot-message-interceptors nil)
         (bot (telega-bot-create :name "HitlBot" :allowed-users '(10) :active t))
         (long-opt (make-string 120 ?A))
         (q-single (tb-test-hitl-q--make
                    :id "hitl-1" :prompt "Pick long option" :kind :single-choice
                    :options (list long-opt "short") :status 'pending))
         (q-multi (tb-test-hitl-q--make
                   :id "hitl-2" :prompt "Select flags" :kind :multi-choice
                   :options '("lint" "test" "docs") :status 'pending))
         (q-num (tb-test-hitl-q--make
                 :id "hitl-3" :prompt "Retry count?" :kind :number :status 'pending))
         answers
         removed-markups
         sent
         (msg-seq 200))
    (cl-letf (((symbol-function 'hitl-question-id) #'tb-test-hitl-q-id)
              ((symbol-function 'hitl-question-prompt) #'tb-test-hitl-q-prompt)
              ((symbol-function 'hitl-question-kind) #'tb-test-hitl-q-kind)
              ((symbol-function 'hitl-question-options) #'tb-test-hitl-q-options)
              ((symbol-function 'hitl-question-default-value) #'tb-test-hitl-q-default-value)
              ((symbol-function 'hitl-question-status) #'tb-test-hitl-q-status)
              ((symbol-function 'hitl-question-target) #'tb-test-hitl-q-target)
              ((symbol-function 'hitl-list-pending) (lambda () (list q-single q-multi q-num)))
              ((symbol-function 'agent-shell-ask-answer)
               (lambda (id resp) (push (cons id resp) answers)))
              ((symbol-function 'telega-chat-get) (lambda (id) (list :id id)))
              ((symbol-function 'telega-server--call)
               (lambda (payload &optional cb _cmd)
                 (cl-incf msg-seq)
                 (push payload sent)
                 (when cb (funcall cb (list :id msg-seq)))))
              ((symbol-function 'telega-server--send)
               (lambda (payload &optional _cmd)
                 (when (equal (plist-get payload :@type) "editMessageReplyMarkup")
                   (push payload removed-markups)))))
      (telega-bot-agent-register-routes bot)
      (telega-bot-agent-register-hitl-target :bot bot :chat-id 20 :thread-id 7)

      ;; 1. Single-choice with 120-char option uses <= 64-byte token & answers with full option
      (run-hook-with-args 'hitl-on-question-created-functions q-single)
      (let* ((rows (plist-get (plist-get (car sent) :reply_markup) :rows))
             (opt1-data (decode-coding-string
                         (base64-decode-string
                          (plist-get (plist-get (aref (aref rows 0) 0) :type) :data))
                         'utf-8)))
        (should (<= (string-bytes opt1-data) 64))
        (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                   :id "q1" :chat_id 20 :message_id ,msg-seq :sender_user_id 10
                                   :payload (:@type "callbackQueryPayloadData"
                                             :data ,(base64-encode-string opt1-data t))))
        (should (equal (car answers) (cons "hitl-1" long-opt))))

      ;; 2. Multi-choice toggles and submits list of selected values
      (setq sent nil answers nil)
      (telega-bot-agent-send-question bot 20 q-multi 7 10)
      (let* ((rows (plist-get (plist-get (car sent) :reply_markup) :rows))
             (opt0-data (decode-coding-string
                         (base64-decode-string
                          (plist-get (plist-get (aref (aref rows 0) 0) :type) :data))
                         'utf-8)))
        (setq sent nil)
        (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                   :id "q2" :chat_id 20 :message_id ,msg-seq :sender_user_id 10
                                   :payload (:@type "callbackQueryPayloadData"
                                             :data ,(base64-encode-string opt0-data t))))
        (let* ((rows2 (plist-get (plist-get (car sent) :reply_markup) :rows))
               (submit-btn (aref (aref rows2 3) 0))
               (submit-data (decode-coding-string
                             (base64-decode-string
                              (plist-get (plist-get submit-btn :type) :data))
                             'utf-8)))
          (should (string-equal (plist-get submit-btn :text) "Submit (1)"))
          (telega-bot-dispatch bot `(:@type "updateNewCallbackQuery"
                                     :id "q3" :chat_id 20 :message_id ,msg-seq :sender_user_id 10
                                     :payload (:@type "callbackQueryPayloadData"
                                               :data ,(base64-encode-string submit-data t))))
          (should (equal (car answers) '("hitl-2" "lint")))))

      ;; 3. Number question answered via Telegram reply & local answer removes keyboard
      (setq sent nil answers nil)
      (telega-bot-agent-send-question bot 20 q-num 7 10)
      (let ((num-msg-id msg-seq))
        (telega-bot-dispatch bot `(:@type "updateNewMessage"
                                   :message (:id 300 :chat_id 20 :message_thread_id 7
                                             :sender_id (:user_id 10)
                                             :reply_to (:@type "messageReplyToMessage"
                                                        :message_id ,num-msg-id)
                                             :content (:@type "messageText" :text (:text "3")))))
        (should (equal (car answers) '("hitl-3" . 3)))
        (setq removed-markups nil)
        (run-hook-with-args 'hitl-on-question-answered-functions q-num 3)
        (should (seq-some (lambda (m) (equal (plist-get m :message_id) num-msg-id))
                          removed-markups))))))

(provide 'test-telega-bot-agent)
;;; test-telega-bot-agent.el ends here
