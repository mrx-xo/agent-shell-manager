;;; agent-shell-manager-test.el --- Tests for agent-shell-manager -*- lexical-binding: t; -*-

;; Run from the repository root, with agent-shell, shell-maker and acp on
;; the load path:
;;
;;   emacs --batch -L . -L <agent-shell> -L <shell-maker> -L <acp> \
;;     -l test/agent-shell-manager-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'cl-lib)
(require 'agent-shell-manager)

;;; Status mapping (pure)

(ert-deftest agent-shell-manager-status-killed-when-shell-process-dead ()
  (should (equal (agent-shell-manager--status-from
                  :shell-alive nil :agent-dead nil :initialized t
                  :status 'ready :session t)
                 "killed")))

(ert-deftest agent-shell-manager-status-killed-when-agent-process-dead ()
  (should (equal (agent-shell-manager--status-from
                  :shell-alive t :agent-dead t :initialized t
                  :status 'ready :session t)
                 "killed")))

(ert-deftest agent-shell-manager-status-initializing-before-init-finished ()
  (should (equal (agent-shell-manager--status-from
                  :shell-alive t :agent-dead nil :initialized nil
                  :status 'ready :session nil)
                 "initializing")))

(ert-deftest agent-shell-manager-status-maps-public-status ()
  (dolist (case '((blocked t "waiting")
                  (busy t "working")
                  (ready t "ready")
                  (ready nil "unknown")))
    (should (equal (agent-shell-manager--status-from
                    :shell-alive t :agent-dead nil :initialized t
                    :status (nth 0 case) :session (nth 1 case))
                   (nth 2 case)))))

;;; Model and mode names through the public config-option API

(defconst agent-shell-manager-test--model-option
  '((:id . "model") (:category . "model") (:current-value . "fable")
    (:options ((:value . "opus") (:name . "Opus 5.5"))
              ((:value . "fable") (:name . "Fable 5.2")))))

(ert-deftest agent-shell-manager-option-name-reads-current-choice ()
  (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) t))
            ((symbol-function 'agent-shell-config-option)
             (lambda (&rest _) agent-shell-manager-test--model-option)))
    (should (equal (agent-shell-manager--option-name (current-buffer) "model")
                   "Fable 5.2"))))

(ert-deftest agent-shell-manager-option-name-falls-back-to-value ()
  "A current value missing from the options list is shown as-is."
  (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) t))
            ((symbol-function 'agent-shell-config-option)
             (lambda (&rest _)
               '((:current-value . "custom-model") (:options)))))
    (should (equal (agent-shell-manager--option-name (current-buffer) "model")
                   "custom-model"))))

(ert-deftest agent-shell-manager-option-name-nil-when-unavailable ()
  "Not initialized, no such option, or an API error all give nil."
  (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) nil))
            ((symbol-function 'agent-shell-config-option)
             (lambda (&rest _) (error "Should not be called"))))
    (should-not (agent-shell-manager--option-name (current-buffer) "model")))
  (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) t))
            ((symbol-function 'agent-shell-config-option) (lambda (&rest _) nil)))
    (should-not (agent-shell-manager--option-name (current-buffer) "model")))
  (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) t))
            ((symbol-function 'agent-shell-config-option)
             (lambda (&rest _) (error "Several options share category"))))
    (should-not (agent-shell-manager--option-name (current-buffer) "model"))))

;;; "Needs you" column and filter

(ert-deftest agent-shell-manager-default-attention-flags-waiting ()
  "Without a configured source, only chats waiting on permissions need you."
  (cl-letf (((symbol-function 'agent-shell-manager--get-status)
             (lambda (b) (if (eq b 'w) "waiting" "ready")))
            ((symbol-function 'agent-shell-manager--pending-permission-count)
             (lambda (_) 2)))
    (should (equal (agent-shell-manager--default-attention 'w)
                   '(0 . "waiting: approval (2)")))
    (should-not (agent-shell-manager--default-attention 'r))))

(ert-deftest agent-shell-manager-needs-group-orders-by-rank ()
  "The Needs me view keeps only chats that need you, in rank order."
  (let ((agent-shell-manager-attention-function
         (lambda (b) (pcase b ('a '(2 . "finished, unread"))
                       ('b '(0 . "waiting: approval"))
                       ('c nil)
                       ('d '(1 . "waiting: question"))))))
    (should (equal (mapcar #'car (agent-shell-manager--needs-entries
                                  (list (list 'a []) (list 'b []) (list 'c []) (list 'd []))))
                   '(b d a)))))

(ert-deftest agent-shell-manager-needs-cell-text ()
  (let ((agent-shell-manager-attention-function
         (lambda (b) (and (eq b 'a) '(0 . "1 waiting: approval")))))
    (should (equal (substring-no-properties (agent-shell-manager--needs-cell 'a))
                   "1 waiting: approval"))
    (should (equal (agent-shell-manager--needs-cell 'z) ""))))

;;; Process shutdown

;; The option-name tests cover vendor labels.  This case covers a distinct
;; contract: formatting mode IDs, including agents using legacy session state.
(defvar agent-shell-manager-mode-name-function)
(ert-deftest agent-shell-manager-mode-name-uses-mode-id ()
  (with-temp-buffer
    (let ((agent-shell-manager-mode-name-function
           (lambda (id) (and (equal id "agent-full-access") "full"))))
      (setq-local agent-shell--state
                  '((:session . ((:mode-id . "agent-full-access")))))
      (cl-letf (((symbol-function 'agent-shell-initialized-p) (lambda (&rest _) t))
                ((symbol-function 'agent-shell-config-option)
                 (lambda (&rest _)
                   '((:current-value . "agent-full-access")
                     (:options . (((:value . "agent-full-access")
                                   (:name . "Full access"))))))))
        (should (equal (agent-shell-manager--get-session-mode (current-buffer)) "full"))
        (let ((agent-shell-manager-mode-name-function nil))
          (should (equal (agent-shell-manager--get-session-mode (current-buffer))
                         "Full access"))))
      (cl-letf (((symbol-function 'agent-shell-config-option) (lambda (&rest _) nil)))
        (should (equal (agent-shell-manager--get-session-mode (current-buffer)) "full"))
        (setq agent-shell--state nil)
        (should (equal (agent-shell-manager--get-session-mode (current-buffer)) "-"))))))

;; Closest coverage: status-killed-when-agent-process-dead only tests status
;; mapping.  This regression needs real, separate ACP and comint processes
;; to catch sending EOF to the helper instead of stopping the agent.
(ert-deftest agent-shell-manager-kill-stops-agent-preserves-transcript ()
  (let* ((buffer (generate-new-buffer " *manager-kill-test*"))
         (client (acp-make-client :command "cat" :context-buffer buffer))
         (agent (make-process :name "manager-test-agent" :command '("cat")
                              :connection-type 'pipe :noquery t))
         (helper (make-process :name "manager-test-helper" :command '("cat")
                               :buffer buffer :connection-type 'pipe :noquery t))
         timers
         (schedule (symbol-function 'run-at-time)))
    (unwind-protect
        (progn
          (map-put! client :process agent)
          (with-current-buffer buffer
            (comint-mode)
            (setq-local agent-shell--state (list (cons :client client)))
            (insert (propertize "Protected transcript" 'read-only t
                                'front-sticky t))
            (set-marker (process-mark helper) (point-max)))
          (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () buffer))
                    ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                    ;; The manager UI isn't present in this batch test.
                    ((symbol-function 'agent-shell-manager-refresh) #'ignore)
                    ((symbol-function 'run-at-time)
                     (lambda (&rest args)
                       (let ((timer (apply schedule args)))
                         (push timer timers)
                         timer))))
            (agent-shell-manager-kill)
            (let ((deadline (+ (float-time) 2)))
              (while (and (process-live-p agent) (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (should-not (process-live-p agent))
            (should (process-live-p helper))
            (should (agent-shell-manager--agent-dead-p buffer))
            (should (buffer-live-p buffer))
            (with-current-buffer buffer
              (should (equal (buffer-string) "Protected transcript")))))
      (mapc #'cancel-timer timers)
      (dolist (process (list agent helper))
        (set-process-sentinel process #'ignore)
        (delete-process process))
      (kill-buffer buffer))))

;;; agent-shell-manager-test.el ends here
