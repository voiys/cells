;;;; relay-test.lisp --- a second process on the machine: the relay (nodecode#169).
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; One image plays both processes. The owner is a real bridge on an
;;;; ephemeral port, which needs no *BRIDGE*: its acceptor closes over its own
;;;; record. The second process is OPEN-BRIDGE on that same port, which finds
;;;; it served and relays. The fake extension polls the owner, so it names
;;;; its secret and Origin itself: *BRIDGE* is the relay, which has neither.

(in-package #:nodecode.test)

(defmacro with-owner ((port-var owner-var &key (secret '(chrome::make-bridge-secret))) &body body)
  "BODY with OWNER-VAR a bridge on an ephemeral port, PORT-VAR (the one
bound, else a fresh one), playing the process that serves it."
  `(with-saved-globals ((chrome::*browser-installed-p*
                         (lambda (id) (declare (ignore id)) t))
                        (chrome::*browser-running-p*
                         (lambda (id) (declare (ignore id)) t))
                        (chrome::*extension-profile-status*
                         (lambda (id) (declare (ignore id)) nil)))
     (let* ((,port-var (or ,port-var (temp-gateway-port)))
            (,owner-var (chrome::start-bridge :port ,port-var :version "0.15.51.6" :secret ,secret)))
       (nlk:with-cleanup ((chrome::stop-bridge ,owner-var))
         ,@body))))

(defmacro with-relay ((relay-var port secret &key (browser "chrome")) &body body)
  "BODY with RELAY-VAR the second process's OPEN-BRIDGE on PORT, as
*BRIDGE*, preferring BROWSER; closed on unwind."
  `(with-saved-globals (chrome::*bridge*)
     (let ((,relay-var (chrome::open-bridge :port ,port :secret ,secret :version "0.15.51.6"
                                            :browser ,browser)))
       (nlk:with-cleanup ((chrome::stop-bridge ,relay-var) (chrome::close-bridge))
         (setf chrome::*bridge* ,relay-var)
         ,@body))))

(defun owner-extension (port owner handler &key instance browser)
  "START-FAKE-EXTENSION polling OWNER on PORT with OWNER's secret."
  (start-fake-extension port handler :secret (chrome::bridge-secret owner)
                        :origin +fake-origin+ :instance instance :browser browser))

(deftest chrome-cell-relay-two-profiles-are-refused-and-reported ()
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil))
      (with-owner (port owner)
        (with-relay (relay port (chrome::bridge-secret owner))
          (with-cell-stop ((owner-extension port owner #'echo-handler :instance "a"))
            (is (equal "tab.list" (nlk:json-value (chrome::bridge-send relay "tab.list" nil :timeout 5)
                                                  :text "action")))
            (with-cell-stop ((owner-extension port owner #'echo-handler :instance "b"))
              (is (await () (eql 2 (chrome::profile-count owner))))
              (is-present (condition (signals-error chrome:chrome-command-failed
                                       (chrome::bridge-send relay "tab.list" nil :timeout 5)))
                "a relayed send refuses while two profiles poll the owner"
                (is (search "2 Chrome profiles run 'Nodecode Chrome Connector'"
                            (princ-to-string condition)))
                (is (search "chrome://extensions" (princ-to-string condition))))
              (let ((text (chrome:status)))
                (is (search "served by another process; this one relays" text))
                (is (search "2 Chrome profiles run the extension" text))
                (is (not (search "extension: connected" text))))
              (let ((line (chrome::connection-line)))
                (is (search "relayed through the process serving" line))
                (is (search "2 Chrome profiles run the extension" line))))
            (is (await () (eql 1 (chrome::profile-count owner))))
            (is (search "extension: connected" (chrome:status)))
            (is (search "extension connected" (chrome::connection-line)))
            (is (equal "tab.list" (nlk:json-value (chrome::bridge-send relay "tab.list" nil :timeout 5)
                                                  :text "action")))))))))

(deftest chrome-cell-relay-sends-through-the-owner ()
  (let ((port nil))
    (with-owner (port owner)
      (with-relay (relay port (chrome::bridge-secret owner))
        (is (chrome::relay-p relay) "a served port: the second process relays")
        ;; Nothing polls yet: the owner's own timeout, in the owner's words.
        (is-present (condition (signals-error chrome:chrome-timeout
                                 (chrome::bridge-send relay "tab.list" nil :timeout 0.5)))
          "a relayed send times out as the owner's does"
          (is (search "not polling" (princ-to-string condition))))
        (with-cell-stop ((owner-extension port owner #'echo-handler))
          (let ((result (chrome::bridge-send relay "tab.list" (nlk:json-object "k" "v") :timeout 10)))
            (is (equal (nlk:json-value result :text "action") "tab.list"))
            (is (equal (nlk:json-value result :text "params" "k") "v")))
          ;; The model's verbs, as a session of the second process calls them.
          (is (search "\"tab.list\"" (chrome:send "tab.list")))
          (let ((text (chrome:status)))
            (is (search "served by another process; this one relays" text))
            (is (search "advertising extension 0.15.51.6" text))
            (is (search "extension: connected (Nodecode Chrome Connector fake" text)))
          (is (search "relayed through the process serving" (chrome::connection-line)))
          (is (search "extension connected" (chrome::connection-line))))))))

(deftest chrome-cell-relay-keeps-the-owners-failure-class ()
  (let ((port nil))
    (with-owner (port owner)
      (with-relay (relay port (chrome::bridge-secret owner))
        (with-cell-stop ((owner-extension port owner (lambda (command)
                                                       (declare (ignore command))
                                                       (values nil "boom"))))
          (is-present (condition (signals-error chrome:chrome-command-failed
                                   (chrome::bridge-send relay "page.click" nil :timeout 10)))
            "ok:false through the owner: CHROME-COMMAND-FAILED"
            (is (search "boom" (princ-to-string condition)))
            (is (search "page.click" (princ-to-string condition)))
            (is (not (search "page.click failed: page.click" (princ-to-string condition))))))))))

(deftest chrome-cell-relay-refused-secret-is-said-by-the-command ()
  ;; A bridge with another secret serves the port (pi-chrome, or a nodecode from
  ;; before the shared connector): no Chrome here, said where it is asked.
  (let ((port nil))
    (with-owner (port owner)
      (with-relay (relay port (chrome::make-bridge-secret))
        (with-cell-stop ((owner-extension port owner #'echo-handler))
          (is-present (condition (signals-error chrome:chrome-offline
                                   (chrome::bridge-send relay "tab.list" nil :timeout 5)))
            "the owner refuses this machine's secret: CHROME-OFFLINE"
            (is (search "refuses this machine's secret" (princ-to-string condition)))
            (is (search (princ-to-string port) (princ-to-string condition))))
          (is (search "refuses this machine's secret" (chrome:status)))
          (is (search "refuses this machine's secret" (chrome::connection-line)))
          (is (eq chrome::*bridge* relay) "a refusal is no takeover"))))))

(deftest chrome-cell-two-homes-share-one-connector-secret ()
  ;; Profiles are two homes on one machine; the connector folder, its secret and
  ;; its port are the machine's, so a gateway of another home serves or relays
  ;; without a secret refusal.
  (let ((port nil)
        (other (merge-pathnames "profiles/other/"
                                (uiop:ensure-directory-pathname nlk:*home*))))
    (ensure-directories-exist other)
    (let ((secret (chrome::bridge-token)))
      (with-owner (port owner :secret secret)
        (with-relay (relay port (let ((nlk:*home* other)) (chrome::bridge-token)))
          (is (equal secret (chrome::relay-secret relay)))
          (is (equal (let ((nlk:*home* other)) (chrome::extension-directory))
                     (chrome::extension-directory)))
          (with-cell-stop ((owner-extension port owner #'echo-handler))
            (is (equal "tab.list" (nlk:json-value (chrome::bridge-send relay "tab.list" nil
                                                                       :timeout 5)
                                                  :text "action")))))))))

(deftest chrome-cell-relay-takes-the-port-when-the-owner-exits ()
  (with-saved-globals ((chrome::*reclaim-seconds* 0.1))
    (let ((port nil)
          (secret (chrome::make-bridge-secret)))
      (with-owner (port owner :secret secret)
        (with-relay (relay port secret)
          (sleep 0.4)
          (is (eq chrome::*bridge* relay) "while the owner serves, the relay relays")
          (chrome::stop-bridge owner)
          (is (await (:timeout 5) (chrome::bridge-p chrome::*bridge*)))
          (is (eql port (chrome::bridge-port chrome::*bridge*)))
          (is (chrome::relay-stopping-p relay) "the relay stood down")
          (is-values (status body) (bridge-http port :get "/status")
            (status eql 200) ((nlk:json-value body :text "mode") "server"))
          ;; The extension of the same home moves the commands here now.
          (with-cell-stop ((start-fake-extension port #'echo-handler :secret secret :origin +fake-origin+))
            (is (equal "tab.list" (nlk:json-value (chrome::bridge-send chrome::*bridge* "tab.list" nil
                                                                       :timeout 10)
                                                  :text "action")))))))))

(deftest chrome-cell-relay-send-takes-over-a-port-left-free ()
  ;; The watcher has not looked yet: the send that finds the owner gone takes the port.
  (with-saved-globals ((chrome::*reclaim-seconds* 600))
    (let ((port nil)
          (secret (chrome::make-bridge-secret)))
      (with-owner (port owner :secret secret)
        (with-relay (relay port secret)
          (chrome::stop-bridge owner)
          (with-cell-stop ((start-fake-extension port #'echo-handler :secret secret :origin +fake-origin+))
            (is (equal "tab.list" (nlk:json-value (chrome::bridge-send relay "tab.list" nil :timeout 10)
                                                  :text "action")))
            (is (chrome::bridge-p chrome::*bridge*))
            (is (eql port (chrome::bridge-port chrome::*bridge*)))))))))

(deftest chrome-cell-relay-targets-the-chosen-browser ()
  ;; The relay's preferred browser rides in POST /command and decides which of
  ;; the owner's pollers runs the command, even when the owner's own setting
  ;; differs; status on the relaying side names the browsers too.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil))
      (with-owner (port owner)
        (with-relay (relay port (chrome::bridge-secret owner) :browser "brave")
          (with-cell-stop ((owner-extension port owner (lambda (command)
                                                        (declare (ignore command))
                                                        (values t "chrome ran"))
                                         :instance "c1" :browser "chrome"))
            (with-cell-stop ((owner-extension port owner (lambda (command)
                                                          (declare (ignore command))
                                                          (values t "brave ran"))
                                           :instance "b1" :browser "brave"))
              (is (await () (eql 2 (chrome::profile-count owner))))
              (is (equal "brave ran" (chrome::bridge-send relay "tab.list" nil :timeout 5)))
              (let ((text (chrome:status))
                    (line (chrome::connection-line)))
                (is (search "browser Brave" text))
                (is (search "extension: connected (Brave (profile b1)); also polling: Chrome (profile c1)"
                            text))
                (is (search "extension connected (Brave (profile b1)); also polling: Chrome (profile c1)"
                            line)))
              (chrome::set-bridge-browser relay "chrome")
              (is (equal "chrome ran" (chrome::bridge-send relay "tab.list" nil :timeout 5)))
              (chrome::set-bridge-browser relay "edge")
              (is-present (condition (signals-error chrome:chrome-command-failed
                                       (chrome::bridge-send relay "tab.list" nil :timeout 5)))
                "Edge chosen on the relay while the owner has Chrome and Brave pollers"
                (is (search "Edge is not polling this bridge" (princ-to-string condition)))
                (is (search "polling instead: Brave (profile b1), Chrome (profile c1)"
                            (princ-to-string condition)))
                (is (search "/chrome browser brave" (princ-to-string condition))))
              (is (search "Edge is not polling this bridge" (chrome::connection-line)))
              (is (null (chrome::bridge-queue owner)) "a refused relayed send queues nothing"))))))))

(deftest chrome-cell-relay-two-profiles-of-chosen-browser-are-refused ()
  ;; Two Brave profiles relayed to an owner that also sees Chrome: Brave's
  ;; profiles are refused, and the relay's error names both Brave profiles.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil))
      (with-owner (port owner)
        (with-relay (relay port (chrome::bridge-secret owner) :browser "brave")
          (with-cell-stop ((owner-extension port owner #'echo-handler :instance "b1" :browser "brave"))
            (with-cell-stop ((owner-extension port owner #'echo-handler :instance "b2" :browser "brave"))
              (with-cell-stop ((owner-extension port owner #'echo-handler :instance "c1" :browser "chrome"))
                (is (await () (eql 3 (chrome::profile-count owner))))
                (is-present (condition (signals-error chrome:chrome-command-failed
                                         (chrome::bridge-send relay "tab.list" nil :timeout 5)))
                  "two Brave profiles relayed: refused naming Brave's profiles"
                  (is (search "2 Brave profiles run 'Nodecode Chrome Connector'"
                              (princ-to-string condition)))
                  (is (search "Brave (profile b1), Brave (profile b2)"
                              (princ-to-string condition))))
                (is (search "2 Brave profiles run the extension" (chrome::connection-line)))
                (is (search "extension: 2 Brave profiles run the extension" (chrome:status)))))))))))

(deftest chrome-cell-relay-carries-its-browser-on-takeover ()
  ;; When the owner exits, the relay becomes the bridge with its preferred
  ;; browser already set, so its next command targets the same browser.
  (with-saved-globals ((chrome::*reclaim-seconds* 0.1)
                       (chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil)
          (secret (chrome::make-bridge-secret)))
      (with-owner (port owner :secret secret)
        (with-relay (relay port secret :browser "brave")
          (chrome::stop-bridge owner)
          (is (await (:timeout 5) (chrome::bridge-p chrome::*bridge*)))
          (is (equal "brave" (chrome::bridge-browser chrome::*bridge*)))
          (with-cell-stop ((start-fake-extension port (lambda (command)
                                                        (declare (ignore command))
                                                        (values t "brave ran"))
                                           :secret secret :origin +fake-origin+
                                           :instance "b1" :browser "brave"))
            (is (equal "brave ran" (chrome::bridge-send chrome::*bridge* "tab.list" nil
                                                        :timeout 10)))))))))

(deftest chrome-cell-a-second-process-starts-and-relays (with-chrome-port (port))
  ;; nodecode#169: a port another process of this home serves is no refusal.
  ;; The cell starts, every session reads the manual, and Chrome works.
  (with-owner (port owner :secret (chrome::bridge-token))
    (with-cell-stop ((chrome-start "background" nil))
      (is (chrome::relay-p chrome::*bridge*) "the cell started, relaying")
      (is (equal chrome::+primer+ (nle:help :chrome)))
      (with-cell-stop ((owner-extension port owner #'echo-handler))
        (is (search "\"tab.list\"" (chrome:send "tab.list")))
        (is (search "relayed through the process serving" (slash-chrome "status" nil)))
        (is (search "extension connected" (slash-chrome "status" nil)))))
    (is (null chrome::*bridge*) "stop takes the relay down")
    (is-values (status) (bridge-http port :get "/status")
      (status eql 200))))

(deftest chrome-cell-relay-targets-a-profile-per-command ()
  ;; The profile rides in POST /command beside the browser: two Brave profiles
  ;; on the owner are each reachable by name, and switching browser targets
  ;; works in the same relay.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil))
      (with-owner (port owner)
        (with-relay (relay port (chrome::bridge-secret owner) :browser "brave")
          (with-cell-stop ((owner-extension port owner (lambda (command)
                                                        (declare (ignore command))
                                                        (values t "brave one"))
                                           :instance "b1" :browser "brave"))
            (with-cell-stop ((owner-extension port owner (lambda (command)
                                                          (declare (ignore command))
                                                          (values t "brave two"))
                                             :instance "b2" :browser "brave"))
              (with-cell-stop ((owner-extension port owner (lambda (command)
                                                            (declare (ignore command))
                                                            (values t "chrome ran"))
                                               :instance "c1" :browser "chrome"))
                (is (await () (eql 3 (chrome::profile-count owner))))
                (is (equal "brave two" (chrome::bridge-send relay "tab.list" nil :timeout 5
                                                             :profile "b2")))
                (is (equal "brave one" (chrome::bridge-send relay "tab.list" nil :timeout 5
                                                             :profile "b1")))
                (is (equal "chrome ran" (chrome::bridge-send relay "tab.list" nil :timeout 5
                                                              :browser "chrome")))
                (is-present (condition (signals-error chrome:chrome-command-failed
                                         (chrome::bridge-send relay "tab.list" nil :timeout 5)))
                  "untargeted relayed send still refuses two Brave profiles"
                  (is (search "2 Brave profiles" (princ-to-string condition))))
                (is (null (chrome::bridge-queue owner)))))))))))

(deftest chrome-cell-relay-forwards-once-it-stood-down ()
  ;; A relay object that stood down while *BRIDGE* is now the live bridge on
  ;; its port forwards a late send transparently.
  (with-saved-globals ((chrome::*reclaim-seconds* 0.1)
                       (chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil)
          (secret (chrome::make-bridge-secret)))
      (with-owner (port owner :secret secret)
        (with-relay (relay port secret :browser "brave")
          (chrome::stop-bridge owner)
          (is (await (:timeout 5) (chrome::bridge-p chrome::*bridge*)))
          (is (chrome::relay-stopping-p relay) "the relay stood down")
          (with-cell-stop ((start-fake-extension port (lambda (command)
                                                        (declare (ignore command))
                                                        (values t "brave two"))
                                           :secret secret :origin +fake-origin+
                                           :instance "b2" :browser "brave"))
            (is (equal "brave two" (chrome::bridge-send relay "tab.list" nil :timeout 10
                                                         :browser "brave" :profile "b2")) "forwards to the live bridge")))))))

(deftest chrome-cell-relay-send-survives-owner-exit-with-its-target ()
  ;; A send finds the owner gone and takes the port: the browser and profile
  ;; it carried are used for the command on the new local bridge.
  (with-saved-globals ((chrome::*reclaim-seconds* 600)
                       (chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil)
          (secret (chrome::make-bridge-secret)))
      (with-owner (port owner :secret secret)
        (with-relay (relay port secret :browser "brave")
          (chrome::stop-bridge owner)
          (with-cell-stop ((start-fake-extension port (lambda (command)
                                                        (declare (ignore command))
                                                        (values t "brave one"))
                                           :secret secret :origin +fake-origin+
                                           :instance "b1" :browser "brave"))
            (with-cell-stop ((start-fake-extension port (lambda (command)
                                                          (declare (ignore command))
                                                          (values t "brave two"))
                                             :secret secret :origin +fake-origin+
                                             :instance "b2" :browser "brave"))
              (is (equal "brave two" (chrome::bridge-send relay "tab.list" nil :timeout 10
                                                           :browser "brave" :profile "b2")))
              (is (chrome::bridge-p chrome::*bridge*))
              (is (await () (eql 2 (chrome::profile-count chrome::*bridge*)))))))))))

(deftest chrome-cell-relay-retries-a-send-once-when-takeover-was-lost ()
  ;; The owner drops the connection mid-command and another process still holds
  ;; the port, so takeover fails: the relay retries POST /command once against
  ;; the new owner.
  (with-saved-globals ((chrome::*reclaim-seconds* 600)
                       (chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil)
          (fails 0))
      (with-owner (port owner)
        (with-relay (relay port (chrome::bridge-secret owner))
          (with-cell-stop ((owner-extension port owner #'echo-handler))
            (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                        (if (and (eq method :post) (search "/command" url) (zerop fails))
                                            (progn (incf fails) (error 'usocket:connection-reset-error))
                                            (apply original method url args)))
              (is (equal "tab.list"
                         (nlk:json-value (chrome::bridge-send relay "tab.list" nil :timeout 5)
                                         :text "action")))
              (is (eql 1 fails) "the first POST broke and the retry succeeded")
              (is (eq chrome::*bridge* relay) "takeover was lost, the relay stays relaying"))))))))

(deftest chrome-cell-relay-owner-is-one-authenticated-status-get ()
  ;; RELAY-OWNER asks once, GET /status with the Bearer secret, and reads the
  ;; protocol-2 AUTHORIZED flag; no extra POST probe on a current owner.
  (let ((port nil))
    (with-owner (port owner)
      (let ((calls '()))
        (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                    (push (cons method url) calls)
                                    (apply original method url args))
          (with-relay (relay port (chrome::bridge-secret owner))
            (multiple-value-bind (status accepted) (chrome::relay-owner relay)
              (is (hash-table-p status))
              (is accepted "this home's secret is accepted")
              (is (eql 2 (nlk:json-value status :integer "protocol")))
              (is (eql 1 (count :get calls :key #'car)) "one GET /status")
              (is (zerop (count :post calls :key #'car)) "no POST probe")))))
      (let ((relay (chrome::open-bridge :port port :secret (chrome::make-bridge-secret))))
        (nlk:with-cleanup ((chrome::stop-bridge relay))
          (multiple-value-bind (status accepted) (chrome::relay-owner relay)
            (is (hash-table-p status))
            (is (not accepted) "another secret is not accepted")))))))

(deftest chrome-cell-relay-owner-without-routing-capabilities-fails-loudly ()
  ;; A newer relay talking to an older owner (no capabilities in /status) must
  ;; refuse a non-default browser or any profile instead of running the wrong
  ;; target silently.
  (let ((relay (chrome::%make-relay :port 17318 :secret (chrome::make-bridge-secret)
                                    :browser "brave"))
        (old (nlk:json-object "browser" "chrome" "protocol" 1)))
    (is (null (chrome::check-relay-target relay old "tab.list" "chrome" nil)))
    (is-present (condition (signals-error chrome:chrome-command-failed
                             (chrome::check-relay-target relay old "tab.list" "brave" nil)))
      "non-default browser on an old owner"
      (is (search "older build" (princ-to-string condition))))
    (is-present (condition (signals-error chrome:chrome-command-failed
                             (chrome::check-relay-target relay old "tab.list" "chrome" "p1")))
      "a profile target on an old owner"
      (is (search "profile routing" (princ-to-string condition))))))

(deftest chrome-cell-relay-set-browser-carries-across-takeover ()
  ;; SET-BRIDGE-BROWSER on a relay switches its preferred browser, and a later
  ;; takeover starts the local bridge on that switched browser.
  (with-saved-globals ((chrome::*reclaim-seconds* 0.1))
    (let ((port nil)
          (secret (chrome::make-bridge-secret)))
      (with-owner (port owner :secret secret)
        (with-relay (relay port secret :browser "chrome")
          (is (equal "brave" (chrome::set-bridge-browser relay "brave")))
          (is (equal "brave" (chrome::preferred-browser relay)))
          (chrome::stop-bridge owner)
          (is (await (:timeout 5) (not (chrome::relay-p chrome::*bridge*))))
          (is (chrome::bridge-p chrome::*bridge*) "takeover replaced the relay")
          (is (equal "brave" (chrome::bridge-browser chrome::*bridge*)) "switched browser survived takeover"))))))

(deftest chrome-cell-relay-in-flight-reset-takes-over-and-retries ()
  ;; The owner's connection drops mid-exchange: relay-send treats it as a
  ;; transport error, takes the port over itself and sends the command through
  ;; the new local bridge, keeping the browser and profile it carried.
  (with-saved-globals ((chrome::*reclaim-seconds* 600)
                       (chrome::*long-poll-seconds* 0.3)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil)
          (secret (chrome::make-bridge-secret))
          (fails 0))
      (with-owner (port owner :secret secret)
        (with-relay (relay port secret :browser "brave")
          (chrome::stop-bridge owner)
          (with-cell-stop ((start-fake-extension port (lambda (command)
                                                       (declare (ignore command))
                                                       (values t "after takeover"))
                                          :secret secret :origin +fake-origin+
                                          :instance "p1" :browser "brave"))
            (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                        (if (and (eq method :post) (search "/command" url)
                                                 (zerop fails))
                                            (progn (incf fails)
                                                   (error 'usocket:connection-reset-error))
                                            (apply original method url args)))
              (is (equal "after takeover"
                         (chrome::bridge-send relay "tab.list" nil :timeout 10
                                              :browser "brave" :profile "p1")))
              (is (eql 1 fails))
              (is (chrome::bridge-p chrome::*bridge*))
              (is (not (chrome::relay-p chrome::*bridge*))))))))))

(deftest chrome-cell-relay-set-browser-on-stale-relay-updates-live-bridge ()
  ;; A browser switch that captured the relay before takeover took *BRIDGE*
  ;; must still update the new live bridge on the same port (Blocker 5).
  (with-saved-globals ((chrome::*reclaim-seconds* 0.1))
    (let ((port nil)
          (secret (chrome::make-bridge-secret)))
      (with-owner (port owner :secret secret)
        (with-relay (relay port secret :browser "chrome")
          (chrome::stop-bridge owner)
          (is (await (:timeout 5) (chrome::bridge-p chrome::*bridge*)))
          (is (chrome::relay-stopping-p relay))
          (is (equal "chrome" (chrome::bridge-browser chrome::*bridge*)))
          (chrome::set-bridge-browser relay "brave")
          (is (equal "brave" (chrome::bridge-browser chrome::*bridge*)) "updating the superseded relay updates the live bridge too")
          (chrome::set-bridge-browser nil "edge")
          (is (equal "edge" (chrome::bridge-browser chrome::*bridge*)) "NIL updates current *bridge* under lock"))))))

(deftest chrome-cell-relay-capability-and-secret-checks-cover-default-and-retry ()
  ;; 1. Requesting default "chrome" against an older owner configured for Brave
  ;;    fails loudly instead of silently running in Brave.
  (let ((port nil))
    (with-owner (port owner)
      (with-relay (relay port (chrome::bridge-secret owner) :browser "chrome")
        (let ((old-brave (nlk:json-object "browser" "brave" "protocol" 1 "authorized" t)))
          (with-stubbed-fdefinition (chrome::relay-owner (r)
                                      (when r (values old-brave t)))
            (is-present (condition (signals-error chrome:chrome-command-failed
                                     (chrome::bridge-send relay "tab.list" nil :timeout 2)))
              "chrome target on an old Brave owner refuses loudly"
              (is (search "older build without browser routing" (princ-to-string condition)))))))))
  ;; 2. Against a wrong-secret owner with a profile target, refused secret wins
  ;;    (CHROME-OFFLINE) over missing profile capability (CHROME-COMMAND-FAILED).
  (let ((port nil))
    (with-owner (port owner)
      (with-relay (relay port (chrome::make-bridge-secret))
        (is-present (condition (signals-error chrome:chrome-offline
                                 (chrome::bridge-send relay "tab.list" nil :timeout 2 :profile "p1")))
          "wrong secret signals chrome-offline even with profile target"
          (is (search "refuses this machine's secret" (princ-to-string condition)))))))
  ;; 3. After a transport error and lost takeover, retry re-checks capabilities
  ;;    against the new owner before posting again.
  (with-saved-globals ((chrome::*reclaim-seconds* 600))
    (let ((port nil)
          (owner-calls 0)
          (post-calls 0))
      (with-owner (port owner)
        (with-relay (relay port (chrome::bridge-secret owner) :browser "brave")
          (let ((new-cap (nlk:json-object "browser" "chrome" "protocol" 2
                                          "capabilities" #("browser-routing" "profile-routing")
                                          "authorized" t))
                (old-owner (nlk:json-object "browser" "chrome" "protocol" 1 "authorized" t)))
            (with-stubbed-fdefinition (chrome::relay-owner (r)
                                        (incf owner-calls)
                                        (when r
                                          (if (= owner-calls 1)
                                              (values new-cap t)
                                              (values old-owner t))))
              (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                          (if (and (eq method :post) (search "/command" url))
                                              (progn (incf post-calls)
                                                     (error 'usocket:connection-reset-error))
                                              (apply original method url args)))
                (is-present (condition (signals-error chrome:chrome-command-failed
                                         (chrome::bridge-send relay "tab.list" nil :timeout 2
                                                              :browser "brave")))
                  "retry checks the new owner's capabilities before sending"
                  (is (search "older build without browser routing" (princ-to-string condition))))
                (is (eql 2 owner-calls) "status re-checked on retry")
                (is (eql 1 post-calls) "second POST never sent to incompatible new owner")))))))))

(deftest chrome-cell-relay-timeout-and-close-do-not-retry-and-warnings-pass ()
  ;; usocket:timeout-error maps to CHROME-TIMEOUT with no retry; close-bridge
  ;; mid-transport fails CHROME-OFFLINE without retrying; benign warnings pass.
  (with-saved-globals ((chrome::*reclaim-seconds* 600))
    (let ((port nil)
          (posts 0))
      (with-owner (port owner)
        (with-relay (relay port (chrome::bridge-secret owner))
          (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                      (if (and (eq method :post) (search "/command" url))
                                          (progn (incf posts) (error 'usocket:timeout-error))
                                          (apply original method url args)))
            (is (signals-error chrome:chrome-timeout
                  (chrome::bridge-send relay "tab.list" nil :timeout 2)))
            (is (eql 1 posts) "usocket:timeout-error never retries"))
          ;; A benign warning during post is not promoted to a fatal error.
          (with-cell-stop ((owner-extension port owner #'echo-handler))
            (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                        (when (and (eq method :post) (search "/command" url))
                                          (warn "harmless relay note"))
                                        (apply original method url args))
              (is (equal "tab.list"
                         (nlk:json-value
                          (handler-bind ((warning #'muffle-warning))
                            (chrome::bridge-send relay "tab.list" nil :timeout 5))
                          :text "action")))))
          ;; If close-bridge stops our relay during a transport error, bail offline.
          (setf posts 0)
          (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                      (if (and (eq method :post) (search "/command" url))
                                          (progn (incf posts)
                                                 (chrome::close-bridge)
                                                 (error 'usocket:connection-reset-error))
                                          (apply original method url args)))
            (is (signals-error chrome:chrome-offline
                  (chrome::bridge-send relay "tab.list" nil :timeout 2)))
            (is (eql 1 posts) "closed relay never retries")))))))

(deftest chrome-cell-relay-status-respects-targeted-profile (with-chrome-session (sid))
  (with-saved-globals ((chrome::*long-poll-seconds* 0.3)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((port nil))
      (with-owner (port owner)
        (with-relay (relay port (chrome::bridge-secret owner))
          (with-cell-stop ((owner-extension port owner #'echo-handler :instance "a" :browser "chrome"))
            (with-cell-stop ((owner-extension port owner #'echo-handler :instance "b" :browser "chrome"))
              (is (await () (eql 2 (chrome::profile-count owner))))
              (is (search "2 Chrome profiles run the extension" (chrome:status :session-id sid)))
              (chrome::set-session-profile sid "b")
              (let ((status (chrome:status :session-id sid))
                    (line (chrome::connection-line sid)))
                (is (search "extension: connected (Chrome (profile b)); also polling: Chrome (profile a)" status))
                (is (search "extension connected (Chrome (profile b)); also polling: Chrome (profile a)" line)))
              (chrome::set-session-profile sid "gone")
              (is (search "Chrome profile 'gone' is not polling" (chrome:status :session-id sid)))
              (is (search "Chrome profile 'gone' is not polling" (chrome::connection-line sid))))))))))
