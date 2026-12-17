;;;; bridge-test.lisp --- the HTTP bridge against a fake extension.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every test here drives a REAL acceptor on an ephemeral port with a Lisp
;;;; thread playing the extension's poll loop, so the wire contract the
;;;; vendored extension depends on — long-poll shape, version header, CORS,
;;;; result correlation, origin refusal — is proved byte for byte.

(in-package #:nodecode.test)

(nlk:access (bridge chrome::bridge))

(defun echo-handler (command)
  "The fake extension answering every command with its own action/params."
  (values t (nlk:json-object "action" (gethash "action" command)
                             "params" (gethash "params" command))))

(deftest chrome-cell-bridge-status-answers-while-idle ()
  (with-chrome-bridge (port bridge :version "0.15.46")
    (multiple-value-bind (status body) (bridge-http port :get "/status")
      (is (eql status 200))
      (is (equal (nlk:json-value body :text "version") "0.15.46"))
      (is (not (nlk:json-value body :boolean "connected")) "idle bridge is not connected")
      (is (eql (nlk:json-value body :integer "queuedCommands") 0))
      (is (equal (nlk:json-value body :text "url") (chrome::bridge-url bridge))))))

(deftest chrome-cell-bridge-long-poll-delivers-command-with-version ()
  (with-chrome-bridge (port bridge :version "0.15.46")
    (with-fake-extension (port #'echo-handler)
      (let ((result (chrome::bridge-send bridge "tab.version"
                                         (nlk:json-object "x" 1)
                                         :timeout 10)))
        (is (equal (nlk:json-value result :text "action") "tab.version"))
        (is (eql (nlk:json-value result :integer "params" "x") 1))
        (is (zerop (hash-table-count bridge.pending)))
        (is (null bridge.queue))
        (is (chrome::bridge-connected-p bridge) "a poll marks the bridge connected")
        (is (equal bridge.client-name "Nodecode Chrome Connector fake"))))
    ;; The poll response itself: header and body both carry the version.
    (with-saved-globals ((chrome::*long-poll-seconds* 0.2))
      (multiple-value-bind (status body headers)
          (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20probe" :origin +fake-origin+
                       :secret bridge.secret)
        (is (eql status 200))
        (is (equal (nlk:json-value body :text "type") "none"))
        (is (equal (nlk:json-value body :text "expectedExtensionVersion") "0.15.46"))
        (is (equal (gethash "x-pi-chrome-version" headers) "0.15.46"))
        (is (equal (gethash "access-control-allow-origin" headers) +fake-origin+))
        (is (equal (gethash "access-control-expose-headers" headers) "x-pi-chrome-version"))
        (is (equal (gethash "vary" headers) "origin"))))))

(deftest chrome-cell-bridge-refuses-foreign-origins (with-chrome-bridge (port bridge))
  (multiple-value-bind (status body) (bridge-http port :get "/next?name=x"
                                                  :origin "https://evil.example")
    (is (eql status 403))
    (is (equal (nlk:json-value body :text "error") "browser origin not allowed")))
  (is (eql 403 (bridge-http port :options "/result" :origin "https://evil.example")))
  (multiple-value-bind (status body headers)
      (bridge-http port :options "/result" :origin +fake-origin+)
    (is (eql status 200))
    (is (nlk:json-value body :boolean "ok"))
    (is (equal (gethash "access-control-allow-methods" headers) "GET,POST,OPTIONS"))
    (is (equal (gethash "access-control-allow-headers" headers) "content-type, authorization")))
  ;; A page's fetch with sec-fetch-site cross-site and no Origin is refused too.
  (is (eql 403 (bridge-http port :get "/next" :headers '(("sec-fetch-site" . "cross-site")))))
  ;; POST /command refuses anything that looks like a browser.
  (multiple-value-bind (status) (bridge-http port :post "/command" :origin +fake-origin+
                                             :body (nlk:json-object "action" "tab.list"))
    (is (eql status 403))))

(deftest chrome-cell-bridge-results-correlate-by-id (with-chrome-bridge (port bridge))
  ;; The fake extension answers each command with its own params so two
  ;; concurrent sends can be told apart; it also delays the first so the
  ;; second's result lands first.
  (with-fake-extension (port (lambda (command)
                               (let ((n (nlk:json-value command :integer "params" "n")))
                                 (when (eql n 1) (sleep 0.3))
                                 (values t (nlk:json-object "n" n)))))
    (let* ((results (make-array 2 :initial-element nil))
           (threads (loop for n from 1 to 2
                          collect (let ((n n))
                                    (nlk:spawn (format nil "sender-~d" n)
                                      (setf (aref results (1- n))
                                            (chrome::bridge-send
                                             bridge "page.probe"
                                             (nlk:json-object "n" n) :timeout 10)))))))
      (dolist (thread threads) (bt2:join-thread thread))
      (is (eql (nlk:json-value (aref results 0) :integer "n") 1))
      (is (eql (nlk:json-value (aref results 1) :integer "n") 2)))))

(deftest chrome-cell-bridge-unknown-result-id-is-404 (with-chrome-bridge (port bridge))
  (multiple-value-bind (status body)
      (bridge-http port :post "/result" :origin +fake-origin+ :secret bridge.secret
                   :body (nlk:json-object "id" "chrome-nope" "ok" t "result" 1))
    (is (eql status 404))
    (is (equal (nlk:json-value body :text "error") "unknown command id"))))

(deftest chrome-cell-bridge-error-result-signals-command-failed (with-chrome-bridge (port bridge))
  (with-fake-extension (port (lambda (command)
                               (declare (ignore command))
                               (values nil "boom")))
    (is-present (condition (signals-error chrome:chrome-command-failed
                             (chrome::bridge-send bridge "page.click"
                                                  (nlk:make-json-object)
                                                  :timeout 10)))
      "ok:false signals CHROME-COMMAND-FAILED"
      (is (search "boom" (princ-to-string condition)))
      (is (search "page.click" (princ-to-string condition))))))

(deftest chrome-cell-bridge-send-times-out-and-cleans-up (with-chrome-bridge (port bridge))
  (is-present (condition (signals-error chrome:chrome-timeout
                           (chrome::bridge-send bridge "tab.list" nil :timeout 0.3)))
    "no extension: CHROME-TIMEOUT"
    (is (search "not polling" (princ-to-string condition)))
    (is (search "last seen never" (princ-to-string condition))))
  (is (zerop (hash-table-count bridge.pending)) "timeout drains pending")
  (is (null bridge.queue) "timeout drains the queue")
  ;; Delivered but never answered: the other classification.
  (with-fake-extension (port (lambda (command)
                               (declare (ignore command))
                               (sleep 2)
                               (values t 1)))
    (let ((condition (signals-error chrome:chrome-timeout
                       (chrome::bridge-send bridge "tab.list" nil :timeout 0.5))))
      (is (and condition (search "received the command" (princ-to-string condition)))))))

(deftest chrome-cell-bridge-a-dead-poll-leaves-the-command-for-a-live-one
    (with-chrome-bridge (port bridge))
  ;; A Chrome killed or restarted mid-poll leaves its GET /next parked here up
  ;; to the long-poll deadline. The next command must wait for a live poll,
  ;; not go down the dead connection and time out as "received the command".
  (let* ((dead (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8)))
         (stream (usocket:socket-stream dead)))
    (write-sequence (sb-ext:string-to-octets
                     (format nil "GET /next?name=Nodecode%20Chrome%20Connector%20dead HTTP/1.1~a~aHost: 127.0.0.1~a~aAuthorization: Bearer ~a~a~a~a~a"
                             #\Return #\Linefeed #\Return #\Linefeed bridge.secret #\Return #\Linefeed
                             #\Return #\Linefeed)
                     :external-format :latin-1)
                    stream)
    (finish-output stream)
    (is (await () bridge.last-seen) "the dead poll reached the bridge")
    (usocket:socket-close dead))
  (let* ((result nil)
         (sender (nlk:spawn "chrome-sender"
                   (setf result (ignore-errors
                                 (chrome::bridge-send bridge "tab.list" nil :timeout 5))))))
    ;; Only the dead poll is parked when the command is queued, so it is woken first.
    (sleep 0.3)
    (with-fake-extension (port #'echo-handler)
      (bt2:join-thread sender))
    ;; The live poll ran the command the dead one was woken for.
    (is (equal (nlk:json-value result :text "action") "tab.list"))))

(deftest chrome-cell-bridge-a-foreign-poll-never-takes-a-command (with-chrome-bridge (port bridge))
  ;; Another extension on the port -- an old build still loaded from a release
  ;; folder, or pi's own -- is parked and named, never handed a command.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t "the foreign extension ran it"))
                          :name "Pi Chrome Connector abc")
      (is (await () (chrome::foreign-polling-p bridge)))
      (is (equal "Pi Chrome Connector abc" bridge.foreign-name))
      (is (equal "Pi Chrome Connector abc"
                 (nlk:json-value (nth-value 1 (bridge-http port :get "/status")) :text "foreignClient")))
      (is-present (condition (signals-error chrome:chrome-timeout
                               (chrome::bridge-send bridge "tab.list" nil :timeout 1)))
        "only a foreign extension polls: the send times out naming it"
        (is (search "'Pi Chrome Connector abc' polling instead of 'Nodecode Chrome Connector'"
                    (princ-to-string condition))))
      ;; Ours, polling beside it, gets the command.
      (with-fake-extension (port #'echo-handler)
        (is (equal "tab.list" (nlk:json-value (chrome::bridge-send bridge "tab.list" nil :timeout 5)
                                              :text "action")))))))

(deftest chrome-cell-bridge-two-profiles-are-refused-not-alternated (with-chrome-bridge (port bridge))
  ;; Two Chrome profiles that load the extension share its name and secret.
  ;; Each command would go to whichever polls first, and a tab id from one
  ;; profile's list is unknown to the other (cells#203): the bridge tells them
  ;; apart by ?instance= and refuses until one is left.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t "profile a"))
                          :instance "a")
      (is (equal "profile a" (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
      (is (eql 1 (chrome::profile-count bridge)))
      (with-fake-extension (port (lambda (command)
                                   (declare (ignore command))
                                   (values t "profile b"))
                            :instance "b")
        (is (await () (eql 2 (chrome::profile-count bridge))))
        (is (eql 2 (nlk:json-value (nth-value 1 (bridge-http port :get "/status"))
                                   :integer "chromeProfiles")))
        (is-present (condition (signals-error chrome:chrome-command-failed
                                 (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
          "two profiles poll: the send is refused, naming the fix"
          (is (search "2 Chrome profiles run 'Nodecode Chrome Connector'"
                      (princ-to-string condition)))
          (is (search "chrome://extensions" (princ-to-string condition))))
        (is (search "2 Chrome profiles run the extension" (chrome::connection-line)))
        (let ((text (chrome:status)))
          (is (search "2 Chrome profiles run the extension" text))
          (is (not (search "extension: connected" text))))
        (is (null bridge.queue) "a refused send queues nothing")
        (is (zerop (hash-table-count bridge.pending))))
      ;; Profile b gone: once its last poll ages out, a takes commands again.
      (is (await () (eql 1 (chrome::profile-count bridge))))
      (is (search "extension connected" (chrome::connection-line)))
      (is (search "extension: connected" (chrome:status)))
      (is (equal "profile a" (chrome::bridge-send bridge "tab.list" nil :timeout 5))))))

(deftest chrome-cell-bridge-body-is-utf8-and-capped (with-chrome-bridge (port bridge))
  (let ((label (format nil "caf~c ~c" (code-char 233) (code-char #x4e2d))))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t (nlk:json-object "label" label))))
      (let ((result (chrome::bridge-send bridge "page.snapshot" nil :timeout 10)))
        (is (equal (nlk:json-value result :text "label") label)))))
  ;; A body past the cap, sent whole: refused unread, so its id is never
  ;; looked up (read, it would answer 404, an unknown id). Declaring a length
  ;; the client never sends would not test the cap: the acceptor reads a body
  ;; to its declared end before it answers, so such a client waits out its
  ;; own timeout.
  (multiple-value-bind (status)
      (bridge-http port :post "/result" :origin +fake-origin+ :secret bridge.secret
                   :body (nlk:json-object "id" "x"
                                          "pad" (make-string chrome::+max-body-bytes+
                                                             :initial-element #\a)))
    (is (eql status 413))))

(deftest chrome-cell-bridge-command-route-round-trips-for-local-processes ()
  (with-chrome-bridge (port bridge)
    (with-fake-extension (port #'echo-handler)
      (multiple-value-bind (status body)
          (bridge-http port :post "/command" :secret bridge.secret
                       :body (nlk:json-object "action" "tab.list"
                                              "params" (nlk:json-object "k" "v")
                                              "timeoutMs" 5000))
        (is (eql status 200))
        (is (nlk:json-value body :boolean "ok"))
        (is (equal (nlk:json-value body :text "result" "action") "tab.list"))
        (is (equal (nlk:json-value body :text "result" "params" "k") "v"))))
    (multiple-value-bind (status body) (bridge-http port :post "/command" :secret bridge.secret
                                                    :body (nlk:json-object "params" 1))
      (is (eql status 400))
      (is (equal (nlk:json-value body :text "error") "Missing command action")))))

(deftest chrome-cell-bridge-a-command-moves-only-with-the-secret (with-chrome-bridge (port bridge))
  ;; cells#14: without the secret no process on the machine takes a command
  ;; off the queue, settles one, or posts one.
  (let* ((result nil)
         (sender (nlk:spawn "chrome-sender"
                   (setf result (ignore-errors
                                 (chrome::bridge-send bridge "tab.list" nil :timeout 10))))))
    (is (await () bridge.queue) "the command waits for a poll")
    ;; No secret, or a wrong one, from a local process or an extension's
    ;; Origin: "none" at once, with the version an old build reloads on.
    (dolist (args (list nil (list :origin +fake-origin+) (list :secret "0000")))
      (multiple-value-bind (status body headers)
          (apply #'bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20thief" args)
        (is (eql status 200))
        (is (equal "none" (nlk:json-value body :text "type")))
        (is (equal "unauthorized" (nlk:json-value body :text "reason")))
        (is (equal (gethash "x-pi-chrome-version" headers) bridge.version))))
    (is (= 1 (length bridge.queue)) "the command is still queued")
    (is (null bridge.extension-origin) "a refused poll pins nothing")
    (is (not (chrome::bridge-connected-p bridge)) "a secretless poll is not the extension")
    (is (chrome::unauthorized-polling-p bridge))
    ;; Delivered to the extension, the command settles only with the secret.
    (let ((id (nlk:json-value (nth-value 1 (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake"
                                                        :origin +fake-origin+ :secret bridge.secret))
                              :text "command" "id")))
      (is id)
      (is (eql 401 (bridge-http port :post "/result"
                                :body (nlk:json-object "id" id "ok" t "result" "forged"))))
      (is (eql 401 (bridge-http port :post "/result" :origin +fake-origin+ :secret "0000"
                                :body (nlk:json-object "id" id "ok" t "result" "forged"))))
      (is (eql 200 (bridge-http port :post "/result" :origin +fake-origin+ :secret bridge.secret
                                :body (nlk:json-object "id" id "ok" t "result" "real")))))
    (bt2:join-thread sender)
    (is (equal "real" result) "only the result carrying the secret settled it"))
  (is (eql 401 (bridge-http port :post "/command" :body (nlk:json-object "action" "tab.list"))))
  (is (eql 401 (bridge-http port :post "/command" :secret (reverse bridge.secret)
                            :body (nlk:json-object "action" "tab.list"))))
  (is (eql 401 (bridge-http port :post "/command" :headers (list (cons "authorization" bridge.secret))
                            :body (nlk:json-object "action" "tab.list"))) "the secret counts only as a Bearer"))

(deftest chrome-cell-bridge-a-secretless-extension-is-named-when-a-send-times-out
    (with-chrome-bridge (port bridge))
  ;; An install from before the secret that did not reload itself: the send's
  ;; error says what to do, instead of "not polling".
  (is (eql 200 (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20old"
                            :origin +fake-origin+)))
  (is-present (condition (signals-error chrome:chrome-timeout
                           (chrome::bridge-send bridge "tab.list" nil :timeout 0.3)))
    "only a secretless poll came: the timeout names it"
    (is (search "without this bridge's secret" (princ-to-string condition)))
    (is (search "chrome://extensions" (princ-to-string condition)))))

(deftest chrome-cell-bridge-another-extension-is-refused-even-with-the-secret ()
  (let ((other "chrome-extension://ponmlkjihgfedcbaponmlkjihgfedcba"))
    ;; Pinned up front, as the cell pins the extension loaded from its folder.
    (with-chrome-bridge (port bridge)
      (chrome::stop-bridge bridge)
      (setf bridge (chrome::start-bridge :port port :extension-origin +fake-origin+)
            chrome::*bridge* bridge)
      (with-saved-globals ((chrome::*long-poll-seconds* 0.2))
        (is (eql 403 (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake"
                                  :origin other :secret bridge.secret)))
        (is (eql 403 (bridge-http port :post "/result" :origin other :secret bridge.secret
                                  :body (nlk:json-object "id" "x" "ok" t))))
        (is (eql 200 (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake"
                                  :origin +fake-origin+ :secret bridge.secret)))))
    ;; Not pinned: the first Origin to authenticate holds it.
    (with-chrome-bridge (port bridge)
      (with-saved-globals ((chrome::*long-poll-seconds* 0.2))
        (is (eql 200 (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake"
                                  :origin +fake-origin+ :secret bridge.secret)))
        (is (equal +fake-origin+ bridge.extension-origin))
        (is (eql 403 (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake"
                                  :origin other :secret bridge.secret)))))))

(deftest chrome-cell-unpacked-extension-origin-is-chromes-id-for-the-folder ()
  ;; Chromium's own vector (components/crx_file/id_util_unittest.cc): "test".
  (is (equal "jpignaibiiemhngfjkcpokkamffknabf" (chrome::extension-id-for-path "test")))
  ;; GenerateIdForPath hashes the folder's absolute path, no trailing slash.
  #-win32
  (let ((folder (truename (uiop:temporary-directory))))
    (is (equal (format nil "chrome-extension://~a"
                       (chrome::extension-id-for-path
                        (string-right-trim "/" (uiop:native-namestring folder))))
               (chrome::unpacked-extension-origin folder)))))

(deftest chrome-cell-bridge-stop-fails-pending-and-closes-port (let ((outcome nil)))
  (with-chrome-bridge (port bridge)
    (let ((sender (bt2:make-thread
                   (lambda ()
                     (setf outcome
                           (handler-case
                               (progn (chrome::bridge-send bridge "tab.list" nil
                                                           :timeout 10)
                                      :returned)
                             (chrome:chrome-command-failed () :failed)
                             (chrome:chrome-timeout () :timeout)))))))
      (is (await () (plusp (hash-table-count
                             (chrome::bridge-pending bridge)))))
      (let ((started (get-internal-real-time)))
        (chrome::stop-bridge bridge)
        (bt2:join-thread sender)
        (is (< (- (get-internal-real-time) started)
               (* 3 internal-time-units-per-second))))
      (is (eq outcome :failed) "a pending send fails on stop")
      (setf bridge nil)
      (is (not (nle:await-port port :attempts 1)) "port closed after stop"))))

(deftest chrome-cell-bridge-probe-refuses-a-bound-port ()
  (let* ((port (temp-gateway-port))
         (holder (usocket:socket-listen "127.0.0.1" port :reuse-address t)))
    (nlk:with-cleanup ((usocket:socket-close holder))
      (is-present (condition (signals-error error (chrome::start-bridge :port port)))
        "start-bridge signals, never dies, on a bound port"
        (is (search (princ-to-string port) (princ-to-string condition)))
        (is (search "already bound" (princ-to-string condition)))))))

(defun listener-threads-for-port (port &aux (suffix (format nil ":~d" port)))
  "Every live hunchentoot listener thread bound to PORT — the thread that
outlives CLACK:STOP when nobody joins the handler that owns it."
  (remove-if-not (lambda (thread &aux (name (bt2:thread-name thread)))
                   (and (stringp name)
                        (uiop:string-prefix-p "hunchentoot-listener-" name)
                        (uiop:string-suffix-p name suffix)
                        (bt2:thread-alive-p thread)))
                 (bt2:all-threads)))

(deftest chrome-cell-bridge-stop-joins-the-acceptor ()
  ;; CLACK:STOP returns after a fixed sleep while hunchentoot's stop runs in
  ;; the dying handler thread; a process exit in that window reaps the
  ;; listener and handler in arbitrary order and prints a JOIN-THREAD-ERROR
  ;; backtrace (the Ctrl-C incident). STOP-BRIDGE must return only once the
  ;; acceptor is gone — proved by the threads, not by a settle sleep.
  (let* ((port (temp-gateway-port))
         (bridge (chrome::start-bridge :port port)))
    (is (= 1 (length (listener-threads-for-port port))) "one listener while live")
    (chrome::stop-bridge bridge)
    (is (null (listener-threads-for-port port)) "no listener the instant stop returns")
    (is (not (nle:await-port port :attempts 1)) "port refuses the instant stop returns")))

(deftest chrome-cell-bridge-commands-target-the-chosen-browser (with-chrome-bridge (port bridge))
  ;; Chrome and Brave poll the same bridge: each command reaches only the
  ;; chosen browser's poller, status names both, and a chosen browser that is
  ;; not polling refuses with what is and the fix.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t "chrome ran"))
                          :instance "c1" :browser "chrome")
      (with-fake-extension (port (lambda (command)
                                   (declare (ignore command))
                                   (values t "brave ran"))
                            :instance "b1" :browser "brave")
        (is (await () (eql 2 (length (chrome::live-profiles bridge)))))
        (chrome::set-bridge-browser bridge "brave")
        (is (equal "brave ran" (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
        (chrome::set-bridge-browser bridge "chrome")
        (is (equal "chrome ran" (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
        (multiple-value-bind (status body) (bridge-http port :get "/status")
          (is (eql status 200))
          (is (equal "chrome" (nlk:json-value body :text "browser")))
          (is (eql 2 (nlk:json-value body :integer "chromeProfiles")))
          (let ((browsers (nlk:json-value body :array "browsers"))
                (instances (nlk:json-value body :array "instances")))
            (is (equal '("brave" "chrome")
                       (map 'list (lambda (entry) (nlk:json-value entry :text "id")) browsers)))
            (is (equal "Brave" (nlk:json-value (aref browsers 0) :text "name")))
            (is (equal '("brave" "chrome")
                       (map 'list (lambda (entry) (nlk:json-value entry :text "browser")) instances)))))
        (let ((line (chrome::connection-line))
              (text (chrome:status)))
          (is (search "extension connected (Chrome (profile c1)); also polling: Brave (profile b1)"
                      line))
          (is (search "extension: connected (Chrome (profile c1)); also polling: Brave (profile b1)"
                      text)))
        (chrome::set-bridge-browser bridge "edge")
        (is-present (condition (signals-error chrome:chrome-command-failed
                                 (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
          "Edge chosen while Chrome and Brave poll: refused with the fix"
          (is (search "Edge is not polling this bridge" (princ-to-string condition)))
          (is (search "polling instead: Brave (profile b1), Chrome (profile c1)"
                      (princ-to-string condition)))
          (is (search "/chrome browser brave" (princ-to-string condition))))
        (is (search "Edge is not polling this bridge" (chrome::connection-line)))
        (is (search "extension: Edge is not polling this bridge" (chrome:status)))
        (is (null bridge.queue) "a refused send queues nothing")
        (is (zerop (hash-table-count bridge.pending)))))))

(deftest chrome-cell-bridge-two-profiles-of-chosen-browser-are-refused (with-chrome-bridge (port bridge))
  ;; Another browser polling is not a second Chrome profile: two profiles of
  ;; the chosen browser are refused naming that browser, while a command for
  ;; Brave still goes to Brave.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t "chrome one"))
                          :instance "c1" :browser "chrome")
      (with-fake-extension (port (lambda (command)
                                   (declare (ignore command))
                                   (values t "chrome two"))
                            :instance "c2" :browser "chrome")
        (with-fake-extension (port (lambda (command)
                                     (declare (ignore command))
                                     (values t "brave ran"))
                              :instance "b1" :browser "brave")
          (is (await () (eql 3 (length (chrome::live-profiles bridge)))))
          (is-present (condition (signals-error chrome:chrome-command-failed
                                   (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
            "two Chrome profiles poll: refused, naming Chrome's two profiles"
            (is (search "2 Chrome profiles run 'Nodecode Chrome Connector'"
                        (princ-to-string condition)))
            (is (search "Chrome (profile c1), Chrome (profile c2)"
                        (princ-to-string condition)))
            (is (not (search "Brave" (princ-to-string condition)))))
          (is (search "2 Chrome profiles run the extension (Chrome (profile c1), Chrome (profile c2))"
                      (chrome::connection-line)))
          (is (search "extension: 2 Chrome profiles run the extension" (chrome:status)))
          (chrome::set-bridge-browser bridge "brave")
          (is (equal "brave ran" (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
          (let ((text (chrome:status)))
            (is (search "extension: connected (Brave (profile b1)); also polling: Chrome (profile c1), Chrome (profile c2)"
                        text))))))))

(deftest chrome-cell-bridge-chosen-browser-not-polling-is-named (with-chrome-bridge (port bridge :browser "brave"))
  ;; A bridge started for Brave with only a Chrome poller: commands refuse at
  ;; once, naming Chrome as what polls and /chrome browser as the fix. With no
  ;; poller at all, the chosen browser's extension is said not polling (the
  ;; timeout class), and another browser's poller never receives the command.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (is-present (condition (signals-error chrome:chrome-timeout
                             (chrome::bridge-send bridge "tab.list" nil :timeout 0.3)))
      "nothing polls: timeout, not a wrong-browser refusal"
      (is (search "Brave extension is not polling" (princ-to-string condition))))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t "chrome ran"))
                          :instance "legacy" :browser "chrome")
      (is (await () (eql 1 (length (chrome::live-profiles bridge)))))
      (is-present (condition (signals-error chrome:chrome-command-failed
                               (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
        "Brave chosen, only Chrome polling"
        (is (search "Brave is not polling this bridge" (princ-to-string condition)))
        (is (search "polling instead: Chrome (profile legacy)" (princ-to-string condition)))
        (is (search "/chrome browser chrome" (princ-to-string condition))))
      (is (search "extension: Brave is not polling this bridge" (chrome:status)))
      (is (null bridge.queue)))))

(deftest chrome-cell-bridge-legacy-extension-without-browser-is-chrome (with-chrome-bridge (port bridge))
  ;; An extension build from before the browser handshake sends only
  ;; ?name=&instance=; the bridge records it as Chrome and drives it.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t "legacy ran"))
                          :instance "old-instance")
      (is (await () (eql 1 (length (chrome::live-profiles bridge)))))
      (is (equal "chrome" (second (first (chrome::live-profiles bridge)))))
      (is (equal "legacy ran" (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
      (let ((body (nth-value 1 (bridge-http port :get "/status"))))
        (is (equal "chrome" (nlk:json-value (aref (nlk:json-value body :array "instances") 0)
                                             :text "browser")))))))

(deftest chrome-cell-bridge-start-latch-unwind-stops-the-acceptor ()
  ;; A Ctrl-C during START-CELLS lands inside START-BRIDGE's acceptance
  ;; latch: the cell is not yet recorded as started, so STOP-CELLS never
  ;; sees this acceptor. The non-local exit must take the acceptor with it
  ;; instead of leaving it for image exit to reap.
  (let ((port (temp-gateway-port)))
    (with-stubbed-fdefinition (nle::http-answers-p (port &key attempts)
                               ;; The acceptor is live before the latch is abandoned, exactly
                               ;; as an interrupt mid-poll would find it.
                               (funcall original port)
                               (throw 'interrupted :interrupted))
      (is (eq :interrupted (catch 'interrupted (chrome::start-bridge :port port)))))
    (is (null (listener-threads-for-port port)) "no orphaned listener after the unwind")
    (is (not (nle:await-port port :attempts 1)) "port refuses after the unwind")))

(deftest chrome-cell-bridge-two-profiles-race-leaves-the-command-queued ()
  ;; A command enqueued for a single profile must not be taken after a second
  ;; profile of the same browser starts polling before a poll wakes (ttla
  ;; ChromeBridgeProfiles): it waits until one profile is live again.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.15)
                       (chrome::*profile-quiet-seconds* 5))
    (with-chrome-bridge (port bridge :browser "chrome")
      (let ((a (chrome::%make-poller :browser "chrome"))
            (b (chrome::%make-poller :browser "chrome"))
            (pending (chrome::%make-pending :id "p-race" :action "tab.list"
                                             :browser "chrome"
                                             :params (nlk:make-json-object))))
        (setf (chrome::poller-seen a) (get-universal-time)
              (chrome::poller-seen b) (get-universal-time))
        (setf (gethash "a" (chrome::bridge-instances bridge)) a
              (gethash "b" (chrome::bridge-instances bridge)) b
              (gethash "p-race" (chrome::bridge-pending bridge)) pending
              (chrome::bridge-queue bridge) (list pending))
        (multiple-value-bind (status body)
            (bridge-http port :get
                         "/next?name=Nodecode%20Chrome%20Connector%20fake&instance=a&browser=chrome"
                         :origin +fake-origin+ :secret (chrome::bridge-secret bridge)
                         :timeout 2)
          (is (eql status 200))
          (is (equal "none" (nlk:json-value body :text "type")))
          (is (null (chrome::pending-delivered-at pending)))
          (is (eql 1 (length (chrome::bridge-queue bridge)))))
        ;; One profile goes quiet: the remaining profile gets the command.
        (setf (chrome::poller-seen b) (- (get-universal-time) 60))
        (multiple-value-bind (status body)
            (bridge-http port :get
                         "/next?name=Nodecode%20Chrome%20Connector%20fake&instance=a&browser=chrome"
                         :origin +fake-origin+ :secret (chrome::bridge-secret bridge)
                         :timeout 2)
          (is (eql status 200))
          (is (equal "command" (nlk:json-value body :text "type")))
          (is (equal "tab.list" (nlk:json-value (nlk:json-value body :object "command")
                                                 :text "action")))
          (is (not (null (chrome::pending-delivered-at pending)))))))))

(deftest chrome-cell-bridge-send-past-stop-check-does-not-wait-out-timeout ()
  ;; The precheck can pass, then stop-bridge runs before the enqueue lock
  ;; (ttla ChromeBridgeStop): the send must fail offline at once, never append
  ;; behind the stopped acceptor and wait out its timeout.
  (with-chrome-bridge (port bridge)
    (let ((started nil) (outcome nil) (elapsed nil))
      (let ((thread nil))
        (bt2:with-lock-held ((chrome::bridge-lock bridge))
          (setf thread
                (bt2:make-thread
                 (lambda ()
                   (setf started t)
                   (let ((start (get-internal-real-time)))
                     (setf outcome
                           (handler-case
                               (progn (chrome::bridge-send bridge "tab.list" nil :timeout 0.5)
                                      :returned)
                             (chrome:chrome-offline () :offline)
                             (chrome:chrome-command-failed () :failed)
                             (chrome:chrome-timeout () :timeout)))
                     (setf elapsed (/ (- (get-internal-real-time) start)
                                      internal-time-units-per-second))))))
          (loop repeat 100 until started do (sleep 0.01))
          (sleep 0.05)
          (setf (chrome::bridge-stopping-p bridge) t))
        (bt2:join-thread thread))
      (is (eq outcome :offline))
      (is (< elapsed 0.3)))))

(deftest chrome-cell-bridge-profile-target-routes-exactly (with-chrome-bridge (port bridge))
  ;; Two profiles of the chosen browser poll: a targeted command goes to the
  ;; exact instance's poller, untargeted still refuses, and POST /command
  ;; carries the same target.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t "profile a"))
                          :instance "a" :browser "chrome")
      (with-fake-extension (port (lambda (command)
                                   (declare (ignore command))
                                   (values t "profile b"))
                            :instance "b" :browser "chrome")
        (is (await () (eql 2 (chrome::profile-count bridge))))
        (is (equal "profile b" (chrome::bridge-send bridge "tab.list" nil :timeout 5
                                                    :browser "chrome" :profile "b")))
        (is (equal "profile a" (chrome::bridge-send bridge "tab.list" nil :timeout 5
                                                    :profile "a")))
        (is-present (condition (signals-error chrome:chrome-command-failed
                                 (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
          "untargeted send still refuses two profiles"
          (is (search "2 Chrome profiles" (princ-to-string condition))))
        (is-present (condition (signals-error chrome:chrome-command-failed
                                 (chrome::bridge-send bridge "tab.list" nil :timeout 5
                                                      :profile "nope")))
          "an unknown profile is named with the live ones"
          (is (search "Chrome profile 'nope' is not polling this bridge"
                      (princ-to-string condition)))
          (is (search "Chrome (profile a), Chrome (profile b)"
                      (princ-to-string condition))))
        (multiple-value-bind (status body)
            (bridge-http port :post "/command" :secret (chrome::bridge-secret bridge)
                         :body (nlk:json-object "action" "tab.list"
                                                "browser" "chrome" "profile" "b"
                                                "timeoutMs" 5000))
          (is (eql status 200))
          (is (equal "profile b" (nlk:json-value body :text "result"))))
        (is (null (chrome::bridge-queue bridge)))
        (is (zerop (hash-table-count (chrome::bridge-pending bridge))))))))

(deftest chrome-cell-bridge-legacy-and-modern-profiles-coexist (with-chrome-bridge (port bridge))
  ;; A poll without ?instance= is tracked under the empty instance and serves
  ;; untargeted commands alone; beside a modern profile it is a second Chrome
  ;; profile, so untargeted sends refuse until the modern one is targeted.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.3)
                       (chrome::*profile-quiet-seconds* 1))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t "legacy ran")))
      (is (await () (eql 1 (chrome::profile-count bridge))))
      (is (equal "" (first (first (chrome::live-profiles bridge)))) "legacy poller uses the empty instance")
      (is (equal "legacy ran" (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
      (with-fake-extension (port (lambda (command)
                                   (declare (ignore command))
                                   (values t "modern ran"))
                            :instance "modern" :browser "chrome")
        (is (await () (eql 2 (chrome::profile-count bridge))))
        (is-present (condition (signals-error chrome:chrome-command-failed
                                 (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
          "legacy plus modern is two profiles: untargeted refused"
          (is (search "2 Chrome profiles" (princ-to-string condition)))
          (is (search "Chrome (profile unknown), Chrome (profile modern)"
                      (princ-to-string condition))))
        (is (equal "modern ran" (chrome::bridge-send bridge "tab.list" nil :timeout 5
                                                      :profile "modern"))))
      (is (await () (eql 1 (chrome::profile-count bridge))))
      (is (equal "legacy ran" (chrome::bridge-send bridge "tab.list" nil :timeout 5))))))

(deftest chrome-cell-bridge-busy-poller-stays-live (with-chrome-bridge (port bridge))
  ;; A poller with a delivered command stays live past *PROFILE-QUIET-SECONDS*
  ;; and has its seen time refreshed when the result settles.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.2)
                       (chrome::*profile-quiet-seconds* 0.3))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (sleep 1)
                                 (values t "slow"))
                          :instance "busy" :browser "chrome")
      (is (await () (eql 1 (chrome::profile-count bridge))))
      (let ((result nil))
        (let ((sender (nlk:spawn "busy-sender"
                        (setf result (chrome::bridge-send bridge "page.probe" nil :timeout 5)))))
          (sleep 0.6)
        (is (eql 1 (chrome::profile-count bridge)) "an in-flight poller is not evicted")
        (is (plusp (chrome::poller-in-flight (gethash "busy" (chrome::bridge-instances bridge)))))
        (bt2:join-thread sender)
        (is (equal "slow" result))
        (let ((poller (gethash "busy" (chrome::bridge-instances bridge))))
          (is (zerop (chrome::poller-in-flight poller)))
          (is (<= (- (get-universal-time) (chrome::poller-seen poller)) 2) "seen refreshed on settle")))))))

(deftest chrome-cell-bridge-stale-next-is-superseded-by-a-new-generation
    (with-chrome-bridge (port bridge))
  ;; A second GET /next for the same instance bumps the poller's generation:
  ;; the first handler answers "none" at once instead of waiting out its
  ;; deadline, and the command goes to the newer handler.
  (with-saved-globals ((chrome::*long-poll-seconds* 4))
    (let* ((secret (chrome::bridge-secret bridge))
           (query "/next?name=Nodecode%20Chrome%20Connector%20fake&instance=stale&browser=chrome")
           (first-reply nil)
           (second-reply nil)
           (first (nlk:spawn "stale-poll"
                    (setf first-reply (multiple-value-list
                                       (bridge-http port :get query :origin +fake-origin+
                                                    :secret secret :timeout 10))))))
      (is (await () (gethash "stale" (chrome::bridge-instances bridge))) "first poll registered")
      (sleep 0.2)
      (let ((fresh-poll (nlk:spawn "fresh-poll"
                          (setf second-reply (multiple-value-list
                                              (bridge-http port :get query :origin +fake-origin+
                                                           :secret secret :timeout 10)))))
            (started (get-internal-real-time)))
        (bt2:join-thread first)
        (is (< (/ (- (get-internal-real-time) started) internal-time-units-per-second) 2) "stale /next answered at once")
        (is (equal "none" (nlk:json-value (second first-reply) :text "type")))
        (let ((result nil))
          (let ((sender (nlk:spawn "generation-sender"
                           (setf result (chrome::bridge-send bridge "tab.list" nil
                                                             :timeout 5 :profile "stale")))))
            (bt2:join-thread fresh-poll)
            (is second-reply "the fresh poll takes the command")
            (let* ((body (second second-reply))
                   (id (nlk:json-value body :text "command" "id")))
              (is (equal "command" (nlk:json-value body :text "type")))
              (is (eql 200 (bridge-http port :post "/result" :origin +fake-origin+ :secret secret
                                        :body (nlk:json-object "id" id "ok" t "result" "fresh"))))
              (bt2:join-thread sender)
              (is (equal "fresh" result)))))))))

(deftest chrome-cell-bridge-result-settles-once (with-chrome-bridge (port bridge))
  ;; A second POST /result for the same id finds nothing: the first settled it.
  (with-saved-globals ((chrome::*long-poll-seconds* 1))
    (let* ((secret (chrome::bridge-secret bridge))
           (result nil)
           (sender (nlk:spawn "settle-sender"
                     (setf result (chrome::bridge-send bridge "tab.list" nil :timeout 5)))))
      (is (await () (chrome::bridge-queue bridge)) "the command waits for a poll")
      (multiple-value-bind (status body)
          (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake&instance=s1&browser=chrome"
                       :origin +fake-origin+ :secret secret :timeout 3)
        (is (eql 200 status))
        (let ((id (nlk:json-value body :text "command" "id")))
          (is (eql 200 (bridge-http port :post "/result" :origin +fake-origin+ :secret secret
                                    :body (nlk:json-object "id" id "ok" t "result" "done"))))
          (multiple-value-bind (status2 body2)
              (bridge-http port :post "/result" :origin +fake-origin+ :secret secret
                           :body (nlk:json-object "id" id "ok" t "result" "again"))
            (is (eql status2 404))
            (is (equal "unknown command id" (nlk:json-value body2 :text "error"))))))
      (bt2:join-thread sender)
      (is (equal "done" result))
      (is (zerop (hash-table-count (chrome::bridge-pending bridge))))
      (is (zerop (chrome::poller-in-flight (gethash "s1" (chrome::bridge-instances bridge))))))))

(deftest chrome-cell-bridge-result-races-stop-settling-once (with-chrome-bridge (port bridge))
  ;; /result racing STOP-BRIDGE: whichever settles first wins, the pending is
  ;; signalled once and its poller's in-flight count lands back at zero.
  (let* ((secret (chrome::bridge-secret bridge))
         (result nil)
         (outcome nil)
         (sender (nlk:spawn "race-sender"
                   (setf outcome (handler-case
                                     (progn (setf result (chrome::bridge-send bridge "tab.list" nil
                                                                              :timeout 5))
                                            :ok)
                                   (chrome:chrome-offline () :offline)
                                   (chrome:chrome-command-failed () :failed)
                                   (chrome:chrome-timeout () :timeout)))))
         (id nil)
         (stopped nil))
    (is (await () (chrome::bridge-queue bridge)))
    (multiple-value-bind (status body)
        (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake&instance=r1&browser=chrome"
                     :origin +fake-origin+ :secret secret :timeout 3)
      (is (eql 200 status))
      (setf id (nlk:json-value body :text "command" "id")))
    (let ((status :none))
      (let ((poster (nlk:spawn "race-poster"
                       (setf status (ignore-errors
                                     (bridge-http port :post "/result" :origin +fake-origin+
                                                  :secret secret :timeout 3
                                                  :body (nlk:json-object "id" id "ok" t "result" "won"))))))
            (stopper (nlk:spawn "race-stopper"
                         (sleep 0.01)
                         (chrome::stop-bridge bridge)
                         (setf stopped t))))
        (bt2:join-thread poster)
        (bt2:join-thread stopper))
      (bt2:join-thread sender)
      (is stopped)
      (is (member status '(200 404 :none)))
      (if (eql status 200)
          (progn (is (eq outcome :ok)) (is (equal "won" result)))
          (progn (is (eq outcome :failed)) (is (null result))))
      (is (zerop (hash-table-count (chrome::bridge-pending bridge))))
      (is (null (chrome::bridge-queue bridge)))
      (let ((poller (gethash "r1" (chrome::bridge-instances bridge))))
        (is (and poller (zerop (chrome::poller-in-flight poller))) "in-flight counted down once")))))

(deftest chrome-cell-bridge-foreign-origin-is-seen-when-authenticated (with-chrome-bridge (port bridge))
  (with-saved-globals ((chrome::*long-poll-seconds* 0.2))
    (let ((other "chrome-extension://ponmlkjihgfedcbaponmlkjihgfedcba")
          (secret (chrome::bridge-secret bridge)))
      (is (eql 200 (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake"
                                :origin other)))
      (is (null (chrome::bridge-foreign-origin-seen bridge)) "secretless poll records no foreign origin")
      (is (eql 200 (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake"
                                :origin +fake-origin+ :secret secret)))
      (is (eql 403 (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake"
                                  :origin other :secret secret)))
      (is (chrome::foreign-origin-polling-p bridge))
      (let ((body (nth-value 1 (bridge-http port :get "/status"))))
        (is (integerp (nlk:json-value body :number "foreignOriginSeenAt"))))
      (is (eql 403 (bridge-http port :post "/result" :origin other :secret secret
                                :body (nlk:json-object "id" "x" "ok" t))))
      (is (equal +fake-origin+ (chrome::bridge-extension-origin bridge))))))

(deftest chrome-cell-bridge-status-advertises-protocol-and-authorization (with-chrome-bridge (port bridge))
  (let ((body (nth-value 1 (bridge-http port :get "/status"))))
    (is (eql 2 (nlk:json-value body :integer "protocol")))
    (is (equal '("browser-routing" "profile-routing")
               (coerce (nlk:json-value body :array "capabilities") 'list)))
    (multiple-value-bind (value present) (gethash "authorized" body)
      (declare (ignore value))
      (is present "authorized is reported either way"))
    (is (null (nlk:json-value body :boolean "authorized")) "no bearer: not authorized")
    (is (equal "server" (nlk:json-value body :text "mode"))))
  (let ((body (nth-value 1 (bridge-http port :get "/status" :secret (chrome::bridge-secret bridge)))))
    (is (nlk:json-value body :boolean "authorized") "bearer secret: authorized")))

(deftest chrome-cell-bridge-timeout-uses-the-target-browsers-last-seen (with-chrome-bridge (port bridge :browser "chrome"))
  ;; Per-browser last-seen: a fresh poller of another browser must not make the
  ;; chosen browser look like it polled a moment ago.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.2)
                       (chrome::*profile-quiet-seconds* 2))
    (setf (gethash "brave" (chrome::bridge-browser-seen bridge)) (get-universal-time)
          (gethash "chrome" (chrome::bridge-browser-seen bridge)) (- (get-universal-time) 120)
          (chrome::bridge-last-seen bridge) (get-universal-time))
    (is-present (condition (signals-error chrome:chrome-timeout
                             (chrome::bridge-send bridge "tab.list" nil :timeout 0.3)))
      "the timeout classifies by Chrome's own last-seen"
      (is (search "last seen 12" (princ-to-string condition)))
      (is (not (search "last seen 0s" (princ-to-string condition))))
      (is (not (search "did not pick up" (princ-to-string condition)))))))

(deftest chrome-cell-bridge-legacy-poller-is-chrome-only-never-steals-brave (with-chrome-bridge (port bridge))
  ;; A legacy extension (no ?browser=) counts as Chrome only: beside Brave it
  ;; does not inflate Brave's profile count, and beside two Brave profiles it
  ;; never steals an untargeted Brave command.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.3)
                       (chrome::*profile-quiet-seconds* 2))
    (with-fake-extension (port (lambda (command)
                                 (declare (ignore command))
                                 (values t "legacy ran"))
                          :instance "legacy-id")
      (with-fake-extension (port (lambda (command)
                                   (declare (ignore command))
                                   (values t "brave one"))
                            :instance "b1" :browser "brave")
        (is (await () (eql 2 (chrome::profile-count bridge))))
        (chrome::set-bridge-browser bridge "brave")
        (is (equal "brave one" (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
        (let ((line (chrome::connection-line)))
          (is (search "extension connected (Brave (profile b1)); also polling: Chrome (profile legacy-i)" line))
          (is (not (search "2 Brave profiles" line))))
        (with-fake-extension (port (lambda (command)
                                     (declare (ignore command))
                                     (values t "brave two"))
                              :instance "b2" :browser "brave")
          (is (await () (eql 3 (chrome::profile-count bridge))))
          (is-present (condition (signals-error chrome:chrome-command-failed
                                   (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
            "two Brave profiles refuse even when a legacy Chrome poller is live"
            (is (search "2 Brave profiles" (princ-to-string condition)))
            (is (not (search "legacy" (princ-to-string condition)))))
          ;; Even if a Brave command were already queued when two Brave profiles
          ;; exist, the legacy Chrome poller must not steal it on /next.
          (let ((pending (chrome::%make-pending :id "p-brave-race" :action "tab.list"
                                                :browser "brave"
                                                :params (nlk:make-json-object))))
            (bt2:with-lock-held ((chrome::bridge-lock bridge))
              (setf (gethash "p-brave-race" (chrome::bridge-pending bridge)) pending
                    (chrome::bridge-queue bridge) (list pending)))
            (nlk:with-cleanup ((bt2:with-lock-held ((chrome::bridge-lock bridge))
                                 (chrome::%settle-pending bridge pending)))
              (multiple-value-bind (status body)
                  (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20legacy&instance=legacy-id"
                               :origin +fake-origin+ :secret (chrome::bridge-secret bridge)
                               :timeout 2)
                (is (eql status 200))
                (is (equal "none" (nlk:json-value body :text "type")))
                (is (null (chrome::pending-delivered-at pending)))))))))))

(deftest chrome-cell-bridge-uuid-profile-prefix-matching-and-hints (with-chrome-bridge (port bridge))
  ;; Real extension instances are 36-char UUIDs. Status displays 8-char prefixes
  ;; when unique, routing accepts both the 8-char prefix and full UUID, unknown
  ;; profile hints suggest a live id (never the missing one), colliding prefixes
  ;; refuse loudly with full ids, and percent-encoded ?instance= decodes cleanly.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.3)
                       (chrome::*profile-quiet-seconds* 2))
    (let ((uuid-a "a1b2c3d4-1111-4222-8333-444455556666")
          (uuid-b "99887766-2222-4333-8444-555566667777"))
      (with-fake-extension (port (lambda (command)
                                   (declare (ignore command))
                                   (values t "uuid a"))
                            :instance uuid-a :browser "chrome")
        (with-fake-extension (port (lambda (command)
                                     (declare (ignore command))
                                     (values t "uuid b"))
                              :instance uuid-b :browser "chrome")
          (is (await () (eql 2 (chrome::profile-count bridge))))
          ;; Untargeted refusal names short prefixes AND suggests /chrome profile <live-id>.
          (is-present (condition (signals-error chrome:chrome-command-failed
                                   (chrome::bridge-send bridge "tab.list" nil :timeout 5)))
            "two UUID profiles refuse naming /chrome profile"
            (is (search "Chrome (profile 99887766), Chrome (profile a1b2c3d4)"
                        (princ-to-string condition)))
            (is (search "/chrome profile 99887766" (princ-to-string condition))))
          ;; Short 8-char prefix from status routes directly, as does the full UUID.
          (is (equal "uuid a" (chrome::bridge-send bridge "tab.list" nil :timeout 5 :profile "a1b2c3d4")))
          (is (equal "uuid b" (chrome::bridge-send bridge "tab.list" nil :timeout 5 :profile uuid-b)))
          ;; Unknown profile suggests a real live id, never the dead id.
          (is-present (condition (signals-error chrome:chrome-command-failed
                                   (chrome::bridge-send bridge "tab.list" nil :timeout 5 :profile "nope")))
            "missing profile suggests a live id"
            (is (search "/chrome profile 99887766" (princ-to-string condition)))
            (is (not (search "/chrome profile nope" (princ-to-string condition))))))))
    ;; Colliding 8-char prefixes refuse loudly naming full ids; a longer prefix wins.
    (let ((col-1 "deadbeef-1111-4000-8000-000000000001")
          (col-2 "deadbeef-2222-4000-8000-000000000002"))
      (with-fake-extension (port (lambda (command)
                                   (declare (ignore command))
                                   (values t "col 1"))
                            :instance col-1 :browser "brave")
        (with-fake-extension (port (lambda (command)
                                     (declare (ignore command))
                                     (values t "col 2"))
                              :instance col-2 :browser "brave")
          (is (await () (eql 2 (length (chrome::profiles-of-browser (chrome::live-profiles bridge) "brave")))))
          (is-present (condition (signals-error chrome:chrome-command-failed
                                   (chrome::bridge-send bridge "tab.list" nil :timeout 5
                                                        :browser "brave" :profile "deadbeef")))
            "ambiguous prefix refuses with full ids"
            (is (search col-1 (princ-to-string condition)))
            (is (search col-2 (princ-to-string condition))))
          (is (equal "col 2" (chrome::bridge-send bridge "tab.list" nil :timeout 5
                                                  :browser "brave" :profile "deadbeef-2"))))))
    ;; Percent-encoded ?instance= is decoded in note-seen.
    (multiple-value-bind (status)
        (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake&instance=prof%2F1&browser=edge"
                     :origin +fake-origin+ :secret (chrome::bridge-secret bridge) :timeout 2)
      (is (eql status 200))
      (is (gethash "prof/1" (chrome::bridge-instances bridge))))))

(deftest chrome-cell-bridge-timeout-does-not-refresh-poller-seen-and-foreign-expires
    (with-chrome-bridge (port bridge))
  ;; A delivered command that times out decrements in-flight WITHOUT refreshing
  ;; poller-seen, so a dead poller ages out instead of staying zombie-live.
  (with-saved-globals ((chrome::*long-poll-seconds* 0.2)
                       (chrome::*profile-quiet-seconds* 2))
    (let* ((secret (chrome::bridge-secret bridge))
           (old-time (- (get-universal-time) 10))
           (sender (nlk:spawn "timeout-sender"
                     (signals-error chrome:chrome-timeout
                       (chrome::bridge-send bridge "page.probe" nil :timeout 0.4)))))
      (is (await () (chrome::bridge-queue bridge)))
      (multiple-value-bind (status body)
          (bridge-http port :get "/next?name=Nodecode%20Chrome%20Connector%20fake&instance=dead-p&browser=chrome"
                       :origin +fake-origin+ :secret secret :timeout 2)
        (is (eql status 200))
        (is (equal "command" (nlk:json-value body :text "type"))))
      ;; Backdate seen while in-flight, simulating a browser that crashed mid-command.
      (let ((poller (gethash "dead-p" (chrome::bridge-instances bridge))))
        (bt2:with-lock-held ((chrome::bridge-lock bridge))
          (setf (chrome::poller-seen poller) old-time))
        (is (eql 1 (chrome::profile-count bridge)) "still live while in-flight")
        (is (bt2:join-thread sender) "command timed out")
        (is (zerop (chrome::poller-in-flight poller)))
        (is (eql old-time (chrome::poller-seen poller)) "timeout did not refresh seen")
        (is (zerop (chrome::profile-count bridge)) "dead poller evicted at once"))))
  ;; Stale foreignClient expires from /status past 60s.
  (setf (chrome::bridge-foreign-name bridge) "Old Foreign"
        (chrome::bridge-foreign-seen bridge) (- (get-universal-time) 120))
  (let ((body (nth-value 1 (bridge-http port :get "/status"))))
    (is (null (nlk:json-value body :text "foreignClient")) "stale foreignClient expires"))
  ;; A refused foreign origin surfaces in timeout and status.
  (setf (chrome::bridge-foreign-origin-seen bridge) (get-universal-time))
  (is-present (condition (signals-error chrome:chrome-timeout
                           (chrome::bridge-send bridge "tab.list" nil :timeout 0.2)))
    "timeout surfaces recent refused foreign origin"
    (is (search "another extension copy tried this bridge" (princ-to-string condition))))
  (is (search "another extension copy tried this bridge" (chrome::connection-line)))
  (is (search "another extension copy tried this bridge" (chrome:status))))
