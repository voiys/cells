;;;; cell-test.lisp --- START-CELL, its config, and the /chrome entrypoint.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The loader contract end to end: START-CELL (config) brings the bridge up
;;;; on the (test-rebound) port and registers /chrome (nle:register-command);
;;;; the stop thunk takes the bridge down. The command is driven exactly as
;;;; SLASH drives it for every caller, and its answer is the text it shows.

(in-package #:nodecode.test)

(defmacro with-chrome-port ((port-var) &body body)
  "BODY with the bridge's port an ephemeral one, PORT-VAR; the bridge, its
settings and the registry restored on unwind."
  `(let ((,port-var (temp-gateway-port)))
     (declare (ignorable ,port-var))
     ;; Onboard's opener and config seams are harmless stand-ins: a test never
     ;; starts a browser or writes the operator's config.
     (with-saved-globals ((chrome::*bridge-port* ,port-var) chrome::*bridge*
                          chrome::*screenshot-dir* chrome::*background* chrome::*browser*
                          nle::*registered-commands*
                          (chrome::*open-command*
                           (lambda (browser) (declare (ignore browser)) '(("true"))))
                          (chrome::*config-read* (lambda (path) (declare (ignore path)) "chrome"))
                          (chrome::*config-write* (lambda (path value) (declare (ignore path value)) nil))
                          (chrome::*folder-revealer* nil)
                          (chrome::*browser-installed-p* (lambda (id) (declare (ignore id)) t))
                          (chrome::*browser-running-p* (lambda (id) (declare (ignore id)) t))
                          (chrome::*extension-profile-status*
                           (lambda (id) (declare (ignore id)) nil))
                          ;; Detection seams answer nothing installed here, so the
                          ;; registry stays whole whatever the host has.
                          (chrome::*installed-browsers* (lambda () nil))
                          (chrome::*running-browsers* (lambda () nil))
                          (chrome::*default-browser* (lambda () nil)))
       ,@body)))

(defun slash-chrome (args session-id)
  "Drive /chrome ARGS as every caller does: the answer's text."
  (cell-entry "nodecode-chrome" "chrome" args session-id))

(define-cell-lifecycle-tests "chrome"
  (:fixture with-chrome-port (port))
  (:config "enabled" t "background" nil)
  (:command "chrome")
  (:help :chrome)
  (:running (is chrome::*bridge* "the bridge is the one live bridge")
            (is-values (status body) (bridge-http port :get "/status")
              (status eql 200) ((nlk:json-value body :text "version") "0.15.51.7"))
            (is (equal "0.15.51.7" (chrome::vendored-extension-version)))
            ;; cells#14: the bridge holds the connector's secret, kept 0600 in the folder
            ;; Chrome loads, and pins the extension loaded from there.
            (is (equal (chrome::bridge-token) (chrome::bridge-secret chrome::*bridge*)))
            (is (equal (chrome::bridge-token) (chrome::bridge-token)) "minted once")
            (is (eql 64 (length (chrome::bridge-token))))
            #-win32 (is (zerop (logand #o077 (sb-posix:stat-mode
                                              (sb-posix:stat (namestring (chrome::secret-file)))))))
            #-win32 (is (equal (chrome::unpacked-extension-origin (chrome::extension-directory))
                               (chrome::bridge-extension-origin chrome::*bridge*)))
            (is (eql 401 (bridge-http port :post "/command" :body (nlk:json-object "action" "tab.list"))))
            ;; No authorization step: every session reads the manual.
            (is (equal chrome::+primer+ (nle:help :chrome)))
            (is (null (chrome::session-background "s1")) "the section's background default"))
  (:stopped (is (null chrome::*bridge*))
            (is (not (nle:await-port port :attempts 1)) "stop closes the port"))
  (:refused ("screenshot_dir" 5) ("browser" "netscape")))

(deftest chrome-cell-disabled-and-refused-configs (with-chrome-port (port))
  (with-cell-stop ((chrome-start "enabled" nil))
    (is (null chrome::*bridge*) "disabled installs nothing")
    (is (not (nle:await-port port :attempts 1))))
  (is (signals-error nlk:config-refusal (chrome-start "screenshot_dir" 5)))
  (is (null chrome::*bridge*))
  ;; A whole config without a chrome section still starts (defaults).
  (with-cell-stop ((chrome:start-cell (make-hash-table :test #'equal)))
    (is chrome::*bridge*)))

(deftest chrome-cell-screenshot-dir-expands-home ()
  (flet ((dir (text) (getf (nlk:section-settings (nlk:find-section '("chrome"))
                                                 (nlk:json-object "screenshot_dir" text))
                           :screenshot-dir)))
    (is (equal (merge-pathnames "shots/" (user-homedir-pathname)) (dir "~/shots")))
    (is (equal #p"/tmp/x/" (dir "/tmp/x")))))

(deftest chrome-cell-slash-dispatch-answers-its-text (with-chrome-session (sid))
  (with-chrome-port (port)
    (with-cell-stop ((chrome-start "background" t))
      (let ((text (slash-chrome "status" sid)))
        (is (search "never polled" text))
        (is (search "background on for this session" text) "the section's default"))
      (is (search "background off for this session" (slash-chrome "background off" sid)))
      (is (null (chrome::session-background sid)))
      (is (search "background is off" (slash-chrome "background" sid)))
      (is (search "background off for this session" (slash-chrome "status" sid)))
      (is (search "background on for this session" (slash-chrome "background on" sid)))
      (is (eq t (chrome::session-background sid)))
      ;; There is no authorization step to take.
      (is (search "authorize is not one of its choices" (slash-chrome "authorize 2h" sid)))
      (is (search "bogus is not one of its choices" (slash-chrome "bogus" sid)))
      (multiple-value-bind (text dialog) (slash-chrome "" sid)
        (is (search "never polled" text) "bare /chrome says where the bridge stands")
        (is-present (rows (and dialog (nle::json-array dialog "rows"))) "and answers its panel"
          (is (equal '("/chrome status" "/chrome doctor" "/chrome onboard"
                       "/chrome background on" "/chrome background off" "/chrome browser")
                     (map 'list (lambda (row) (nle::json-value row :text "run" "enter")) rows)) "a row runs each line")
          (is (equal '("" "" "" "●" "" "") (map 'list (lambda (row) (nle::json-value row :string "mark")) rows)))))
      (is (= 4 (length (nle::json-array (nth-value 1 (slash-chrome "" nil)) "rows"))) "no session, no background rows")
      (is (search "No session bound" (slash-chrome "background on" nil)))
      (let ((text (slash-chrome "onboard" sid)))
        (is (search "chrome://extensions" text))
        (is (search (namestring (chrome::extension-directory)) text))
        (is (probe-file (merge-pathnames "manifest.json" (chrome::extension-directory)))))
      (with-saved-globals ((chrome::*doctor-timeout-seconds* 0.3))
        (let ((text (slash-chrome "doctor" sid)))
          (is (search "Chrome doctor:" text))
          (is (search "not polling" text) "no extension: the timeout class is the diagnosis")))
      ;; Doctor against a fake extension: version mismatch is a warning. Its page
      ;; checks run in a tab of its own, on the bridge's /status page (a fresh tab
      ;; is about:blank, which no extension may script), closed after.
      (let ((sent '()))
        (with-fake-extension (port (lambda (command &aux (action (gethash "action" command))
                                                         (params (gethash "params" command)))
                                     (push (list action (gethash "sessionKey" params)
                                                 (gethash "url" params))
                                           sent)
                                     (values t (cond
                                                 ((equal action "tab.version")
                                                  (nlk:json-object "extensionVersion" "0.15.40"))
                                                 ((equal action "page.evaluate") 2)
                                                 (t (nlk:json-object "arithmetic" 2
                                                                     "location" "https://example.com/x"
                                                                     "webdriver" :false))))))
          (let ((text (slash-chrome "doctor" sid)))
            (is (search "extension 0.15.40 ok, evaluate ok, probe ok (example.com)" text))
            (is (search "differs from vendored 0.15.51.7" text))))
        (setf sent (reverse sent))
        (is (equal '("tab.version" "page.navigate" "page.evaluate" "page.probe" "automation.cleanup")
                   (mapcar #'first sent)))
        (is (every (lambda (entry) (equal "doctor" (second entry))) sent))
        (is (equal (format nil "http://127.0.0.1:~d/status" port) (third (second sent))))))))

(deftest chrome-cell-installs-the-extension-under-the-home ()
  ;; The folder the operator loads is a copy under the home, refreshed when the
  ;; shipped version changes: Chrome reloads an unpacked extension from the
  ;; folder it was loaded from, and the shipped one moves with every release.
  (let* ((folder (chrome::install-extension))
         (manifest (merge-pathnames "manifest.json" folder))
         (worker (merge-pathnames "service_worker.js" folder)))
    (is (equal folder (chrome::extension-directory)))
    (is (uiop:string-prefix-p (namestring (nlk:home)) (namestring folder)))
    (is (equal (chrome::vendored-extension-version) (chrome::manifest-field folder "version")))
    (is (probe-file worker))
    ;; A current copy is left alone.
    (with-open-file (out worker :direction :output :if-exists :append)
      (write-line "// local mark" out))
    (chrome::install-extension)
    (is (search "// local mark" (uiop:read-file-string worker)))
    ;; An older one is replaced, worker and all.
    (with-open-file (out manifest :direction :output :if-exists :supersede)
      (write-string "{\"version\": \"0.0.1\"}" out))
    (chrome::install-extension)
    (is (equal (chrome::vendored-extension-version) (chrome::manifest-field folder "version")))
    (is (not (search "// local mark" (uiop:read-file-string worker))))))

(deftest chrome-cell-onboard-knows-the-chromium-browsers ()
  (dolist (id '("chromium" "brave" "edge" "vivaldi" "arc"))
    (is (chrome::browser-entry id)))
  (let ((openers (chrome::browser-openers "brave")))
    (cond ((uiop:os-macosx-p)
           (is (equal '(("open" "-a" "Brave Browser" "brave://extensions")) openers)))
          ((uiop:os-windows-p)
           (is (equal '(("cmd" "/c" "start" "" "brave.exe" "brave://extensions"))
                      openers)))
          (t (is (equal '(("brave-browser" "brave://extensions")
                          ("brave" "brave://extensions"))
                        openers))))))

(deftest chrome-cell-browser-choice-targets-the-bridge (with-chrome-session (sid))
  ;; chrome.browser is the browser the bridge starts with, and /chrome browser
  ;; re-points the running bridge (or relay) without a restart.
  (with-chrome-port (port)
    (with-cell-stop ((chrome-start "browser" "brave"))
      (is (equal "brave" (chrome::preferred-browser chrome::*bridge*)))
      (let ((body (nth-value 1 (bridge-http port :get "/status"))))
        (is (equal "brave" (nlk:json-value body :text "browser"))))
      (is (search "Chrome browser: Microsoft Edge" (slash-chrome "browser edge" sid)))
      (is (equal "edge" (chrome::preferred-browser chrome::*bridge*)))
      (is (equal "edge" (nlk:json-value (nth-value 1 (bridge-http port :get "/status")) :text "browser"))))))

(deftest chrome-cell-onboard-asks-for-the-browser-first-time (with-chrome-session (sid))
  (with-chrome-port (port)
    (let ((saved nil))
      (with-saved-globals ((chrome::*config-read* (lambda (path)
                                                     (declare (ignore path))
                                                     saved))
                           (chrome::*config-write* (lambda (path value)
                                                     (declare (ignore path))
                                                     (setf saved value))))
        (with-cell-stop ((chrome-start "background" t))
          (multiple-value-bind (text dialog) (slash-chrome "onboard" sid)
            (is (search "Chrome is the default" text))
            (is-present (rows (and dialog (nle::json-array dialog "rows")))
              "the first onboard offers every browser"
              (is (equal '("/chrome onboard chrome" "/chrome onboard chromium"
                           "/chrome onboard brave" "/chrome onboard edge"
                           "/chrome onboard vivaldi" "/chrome onboard arc")
                         (map 'list (lambda (row) (nle::json-value row :text "run" "enter"))
                              rows)))
              (is (equal '("●" "" "" "" "" "")
                         (map 'list (lambda (row) (nle::json-value row :string "mark")) rows)))))
          (is (null saved) "nothing is saved before the operator picks")
          (let ((text (slash-chrome "onboard brave" sid)))
            (is (equal "brave" saved))
            (is (search "brave://extensions" text))
            (is (search (namestring (chrome::extension-directory)) text)))
          (is (equal "brave" chrome::*browser*))
          ;; A later bare onboard uses the remembered browser.
          (is (search "brave://extensions" (slash-chrome "onboard" sid)))
          (multiple-value-bind (text dialog) (slash-chrome "browser" sid)
            (is (search "Chrome browser: Brave" text))
            (is-present (rows (and dialog (nle::json-array dialog "rows")))
              "the browser dialog offers them again"
              (is (equal "/chrome browser edge"
                         (nle::json-value (aref rows 3) :text "run" "enter")))
              (is (equal '("" "" "●" "" "" "")
                         (map 'list (lambda (row) (nle::json-value row :string "mark"))
                              rows)))))
          (is (search "Microsoft Edge" (slash-chrome "browser edge" sid)))
          (is (equal "edge" saved))
          (is (search "not a browser it knows" (slash-chrome "onboard netscape" sid))))))))

;;; --- feature 2: precise status/doctor diagnosis -----------------------------

(defun write-json-test-file (path object)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :external-format :utf-8)
    (write-string (nlk:encode-json-object object) out)))

(defun test-connector-prefs (connector folder &key (state 1) version reasons)
  (let ((entry (nlk:json-object "path" folder "state" state)))
    (when version
      (setf (gethash "manifest" entry) (nlk:json-object "version" version)))
    (when reasons
      (setf (gethash "disable_reasons" entry) (coerce reasons 'vector)))
    (let ((settings (nlk:make-json-object)))
      (setf (gethash connector settings) entry)
      (nlk:json-object "extensions" (nlk:json-object "settings" settings)))))

(defun test-prefs-root (parent tag)
  (let ((root (merge-pathnames (format nil "~a/" tag) parent)))
    (ensure-directories-exist root)
    root))

(defun profile-status-stub (alist)
  (lambda (id) (cdr (assoc id alist :test #'string-equal))))

(defun diagnosis-texts (sid &key browser (installed t) (running t) profiles)
  "(values CONNECTION-LINE STATUS DOCTOR) for the stubbed browser diagnosis seams."
  (with-saved-globals ((chrome::*browser* browser)
                       (chrome::*browser-installed-p* (lambda (id) (declare (ignore id)) installed))
                       (chrome::*browser-running-p* (lambda (id) (declare (ignore id)) running))
                       (chrome::*extension-profile-status* (profile-status-stub profiles))
                       (chrome::*doctor-timeout-seconds* 0.1))
    (when chrome::*bridge* (chrome::set-bridge-browser chrome::*bridge* browser))
    (values (chrome::connection-line)
            (slash-chrome "status" sid)
            (slash-chrome "doctor" sid))))

(deftest chrome-cell-profile-prefs-detect-connector-state (with-temp-directory (parent "chrome-prefs"))
  (let* ((connector "abcdefghijklmnopabcdefghijklmnop")
         (folder (merge-pathnames "connector/" parent))
         (folder-text (string-right-trim "/\\" (uiop:native-namestring folder))))
    (ensure-directories-exist folder)
    ;; Enabled in Default: Local State selects it, Preferences carries the entry.
    (let ((root (test-prefs-root parent "enabled")))
      (write-json-test-file (merge-pathnames "Local State" root)
                            (nlk:json-object "profile" (nlk:json-object "last_used" "Default")))
      (write-json-test-file (merge-pathnames "Default/Preferences" root)
                            (test-connector-prefs connector folder-text
                                                  :version "0.15.51.6"))
      (let ((status (chrome::extension-status-in-directory root connector folder-text)))
        (is (eq :enabled (getf status :state)))
        (is (equal "Default" (getf status :profile)))
        (is (equal "0.15.51.6" (getf status :version)))))
    ;; Secure Preferences wins; state 0 or a disable reason means disabled.
    (let ((root (test-prefs-root parent "disabled")))
      (write-json-test-file (merge-pathnames "Default/Preferences" root) (nlk:json-object))
      (write-json-test-file (merge-pathnames "Default/Secure Preferences" root)
                            (test-connector-prefs connector folder-text :state 0))
      (let ((status (chrome::extension-status-in-directory root connector folder-text)))
        (is (eq :disabled (getf status :state)))
        (is (equal "Default" (getf status :profile)))))
    (let ((root (test-prefs-root parent "reasons")))
      (write-json-test-file (merge-pathnames "Default/Preferences" root)
                            (test-connector-prefs connector folder-text :reasons '(1)))
      (is (eq :disabled (getf (chrome::extension-status-in-directory root connector folder-text)
                              :state))))
    ;; Readable prefs without the connector: missing.
    (let ((root (test-prefs-root parent "missing")))
      (write-json-test-file (merge-pathnames "Default/Preferences" root)
                            (nlk:json-object "extensions" (nlk:json-object "settings" (nlk:json-object))))
      (is (eq :missing (getf (chrome::extension-status-in-directory root connector folder-text)
                             :state))))
    ;; Malformed Local State is ignored; an unreadable profile is skipped.
    (let ((root (test-prefs-root parent "unreadable")))
      (let ((state (merge-pathnames "Local State" root)))
        (ensure-directories-exist state)
        (with-open-file (out state :direction :output :if-exists :supersede)
          (write-string "not json" out)))
      (let ((prefs (merge-pathnames "Default/Preferences" root)))
        (ensure-directories-exist prefs)
        (with-open-file (out prefs :direction :output :if-exists :supersede)
          (write-string "not json" out)))
      (is (null (chrome::extension-status-in-directory root connector folder-text)) "no readable profile prefs: NIL, never an error")
      (write-json-test-file (merge-pathnames "Profile 1/Preferences" root)
                            (test-connector-prefs connector folder-text))
      (let ((status (chrome::extension-status-in-directory root connector folder-text)))
        (is (eq :enabled (getf status :state)))
        (is (equal "Profile 1" (getf status :profile))))
      (is (eq :enabled (getf (chrome::extension-status-in-directory root "no-such-id" folder-text) :state)) "the connector folder path identifies an unpacked extension")
      (let ((root (test-prefs-root parent "gone")))
        (write-json-test-file (merge-pathnames "Default/Preferences" root)
                              (test-connector-prefs connector "/no/such/folder"))
        (is (eq :missing (getf (chrome::extension-status-in-directory root connector folder-text) :state)) "an entry whose folder is gone reads as missing"))
      ;; Local State's last_used profile is checked first.
      (let ((root (test-prefs-root parent "last-used")))
        (write-json-test-file (merge-pathnames "Local State" root)
                              (nlk:json-object "profile" (nlk:json-object "last_used" "Profile 2")))
        (write-json-test-file (merge-pathnames "Default/Preferences" root)
                              (test-connector-prefs connector folder-text :state 0))
        (write-json-test-file (merge-pathnames "Profile 2/Preferences" root)
                              (test-connector-prefs connector folder-text :state 1))
        (write-json-test-file (merge-pathnames "Profile 3/Preferences" root)
                              (test-connector-prefs connector folder-text :state 1))
        (let ((status (chrome::extension-status-in-directory root connector folder-text)))
          (is (eq :enabled (getf status :state)))
          (is (equal "Profile 2" (getf status :profile)) "last-used wins, not the last folder")))
      ;; Without last_used, last_active_profiles orders the profiles.
      (let ((root (test-prefs-root parent "active")))
        (write-json-test-file (merge-pathnames "Local State" root)
                              (nlk:json-object "profile"
                                               (nlk:json-object "last_active_profiles" #("Profile 3"))))
        (write-json-test-file (merge-pathnames "Default/Preferences" root)
                              (test-connector-prefs connector folder-text :state 1))
        (write-json-test-file (merge-pathnames "Profile 3/Preferences" root)
                              (test-connector-prefs connector folder-text :state 1))
        (let ((status (chrome::extension-status-in-directory root connector folder-text)))
          (is (equal "Profile 3" (getf status :profile))))))))

(deftest chrome-cell-diagnosis-names-the-next-step (with-chrome-session (sid))
  (with-chrome-port (port)
    (with-cell-stop ((chrome-start "background" t))
      (let ((folder (chrome::extension-folder-text)))
        ;; Chosen browser not installed: name it and point at /chrome browser.
        (multiple-value-bind (line status doctor)
            (diagnosis-texts sid :browser "brave" :installed nil)
          (is (search "extension never polled" line))
          (is (search "Brave is not installed" line))
          (is (search "/chrome browser" line))
          (is (search "Brave is not installed" status))
          (is (search "not polling" doctor))
          (is (search "Brave is not installed" doctor)))
        ;; Installed but not running: open it and load the folder at its page.
        (multiple-value-bind (line status doctor)
            (diagnosis-texts sid :browser "edge" :running nil)
          (is (search "open Microsoft Edge" line))
          (is (search folder line))
          (is (search "edge://extensions" line))
          (is (search "open Microsoft Edge" status))
          (is (search "not polling" doctor))
          (is (search "edge://extensions" doctor)))
        ;; Running, extension never loaded: load from the folder at the chosen page.
        (multiple-value-bind (line status doctor)
            (diagnosis-texts sid :browser "brave"
                             :profiles '(("brave" . (:state :missing :profile "Default"))))
          (is (search (format nil "load the extension from ~a at brave://extensions in Brave" folder)
                      line))
          (is (search "brave://extensions" status))
          (is (not (search "chrome://extensions" line)) "the chosen browser's page, not Chrome's")
          (is (search "not polling" doctor))
          (is (search "brave://extensions" doctor)))
        ;; Disabled in the chosen browser: say so and name its page.
        (multiple-value-bind (line status doctor)
            (diagnosis-texts sid :browser "edge"
                             :profiles '(("edge" . (:state :disabled :profile "Default"))))
          (is (search "disabled in Microsoft Edge" line))
          (is (search "enable it at edge://extensions" line))
          (is (search folder line))
          (is (search "disabled in Microsoft Edge" status))
          (is (search "disabled in Microsoft Edge" doctor)))
        ;; Enabled but never polled: reload it at the chosen page.
        (let ((line (diagnosis-texts sid :browser "vivaldi"
                                     :profiles '(("vivaldi" . (:state :enabled :profile "Default"))))))
          (is (search "reload 'Nodecode Chrome Connector' at vivaldi://extensions" line))
          (is (search folder line)))
        ;; Loaded in another browser: name it and offer /chrome browser.
        (multiple-value-bind (line status doctor)
            (diagnosis-texts sid :browser "chrome"
                             :profiles '(("chrome" . (:state :missing))
                                         ("brave" . (:state :enabled))))
          (is (search "the extension is loaded in Brave" line))
          (is (search "/chrome browser brave" line))
          (is (search "the extension is loaded in Brave" status))
          (is (search "the extension is loaded in Brave" doctor)))
        ;; Version mismatch from profile prefs: reload at the chosen page.
        (multiple-value-bind (line status doctor)
            (diagnosis-texts sid :browser "chromium"
                             :profiles '(("chromium" . (:state :enabled :version "0.15.40"
                                                                 :profile "Default"))))
          (is (search "extension 0.15.40 differs from vendored 0.15.51.7 in Chromium" line))
          (is (search "chrome://extensions" line))
          (is (not (search "extension connected" line)))
          (is (search "0.15.40" status))
          (is (search "0.15.40" doctor)))
        ;; Unreadable profile prefs: fall back to bridge poll wording, with a next step.
        (multiple-value-bind (line status doctor)
            (diagnosis-texts sid :browser "chrome" :profiles nil)
          (is (search "extension never polled: load the extension from" line))
          (is (search (format nil "~a at chrome://extensions in Google Chrome" folder) line))
          (is (search "never polled: load the extension from" status))
          (is (search "not polling" doctor)))
        ;; Seen before but quiet now: the same diagnosis, worded as not polling.
        (setf (chrome::bridge-last-seen chrome::*bridge*) (- (get-universal-time) 400))
        (let ((line (diagnosis-texts sid :browser "brave" :installed nil)))
          (is (search "extension not polling: Brave is not installed" line)))))))

(deftest chrome-cell-connected-status-warns-wrong-browser-and-old-version (with-chrome-session (sid))
  (with-chrome-port (port)
    (with-cell-stop ((chrome-start "background" t))
      (with-fake-extension (port (lambda (command) (declare (ignore command))
                                   (values t (nlk:json-object "tabs" #()))))
        (is (await () (chrome::bridge-connected-p chrome::*bridge*)))
        ;; Polling, but local prefs say the chosen browser lacks the connector
        ;; while another browser has it loaded.
        (with-saved-globals ((chrome::*browser* "chrome")
                             (chrome::*extension-profile-status*
                              (profile-status-stub '(("chrome" . (:state :missing))
                                                     ("brave" . (:state :enabled))))))
          (chrome::set-bridge-browser chrome::*bridge* "chrome")
          (let ((line (chrome::connection-line))
                (status (chrome:status :session-id sid)))
            (is (search "extension connected (the extension is loaded in Brave, not Google Chrome" line))
            (is (search "run /chrome browser brave" status))
            (is (search "extension: connected (Nodecode Chrome Connector fake" status))))
        ;; Polling, but the profile prefs carry an older connector version.
        (with-saved-globals ((chrome::*browser* "chromium")
                             (chrome::*extension-profile-status*
                              (profile-status-stub '(("chromium" . (:state :enabled
                                                                     :version "0.15.40"
                                                                     :profile "Default"))))))
          (chrome::set-bridge-browser chrome::*bridge* "chromium")
          (let ((line (chrome::connection-line))
                (status (chrome:status :session-id sid)))
            (is (search "extension connected (extension 0.15.40 differs from vendored 0.15.51.7: reload it at chrome://extensions" line))
            (is (search "0.15.40" status))
            (is (not (search "never polled" status)))))))))

(deftest chrome-cell-doctor-and-refusals-use-chosen-page (with-chrome-bridge (port bridge))
  (with-saved-globals ((chrome::*browser* "brave"))
    (chrome::set-bridge-browser bridge "brave")
    ;; Doctor's version warning names the chosen browser's extensions page.
    (let ((report (chrome::doctor-report bridge
                                         (nlk:json-object "extensionVersion" "0.15.40")
                                         2
                                         (nlk:json-object "arithmetic" 2
                                                          "location" "https://example.com/x"))))
      (is (search "brave://extensions" report))
      (is (not (search "chrome://extensions" report))))
    ;; Two-profile and foreign-poll refusals use the same page.
    (is (search "brave://extensions"
                (chrome::two-profiles-text "brave" '(("i" "brave" 0)) "Nodecode Chrome Connector")))
    (is (search "brave://extensions"
                (chrome::profiles-line '(("i" "brave" 0) ("j" "brave" 0)))))
    (setf (chrome::bridge-foreign-seen bridge) (get-universal-time)
          (chrome::bridge-foreign-name bridge) "Pi Chrome Connector")
    (is (search "remove it at brave://extensions" (chrome::connection-line)))
    ;; A send timeout names the same page.
    (is-present (condition (signals-error chrome:chrome-timeout
                            (chrome::bridge-send bridge "tab.list" nil :timeout 0.1)))
      "a send timeout says where to reload"
      (is (search "brave://extensions" (princ-to-string condition)))
      (is (not (search "chrome://extensions" (princ-to-string condition)))))))
(deftest chrome-cell-detects-installed-browsers-by-os ()
  ;; macOS: app bundles under the bound folders.
  (with-temp-directory (apps "apps")
    (ensure-directories-exist (merge-pathnames "Brave Browser.app/" apps))
    (ensure-directories-exist (merge-pathnames "Google Chrome.app/" apps))
    (with-saved-globals ((chrome::*mac-app-directories* (list apps)))
      (is (equal '("chrome" "brave") (chrome::installed-browser-ids :os :macos)))
      (is (chrome::browser-installed-path "chrome" :os :macos))
      (is (null (chrome::browser-installed-path "edge" :os :macos)))))
  ;; Linux: executables on PATH.
  (with-saved-globals ((chrome::*executable-lookup*
                        (lambda (name)
                          (when (member name '("chromium" "vivaldi-stable") :test #'string=)
                            (make-pathname :name name :defaults (uiop:temporary-directory))))))
    (is (equal '("chromium" "vivaldi") (chrome::installed-browser-ids :os :linux))))
  ;; Windows: standard install path first, then command names on PATH.
  (with-temp-directory (root "win")
    (let ((exe (chrome::path-under root '("Google" "Chrome" "Application" "chrome.exe"))))
      (ensure-directories-exist exe)
      (with-open-file (out exe :direction :output) (write-string "" out))
      (with-saved-globals ((chrome::*windows-install-roots* (lambda () (list root)))
                           (chrome::*executable-lookup*
                            (lambda (name)
                              (when (string-equal name "msedge.exe")
                                (make-pathname :name "msedge.exe"
                                               :defaults (uiop:temporary-directory))))))
        (is (equal '("chrome" "edge") (chrome::installed-browser-ids :os :windows)))
        (is (probe-file (chrome::browser-installed-path "chrome" :os :windows)))
        (is (chrome::browser-installed-path "edge" :os :windows) "PATH command found")))))

(deftest chrome-cell-detects-running-browsers-by-os ()
  (with-saved-globals ((chrome::*process-lister*
                        (lambda ()
                          (list "/Applications/Brave Browser.app/Contents/MacOS/Brave Browser"
                                "Google Chrome Helper"
                                "/Applications/Vivaldi.app/Contents/MacOS/Vivaldi"
                                "ps"))))
    (is (equal '("brave" "vivaldi") (chrome::running-browser-ids :os :macos))))
  (with-saved-globals ((chrome::*process-lister*
                        (lambda () (list "chrome" "/usr/lib/microsoft-edge/msedge" "bash"))))
    (is (equal '("chrome" "edge") (chrome::running-browser-ids :os :linux))))
  (with-saved-globals ((chrome::*process-lister*
                        (lambda () (list "chrome.exe" "brave.exe" "explorer.exe"))))
    (is (equal '("chrome" "brave") (chrome::running-browser-ids :os :windows)))))

(deftest chrome-cell-detects-default-browser ()
  (flet ((handlers (json)
           (coerce (nlk:json-value (nlk:decode-json json) :array) 'list)))
    (is (equal "brave"
               (chrome::default-browser-from-handlers
                (handlers "[{\"LSHandlerURLScheme\":\"https\",\"LSHandlerRoleAll\":\"com.brave.browser\"}]"))))
    (is (equal "edge"
               (chrome::default-browser-from-handlers
                (handlers "[{\"LSHandlerURLScheme\":\"http\",\"LSHandlerRoleViewer\":\"com.microsoft.edgemac\"}]"))))
    (is (null (chrome::default-browser-from-handlers
               (handlers "[{\"LSHandlerURLScheme\":\"https\",\"LSHandlerRoleAll\":\"com.apple.Safari\"}]")))))
  (with-saved-globals ((chrome::*mac-handlers-reader*
                        (lambda ()
                          (list (nlk:json-object "LSHandlerURLScheme" "https"
                                                 "LSHandlerRoleAll" "com.google.Chrome")))))
    (is (equal "chrome" (chrome::default-browser-id :os :macos))))
  (with-saved-globals ((chrome::*xdg-settings-reader* (lambda () "brave-browser.desktop")))
    (is (equal "brave" (chrome::default-browser-id :os :linux))))
  (is (equal "chromium" (chrome::default-browser-from-desktop-file "chromium.desktop")))
  (is (null (chrome::default-browser-from-desktop-file "firefox.desktop"))))

(deftest chrome-cell-browser-openers-by-os ()
  (is (equal '(("open" "-a" "Brave Browser" "brave://extensions"))
             (chrome::browser-openers "brave" :os :macos)) "mac app name without .app")
  (is (equal '(("open" "-a" "/Applications/Brave Browser.app" "brave://extensions"))
             (chrome::browser-openers "brave" :os :macos :resolved "/Applications/Brave Browser.app")))
  (is (equal '(("/usr/bin/brave-browser" "brave://extensions"))
             (chrome::browser-openers "brave" :os :linux :resolved "/usr/bin/brave-browser")))
  (is (equal '(("cmd" "/c" "start" "" "brave.exe" "brave://extensions"))
             (chrome::browser-openers "brave" :os :windows)))
  (is (equal '(("cmd" "/c" "start" "" "C:/Apps/Brave/brave.exe" "brave://extensions"))
             (chrome::browser-openers "brave" :os :windows :resolved "C:/Apps/Brave/brave.exe"))))

(deftest chrome-cell-installed-openers-use-resolved-path ()
  (when (uiop:os-macosx-p)
    (with-temp-directory (apps "apps")
      (ensure-directories-exist (merge-pathnames "Brave Browser.app/" apps))
      (with-saved-globals ((chrome::*mac-app-directories* (list apps)))
        (let ((resolved (chrome::path-string
                         (chrome::browser-installed-path "brave" :os :macos))))
          (is (search "Brave Browser.app" resolved))
          (is (equal (list (list "open" "-a" resolved "brave://extensions"))
                     (chrome::installed-browser-openers "brave")))))
      (with-saved-globals ((chrome::*mac-app-directories*
                            (list (merge-pathnames "empty/" apps))))
        (is (equal '(("open" "-a" "Brave Browser" "brave://extensions"))
                   (chrome::installed-browser-openers "brave")))))))

(deftest chrome-cell-dialog-marks-installed-running-and-default (with-chrome-session (sid))
  (with-chrome-port (port)
    (let ((saved nil))
      (with-saved-globals ((chrome::*config-read* (lambda (path) (declare (ignore path)) saved))
                           (chrome::*config-write* (lambda (path value)
                                                     (declare (ignore path))
                                                     (setf saved value)))
                           (chrome::*installed-browsers* (lambda () '("chrome" "brave")))
                           (chrome::*running-browsers* (lambda () '("brave")))
                           (chrome::*default-browser* (lambda () "brave")))
        (with-cell-stop ((chrome-start "background" t))
          (multiple-value-bind (text dialog) (slash-chrome "onboard" sid)
            (is (search "Chrome is the default" text))
            (let* ((rows (nle::json-array dialog "rows"))
                   (details (map 'list (lambda (row) (nle::json-value row :text "detail")) rows)))
              (is (search "chrome://extensions · installed" (nth 0 details)))
              (is (not (search "not installed" (nth 0 details))))
              (is (search "brave://extensions · installed, default, running" (nth 2 details)))
              (is (search "edge://extensions · not installed" (nth 3 details)))))
          (multiple-value-bind (text dialog) (slash-chrome "onboard edge" sid)
            (is (search "Microsoft Edge" text))
            (is (search "not installed" text))
            (is (search "/chrome browser" text))
            (is (null saved) "a browser not installed is not remembered")
            (is dialog "and the dialog offers another choice"))
          (let ((text (slash-chrome "onboard brave" sid)))
            (is (equal "brave" saved))
            (is (search "brave://extensions" text))
            (is (search (namestring (chrome::extension-directory)) text))))))))
