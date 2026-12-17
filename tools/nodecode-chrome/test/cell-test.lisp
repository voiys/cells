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
                          chrome::*screenshot-dir* chrome::*background* chrome::*browser* chrome::*profile*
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
          (is (equal '("/chrome status" "/chrome doctor" "/chrome onboard" "/chrome profile"
                       "/chrome background on" "/chrome background off" "/chrome browser")
                     (map 'list (lambda (row) (nle::json-value row :text "run" "enter")) rows)) "a row runs each line")
          (is (equal '("" "" "" "" "●" "" "") (map 'list (lambda (row) (nle::json-value row :string "mark")) rows)))))
      (is (= 5 (length (nle::json-array (nth-value 1 (slash-chrome "" nil)) "rows"))) "no session, no background rows")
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
        ;; The doctor's sessionKey is per home and per run: never a shared "doctor".
        (is (every (lambda (entry)
                     (let ((key (second entry)))
                       (and (stringp key)
                            (uiop:string-prefix-p (format nil "doctor:~a:" (chrome::home-scope)) key))))
                   sent))
        (is (= 1 (length (remove-duplicates (mapcar #'second sent) :test #'string=))))
        (is (equal (format nil "http://127.0.0.1:~d/status" port) (third (second sent))))
        (let ((first-doctor-key (second (first sent))))
          (setf sent '())
          (slash-chrome "doctor" sid)
          (is (not (equal first-doctor-key (second (first (reverse sent)))))) "a second doctor run gets a fresh sessionKey")))))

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
            (is (search "extension: connected (Nodecode Chrome Connector fake" status)))))
      ;; Polling, but the profile prefs carry an older connector version.
      (with-fake-extension (port (lambda (command) (declare (ignore command))
                                   (values t (nlk:json-object "tabs" #())))
                            :instance "ch1" :browser "chromium")
        (is (await () (chrome::profiles-of-browser (chrome::live-profiles chrome::*bridge*) "chromium")))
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

;;; --- multi-home / profile gaps: lifecycle, session profile, doctor ----------

(deftest chrome-cell-session-browser-and-profile-commands (with-chrome-session (sid))
  (let ((other (ensure-durable-session "s-chrome-other"))
        (saved nil))
    (with-chrome-port (port)
      (with-saved-globals ((chrome::*config-read* (lambda (path) (declare (ignore path)) saved))
                           (chrome::*config-write* (lambda (path value)
                                                     (declare (ignore path))
                                                     (setf saved value))))
        (with-cell-stop ((chrome-start "background" t))
          ;; Nothing set: the session follows the home choice.
          (is (null (chrome::session-target-browser sid)))
          (is (null (chrome::session-target-profile sid)))
          (is (search "Chrome profile: auto" (slash-chrome "profile" sid)))
          (is (search "browser Google Chrome" (slash-chrome "profile" sid)))
          ;; /chrome profile ID sets this session's profile override only.
          (let ((text (slash-chrome "profile p-2" sid)))
            (is (search "Chrome profile: p-2" text))
            (is (search "this session" text)))
          (is (equal "p-2" (chrome::session-target-profile sid)))
          (is (null (chrome::session-target-browser sid)) "profile leaves browser to the home choice")
          (is (search "profile p-2 (this session" (slash-chrome "status" sid)))
          ;; The panel names the profile target and the browser.
          (multiple-value-bind (text dialog) (slash-chrome "" sid)
            (declare (ignore text))
            (let* ((dialog-rows (nle::json-array dialog "rows"))
                   (profile-row (aref dialog-rows 3)))
              (is (equal "/chrome profile" (nle::json-value profile-row :text "run" "enter")))
              (is (search "Profile: p-2" (nle::json-value profile-row :text "label")))
              (is (search "profile p-2" (nle::json-value profile-row :text "detail")))))
          ;; Another session keeps its own browser and profile overrides.
          (chrome::set-session-browser sid "brave")
          (chrome::set-session-browser other "edge")
          (chrome::set-session-profile other "q-9")
          (is (equal "brave" (chrome::session-target-browser sid)))
          (is (equal "p-2" (chrome::session-target-profile sid)))
          ;; /chrome browser saves the home choice and clears THIS session's
          ;; browser and profile overrides; other sessions keep theirs.
          (is (search "Chrome browser: Microsoft Edge" (slash-chrome "browser edge" sid)))
          (is (equal "edge" saved))
          (is (null (chrome::session-target-browser sid)))
          (is (null (chrome::session-target-profile sid)))
          (is (equal "edge" (chrome::session-target-browser other)) "other session keeps its browser")
          (is (equal "q-9" (chrome::session-target-profile other)) "other session keeps its profile")
          ;; auto clears this session's profile override, back to the home choice.
          (chrome::set-session-profile sid "p-3")
          (let ((text (slash-chrome "profile auto" sid)))
            (is (search "Chrome profile: auto" text))
            (is (search "home" text)))
          (is (null (chrome::session-target-profile sid)))
          ;; /chrome profile validates against whitespace and length.
          (is (search "without spaces" (slash-chrome "profile a b" sid)))
          (is (null (chrome::session-target-profile sid)) "invalid profile with space not saved")
          (is (search "too long" (slash-chrome (format nil "profile ~a" (make-string 129 :initial-element #\x)) sid)))
          (is (null (chrome::session-target-profile sid)) "oversized profile not saved")
          ;; session-target-text follows *browser*, never drifting to disk config.
          (let ((saved "vivaldi"))
            (with-saved-globals ((chrome::*browser* "brave")
                                 (chrome::*config-read* (lambda (path) (declare (ignore path)) saved)))
              (is (search "browser Brave (home)" (chrome::session-target-text sid)))))
          ;; No session bound: profile acts on a session like background does.
          (is (search "No session bound" (slash-chrome "profile p-4" nil)))
          (is (search "No session bound" (slash-chrome "profile auto" nil))))))))

(deftest chrome-cell-profile-config-validates-and-sets-target (with-chrome-port (port))
  (flet ((settings (profile)
           (nlk:section-settings (nlk:find-section '("chrome")) (nlk:json-object "profile" profile))))
    (is (equal "p-2" (getf (settings "p-2") :profile)))
    (is (equal "" (getf (settings "") :profile)) "blank means any live profile")
    (is (equal "" (getf (nlk:section-settings (nlk:find-section '("chrome")) (nlk:json-object)) :profile)) "absent defaults to blank")
    (is (signals-error nlk:config-refusal (settings 5)) "a non-string profile refuses")
    (is (signals-error nlk:config-refusal (settings "a b")) "an id with a space refuses"))
  (is (signals-error nlk:config-refusal (chrome-start "profile" 5)))
  (is (signals-error nlk:config-refusal (chrome-start "profile" "a b")))
  (with-cell-stop ((chrome-start "profile" "p-2"))
    (is (equal "p-2" chrome::*profile*))
    (is (search "profile p-2 (home)" (chrome::session-target-text nil))))
  (with-cell-stop ((chrome-start "profile" ""))
    (is (null chrome::*profile*) "blank profile setting leaves the target untargeted")))

(deftest chrome-cell-extension-install-is-upgrade-only-and-locked (with-temp-workspace (dir))
  ;; connector-home is the profiles directory's parent: DIR is this test's own home.
  (with-saved-globals ((nlk:*profiles-directory* (merge-pathnames "profiles/" dir))
                       (nlk::*folder-lock-wait* 1))
    (let* ((folder (chrome::extension-directory))
           (manifest (merge-pathnames "manifest.json" folder))
           (worker (merge-pathnames "service_worker.js" folder))
           (vendored (chrome::vendored-extension-version))
           (lock-path (nlk:folder-lock-path (chrome::extension-directory))))
      (is (equal (namestring dir) (namestring (chrome::connector-home))))
      (is (uiop:string-prefix-p (namestring (truename dir)) (namestring lock-path)) "connector lock sits inside the connector home, never its parent")
      (is (eql -1 (chrome::version-compare "0.15.51.7" "0.15.51.10")) "semver compares components as numbers, not text")
      (is (eql 0 (chrome::version-compare "1.2" "1.2.0")) "missing components count as zero")
      (is (eql 1 (chrome::version-compare "2.0" "1.9.9")))
      (is (null (chrome::version-compare "dev" "1.0")) "an unreadable version is not comparable")
      ;; Fresh install copies the shipped version, manifest.json last.
      (is (equal folder (chrome::install-extension)))
      (is (equal vendored (chrome::manifest-field folder "version")))
      ;; Upgrade-only: a newer copy already in place is never downgraded by an
      ;; older build starting.
      (write-temp-file manifest "{\"version\": \"99.0.0\"}")
      (write-temp-file worker "// newer copy")
      (chrome::install-extension)
      (is (equal "99.0.0" (chrome::manifest-field folder "version")) "newer copy kept")
      (is (equal "// newer copy" (uiop:read-file-string worker)) "its files untouched")
      ;; An older copy is refreshed to the shipped version.
      (write-temp-file manifest "{\"version\": \"0.0.1\"}")
      (chrome::install-extension)
      (is (equal vendored (chrome::manifest-field folder "version")))
      (is (not (equal "// newer copy" (uiop:read-file-string worker))))
      ;; Atomic writes leave no temp files behind.
      (let ((expected (mapcar #'file-namestring (uiop:directory-files (chrome::shipped-extension-directory)))))
        (is (null (set-difference (mapcar #'file-namestring (uiop:directory-files folder)) expected
                                  :test #'equal)) "the copy holds only the shipped files"))
      ;; Under the connector folder lock: a foreign process holding it keeps an
      ;; older copy untouched, and the next install upgrades once released.
      (write-temp-file manifest "{\"version\": \"0.0.2\"}")
      (ensure-directories-exist lock-path)
      (with-folder-lock-holder (lock-path)
        (is (signals-error error (chrome::install-extension)) "refused while another process holds the folder lock")
        (is (equal "0.0.2" (chrome::manifest-field folder "version")) "nothing written while the lock was held"))
      (chrome::install-extension)
      (is (equal vendored (chrome::manifest-field folder "version")) "upgraded once the lock is free"))))

(deftest chrome-cell-bridge-token-rereads-under-lock-and-serializes-threads (with-temp-workspace (dir))
  (with-saved-globals ((nlk:*profiles-directory* (merge-pathnames "profiles/" dir))
                       (nlk::*folder-lock-wait* 2))
    (let* ((first (chrome::bridge-token))
           (file (chrome::secret-file))
           (digits "0123456789abcdef"))
      (is (equal file (merge-pathnames "bridge-secret.txt" (chrome::extension-directory))))
      (is (equal first (chrome::bridge-token)) "reuses the stored secret")
      (is (>= (length first) 32))
      (is (every (lambda (c) (digit-char-p c 16)) first))
      ;; Two threads cold-starting together serialize and mint or read ONE secret.
      (delete-file file)
      (let* ((start (bt2:make-semaphore :name "chrome-token-start"))
             (results (make-array 2 :initial-element nil))
             (threads (loop for i below (length results)
                            collect (let ((slot i))
                                      (nlk:spawn "chrome-token-racer"
                                        (bt2:wait-on-semaphore start)
                                        (setf (aref results slot) (chrome::bridge-token)))))))
        (bt2:signal-semaphore start :count (length results))
        (mapc (lambda (thread) (bt2:join-thread thread)) threads)
        (is (equal (aref results 0) (aref results 1)) "two cold starts mint one secret")
        (is (equal (aref results 0) (chrome::bridge-token)) "and the file holds it"))
      ;; A foreign process holds the connector lock while a peer's secret lands:
      ;; the waiting call re-reads the file inside the lock instead of minting
      ;; over it (no split-brain secret between two cold starts).
      (let ((written (coerce (loop for i below 64 collect (char digits (mod i 16))) 'string))
            (got nil)
            (waiting (bt2:make-semaphore :name "chrome-token-waiting"))
            (thread nil)
            (lock-path (nlk:folder-lock-path (chrome::extension-directory))))
        (ensure-directories-exist lock-path)
        (with-folder-lock-holder (lock-path)
          (setf thread (nlk:spawn "chrome-token-waiter"
                         (bt2:signal-semaphore waiting)
                         (setf got (chrome::bridge-token))))
          (is (bt2:wait-on-semaphore waiting :timeout 5))
          (sleep 0.2)
          (is (null got) "the call waits while the folder lock is held")
          (nlk:write-file-atomically file (format nil "~a~%" written)
                                     :mode #o600 :directory-mode #o700))
        (bt2:join-thread thread)
        (is (equal written got) "the waiter re-reads the peer's secret inside the lock")
        (is (equal written (chrome::bridge-token)) "and keeps it")))))

(defmacro with-test-owner ((port-var owner-var &key (secret '(chrome::make-bridge-secret))) &body body)
  "A local bridge on an ephemeral port, OWNER-VAR bound, port PORT-VAR."
  `(let* ((,port-var (temp-gateway-port))
          (,owner-var (chrome::start-bridge :port ,port-var :version "0.15.51.7" :secret ,secret)))
     (nlk:with-cleanup ((chrome::stop-bridge ,owner-var))
       ,@body)))

(defmacro with-test-relay ((relay-var port secret) &body body)
  "OPEN-BRIDGE of PORT bound as RELAY-VAR and CHROME::*BRIDGE*; stopped on unwind."
  `(with-saved-globals (chrome::*bridge*)
     (let ((,relay-var (chrome::open-bridge :port ,port :secret ,secret :version "0.15.51.7")))
       (nlk:with-cleanup ((chrome::stop-bridge ,relay-var) (chrome::close-bridge))
         (setf chrome::*bridge* ,relay-var)
         ,@body))))

(deftest chrome-cell-doctor-relay-timeout-and-foreign-client ()
  (with-saved-globals ((chrome::*long-poll-seconds* 0.5)
                       (chrome::*profile-quiet-seconds* 2)
                       (chrome::*doctor-timeout-seconds* 0.25))
    (let ((secret (chrome::make-bridge-secret))
          (port nil))
      (with-test-owner (port owner :secret secret)
        (with-test-relay (relay port secret)
          ;; An extension connected through the owner that never answers in time:
          ;; the relayed doctor surfaces the timeout itself, never a bare line.
          (with-cell-stop ((start-fake-extension port (lambda (command)
                                                        (declare (ignore command))
                                                        (sleep 1.2)
                                                        (values t (nlk:json-object "ok" t)))
                                                  :secret secret :origin +fake-origin+
                                                  :browser "chrome" :instance "p1"))
            (is (await () (chrome::bridge-connected-p owner)))
            (let ((text (chrome::do-doctor)))
              (is (search "Chrome doctor:" text))
              (is (search "Timed out" text) "relay doctor names the timeout")
              (is (not (search "extension connected" text)))))
          ;; Another extension polling the port is named by the owner's
          ;; foreignClient: relayed status and doctor warn about it.
          (with-cell-stop ((start-fake-extension port #'echo-handler
                                                  :secret secret :origin +fake-origin+
                                                  :name "Nodecode Chrome Connector fake"
                                                  :browser "chrome" :instance "p1"))
            (is (await () (chrome::bridge-connected-p owner)))
            (with-cell-stop ((start-fake-extension port #'echo-handler
                                                    :secret secret :origin +fake-origin+
                                                    :name "Pi Chrome Connector abc"
                                                    :browser "chrome" :instance "p2"))
              (is (await () (search "Pi Chrome Connector abc"
                                    (or (nlk:json-value (nth-value 1 (bridge-http port :get "/status"))
                                                        :text "foreignClient")
                                        ""))))
              (is (search "another extension 'Pi Chrome Connector abc' is polling the port too"
                          (chrome::connection-line)))
              (let ((text (chrome::do-doctor)))
                (is (search "Pi Chrome Connector abc" text) "doctor warns about the foreign client the owner sees")))))))))

(deftest chrome-cell-doctor-local-foreign-client-warning ()
  ;; A foreign poller's name reaches the doctor report from the local bridge.
  (with-chrome-bridge (port bridge :version "0.15.51.7")
    (with-cell-stop ((start-fake-extension port #'echo-handler
                                            :name "Nodecode Chrome Connector fake"
                                            :browser "chrome" :instance "p1"))
      (is (await () (chrome::bridge-connected-p bridge)))
      (with-cell-stop ((start-fake-extension port #'echo-handler
                                              :name "Pi Chrome Connector abc"
                                              :browser "chrome" :instance "p2"))
        (is (await () (chrome::foreign-polling-p bridge)))
        (let ((text (chrome::do-doctor)))
          (is (search "Chrome doctor: extension" text))
          (is (search "Pi Chrome Connector abc" text) "a second extension polling the port is warned about"))
        (is (search "another extension 'Pi Chrome Connector abc' is polling the port too"
                    (chrome::connection-line)) "the local status line names the foreign poller too")))))
