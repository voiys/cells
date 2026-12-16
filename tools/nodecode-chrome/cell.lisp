;;;; cell.lisp --- START-CELL and the /chrome slash command.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The cell entry the loader finds by name: read the `chrome' section
;;;; once, refresh the loadable copy of the extension under the home, start
;;;; the bridge advertising the vendored extension's version, put the primer
;;;; on the manual, register /chrome, return the stop thunk. There is no
;;;; authorization step: a running cell is Chrome control for every
;;;; session. Config is materialized here and closed over; nothing rewrites it
;;;; later — the one operator toggle (background, in /chrome) is a session-state
;;;; row, not config.
;;;;
;;;; Config, a sibling top-level key next to `cells':
;;;;   "cells": ["nodecode-chrome"],
;;;;   "chrome": {"enabled": true,
;;;;              "browser": "chrome",
;;;;              "background": true,
;;;;              "screenshot_dir": "~/.nodecode/chrome-screenshots"}
;;;;
;;;; Slash output: every subcommand answers one line; the long-form reports
;;;; are model-facing ((chrome:status) via eval).

(in-package #:nodecode-chrome)

(defparameter *doctor-timeout-seconds* 10
  "Per-probe wait in /chrome doctor (pi-chrome's 10 s). Tests shorten it.")

;;; --- the manual -----------------------------------------------------------
;;; (help :chrome) answers it while the cell runs; a request carries the one
;;; line the :HELP clause below gives, never this text. Vocabulary here is the
;;; contract the surface (surface.lisp) keeps; change both together.

(defparameter +primer+
  "Chrome control through the nodecode-chrome cell: it drives the user's real, signed-in
Chrome profile via a companion extension. Everything is a Lisp function in the chrome:
package, called through eval. Every function returns a string.

  (chrome:snapshot &key mode query near-uid containing-text role-filter max-elements limit)
      mode: :auto (default) :interactive :forms :page-map :text :changes :full
      :query \"merge button\" ranks matches; :near-uid \"el-12\" sorts by proximity
  (chrome:inspect \"el-12\")                   one element in depth: context, nearby text/actions
  (chrome:click \"el-12\" &key snapshot)        also :selector \"css\" or :x N :y N instead of a uid
  (chrome:type \"text\" &key uid selector enter snapshot)
  (chrome:fill \"el-3\" \"text\" &key submit snapshot)
  (chrome:key \"Enter\" &key shift ctrl alt meta snapshot)
  (chrome:navigate \"https://...\" &key timeout-ms)
  (chrome:wait-for &key selector expression timeout-ms)
  (chrome:evaluate \"document.title\")          JSON-serializable value, as text
  (chrome:screenshot &key format full-page)   saves a file and returns its PATH; (look PATH) shows it
  (chrome:tabs)  (chrome:status)
  (chrome:send \"page.scroll\" :delta-y 800)    raw access to any extension action; keyword params
      map to camelCase (:include-snapshot -> includeSnapshot, :target -> targetId); returns the
      result as JSON text. Actions: tab.list/new/activate/close/group/ungroup, page.hover/drag/
      tap/upload/scroll, page.console.list, page.network.list, page.network.get, page.probe.
All actions accept :background (default t: Chrome keeps its focus; nil lets the user watch)
and :target / :url-includes / :title-includes to address an existing tab.

Rules:
1. Snapshot before you click or type. Prefer uids over selectors; uids come from the latest
   snapshot and die on navigation, so re-snapshot after navigate or a page-changing click.
2. Pass :snapshot t on click/type/fill/key to verify in one round trip.
3. Without a target, actions run in this session's own automation tab, never the user's
   active tab.
4. Calls block until Chrome answers (usually under 3 s). For navigate, wait-for, screenshot
   and slow pages pass yield_time_ms 40000 on the eval call so the form is not
   backgrounded; if you ever see status running, (eval-await ID) - never re-send the action.
5. CHROME-OFFLINE or a timeout naming the extension: ask the user to open /chrome and run its
   Doctor (or Install the extension when it was never loaded).
6. Output is capped near 6000 characters; zoom with :mode, :query, :near-uid or :limit.
7. Native file pickers, permission prompts and other browser chrome cannot be driven."
  "What (help :chrome) answers while the cell runs.")

(defparameter *chromium-browsers*
  '(("chrome" "Google Chrome" "chrome://extensions" "Google Chrome" ("google-chrome-stable" "google-chrome"))
    ("chromium" "Chromium" "chrome://extensions" "Chromium" ("chromium" "chromium-browser"))
    ("brave" "Brave" "brave://extensions" "Brave Browser" ("brave-browser" "brave"))
    ("edge" "Microsoft Edge" "edge://extensions" "Microsoft Edge" ("microsoft-edge-stable" "microsoft-edge"))
    ("vivaldi" "Vivaldi" "vivaldi://extensions" "Vivaldi" ("vivaldi-stable" "vivaldi"))
    ("arc" "Arc" "arc://extensions" "Arc" nil))
  "Chromium-based browsers /chrome knows: id, name, extensions page, macOS app
name, and Linux executables. The extension speaks the same chrome.* APIs and
chrome-extension:// origin in all of them.")

(defparameter *config-read* #'nle:config-get
  "The reader this cell asks for the operator's chosen browser.")

(defparameter *config-write* #'nle:config-set
  "The writer this cell uses to remember the chosen browser; tests watch it here.")

(defvar *browser* "chrome"
  "The Chromium browser id the extension is loaded in, from the config's
chrome.browser setting at start.")

(defun browser-entry (id)
  (find id *chromium-browsers* :key #'first :test #'string-equal))

(defun browser-name (id)
  (second (browser-entry id)))

(defun browser-page (id)
  (third (browser-entry id)))

(defun browser-openers (id)
  "The commands that show BROWSER ID's extensions page on this OS."
  (let ((entry (browser-entry id)))
    (when entry
      (destructuring-bind (key name page app exes) entry
        (declare (ignore key name))
        (cond ((uiop:os-macosx-p) (when app (list (list "open" "-a" app page))))
              ((uiop:os-windows-p) '())
              (t (loop for exe in exes collect (list exe page))))))))

(defparameter *open-command* #'browser-openers
  "Answers the opener commands for a browser id; tests stub this seam.")

(defparameter *folder-revealer* (and (uiop:os-macosx-p) '("open" "-R"))
  "The command /chrome onboard prefixes to the extension folder to show it in
the file manager, or NIL.")

(defun shipped-extension-directory ()
  (asdf:system-relative-pathname "nodecode-chrome" "browser-extension/"))

(defun connector-home ()
  "The default home, where the machine's one Chrome connector lives. Chrome is
one browser and 127.0.0.1:17318 one port for every profile, so the extension
copy and its secret are the machine's, not a home's: a profile's gateway
serves or relays the same bridge as the default home's instead of colliding."
  ;; The default home is the profiles directory's parent: ~/.nodecode/profiles/
  ;; under ~/.nodecode/, and a test's scratch profiles/ under its scratch home.
  (let ((profiles (uiop:ensure-directory-pathname nlk:*profiles-directory*)))
    (uiop:ensure-directory-pathname (uiop:pathname-parent-directory-pathname profiles))))

(defun extension-directory ()
  "The folder the operator loads unpacked: one copy per machine under the
default home, because the shipped folder moves with every release and Chrome
reloads an unpacked extension from the folder it was loaded from."
  (merge-pathnames "chrome-extension/" (connector-home)))

(defun manifest-field (directory key)
  (ignore-errors
   (nlk:json-value (nlk:decode-json (uiop:read-file-string
                                     (merge-pathnames "manifest.json" directory)))
                   :text key)))

(defun vendored-extension-version ()
  "The version in the shipped manifest.json — what the bridge advertises."
  ;; Read from the file, never hard-coded: the two can only drift together.
  (or (manifest-field (shipped-extension-directory) "version")
      (error "chrome: cannot read ~a" (shipped-extension-directory))))

(defun install-extension (&aux (source (shipped-extension-directory))
                               (target (extension-directory)))
  "Refresh the loadable copy when its version is not the shipped one; => its
folder. The extension, loaded from there, sees the newer version the bridge
advertises and reloads itself onto the new files."
  (unless (equal (manifest-field target "version") (vendored-extension-version))
    (ensure-directories-exist target)
    ;; manifest.json last: a half-copied folder still reads as the old version.
    (dolist (file (sort (uiop:directory-files source) #'string<
                        :key (lambda (file) (if (equal (file-namestring file) "manifest.json")
                                                "~" (file-namestring file)))))
      (uiop:copy-file file (merge-pathnames (file-namestring file) target))))
  target)

(defun secret-file ()
  "Where the bridge secret lives: inside the extension's loadable copy, so the
extension reads it as one of its own files and no other extension can."
  (merge-pathnames "bridge-secret.txt" (extension-directory)))

(defun unpacked-extension-origin (directory)
  "The Origin of the extension Chrome loads unpacked from DIRECTORY, or NIL
where it is not computed. Chrome names such an extension (no manifest key)
by the first 16 bytes of SHA-256 over its folder's absolute, symlink-free
path, in hex spelled a-p: crx_file::id_util GenerateIdForPath over
base::MakeAbsoluteFilePath."
  ;; Windows hashes the UTF-16 path with its drive letter folded, through
  ;; _wfullpath rather than a symlink-resolving realpath; unproved there, the
  ;; bridge pins the first authenticated Origin instead.
  #+win32 (declare (ignore directory))
  #+win32 nil
  #-win32
  (nlk:when-let (truename (ignore-errors (truename directory)))
    (format nil "chrome-extension://~a"
            (extension-id-for-path (string-right-trim "/" (uiop:native-namestring truename))))))

(defun extension-id-for-path (path)
  "Chrome's extension ID for PATH's bytes (crx_file::id_util GenerateId): the
first 32 hex digits of their SHA-256, each digit 0-f spelled a-p."
  (map 'string (lambda (c) (code-char (+ (char-code #\a) (digit-char-p c 16))))
       (subseq (nlk:sha256-text path) 7 39)))

(defun bridge-token (&aux (file (secret-file)))
  "This home's bridge secret, minted 0600 on first use and kept across
restarts. The extension sends it on every poll and result; a local tool
posting to /command sends it as `Authorization: Bearer <secret>'."
  (let ((text (ignore-errors (string-trim '(#\Space #\Tab #\Newline #\Return)
                                          (uiop:read-file-string file)))))
    (if (and text (>= (length text) 32) (every (lambda (c) (digit-char-p c 16)) text))
        text
        (let ((secret (make-bridge-secret)))
          (nlk:write-file-atomically file (format nil "~a~%" secret)
                                     :mode #o600 :directory-mode #o700)
          secret))))

(defun open-extensions-page (browser)
  "Show BROWSER's extensions page with the first command *OPEN-COMMAND* gives
that works: one still running after a second is a browser it started, reaped
when that exits; one that exited 0 handed the page to a running browser."
  (dolist (argv (funcall *open-command* browser))
    (nlk:bind (((pid _ _ process)
                (ignore-errors (nlk:spawn-program argv :output nil :error-output nil))))
      (when pid
        (let ((code (loop repeat 20
                          for code = (nlk:child-exit pid process)
                          when code return code
                          do (sleep 0.05))))
          (cond ((null code)
                 (nlk:spawn "chrome-onboard-reap" (nlk:wait-for-child pid process))
                 (return t))
                ((zerop code) (return t))))))))

;;; --- subcommands: each answers its text -----------------------------------

(defun connection-line (&aux (bridge (live-bridge))
                             (profiles (if (and bridge (not (relay-p bridge))) (profile-count bridge) 0)))
  (cond ((null bridge) "bridge not running")
        ((relay-p bridge) (relay-line bridge))
        ((< 1 profiles) (profiles-line profiles))
        ((bridge-connected-p bridge) "extension connected")
        ((foreign-polling-p bridge)
         (format nil "'~a' is polling instead; remove it at chrome://extensions and install this one from /chrome"
                 (bridge-foreign-name bridge)))
        ((unauthorized-polling-p bridge)
         "an extension without this bridge's secret is polling; reload it at chrome://extensions or install it from /chrome")
        ((poll-age-seconds bridge) "extension not polling")
        (t "extension never polled; install it from /chrome")))

(defun relay-line (relay)
  "CONNECTION-LINE for a process that relays through the port's owner."
  (multiple-value-bind (owner accepted) (relay-owner relay)
    (cond (accepted
           (let ((profiles (or (and owner (nlk:json-value owner :integer "chromeProfiles")) 0)))
             (format nil "relayed through the process serving 127.0.0.1:~d; ~a"
                     (relay-port relay)
                     (cond ((< 1 profiles) (profiles-line profiles))
                           ((and owner (nlk:json-value owner :boolean "connected")) "extension connected")
                           (t "extension not polling there")))))
          (owner (refused-secret-text relay))
          (t (format nil "127.0.0.1:~d is held by a process that is not a Chrome bridge; ~
                          this one takes it over once it is free"
                     (relay-port relay))))))

(defun do-status (session-id)
  (format nil "~a; background ~:[off~;on~] for this session"
          (connection-line) (session-background session-id)))

(defun do-background (session-id args &aux (word (string-downcase (string-trim " " args))))
  (cond
    ((member word '("on" "off") :test #'string=)
     (set-session-background session-id (string= word "on"))
     (format nil "Chrome background ~a for this session" word))
    (t (values (format nil "Chrome background is ~:[off~;on~] for this session"
                       (session-background session-id))
               (panel session-id)))))

(defun do-doctor ()
  "pi-chrome's doctor, one line: version probe, evaluate, page probe."
  ;; It calls the bridge directly, outside any session.
  ;; The page checks run in a tab of the doctor's own, on the bridge's /status
  ;; page (a fresh tab is about:blank, which no extension may script), closed
  ;; after.
  (nlk:with-handlers ((chrome-error (condition)
                        (format nil "Chrome doctor: ~a" condition)))
    (let ((bridge (or (live-bridge) (error 'chrome-offline))))
      (flet ((ask (action &rest params)
               (let ((object (nlk:json-object "sessionKey" "doctor" "foreground" :false)))
                 (loop for (key value) on params by #'cddr
                       do (setf (gethash key object) value))
                 (bridge-send bridge action object :timeout *doctor-timeout-seconds*))))
        (nlk:with-cleanup ((ignore-errors (ask "automation.cleanup")))
          (doctor-report bridge (ask "tab.version")
                         (progn (ask "page.navigate" "url" (format nil "~a/status" (bridge-url bridge)))
                                (ask "page.evaluate" "expression" "1+1" "awaitPromise" t))
                         (ask "page.probe")))))))

(defun doctor-report (bridge version value probe)
  "The doctor's line from its three answers."
  (let ((extension-version (jv version :text "extensionVersion"))
        (warnings '()))
    (unless (equal extension-version (advertised-version bridge))
      (push (format nil "extension ~a differs from vendored ~a: reload it at chrome://extensions"
                    extension-version (advertised-version bridge))
            warnings))
    (unless (eql value 2)
      (push "evaluate did not answer 2" warnings))
    (unless (eql (jv probe :number "arithmetic") 2)
      (push "page probe failed" warnings))
    (when (jv probe :boolean "webdriver")
      (push "Chrome reports navigator.webdriver to sites" warnings))
    (when (and (bridge-p bridge) (foreign-polling-p bridge))
      (push (format nil "'~a' also polls this port: remove it at chrome://extensions"
                    (bridge-foreign-name bridge))
            warnings))
    (format nil "Chrome doctor: extension ~a ok, evaluate ok, probe ok (~a)~@[; ~{~a~^; ~}~]"
            extension-version
            (or (ignore-errors (let ((location (jv probe :text "location")))
                                 (or (quri:uri-authority (quri:uri location)) location)))
                "?")
            warnings)))

(defun chosen-browser ()
  "The browser id remembered in the shared config, or NIL when never chosen."
  (let ((value (funcall *config-read* '("chrome" "browser"))))
    (and (stringp value) (plusp (length value))
         (string-downcase (string-trim " " value)))))

(defun save-browser (id)
  "Remember browser ID in the shared config and for this image."
  (funcall *config-write* '("chrome" "browser") id)
  (setf *browser* id))

(defun browser-dialog (&optional (command "/chrome onboard"))
  "The dialog of every Chromium browser, the default marked; a row picks one."
  (let ((current (or (chosen-browser) *browser* "chrome")))
    (nle:list-dialog
     :title "Chrome browser"
     :summary "Which Chromium browser should load the extension? Chrome is the default"
     :rows (loop for entry in *chromium-browsers*
                 for id = (first entry)
                 collect (nle:run-row (second entry)
                                      (format nil "~a ~a" command id)
                                      :detail (third entry)
                                      :mark (if (string-equal id current) "●" "")
                                      :mark-tone :accent)))))

(defun onboard-browser (id)
  "Open browser ID's extensions page and show the folder to load unpacked."
  (let ((folder (namestring (install-extension)))
        (page (browser-page id)))
    (open-extensions-page id)
    (when *folder-revealer*
      (nlk:bind (((pid _ _ process)
                  (ignore-errors (nlk:spawn-program (append *folder-revealer* (list folder))
                                                    :output nil :error-output nil))))
        (when pid (nlk:spawn "chrome-onboard-reap" (nlk:wait-for-child pid process)))))
    (format nil "Load unpacked at ~a, Developer mode on and left on: ~a ~
                 (remove any 'Pi Chrome Connector' first)"
            page folder)))

(defun do-onboard (args)
  "The /chrome onboard command: choose a browser first time, then open its
page and tell the operator the folder to load."
  (let* ((word (string-downcase (string-trim " " args)))
         (chosen (chosen-browser)))
    (cond
      ((plusp (length word))
       (if (browser-entry word)
           (progn
             (unless (and chosen (string-equal chosen word))
               (save-browser word))
             (onboard-browser word))
           (values (format nil "/chrome: ~a is not a browser it knows (~{~a~^, ~})"
                           word (mapcar #'first *chromium-browsers*))
                   (browser-dialog))))
      (chosen (onboard-browser chosen))
      (t (values "Which browser should load the extension? Chrome is the default; pick one:"
                 (browser-dialog))))))

(defun do-browser (args &aux (word (string-downcase (string-trim " " args))))
  "The /chrome browser command: show or change the remembered Chromium browser."
  (cond
    ((zerop (length word))
     (let ((id (or (chosen-browser) *browser* "chrome")))
       (values (format nil "Chrome browser: ~a (choose one; Chrome is the default)"
                       (browser-name id))
               (browser-dialog "/chrome browser"))))
    ((not (browser-entry word))
     (values (format nil "/chrome: ~a is not a browser it knows (~{~a~^, ~})"
                     word (mapcar #'first *chromium-browsers*))
             (browser-dialog "/chrome browser")))
    (t
     (save-browser word)
     (format nil "Chrome browser: ~a; load the extension there with /chrome onboard"
             (browser-name word)))))

(defun panel (session-id)
  "The dialog bare /chrome answers: a row for each thing it does, and for a
session's own eval, whether its Chrome work stays in background tabs."
  (let ((session (and (stringp session-id) (nlk:store-open-p))))
    (nle:list-dialog
     :title "Chrome" :summary (connection-line)
     :rows (append
            (list (nle:run-row "Status" "/chrome status" :detail "the bridge, the extension and this session's tabs")
                  (nle:run-row "Doctor" "/chrome doctor" :detail "probe the extension: its version, an evaluate, a page")
                  (nle:run-row "Install the extension" "/chrome onboard"
                               :detail (format nil "open ~a and the folder to load unpacked"
                                               (browser-page *browser*))))
            (when session
              (let ((on (session-background session-id)))
                (list (nle:run-row "Leave Chrome's focus alone" "/chrome background on"
                                   :detail "this session's actions work behind whatever you look at"
                                   :mark (if on "●" "") :mark-tone :accent)
                      (nle:run-row "Bring Chrome forward" "/chrome background off"
                                   :detail "this session's actions take Chrome's focus"
                                   :mark (if on "" "●") :mark-tone :accent))))
            (list (nle:run-row (format nil "Browser: ~a" (browser-name *browser*))
                               "/chrome browser"
                               :detail "which Chromium browser to drive: Chrome, Chromium, Brave, Edge, Vivaldi or Arc"))))))

(defun run-subcommand (session-id args)
  (let* ((tokens (nlk:split-words args))
         (head (string-downcase (or (first tokens) "")))
         (rest (format nil "~{~a~^ ~}" (rest tokens))))
    (macrolet ((with-session (&body body)
                 `(if (and (stringp session-id) (nlk:store-open-p))
                      (progn ,@body)
                      "No session bound to this command")))
      (nlk:dispatch head string=
        ("" (values (connection-line) (panel session-id)))
        ("status" (do-status session-id))
        ("background" (with-session (do-background session-id rest)))
        ("browser" (do-browser rest))
        ("doctor" (do-doctor))
        ("onboard" (do-onboard rest))
        (t (values (format nil "/chrome: ~a is not one of its choices" head) (panel session-id)))))))

;;; --- the entry ------------------------------------------------------------

(nle:define-cell chrome
  (:section ("chrome")
    (:guide "browser picks the Chromium browser; background decides whether actions keep Chrome's focus")
    ("browser" :choice :options '("chrome" "chromium" "brave" "edge" "vivaldi" "arc")
               :default "chrome"
               :doc "which Chromium browser the extension is loaded in; /chrome browser changes it")
    ("background" :boolean :default t
                  :doc "whether actions keep Chrome's focus by default; /chrome sets a session's own")
    ("screenshot_dir" :directory :default "chrome-screenshots/"
                      :doc "where a screenshot lands; a leading ~/ expands"))
  ;; A refused section signals NLK:CONFIG-REFUSAL, the loader's one loud
  ;; warning. A port another process serves is no refusal: this process
  ;; relays through it (OPEN-BRIDGE, nodecode#169).
  (:start (lambda ()
            (setf *screenshot-dir* (setting :screenshot-dir)
                  *background* (setting :background)
                  *browser* (setting :browser))
            (close-bridge)
            (install-extension)
            (setf *bridge* (open-bridge :version (vendored-extension-version)
                                         :name (manifest-field (shipped-extension-directory) "name")
                                         :secret (bridge-token)
                                         ;; The secret lives in that folder, so the extension loaded
                                         ;; from it is the only one that holds it rightfully.
                                         :extension-origin (unpacked-extension-origin
                                                            (extension-directory))))
            (nle:on-stop #'close-bridge)))
  (:help :chrome "chrome: the operator's real, signed-in Chrome - snapshot, click, type, navigate" +primer+)
  (:command "chrome" (lambda (args session-id) (run-subcommand session-id args))
            :label "Chrome"
            :catches 'chrome-error
            :description "Chrome control: the connection, the doctor, the extension, background tabs"))
