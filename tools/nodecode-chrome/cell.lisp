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

(defparameter *config-read* #'nle:config-get
  "The reader this cell asks for the operator's chosen browser.")

(defparameter *config-write* #'nle:config-set
  "The writer this cell uses to remember the chosen browser; tests watch it here.")

(defun browser-ids ()
  (mapcar (lambda (entry) (getf entry :id)) *chromium-browsers*))

(defun mac-app-name (entry)
  "ENTRY's macOS app name without the .app suffix, the form `open -a' takes."
  (let ((app (getf entry :mac-app)))
    (if (and app (uiop:string-suffix-p app ".app"))
        (subseq app 0 (- (length app) 4))
        app)))

(defun current-os ()
  "The operating system as one keyword: :MACOS, :WINDOWS or :LINUX."
  (cond ((uiop:os-macosx-p) :macos)
        ((uiop:os-windows-p) :windows)
        (t :linux)))

(defun browser-openers (id &key (os (current-os)) resolved)
  "The commands that show BROWSER ID's extensions page on OS. RESOLVED, when
given, is the installed app bundle or executable path to run instead of the
registry's name: macOS opens the bundle, Linux runs the executable, Windows
starts it through cmd."
  (let ((entry (browser-entry id)))
    (when entry
      (let ((page (browser-page id)))
        (ecase os
          (:macos (list (list "open" "-a" (or resolved (mac-app-name entry)) page)))
          (:windows (list (list "cmd" "/c" "start" ""
                                (or resolved (first (getf entry :win-exes)))
                                page)))
          (:linux (if resolved
                      (list (list resolved page))
                      (loop for exe in (getf entry :linux-exes)
                            collect (list exe page)))))))))

;;; --- which browsers this machine has --------------------------------------
;;; The registry is the vocabulary; these probes answer what is installed,
;;; running and default here. Each OS fact has one seam a test stubs, so no
;;; test depends on the apps on the host.

(defun split-lines (text)
  "TEXT split on CR or LF, empty lines dropped."
  (loop with lines = '()
        with start = 0
        for index from 0 below (length text)
        when (member (char text index) '(#\Newline #\Return))
          do (when (< start index) (push (subseq text start index) lines))
             (setf start (1+ index))
        finally (when (< start (length text)) (push (subseq text start) lines))
                (return (nreverse lines))))

(defun executable-on-path (name)
  "NAME's pathname in the first PATH directory holding it, or NIL."
  (let ((names #+win32 (if (find #\. name)
                           (list name)
                           (mapcar (lambda (extension)
                                     (concatenate 'string name extension))
                                   (uiop:split-string (or (uiop:getenv "PATHEXT")
                                                          ".COM;.EXE;.BAT;.CMD")
                                                      :separator ";")))
              #-win32 (list name)))
    (loop for directory in (uiop:split-string (or (uiop:getenv "PATH") "")
                                              :separator #+win32 ";" #-win32 ":")
          for folder = (and (plusp (length directory))
                            (ignore-errors (uiop:parse-native-namestring directory
                                                                        :ensure-directory t)))
          thereis (and folder
                       (loop for file in names
                             thereis (ignore-errors (probe-file (merge-pathnames file folder))))))))

(defun process-command-list ()
  "The command of every running process, as far as this OS lists it: ps on
macOS and Linux, tasklist on Windows."
  (if (uiop:os-windows-p)
      (nlk:bind (((out _ _) (nlk:run-bounded '("tasklist" "/fo" "csv" "/nh") :seconds 2)))
        (loop for line in (split-lines (or out ""))
              for comma = (position #\, line)
              for name = (string-trim "\"" (subseq line 0 (or comma (length line))))
              when (plusp (length name)) collect name))
      (nlk:bind (((out _ _) (nlk:run-bounded '("ps" "-A" "-o" "comm=") :seconds 2)))
        (loop for line in (split-lines (or out ""))
              for command = (string-trim " " line)
              when (plusp (length command)) collect command))))

(defparameter *mac-app-directories*
  (list (uiop:parse-native-namestring "/Applications/" :ensure-directory t)
        (uiop:parse-native-namestring "/System/Applications/" :ensure-directory t)
        (merge-pathnames "Applications/" (user-homedir-pathname)))
  "macOS folders an .app bundle is looked for in; tests bind this seam.")

(defparameter *executable-lookup* #'executable-on-path
  "Answers an executable name's pathname on PATH, or NIL; tests stub this seam.")

(defparameter *windows-install-roots*
  (lambda ()
    (loop for name in '("LOCALAPPDATA" "PROGRAMFILES" "PROGRAMFILES(X86)")
          for value = (uiop:getenv name)
          when (and value (plusp (length value))) collect value))
  "Answers the root folders a Windows browser installs under; tests stub this seam.")

(defparameter *process-lister* #'process-command-list
  "Answers the command of every running process; tests stub this seam.")

(defun path-string (path)
  "PATH as a native namestring with no trailing directory separator."
  (string-right-trim '(#\/ #\\) (uiop:native-namestring path)))

(defun mac-app-path (entry)
  "The .app bundle pathname of browser ENTRY in *MAC-APP-DIRECTORIES*, or NIL."
  (loop with app = (getf entry :mac-app)
        for directory in *mac-app-directories*
        for candidate = (merge-pathnames app directory)
        for found = (uiop:directory-exists-p candidate)
        when found return (uiop:ensure-directory-pathname found)))

(defun path-under (root segments)
  "The native pathname of SEGMENTS (folders then a file name) under ROOT."
  (let ((directory (uiop:ensure-directory-pathname
                    (if (stringp root)
                        (uiop:parse-native-namestring root :ensure-directory t)
                        root))))
    (dolist (segment (butlast segments))
      (setf directory (merge-pathnames (format nil "~a/" segment) directory)))
    (merge-pathnames (car (last segments)) directory)))

(defun windows-installed-path (entry roots)
  "ENTRY's executable path under the first folder in ROOTS holding it, or NIL."
  (loop for root in roots
        thereis (loop for segments in (getf entry :win-paths)
                      for candidate = (ignore-errors (path-under root segments))
                      when (and candidate (probe-file candidate))
                        return (probe-file candidate))))

(defun browser-installed-path (id &key (os (current-os)))
  "Where browser ID is installed on OS, or NIL: its .app bundle pathname on
macOS, its executable pathname on Linux and Windows."
  (let ((entry (browser-entry id)))
    (when entry
      (ecase os
        (:macos (mac-app-path entry))
        (:linux (loop for exe in (getf entry :linux-exes)
                      for found = (funcall *executable-lookup* exe)
                      when found return found))
        (:windows (or (windows-installed-path entry (funcall *windows-install-roots*))
                      (loop for command in (getf entry :win-exes)
                            for found = (funcall *executable-lookup* command)
                            when found return found)))))))

(defun installed-browser-ids (&key (os (current-os)))
  "The ids of the Chromium browsers installed on OS."
  (loop for entry in *chromium-browsers*
        for id = (getf entry :id)
        when (browser-installed-path id :os os) collect id))

(defun process-basename (command)
  "COMMAND's executable name without directories or surrounding space."
  (let* ((trimmed (string-trim (list #\Space #\Tab #\" #\Return) command))
         (slash (position #\/ trimmed :from-end t))
         (backslash (position #\\ trimmed :from-end t))
         (start (1+ (max (or slash -1) (or backslash -1)))))
    (subseq trimmed start)))

(defun browser-running-p (id &key (os (current-os)) (commands (funcall *process-lister*)))
  "Whether browser ID runs now: one of COMMANDS has its process name on OS."
  (let ((entry (browser-entry id)))
    (when entry
      (let ((wanted (ecase os
                      (:macos (list (first (getf entry :mac-processes))))
                      (:windows (getf entry :win-processes))
                      (:linux (getf entry :linux-processes)))))
        (and (loop for command in commands
                   for base = (process-basename command)
                   thereis (member base wanted :test #'string-equal))
             t)))))

(defun running-browser-ids (&key (os (current-os)))
  "The ids of the Chromium browsers running on OS."
  (let ((commands (funcall *process-lister*)))
    (loop for entry in *chromium-browsers*
          for id = (getf entry :id)
          when (browser-running-p id :os os :commands commands) collect id)))

(defun bundle-id-browser (bundle-id)
  "The browser id whose macOS bundle id is BUNDLE-ID, or NIL."
  (loop for entry in *chromium-browsers*
        when (and bundle-id (string-equal bundle-id (getf entry :mac-bundle)))
          return (getf entry :id)))

(defun default-browser-from-handlers (handlers)
  "The browser id macOS's LaunchServices HANDLERS pick for https, else http, or NIL."
  (flet ((handler-bundle (scheme)
           (loop for handler in handlers
                 when (equal scheme (nlk:json-value handler :text "LSHandlerURLScheme"))
                   return (or (nlk:json-value handler :text "LSHandlerRoleAll")
                              (nlk:json-value handler :text "LSHandlerRoleViewer")))))
    (loop for scheme in '("https" "http")
          for bundle = (handler-bundle scheme)
          for id = (bundle-id-browser bundle)
          when id return id)))

(defparameter *launch-services-plist*
  (merge-pathnames "Library/Preferences/com.apple.LaunchServices/com.apple.launchservices.secure.plist"
                   (user-homedir-pathname))
  "macOS's LaunchServices handler list; tests bind this seam.")

(defun launch-services-handlers ()
  "The LSHandler records in *LAUNCH-SERVICES-PLIST*, or NIL when unreadable."
  (when (probe-file *launch-services-plist*)
    (nlk:bind (((out _ status)
                (nlk:run-bounded (list "plutil" "-extract" "LSHandlers" "json" "-o" "-"
                                       (uiop:native-namestring *launch-services-plist*))
                                :seconds 2)))
      (when (and (eql status 0) out (plusp (length out)))
        (ignore-errors
         (let ((value (nlk:decode-json out)))
           (coerce (or (nlk:json-value value :array) #()) 'list)))))))

(defparameter *mac-handlers-reader* #'launch-services-handlers
  "Answers macOS's LaunchServices handler records; tests stub this seam.")

(defun default-browser-from-desktop-file (desktop)
  "The browser id the freedesktop DESKTOP file name names, or NIL."
  (let ((name (string-downcase (or desktop ""))))
    (cond ((search "google-chrome" name) "chrome")
          ((search "chromium" name) "chromium")
          ((search "brave" name) "brave")
          ((search "microsoft-edge" name) "edge")
          ((search "vivaldi" name) "vivaldi")
          ((uiop:string-prefix-p "arc" name) "arc"))))

(defun xdg-default-browser ()
  "What xdg-settings reports as this desktop's default web browser, or NIL."
  (nlk:bind (((out _ status) (nlk:run-bounded '("xdg-settings" "get" "default-web-browser")
                                              :seconds 2)))
    (when (eql status 0)
      (let ((text (and out (string-trim '(#\Space #\Tab #\Newline #\Return) out))))
        (and text (plusp (length text)) text)))))

(defparameter *xdg-settings-reader* #'xdg-default-browser
  "Answers the xdg-settings default web browser desktop file; tests stub this seam.")

(defun default-browser-id (&key (os (current-os)))
  "This OS's default browser as a browser id, or NIL where it cannot be read."
  (ecase os
    (:macos (default-browser-from-handlers (funcall *mac-handlers-reader*)))
    (:linux (default-browser-from-desktop-file (funcall *xdg-settings-reader*)))
    (:windows nil)))

(defparameter *installed-browsers* #'installed-browser-ids
  "Answers the ids of the Chromium browsers installed here; tests stub this seam.")

(defparameter *running-browsers* #'running-browser-ids
  "Answers the ids of the Chromium browsers running here; tests stub this seam.")

(defparameter *default-browser* #'default-browser-id
  "Answers the system default browser id here, or NIL; tests stub this seam.")

(defun installed-browser-openers (id)
  "BROWSER-OPENERS for ID, naming its installed app or executable when found."
  (let ((path (browser-installed-path id)))
    (browser-openers id :resolved (and path (path-string path)))))

(defparameter *open-command* #'installed-browser-openers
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

;;; --- browser and extension diagnosis --------------------------------------

(defun directory-pathname (thing)
  (uiop:ensure-directory-pathname
   (if (stringp thing) (uiop:parse-native-namestring thing) thing)))

(defun path-with (base segments)
  (let ((path (directory-pathname base)))
    (dolist (segment segments path)
      (setf path (merge-pathnames (format nil "~a/" segment) path)))))

(defun file-under (base segments)
  (if (null segments)
      (directory-pathname base)
      (merge-pathnames (car (last segments)) (path-with base (butlast segments)))))

(defun browser-installed-p (id)
  "Whether browser ID is installed on this OS, from the detection seams."
  (and (browser-installed-path id) t))

(defun read-json-object-file (path)
  (ignore-errors
   (let ((object (and (probe-file path)
                      (nlk:decode-json (uiop:read-file-string path)))))
     (and (hash-table-p object) object))))

(defun linux-config-home (browser home)
  (let* ((configured (and (string-equal browser "chrome") (uiop:getenv "CHROME_CONFIG_HOME")))
         (value (or (and configured (plusp (length configured)) configured)
                    (uiop:getenv "XDG_CONFIG_HOME"))))
    (if (and value (plusp (length value)))
        (directory-pathname value)
        (path-with home (list ".config")))))

(defun browser-user-data-directory (browser)
  "BROWSER's user data directory on this OS, or NIL for an unknown browser."
  (let ((home (user-homedir-pathname)))
    (cond
      ((uiop:os-macosx-p)
       (let ((segments (browser-location browser :user-data-mac)))
         (and segments (path-with home segments))))
      ((uiop:os-windows-p)
       (let ((value (uiop:getenv "LOCALAPPDATA"))
             (segments (browser-location browser :user-data-win)))
         (and segments
              (path-with (if (and value (plusp (length value)))
                             (directory-pathname value)
                             (path-with home (list "AppData" "Local")))
                         segments))))
      (t
       (let ((segments (browser-location browser :user-data-linux)))
         (and segments
              (path-with (linux-config-home browser home)
                         (if (string= (first segments) ".config")
                             (rest segments) segments))))))))

(defun profile-sort-key (name)
  (cond
    ((string= name "Default") 0)
    ((uiop:string-prefix-p "Profile " name)
     (let ((rest (subseq name (length "Profile "))))
       (if (and (plusp (length rest)) (every #'digit-char-p rest))
           (parse-integer rest)
           -1)))
    (t -1)))

(defun profile-directory-p (name)
  (or (string= name "Default")
      (plusp (profile-sort-key name))))

(defun usable-profile-p (root name)
  (ignore-errors
   (probe-file (merge-pathnames "Preferences" (path-with root (list name))))))

(defun profile-directory-names (root)
  (let ((directories (ignore-errors (uiop:subdirectories root))))
    (loop for directory in directories
          for name = (car (last (pathname-directory directory)))
          when (and name (profile-directory-p name))
            collect name)))

(defun local-state-active-profiles (local-state)
  (let ((last-used (nlk:json-value local-state :text "profile" "last_used"))
        (active (nlk:json-value local-state :array "profile" "last_active_profiles")))
    (remove-duplicates
     (append (and last-used (list last-used))
             (and active (map 'list (lambda (name) (and (stringp name) name)) active)))
     :test #'string=)))

(defun browser-profile-names (root local-state)
  "ROOT's usable profiles, Local State's last-used and active profiles first."
  (let* ((usable (remove-if-not (lambda (name) (usable-profile-p root name))
                                (profile-directory-names root)))
         (preferred (remove-if-not (lambda (name)
                                     (and name (member name usable :test #'string=)))
                                   (local-state-active-profiles local-state)))
         (others (sort (set-difference usable preferred :test #'string=)
                       #'< :key #'profile-sort-key)))
    (append preferred others)))

(defun extension-folder-text ()
  (let ((true (ignore-errors (truename (extension-directory)))))
    (string-right-trim "/\\" (uiop:native-namestring (or true (extension-directory))))))

(defun connector-extension-id ()
  (let ((origin (unpacked-extension-origin (extension-directory))))
    (and origin
         (if (uiop:string-prefix-p "chrome-extension://" origin)
             (subseq origin (length "chrome-extension://"))
             origin))))

(defun path-equal-p (first second)
  (and first second
       (string-equal (string-right-trim "/\\" first)
                     (string-right-trim "/\\" second))))

(defun extension-settings-entry (preferences connector-id folder)
  (let ((settings (nlk:json-value preferences :object "extensions" "settings")))
    (when settings
      (or (and connector-id (gethash connector-id settings))
          (loop for key being the hash-keys of settings using (hash-value entry)
                when (and (hash-table-p entry)
                          (path-equal-p (nlk:json-value entry :text "path") folder))
                  return entry)))))

(defun extension-entry-status (entry)
  (let* ((path (nlk:json-value entry :text "path"))
         (state (nlk:json-value entry :integer "state"))
         (reasons (nlk:json-value entry :any "disable_reasons"))
         (disabled (or (eql state 0)
                       (and (vectorp reasons) (plusp (length reasons)))
                       (and (numberp reasons) (/= reasons 0))))
         (installed (or (null path)
                        (and (plusp (length path))
                             (ignore-errors (probe-file (directory-pathname path))))))
         (version (or (nlk:json-value entry :text "manifest" "version")
                      (and installed path (plusp (length path))
                           (ignore-errors (manifest-field (directory-pathname path) "version"))))))
    (cond
      ((not installed) (list :state :missing))
      (disabled (list :state :disabled :version version))
      (t (list :state :enabled :version version)))))

(defun read-profile-extension (profile-dir connector-id folder)
  (let ((readable nil))
    (dolist (name '("Secure Preferences" "Preferences")
                  (and readable (list :state :missing)))
      (let ((preferences (read-json-object-file (merge-pathnames name profile-dir))))
        (when preferences
          (setf readable t)
          (let ((entry (extension-settings-entry preferences connector-id folder)))
            (when entry
              (return (extension-entry-status entry)))))))))

(defun extension-status-in-directory (root connector-id folder)
  "Best-effort connector status from ROOT's Local State and profile preferences.
=> plist (:state :enabled/:disabled/:missing :version ... :profile ...) or NIL
when no profile preferences can be read."
  (let* ((root (directory-pathname root))
         (local-state (read-json-object-file (merge-pathnames "Local State" root)))
         (profiles (browser-profile-names root local-state))
         (statuses (loop for name in profiles
                         for status = (read-profile-extension
                                       (path-with root (list name)) connector-id folder)
                         when status
                           collect (list* :profile name status))))
    (or (find :enabled statuses :key (lambda (status) (getf status :state)))
        (find :disabled statuses :key (lambda (status) (getf status :state)))
        (first statuses))))

(defun extension-profile-status (&optional (browser *browser*))
  "Connector status read from BROWSER's Chromium profile preferences; NIL when unreadable."
  (let ((root (browser-user-data-directory browser)))
    (and root
         (extension-status-in-directory root (connector-extension-id) (extension-folder-text)))))

(defparameter *browser-installed-p* #'browser-installed-p
  "Answers whether a browser id is installed; tests stub this seam.")

(defparameter *browser-running-p* #'browser-running-p
  "Answers whether a browser id is running; tests stub this seam.")

(defparameter *extension-profile-status* #'extension-profile-status
  "Answers the connector status from a browser's profile preferences, or NIL
when unreadable; tests stub this seam.")

(defun find-enabled-browser (browser)
  (dolist (entry *chromium-browsers*)
    (let ((id (getf entry :id)))
      (unless (string-equal id browser)
        (let ((status (ignore-errors (funcall *extension-profile-status* id))))
          (when (eq (getf status :state) :enabled)
            (return id)))))))

(defun browser-diagnosis (&optional (browser *browser*))
  "Why BROWSER's extension may not be polling, from best-effort local probes.
=> plist with :STATE and the browser's :NAME, :PAGE, :FOLDER and details."
  (let ((name (or (browser-name browser) browser))
        (page (or (browser-page browser) "chrome://extensions"))
        (folder (extension-folder-text)))
    (flet ((result (state &rest details)
             (list* :state state :browser browser :name name :page page :folder folder details)))
      (cond
        ((not (funcall *browser-installed-p* browser))
         (result :not-installed))
        ((not (funcall *browser-running-p* browser))
         (result :not-running))
        (t
         (let* ((status (ignore-errors (funcall *extension-profile-status* browser)))
                (state (getf status :state))
                (version (getf status :version)))
           (cond
             ((eq state :disabled)
              (result :disabled :profile (getf status :profile)))
             ((and version (not (equal version (vendored-extension-version))))
              (result :version-mismatch :version version
                                         :vendored (vendored-extension-version)))
             ((eq state :missing)
              (let ((other (find-enabled-browser browser)))
                (if other
                    (result :wrong-browser :other other
                                            :other-name (browser-name other))
                    (result :missing))))
             ((eq state :enabled)
              (result :enabled :profile (getf status :profile)))
             (t
              (result :unknown)))))))))

(defun diagnosis-next-step (diagnosis)
  "One clear next step for a BROWSER-DIAGNOSIS plist."
  (let ((name (getf diagnosis :name))
        (page (getf diagnosis :page))
        (folder (getf diagnosis :folder)))
    (case (getf diagnosis :state)
      (:not-installed
       (format nil "~a is not installed; run /chrome browser to choose another" name))
      (:not-running
       (format nil "open ~a and load the extension from ~a at ~a" name folder page))
      (:disabled
       (format nil "'Nodecode Chrome Connector' is disabled in ~a; enable it at ~a (loaded from ~a)"
               name page folder))
      (:wrong-browser
       (format nil "the extension is loaded in ~a; run /chrome browser ~a, or load it from ~a at ~a"
               (getf diagnosis :other-name) (getf diagnosis :other) folder page))
      (:version-mismatch
       (format nil "extension ~a differs from vendored ~a in ~a; reload it at ~a"
               (getf diagnosis :version) (getf diagnosis :vendored) name page))
      (:missing
       (format nil "load the extension from ~a at ~a in ~a" folder page name))
      (:enabled
       (format nil "reload 'Nodecode Chrome Connector' at ~a (loaded from ~a)" page folder))
      (t
       (format nil "load the extension from ~a at ~a in ~a" folder page name)))))

(defun profile-version-warning (&optional (browser *browser*))
  "A reload hint when BROWSER's profile prefs list a different connector version."
  (let* ((status (ignore-errors (funcall *extension-profile-status* browser)))
         (version (getf status :version)))
    (when (and version (not (equal version (vendored-extension-version))))
      (format nil "extension ~a differs from vendored ~a: reload it at ~a"
              version (vendored-extension-version) (extension-page browser)))))

(defun browser-polling-warning (&optional (browser *browser*))
  "A hint when BROWSER polls this bridge but local state says another browser does."
  (let ((diagnosis (ignore-errors (browser-diagnosis browser))))
    (case (getf diagnosis :state)
      (:not-installed
       (format nil "~a is not installed; run /chrome browser to choose another"
               (getf diagnosis :name)))
      (:not-running
       (format nil "~a is not running; the extension polls from another browser or profile"
               (getf diagnosis :name)))
      (:disabled
       (format nil "the extension is disabled in ~a; enable it at ~a"
               (getf diagnosis :name) (getf diagnosis :page)))
      (:wrong-browser
       (format nil "the extension is loaded in ~a, not ~a; run /chrome browser ~a"
               (getf diagnosis :other-name) (getf diagnosis :name) (getf diagnosis :other)))
      (:missing
       (format nil "the extension polls this bridge, but not from ~a; run /chrome browser to name it"
               (getf diagnosis :name)))
      (t nil))))

(defun connected-warnings (&optional (browser *browser*))
  "Profile-derived hints for a bridge that has an extension polling it."
  (remove nil (list (profile-version-warning browser)
                    (browser-polling-warning browser))))

;;; --- subcommands: each answers its text -----------------------------------

(defun connection-line (&aux (bridge (live-bridge))
                             (profiles (if (and bridge (not (relay-p bridge))) (live-profiles bridge) '())))
  (let* ((chosen (if bridge (preferred-browser bridge) *browser*))
         (page (extension-page chosen))
         (mine (profiles-of-browser profiles chosen)))
    (cond
      ((null bridge) "bridge not running")
      ((relay-p bridge) (relay-line bridge))
      ((< 1 (length mine)) (profiles-line mine))
      ((and (zerop (length mine)) (plusp (length profiles)))
       (wrong-browser-text chosen profiles))
      ((bridge-connected-p bridge)
       (let ((warnings (connected-warnings chosen)))
         (if warnings
             (format nil "extension connected (~{~a~^; ~})" warnings)
             (connected-text profiles chosen))))
      ((foreign-polling-p bridge)
       (format nil "'~a' is polling instead; remove it at ~a and install this one from /chrome"
               (bridge-foreign-name bridge) page))
      ((unauthorized-polling-p bridge)
       (format nil "an extension without this bridge's secret is polling; reload it at ~a ~
                    or install it from /chrome"
               page))
      ((poll-age-seconds bridge)
       (format nil "extension not polling: ~a" (diagnosis-next-step (browser-diagnosis chosen))))
      (t
       (format nil "extension never polled: ~a" (diagnosis-next-step (browser-diagnosis chosen)))))))

(defun relay-line (relay)
  "CONNECTION-LINE for a process that relays through the port's owner."
  (multiple-value-bind (owner accepted) (relay-owner relay)
    (cond (accepted
           (let* ((profiles (status-profiles owner))
                  (chosen (preferred-browser relay))
                  (mine (profiles-of-browser profiles chosen)))
             (format nil "relayed through the process serving 127.0.0.1:~d; ~a"
                     (relay-port relay)
                     (cond ((< 1 (length mine)) (profiles-line mine))
                           ((and (zerop (length mine)) (plusp (length profiles)))
                            (wrong-browser-text chosen profiles))
                           ((and owner (nlk:json-value owner :boolean "connected"))
                            (let ((warnings (connected-warnings chosen)))
                              (if warnings
                                  (format nil "extension connected (~{~a~^; ~})" warnings)
                                  (connected-text profiles chosen))))
                           (t (format nil "extension not polling there: ~a"
                                      (diagnosis-next-step (browser-diagnosis chosen))))))))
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
  (nlk:with-handlers ((chrome-timeout (condition)
                        (let ((line (connection-line))
                              (bridge (live-bridge))
                              (prefix "extension never polled: "))
                          (cond
                            ((and bridge (not (relay-p bridge)) (bridge-connected-p bridge))
                             (format nil "Chrome doctor: ~a" condition))
                            ((uiop:string-prefix-p prefix line)
                             (format nil "Chrome doctor: extension not polling: ~a"
                                     (subseq line (length prefix))))
                            (t
                             (format nil "Chrome doctor: ~a" line)))))
                      (chrome-error (condition)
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
        (page (extension-page))
        (warnings '()))
    (unless (equal extension-version (advertised-version bridge))
      (push (format nil "extension ~a differs from vendored ~a: reload it at ~a"
                    extension-version (advertised-version bridge) page)
            warnings))
    (unless (eql value 2)
      (push "evaluate did not answer 2" warnings))
    (unless (eql (jv probe :number "arithmetic") 2)
      (push "page probe failed" warnings))
    (when (jv probe :boolean "webdriver")
      (push "Chrome reports navigator.webdriver to sites" warnings))
    (when (and (bridge-p bridge) (foreign-polling-p bridge))
      (push (format nil "'~a' also polls this port: remove it at ~a"
                    (bridge-foreign-name bridge) page)
            warnings))
    (nlk:when-let (warning (browser-polling-warning))
      (push warning warnings))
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
  "Remember browser ID in the shared config and for this image, and point
whatever bridge runs here at it."
  (funcall *config-write* '("chrome" "browser") id)
  (setf *browser* id)
  (when *bridge* (set-bridge-browser *bridge* id)))

(defun browser-available-p (id)
  "Whether ID can be opened here: detection found it installed, or found no
browsers at all (an unknown host), so the whole registry stays usable."
  (let ((installed (funcall *installed-browsers*)))
    (or (null installed) (member id installed :test #'string-equal))))

(defun not-installed-text (id)
  "The line a chosen browser detection did not find installed answers."
  (format nil "~a is not installed on this machine; choose one with /chrome browser"
          (browser-name id)))

(defun browser-detail (entry installed running default)
  "A browser row's detail: its extensions page and what was detected."
  (let ((id (getf entry :id))
        (notes '()))
    (when installed
      (push (if (member id installed :test #'string-equal) "installed" "not installed") notes))
    (when (and default (string-equal id default)) (push "default" notes))
    (when (member id running :test #'string-equal) (push "running" notes))
    (if notes
        (format nil "~a · ~{~a~^, ~}" (getf entry :page) (nreverse notes))
        (getf entry :page))))

(defun browser-dialog (&optional (command "/chrome onboard"))
  "The dialog of every Chromium browser, installed, running and default marked;
a row picks one."
  (let ((current (or (chosen-browser) *browser* "chrome"))
        (installed (funcall *installed-browsers*))
        (running (funcall *running-browsers*))
        (default (funcall *default-browser*)))
    (nle:list-dialog
     :title "Chrome browser"
     :summary "Which Chromium browser should load the extension? Chrome is the default"
     :rows (loop for entry in *chromium-browsers*
                 for id = (getf entry :id)
                 collect (nle:run-row (getf entry :name)
                                      (format nil "~a ~a" command id)
                                      :detail (browser-detail entry installed running default)
                                      :mark (if (string-equal id current) "●" "")
                                      :mark-tone :accent)))))

(defun onboard-browser (id)
  "Open browser ID's extensions page and show the folder to load unpacked; a
browser detection did not find installed answers NOT-INSTALLED-TEXT."
  (if (not (browser-available-p id))
      (not-installed-text id)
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
                page folder))))

(defun do-onboard (args)
  "The /chrome onboard command: choose a browser first time, then open its
page and tell the operator the folder to load."
  (let* ((word (string-downcase (string-trim " " args)))
         (chosen (chosen-browser)))
    (cond
      ((plusp (length word))
       (if (not (browser-entry word))
           (values (format nil "/chrome: ~a is not a browser it knows (~{~a~^, ~})"
                           word (browser-ids))
                   (browser-dialog))
           (if (not (browser-available-p word))
               (values (not-installed-text word) (browser-dialog))
               (progn
                 (unless (and chosen (string-equal chosen word))
                   (save-browser word))
                 (onboard-browser word)))))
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
                     word (browser-ids))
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
                                         :browser *browser*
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
