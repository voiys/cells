;;;; bridge.lisp --- the HTTP bridge the companion extension polls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The extension is an HTTP CLIENT of this process: it long-polls GET /next
;;;; (held up to *LONG-POLL-SECONDS*, answered with one command or "none"),
;;;; POSTs each command's outcome to /result, and preflights that POST with
;;;; OPTIONS. The port is hard-coded in the extension's manifest, so this
;;;; bridge is its own clack/hunchentoot acceptor on 127.0.0.1:17318 — never
;;;; a route on the gateway's listener. The wire shapes, the CORS rules and
;;;; the timeout classification are pi-chrome's (index.ts), ported verbatim:
;;;; browser-extension/ is pi-chrome's extension with the changes its NOTICE
;;;; lists; the one on the wire is the bridge secret (below).
;;;;
;;;; One command in flight per send: BRIDGE-SEND enqueues a PENDING, wakes a
;;;; parked poller, and waits on the pending's own semaphore. The extension
;;;; serializes commands itself (it awaits each before polling again), so the
;;;; queue is normally at most one deep. Threads: pollers are hunchentoot
;;;; worker threads parked on the READY semaphore; senders are EVAL's
;;;; eval-N threads parked on DONE. Neither holds the bridge lock across a
;;;; wait.
;;;;
;;;; Retention: everything here is live-only. A gateway restart forgets the
;;;; queue; the extension reconnects on its own 2 s backoff and a result it
;;;; posts for a command from a previous life 404s by id.
;;;;
;;;; The secret (cells#14): every request that moves a command -- GET /next,
;;;; POST /result, POST /command -- carries `Authorization: Bearer <secret>'.
;;;; The cell mints one per machine (BRIDGE-TOKEN, cell.lisp) into the
;;;; extension's loadable copy under the default home, 0600, so only this
;;;; user and the extension loaded from there read it; every profile shares it.
;;;; pi-chrome has none, and without it any local
;;;; process or other user on the machine could take commands off the queue,
;;;; forge their results, or drive Chrome through /command. A /next without it
;;;; takes nothing and hears "none" at once with the version header, so an
;;;; extension built before the secret reloads itself onto the build that
;;;; sends it. The first authenticated request carrying an Origin pins that
;;;; Origin as the extension's: any other is refused for the bridge's life.
;;;;
;;;; A second process (nodecode#169). The port is the extension's, so one
;;;; process on the machine serves it. Any other that starts the cell -- a
;;;; headless `nodecode rpc', a bench, a second gateway, another profile -- is
;;;; pi-chrome's "client mode", a RELAY: each command goes to the owner as a
;;;; POST /command carrying the machine's secret, and the owner queues it
;;;; beside its own. A relay tries the port every *RECLAIM-SECONDS*, and the
;;;; first try that binds it (the owner exited) makes it the bridge, so the
;;;; extension has a process to poll while any home's runs. An owner that
;;;; refuses the secret -- a pi-chrome host, or a nodecode whose connector
;;;; predates the shared one -- leaves this process without Chrome: the
;;;; command that tries says so, never the boot.
;;;; POST /command is also what a real pi session that lost the port to us
;;;; sends, and curl's probe.

(in-package #:nodecode-chrome)

;;; Tests SETF an ephemeral port; this is deliberately not a config key — the
;;; extension would not follow it.
(defparameter *bridge-port* 17318
  "The extension's hard-coded bridge port.")

;;; Must stay at or under the extension's own 25 s command budget and under
;;; the MV3 idle kill.
(defparameter *long-poll-seconds* 25
  "How long GET /next parks before answering \"none\".")

(defparameter *profile-quiet-seconds* 35
  "How long a Chrome profile counts as polling after its last /next or /result:
a long poll and a margin.")

(defparameter *send-timeout-seconds* 30
  "Default wait for one command's result (pi-chrome DEFAULT_TIMEOUT_MS).")

;;; A full-page screenshot arrives as tiles of base64 PNG inside one JSON
;;; document — multi-MB is ordinary.
(defconstant +max-body-bytes+ (* 16 1024 1024)
  "Ceiling on a /result or /command body.")

;;; DEFVAR: a reload of this file mid-serve must
;;; not forget a running acceptor.
(defvar *bridge* nil
  "The one live bridge, or NIL.")

;;; --- browsers -------------------------------------------------------------

(defparameter *chromium-browsers*
  '((:id "chrome" :name "Google Chrome" :page "chrome://extensions"
     :mac-app "Google Chrome.app" :mac-bundle "com.google.Chrome"
     :mac-processes ("Google Chrome" "Google Chrome Helper")
     :linux-exes ("google-chrome-stable" "google-chrome")
     :linux-processes ("chrome")
     :win-paths (("Google" "Chrome" "Application" "chrome.exe"))
     :win-exes ("chrome.exe" "chrome")
     :win-processes ("chrome.exe")
     :user-data-mac ("Library" "Application Support" "Google" "Chrome")
     :user-data-linux (".config" "google-chrome")
     :user-data-win ("Google" "Chrome" "User Data"))
    (:id "chromium" :name "Chromium" :page "chrome://extensions"
     :mac-app "Chromium.app" :mac-bundle "org.chromium.Chromium"
     :mac-processes ("Chromium" "Chromium Helper")
     :linux-exes ("chromium" "chromium-browser")
     :linux-processes ("chromium" "chromium-browser")
     :win-paths (("Chromium" "Application" "chrome.exe"))
     :win-exes ("chromium.exe" "chromium")
     :win-processes ("chromium.exe")
     :user-data-mac ("Library" "Application Support" "Chromium")
     :user-data-linux (".config" "chromium")
     :user-data-win ("Chromium" "User Data"))
    (:id "brave" :name "Brave" :page "brave://extensions"
     :mac-app "Brave Browser.app" :mac-bundle "com.brave.Browser"
     :mac-processes ("Brave Browser" "Brave Browser Helper")
     :linux-exes ("brave-browser" "brave")
     :linux-processes ("brave" "brave-browser")
     :win-paths (("BraveSoftware" "Brave-Browser" "Application" "brave.exe"))
     :win-exes ("brave.exe" "brave" "brave-browser")
     :win-processes ("brave.exe")
     :user-data-mac ("Library" "Application Support" "BraveSoftware" "Brave-Browser")
     :user-data-linux (".config" "BraveSoftware" "Brave-Browser")
     :user-data-win ("BraveSoftware" "Brave-Browser" "User Data"))
    (:id "edge" :name "Microsoft Edge" :page "edge://extensions"
     :mac-app "Microsoft Edge.app" :mac-bundle "com.microsoft.edgemac"
     :mac-processes ("Microsoft Edge" "Microsoft Edge Helper")
     :linux-exes ("microsoft-edge-stable" "microsoft-edge")
     :linux-processes ("msedge")
     :win-paths (("Microsoft" "Edge" "Application" "msedge.exe"))
     :win-exes ("msedge.exe" "msedge")
     :win-processes ("msedge.exe")
     :user-data-mac ("Library" "Application Support" "Microsoft Edge")
     :user-data-linux (".config" "microsoft-edge")
     :user-data-win ("Microsoft" "Edge" "User Data"))
    (:id "vivaldi" :name "Vivaldi" :page "vivaldi://extensions"
     :mac-app "Vivaldi.app" :mac-bundle "com.vivaldi.Vivaldi"
     :mac-processes ("Vivaldi" "Vivaldi Helper")
     :linux-exes ("vivaldi-stable" "vivaldi")
     :linux-processes ("vivaldi" "vivaldi-bin")
     :win-paths (("Vivaldi" "Application" "vivaldi.exe"))
     :win-exes ("vivaldi.exe" "vivaldi")
     :win-processes ("vivaldi.exe")
     :user-data-mac ("Library" "Application Support" "Vivaldi")
     :user-data-linux (".config" "vivaldi")
     :user-data-win ("Vivaldi" "User Data"))
    (:id "arc" :name "Arc" :page "arc://extensions"
     :mac-app "Arc.app" :mac-bundle "company.thebrowser.Browser"
     :mac-processes ("Arc" "Arc Helper")
     :linux-exes nil
     :linux-processes ("arc")
     :win-paths (("Arc" "Arc.exe") ("Programs" "Arc" "Arc.exe"))
     :win-exes ("arc.exe" "arc")
     :win-processes ("arc.exe")
     :user-data-mac ("Library" "Application Support" "Arc" "User Data")
     :user-data-linux (".config" "arc" "User Data")
     :user-data-win ("Arc" "User Data")))
  "Chromium-based browsers /chrome knows, one plist each: id, name, extensions
page, and per-OS metadata — macOS app bundle name, bundle id and process names,
Linux executables and process names, Windows install paths, commands and
process names, and each OS's user data directory. The extension speaks the
same chrome.* APIs and chrome-extension:// origin in all of them.")

(defvar *browser* "chrome"
  "The Chromium browser id the extension is loaded in, from the config's
chrome.browser setting at start.")

(defvar *profile* nil
  "The Chrome profile (extension instance id) commands target by default, from
the config's chrome.profile setting at start; NIL means any single live profile
of the browser.")

(defun browser-entry (id)
  (and (stringp id)
       (find id *chromium-browsers* :key (lambda (entry) (getf entry :id))
                              :test #'string-equal)))

(defun browser-name (id)
  (getf (browser-entry id) :name))

(defun browser-page (id)
  (getf (browser-entry id) :page))

(defun browser-location (id key)
  (and (stringp id) (getf (browser-entry id) key)))

(defun extension-page (&optional (browser *browser*))
  "BROWSER's extensions page, for messages and next steps."
  (or (browser-page browser) "chrome://extensions"))
(defparameter *browser-labels*
  '(("chrome" . "Chrome")
    ("chromium" . "Chromium")
    ("brave" . "Brave")
    ("edge" . "Edge")
    ("vivaldi" . "Vivaldi")
    ("arc" . "Arc"))
  "Short names for the browser families the extension reports and /chrome offers.")

(defun browser-label (id)
  "The human name of browser ID, for status lines and errors."
  (or (cdr (assoc id *browser-labels* :test #'string-equal))
      (string-capitalize (if (stringp id) id "?"))))

(defun normalize-browser (value)
  "A browser id from a query or body value; missing or empty means chrome,
where an extension built before the handshake runs."
  (let ((text (and (stringp value)
                   (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) value)))))
    (if (and text (plusp (length text))) text "chrome")))

(defun normalize-profile (value)
  "A profile instance id from a body or query value; missing or blank means NIL,
which leaves the target untargeted (one live profile of the browser)."
  (let ((text (and (stringp value)
                   (string-trim '(#\Space #\Tab #\Newline #\Return) value))))
    (when (and text (plusp (length text))) text)))

(defun validate-browser-id (value)
  "Validate VALUE as a known Chromium browser id (trimmed, downcased), or NIL
when VALUE is NIL. Signals an error on an unknown or non-string browser."
  (when value
    (unless (stringp value)
      (error "Chrome browser must be a string, got ~s" value))
    (let ((id (string-downcase (string-trim '(#\Space #\Tab #\Newline #\Return) value))))
      (if (browser-entry id)
          id
          (error "Unknown Chrome browser ~s (expected one of ~{~a~^, ~})"
                 value (mapcar (lambda (entry) (getf entry :id)) *chromium-browsers*))))))

(defun validate-profile-id (value)
  "Validate VALUE as a profile id (trimmed, no whitespace, <= 128 chars), or NIL
when VALUE is NIL or blank. Signals an error on an invalid value."
  (when value
    (unless (stringp value)
      (error "Chrome profile must be a string, got ~s" value))
    (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) value)))
      (cond ((zerop (length trimmed)) nil)
            ((some (lambda (c) (member c '(#\Space #\Tab #\Newline #\Return))) trimmed)
             (error "Chrome profile must be one profile id without spaces, got ~s" value))
            ((> (length trimmed) 128)
             (error "Chrome profile is too long (~d characters)" (length trimmed)))
            (t trimmed)))))

;;; --- state ----------------------------------------------------------------

(nlk:define-record (poller (:constructor %make-poller))
  "One polling profile: the browser it runs in and when it last spoke."
  (seen 0 :type integer)
  (browser "chrome" :type string)
  (instance "" :type string)
  (waker nil)
  (in-flight 0 :type integer)
  (generation 0 :type integer))

(nlk:define-record (pending (:constructor %make-pending))
  "One command from enqueue to result."
  ;; DELIVERED-AT is set when a poller hands it to the extension;
  ;; RESULT/ERROR-TEXT by /result; DONE is signalled exactly once by %SETTLE-PENDING.
  ;; BROWSER is the browser family that may run it, PROFILE the exact profile
  ;; instance it targets (NIL means the browser's only live profile).
  (id "" :type string :read-only t)
  (action "" :type string :read-only t)
  (browser "chrome" :type string :read-only t)
  (profile nil :read-only t)
  (params nil :read-only t)
  (done (bt2:make-semaphore :name "chrome-pending") :read-only t)
  (result nil)
  (error-text nil)
  (delivered-at nil)
  (poller nil)
  (settled-p nil))

(nlk:define-record (bridge (:constructor %make-bridge))
  (port 0 :type integer)
  (version "" :type string)
  ;; The extension's manifest name: only a poll whose ?name= starts with it
  ;; gets commands.
  (name "" :type string)
  (handler nil)
  (lock (bt2:make-lock :name "chrome-bridge") :read-only t)
  ;; FIFO of PENDING awaiting a poller, oldest first.
  (queue '() :type list)
  ;; id -> PENDING for every command not yet resolved (queued or delivered).
  (pending (make-hash-table :test #'equal) :read-only t)
  ;; Preferred browser id: commands go to its pollers when it is set; the
  ;; bridge refuses to guess when a chosen browser is not polling.
  (browser "chrome" :type string)
  ;; Universal time of the last /next or /result, and the ?name=/?browser= it
  ;; carried; BROWSER-SEEN is the per-browser last-seen for timeout classification.
  (last-seen nil)
  (client-name nil)
  (client-browser nil)
  (browser-seen (make-hash-table :test #'equal) :read-only t)
  ;; Each profile running the extension -> POLLER (last seen, browser, waker,
  ;; in-flight, generation), keyed by the ?instance= it keeps in
  ;; chrome.storage.local ("" for a legacy build that sends none). A targeted
  ;; command goes to its exact instance even when several profiles of the
  ;; browser poll; an untargeted command still refuses until one is left.
  (instances (make-hash-table :test #'equal) :read-only t)
  ;; The same for a poll from any other extension on this port: an old build
  ;; still loaded from a release folder, or pi's own.
  (foreign-seen nil)
  (foreign-name nil)
  ;; Universal time of the last authenticated request refused for another Origin.
  (foreign-origin-seen nil)
  ;; The machine-wide secret every command-moving request carries as a Bearer.
  (secret "" :type string :read-only t)
  ;; The Origin the first authenticated request carried; any other is refused.
  (extension-origin nil)
  ;; Universal time of the last /next refused for want of the secret.
  (unauthorized-seen nil)
  (stopping-p nil))

(nlk:define-record (relay (:constructor %make-relay))
  "A process that found the port served: its commands go through the owner."
  (port 0 :type integer :read-only t)
  (secret "" :type string :read-only t)
  ;; Preferred browser id: relayed commands carry it to the owner.
  (browser "chrome" :type string)
  ;; START-BRIDGE's arguments: the takeover starts the bridge with them.
  (start-arguments '() :type list :read-only t)
  ;; Signalled to end the watcher's wait early, on stop.
  (wake (bt2:make-semaphore :name "chrome-relay") :read-only t)
  (stopping-p nil))

(define-condition bridge-port-taken (error)
  ((port :initarg :port :reader bridge-port-taken-port))
  (:report (lambda (condition stream)
             (format stream "chrome bridge: 127.0.0.1:~d is already bound"
                     (bridge-port-taken-port condition))))
  (:documentation "START-BRIDGE found its port served by another process."))

;;; DEFVAR, as *BRIDGE*'s own: a reload must not forget a takeover in flight.
(defvar *bridge-lock* (bt2:make-lock :name "chrome-bridge-hands")
  "Held while *BRIDGE* changes hands: a takeover against a close.")

(defun bridge-url (bridge)
  (format nil "http://127.0.0.1:~d" (if (relay-p bridge) (relay-port bridge) bridge.port)))

(defun advertised-version (bridge)
  "The extension version BRIDGE advertises, or a relay would on takeover."
  (if (relay-p bridge)
      (getf (relay-start-arguments bridge) :version "0.0.0")
      (bridge-version bridge)))

(defun poll-age-seconds (bridge &optional browser &aux (seen (if browser
                                                               (gethash (normalize-browser browser)
                                                                        (bridge-browser-seen bridge))
                                                               bridge.last-seen)))
  "Seconds since the extension last spoke, or NIL when it never has. With
BROWSER, the last seen of that browser family's pollers."
  (and seen (- (get-universal-time) seen)))

(defun bridge-connected-p (bridge &aux (age (poll-age-seconds bridge)))
  (and age (< age 300)))

(defun foreign-polling-p (bridge &aux (seen bridge.foreign-seen))
  "Whether another extension polled this port in the last minute."
  (and seen (< (- (get-universal-time) seen) 60)))

(defun foreign-origin-polling-p (bridge &aux (seen bridge.foreign-origin-seen))
  "Whether an authenticated request from another Origin was refused in the last minute."
  (and seen (< (- (get-universal-time) seen) 60)))

(defun owner-foreign-origin-polling-p (owner)
  "Whether OWNER's /status reports an authenticated request from another Origin in the last minute."
  (nlk:when-let (seen (and owner (nlk:json-value owner :number "foreignOriginSeenAt")))
    (< (- (get-universal-time) seen) 60)))

(defun unauthorized-polling-p (bridge &aux (seen bridge.unauthorized-seen))
  "Whether a poll without the bridge secret came in the last minute."
  (and seen (< (- (get-universal-time) seen) 60)))

(defun %live-profiles (bridge &aux (now (get-universal-time)) (live '()))
  "List of (INSTANCE BROWSER SEEN) for live pollers, sorted by browser then
instance, forgetting ones quiet past *PROFILE-QUIET-SECONDS* unless a command
is in flight on them. Call with BRIDGE's lock held."
  ;; A live profile polls again as soon as a poll answers, so it is never
  ;; quiet longer than a long poll, bar a command that runs longer. A poller
  ;; with a delivered command (in-flight > 0) stays live however long the
  ;; command runs, then /result refreshes its seen time.
  (maphash (lambda (instance poller)
             (if (or (plusp (poller-in-flight poller))
                     (< (- now (poller-seen poller)) *profile-quiet-seconds*))
                 (push (list instance (poller-browser poller) (poller-seen poller))
                       live)
                 (remhash instance bridge.instances)))
           bridge.instances)
  (sort live (lambda (a b)
               (let ((ba (second a)) (bb (second b)))
                 (if (string-equal ba bb)
                     (string< (first a) (first b))
                     (string< ba bb))))))

(defun live-profiles (bridge)
  "The live (INSTANCE BROWSER SEEN) pollers now."
  (bt2:with-lock-held ((bridge-lock bridge))
    (%live-profiles bridge)))

(defun profile-count (bridge)
  "How many profiles poll BRIDGE now; 0 when none."
  (bt2:with-lock-held ((bridge-lock bridge))
    (length (%live-profiles bridge))))

(defun profiles-of-browser (profiles browser)
  "The profiles in PROFILES whose browser is BROWSER."
  (remove-if-not (lambda (profile) (string-equal (second profile) browser)) profiles))

(defun matching-profiles (profiles browser profile)
  "Live pollers of BROWSER in PROFILES matching PROFILE: an exact instance
match wins; otherwise every non-empty instance with PROFILE as a prefix."
  (let* ((mine (profiles-of-browser profiles browser))
         (exact (find profile mine :key #'first :test #'equal)))
    (cond (exact (list exact))
          ((and (stringp profile) (plusp (length profile)))
           (remove-if-not (lambda (entry)
                            (and (plusp (length (first entry)))
                                 (uiop:string-prefix-p profile (first entry))))
                          mine))
          (t nil))))

(defun profile-live-p (profiles browser profile)
  "Whether PROFILES has a single unambiguous live poller of BROWSER matching PROFILE."
  (= 1 (length (matching-profiles profiles browser profile))))

(defun short-instance-id (instance)
  "INSTANCE's short display prefix (first 8 chars), or NIL for empty."
  (when (and (stringp instance) (plusp (length instance)))
    (if (<= (length instance) 8) instance (subseq instance 0 8))))

(defun display-instance-id (instance &optional profiles)
  "INSTANCE as status and error hints print it: its 8-char prefix when unique
among PROFILES, else the full id, or \"unknown\" when empty."
  (let ((short (short-instance-id instance)))
    (cond ((null short) "unknown")
          ((and profiles
                (< 1 (count-if (lambda (entry)
                                 (equal short (short-instance-id (first entry))))
                               profiles)))
           instance)
          (t short))))

(defun profile-label (instance browser &optional profiles)
  "A poller as status names it: its browser and its profile's instance."
  (format nil "~a (profile ~a)" (browser-label browser)
          (display-instance-id instance profiles)))

(defun profiles-summary (profiles)
  "PROFILES as one comma-separated list of named pollers."
  (format nil "~{~a~^, ~}"
          (mapcar (lambda (profile)
                    (profile-label (first profile) (second profile) profiles))
                  profiles)))

(defun suggested-profile-id (profiles)
  "One usable live profile id from PROFILES, or NIL when none carry an id."
  (let ((first-named (find-if (lambda (entry)
                                (and (stringp (first entry)) (plusp (length (first entry)))))
                              profiles)))
    (when first-named
      (display-instance-id (first first-named) profiles))))

(defun profiles-line (profiles)
  "Status line when PROFILES leave no single poller to drive: names each."
  (let ((browsers (remove-duplicates (mapcar #'second profiles) :test #'string-equal))
        (example (or (suggested-profile-id profiles) "<id>")))
    (format nil "~d ~@[~a ~]profiles run the extension (~a); commands are refused until it is off ~
                 at ~a in all but one, or run /chrome profile ~a to target one"
            (length profiles)
            (and (= 1 (length browsers)) (browser-label (first browsers)))
            (profiles-summary profiles)
            (extension-page (or (second (first profiles)) *browser*))
            example)))

(defun two-profiles-text (browser profiles bridge-name)
  "The refusal when PROFILES of one browser poll BRIDGE-NAME."
  (let ((example (or (suggested-profile-id profiles) "<id>")))
    (format nil "~d ~a profiles run '~a' against this bridge (~a), so a command would go to ~
                 whichever polls first and a tab id from one is unknown to the other. Run ~
                 /chrome profile ~a to target one, or turn it off at ~a in every profile but ~
                 the one to drive; commands work again within half a minute."
            (length profiles) (browser-label browser) bridge-name (profiles-summary profiles)
            example (extension-page browser))))

(defun wrong-browser-text (chosen profiles)
  "The refusal when CHOSEN is not polling but PROFILES are: names both, and the fix."
  (let* ((others (remove-if (lambda (profile) (string-equal (second profile) chosen)) profiles))
         (ids (remove-duplicates (mapcar #'second others) :test #'string-equal))
         (suggested (first ids)))
    (format nil "~a is not polling this bridge; polling instead: ~a. Run /chrome browser ~a ~
                 to drive ~a, or load the extension in ~a."
            (browser-label chosen) (profiles-summary others)
            suggested (browser-label suggested) (browser-label chosen))))

(defun profile-not-polling-text (browser profile profiles)
  "The refusal when PROFILE of BROWSER is targeted but other pollers are live."
  (let* ((mine (profiles-of-browser profiles browser))
         (live-id (suggested-profile-id mine))
         (others (remove-if (lambda (entry) (string-equal (second entry) browser)) profiles))
         (other-browser (and others (second (first others)))))
    (cond (live-id
           (format nil "~a profile '~a' is not polling this bridge; polling instead: ~a. Run ~
                        /chrome profile ~a to target a live profile, or /chrome profile auto to clear it."
                   (browser-label browser) profile (profiles-summary profiles) live-id))
          (other-browser
           (format nil "~a profile '~a' is not polling this bridge; polling instead: ~a. Run ~
                        /chrome browser ~a to switch browsers, or /chrome profile auto to clear it."
                   (browser-label browser) profile (profiles-summary profiles) other-browser))
          (t
           (format nil "~a profile '~a' is not polling this bridge; polling instead: ~a. Run ~
                        /chrome profile auto to clear the profile target."
                   (browser-label browser) profile (profiles-summary profiles))))))

(defun ambiguous-profile-text (browser profile matches)
  "The refusal when PROFILE is a prefix matching more than one live profile of BROWSER."
  (format nil "~a profile prefix '~a' matches ~d live profiles (~a); pass a longer id with ~
               /chrome profile <id>."
          (browser-label browser) profile (length matches)
          (format nil "~{~a~^, ~}"
                  (mapcar (lambda (entry)
                            (format nil "~a (profile ~a)" (browser-label (second entry))
                                    (first entry)))
                          matches))))

(defun connected-text (profiles chosen &optional profile)
  "Status phrase for a connected bridge: the chosen browser's (or targeted
profile's) pollers, plus any other pollers also active."
  (let* ((target-profile (normalize-profile profile))
         (matches (if target-profile
                      (matching-profiles profiles chosen target-profile)
                      (profiles-of-browser profiles chosen)))
         (others (remove-if (lambda (entry) (member entry matches :test #'eq)) profiles)))
    (cond ((and target-profile (< 1 (length matches)))
           (ambiguous-profile-text chosen target-profile matches))
          ((plusp (length matches))
           (format nil "extension connected (~a)~@[; also polling: ~a~]"
                   (profiles-summary matches)
                   (and others (profiles-summary others))))
          ((and target-profile (plusp (length profiles)))
           (profile-not-polling-text chosen target-profile profiles))
          ((plusp (length others))
           (wrong-browser-text chosen profiles))
          (t "extension connected"))))

(defun status-connected-text (profiles chosen client-name age &optional profile)
  "The `extension:' line a surface status shows for PROFILES under CHOSEN (and
optional PROFILE), naming the connected poller's browser and profile."
  (let* ((target-profile (normalize-profile profile))
         (matches (if target-profile
                      (matching-profiles profiles chosen target-profile)
                      (profiles-of-browser profiles chosen))))
    (cond ((and target-profile (< 1 (length matches)))
           (ambiguous-profile-text chosen target-profile matches))
          ((and (null target-profile) (< 1 (length matches)))
           (profiles-line matches))
          ((plusp (length matches))
           (let ((others (remove-if (lambda (entry) (member entry matches :test #'eq)) profiles)))
             (if (null others)
                 (format nil "connected (~a; ~a, last poll ~ds ago)"
                         (or client-name "unnamed") (profiles-summary matches) (or age 0))
                 (format nil "connected (~a); also polling: ~a"
                         (profiles-summary matches) (profiles-summary others)))))
          ((and target-profile (plusp (length profiles)))
           (profile-not-polling-text chosen target-profile profiles))
          ((plusp (length profiles)) (wrong-browser-text chosen profiles))
          (t (format nil "connected (~a, last poll ~ds ago)"
                     (or client-name "unnamed") (or age 0))))))

(defun status-profiles (status)
  "The live (INSTANCE BROWSER SEEN) profiles a /status object reports, or NIL."
  (when (hash-table-p status)
    (let ((instances (ignore-errors (nlk:json-value status :array "instances"))))
      (if instances
          (loop for entry across instances
                collect (list (or (nlk:json-value entry :text "instance") "")
                              (or (nlk:json-value entry :text "browser") "chrome")
                              (or (nlk:json-value entry :number "lastSeenAt") 0)))
          (let ((count (or (nlk:json-value status :integer "chromeProfiles") 0)))
            (loop repeat count collect (list "" "chrome" 0)))))))

(defun status-browsers-json (profiles)
  "The distinct browsers polling now, as /status reports them."
  (let ((ids (sort (remove-duplicates (mapcar #'second profiles) :test #'string-equal)
                   #'string<)))
    (coerce (loop for id in ids
                  collect (nlk:json-object
                           "id" id
                           "name" (browser-label id)
                           "profiles" (count id profiles
                                            :key #'second :test #'string-equal)))
            'vector)))

(defun status-instances-json (profiles)
  "The polling profiles now, as /status reports them."
  (coerce (loop for (instance browser seen) in profiles
                collect (nlk:json-object "instance" instance
                                         "browser" browser
                                         "browserName" (browser-label browser)
                                         "lastSeenAt" seen))
          'vector))

;;; --- sending --------------------------------------------------------------

(defun preferred-browser (connection)
  "CONNECTION's preferred browser id, server bridge or relay."
  (normalize-browser (if (relay-p connection)
                         (bt2:with-lock-held (*bridge-lock*) (relay-browser connection))
                         (bt2:with-lock-held ((bridge-lock connection)) (bridge-browser connection)))))

(defun take-pending-for (bridge poller browser)
  "Pop and return the oldest queued command deliverable to POLLER of BROWSER,
else NIL. A targeted command needs a single unambiguous profile match for
POLLER's instance; an untargeted one needs BROWSER to have at most one live
profile. Call with BRIDGE's lock held."
  (let* ((instance (poller-instance poller))
         (profiles (%live-profiles bridge))
         (mine (profiles-of-browser profiles browser))
         (single (<= (length mine) 1))
         (pending (find-if (lambda (candidate)
                             (and (string-equal (pending-browser candidate) browser)
                                  (if (pending-profile candidate)
                                      (let ((matches (matching-profiles profiles browser
                                                                        (pending-profile candidate))))
                                        (and (= 1 (length matches))
                                             (equal (first (first matches)) instance)))
                                      single)))
                           bridge.queue)))
    (when pending
      (setf bridge.queue (delete pending bridge.queue :count 1))
      (let ((now (get-universal-time)))
        (setf (pending-delivered-at pending) now
              (pending-poller pending) poller
              (poller-seen poller) now
              (gethash browser (bridge-browser-seen bridge)) now)
        (incf (poller-in-flight poller)))
      pending)))

(defun wake-pollers (bridge browser profile)
  "Wakers of BRIDGE's pollers to wake for a command targeting BROWSER/PROFILE.
Call with BRIDGE's lock held."
  (let ((wakers '()))
    (maphash (lambda (instance poller)
               (when (and (string-equal (poller-browser poller) browser)
                          (or (null profile)
                              (equal instance profile)
                              (and (plusp (length instance))
                                   (uiop:string-prefix-p profile instance)))
                          (poller-waker poller))
                 (push (poller-waker poller) wakers)))
             bridge.instances)
    wakers))

(defun %settle-pending (bridge pending &key (result nil result-p) (error-text nil error-p)
                                            refresh-seen)
  "Settle PENDING once: record RESULT/ERROR-TEXT if given, remove it from the
pending table and queue, decrement its poller's in-flight count, refresh the
poller's seen time when REFRESH-SEEN is true (a live /result), and signal its
DONE semaphore once. Call with BRIDGE's lock held."
  (unless (pending-settled-p pending)
    (setf (pending-settled-p pending) t)
    (when result-p (setf (pending-result pending) result))
    (when error-p (setf (pending-error-text pending) error-text))
    (remhash (pending-id pending) (bridge-pending bridge))
    (setf (bridge-queue bridge) (delete pending (bridge-queue bridge)))
    (let ((poller (pending-poller pending)))
      (when poller
        (setf (poller-in-flight poller) (max 0 (1- (poller-in-flight poller))))
        (when refresh-seen
          (let ((now (get-universal-time)))
            (setf (poller-seen poller) now
                  (gethash (poller-browser poller) (bridge-browser-seen bridge)) now)))))
    (bt2:signal-semaphore (pending-done pending))
    t))

(defun bridge-send (bridge action params &key (timeout *send-timeout-seconds*) browser profile)
  "Hand ACTION/PARAMS to the extension and return its decoded result. A
command goes only to a poller of BRIDGE's preferred browser (or BROWSER when
given), and to PROFILE's exact instance (or unambiguous prefix) when that is
non-NIL; another browser's or profile's poll waits for its own commands."
  (when (relay-p bridge)
    (return-from bridge-send
      (relay-send bridge action params :timeout timeout
                                    :browser (normalize-browser (or browser (preferred-browser bridge)))
                                    :profile (normalize-profile profile))))
  ;; PARAMS is a JSON object (EQUAL hash table). Signals CHROME-OFFLINE with
  ;; no bridge, CHROME-COMMAND-FAILED on an ok:false reply, CHROME-TIMEOUT
  ;; when no result lands within TIMEOUT seconds. The UNWIND-PROTECT is what
  ;; makes the wait safe to interrupt: an EVAL-INTERRUPT or a stop leaves no
  ;; orphan in the queue or the pending table.
  (when (or (null bridge) bridge.stopping-p)
    (error 'chrome-offline))
  (check-type action string)
  (let* ((target (normalize-browser (or browser (preferred-browser bridge))))
         (target-profile (normalize-profile profile))
         (profiles (live-profiles bridge))
         (mine (profiles-of-browser profiles target))
         (resolved-profile target-profile))
    (if target-profile
        (let ((matches (matching-profiles profiles target target-profile)))
          (cond ((< 1 (length matches))
                 (error 'chrome-command-failed
                        :action action
                        :detail (ambiguous-profile-text target target-profile matches)))
                ((= 1 (length matches))
                 (setf resolved-profile (first (first matches))))
                ((plusp (length profiles))
                 (error 'chrome-command-failed
                        :action action
                        :detail (profile-not-polling-text target target-profile profiles)))))
        (progn
          (when (< 1 (length mine))
            (error 'chrome-command-failed
                   :action action
                   :detail (two-profiles-text target mine bridge.name)))
          (when (and (zerop (length mine)) (plusp (length profiles)))
            (error 'chrome-command-failed
                   :action action
                   :detail (wrong-browser-text target profiles)))))
    (let ((pending (%make-pending :id (nlk:make-durable-id "chrome")
                                  :action action
                                  :browser target
                                  :profile resolved-profile
                                  :params (or params (nlk:make-json-object)))))
      (nlk:with-cleanup ((bt2:with-lock-held ((bridge-lock bridge))
                           (%settle-pending bridge pending)))
        (dolist (waker (bt2:with-lock-held ((bridge-lock bridge))
                         (when bridge.stopping-p
                           (error 'chrome-offline))
                         (setf (gethash pending.id bridge.pending) pending
                               bridge.queue (append bridge.queue (list pending)))
                         (wake-pollers bridge target resolved-profile)))
          (bt2:signal-semaphore waker))
        (let ((settled-by-peer
                (or (bt2:wait-on-semaphore (pending-done pending) :timeout timeout)
                    (bt2:with-lock-held ((bridge-lock bridge))
                      ;; Atomically claim timeout before classifying so a late /result
                      ;; never gets HTTP 200 after the caller decided it timed out.
                      (if (pending-settled-p pending)
                          t
                          (progn
                            (%settle-pending bridge pending)
                            nil))))))
          (cond
            (settled-by-peer
             (if pending.error-text
                 (error 'chrome-command-failed
                        :action action :detail pending.error-text)
                 pending.result))
            (t
             ;; pi-chrome's three timeout classes: delivered, not polling, not picked up.
             (let* ((age (poll-age-seconds bridge target))
                    (profiles (live-profiles bridge))
                    (mine (profiles-of-browser profiles target))
                    (target-matches (and target-profile
                                         (matching-profiles profiles target target-profile))))
               (error 'chrome-timeout
                      :detail
                      (cond
                        ((pending-delivered-at pending)
                         (format nil "Timed out after ~as: the ~a~@[ profile '~a'~] extension received the ~
                                           command but never returned a result. The action may be ~
                                           long-running, or the result post failed. Run /chrome ~
                                           doctor; if it persists, reload 'Nodecode Chrome Connector' at ~
                                           ~a."
                                 timeout (browser-label target) target-profile (extension-page target)))
                        ((and target-profile (< 1 (length target-matches)))
                         (format nil "Timed out after ~as: ~a" timeout
                                 (ambiguous-profile-text target target-profile target-matches)))
                        ((and target-profile (zerop (length target-matches)))
                         (if (plusp (length profiles))
                             (format nil "Timed out after ~as: ~a" timeout
                                     (profile-not-polling-text target target-profile profiles))
                             (format nil "Timed out after ~as: the ~a profile '~a' extension is not polling ~
                                           (last seen ~a). Install it from /chrome, then load the folder it ~
                                           names at ~a and keep that browser window open."
                                     timeout (browser-label target) target-profile
                                     (if age (format nil "~ds ago" age) "never")
                                     (extension-page target))))
                        ((and (null target-profile) (< 1 (length mine)))
                         (format nil "Timed out after ~as: ~a" timeout
                                 (two-profiles-text target mine bridge.name)))
                        ((and (null target-profile) (zerop (length mine)) (plusp (length profiles)))
                         (format nil "Timed out after ~as: ~a"
                                 timeout (wrong-browser-text target profiles)))
                        ((and (or (null age) (> age 60)) (foreign-polling-p bridge))
                         (format nil "Timed out after ~as: ~a has '~a' polling instead of ~
                                           '~a'. Remove it at ~a, then install ~
                                           this one from /chrome."
                                 timeout (browser-label target) bridge.foreign-name bridge.name
                                 (extension-page target)))
                        ((and (zerop (length mine)) (foreign-origin-polling-p bridge))
                         (format nil "Timed out after ~as: another extension copy tried this bridge ~
                                           with the same secret and was refused. Remove duplicate ~
                                           copies at ~a, then keep only the one loaded from /chrome."
                                 timeout (extension-page target)))
                        ((and (or (null age) (> age 60)) (unauthorized-polling-p bridge))
                         (format nil "Timed out after ~as: an extension is polling without this ~
                                           bridge's secret, most likely a build from before it. Reload ~
                                           'Nodecode Chrome Connector' at ~a, or install ~
                                           it from /chrome and load the folder it names."
                                 timeout (extension-page target)))
                        ((or (null age) (> age 60))
                         (format nil "Timed out after ~as: the ~a extension is not polling ~
                                           (last seen ~a). Install it from /chrome, then load the folder it ~
                                           names at ~a and keep that browser window open."
                                 timeout (browser-label target) (if age (format nil "~ds ago" age) "never")
                                 (extension-page target)))
                        (t
                         (format nil "Timed out after ~as: the ~a extension is polling ~
                                           (last seen ~ds ago) but did not pick up this command in ~
                                           time. Retry; if it persists, reload 'Nodecode Chrome Connector' ~
                                           at ~a."
                                 timeout (browser-label target) age (extension-page target)))))))))))))

;;; --- request plumbing -----------------------------------------------------

(defun request-header (env name &aux (headers (getf env :headers)))
  (and (hash-table-p headers) (gethash name headers)))

(defun json-response (status object &rest extra-headers)
  (list status
        (list* :content-type "application/json; charset=utf-8"
               :cache-control "no-store"
               extra-headers)
        (list (nlk:encode-json-object object))))

(defun refusal (status text &optional cors)
  (apply #'json-response status
         (nlk:json-object "ok" :false "error" text)
         cors))

(defun make-bridge-secret ()
  "A fresh bridge secret: 32 bytes from the operating system, as hex."
  (format nil "~(~{~2,'0x~}~)" (coerce (nlk:random-bytes 32) 'list)))

(defun secret= (a b)
  "Whether strings A and B are equal, in a time that does not depend on where
they first differ."
  (and (= (length a) (length b))
       (zerop (loop with diff = 0
                    for x across a
                    for y across b
                    do (setf diff (logior diff (logxor (char-code x) (char-code y))))
                    finally (return diff)))))

(defun authorized-p (bridge env &aux (header (or (request-header env "authorization") ""))
                                     (scheme "Bearer "))
  "Whether ENV carries BRIDGE's secret as its Bearer credential."
  (and (plusp (length bridge.secret))
       (> (length header) (length scheme))
       (string-equal scheme header :end2 (length scheme))
       (secret= bridge.secret (string-trim " " (subseq header (length scheme))))))

(defun foreign-origin-p (bridge origin)
  "Pin ORIGIN as BRIDGE's extension when none is pinned yet; => whether ORIGIN
is another one. Asked only of an authenticated request."
  (and (plusp (length origin))
       (bt2:with-lock-held ((bridge-lock bridge))
         (if (string/= origin (or bridge.extension-origin
                                  (setf bridge.extension-origin origin)))
             (progn (setf bridge.foreign-origin-seen (get-universal-time))
                    t)
             nil))))

(defun read-body-json (env &aux (length (or (getf env :content-length) 0))
                                (stream (getf env :raw-body)))
  "The request body decoded from UTF-8 octets, or (values NIL STATUS TEXT)
naming the refusal."
  ;; Octets, not a character read: clack's raw body is a latin-1 flexi-stream,
  ;; and a string read would mojibake every non-ASCII character of page text.
  (cond
    ((> length +max-body-bytes+)
     (values nil 413 "request body too large"))
    ((or (zerop length) (null stream))
     (values nil 400 "request body required"))
    (t
     (let ((octets (make-array length :element-type '(unsigned-byte 8))))
       (if (/= length (read-sequence octets stream))
           (values nil 400 "request body ended early")
           (nlk:with-handlers ((error (condition)
                                 (values nil 400 (format nil "invalid JSON: ~a" condition))))
             (values (nlk:decode-json
                      (sb-ext:octets-to-string octets :external-format :utf-8)))))))))

;;; --- routes ---------------------------------------------------------------

(defun note-seen (bridge env &key poll)
  "Record the request's client; => (values OURS BROWSER INSTANCE POLLER),
whether it is this bridge's extension, which browser family the request is
from, the ?instance= it names, and the poller record (when one is known or,
with POLL, created)."
  ;; The poll's ?name=, percent-decoded; a malformed value stays whole. A
  ;; request without one (an older build's POST /result) is ours. ?instance=
  ;; names the profile (its chrome.storage.local id, "" on a legacy build),
  ;; ?browser= its browser family (missing on an older build, which only runs
  ;; in Chrome). With POLL, a new /next for an instance supersedes the prior
  ;; handler: its generation increments and the old waker is signalled so the
  ;; stale handler exits without taking work.
  (let* ((params (ignore-errors (quri:url-decode-params (getf env :query-string)
                                                        :lenient t :percent-decode nil)))
         (name (nlk:when-let (raw (cdr (assoc "name" params :test #'string=)))
                 (handler-case (quri:url-decode raw :lenient t)
                   (error () raw))))
         (raw-instance (cdr (assoc "instance" params :test #'string=)))
         (instance (if raw-instance
                       (handler-case (quri:url-decode raw-instance :lenient t)
                         (error () raw-instance))
                       ""))
         (raw-browser (cdr (assoc "browser" params :test #'string=)))
         (browser (and raw-browser
                       (handler-case (quri:url-decode raw-browser :lenient t)
                         (error () raw-browser)))))
    (bt2:with-lock-held ((bridge-lock bridge))
      (if (or (null name) (uiop:string-prefix-p bridge.name name))
          (let* ((now (get-universal-time))
                 (known (gethash instance bridge.instances))
                 (id (cond (browser (normalize-browser browser))
                           (known (poller-browser known))
                           (t "chrome")))
                 (poller (or known (and poll (%make-poller :browser id :instance instance)))))
            (setf bridge.last-seen now)
            (when (or poll browser known)
              (setf (gethash id bridge.browser-seen) now
                    (bridge-client-browser bridge) id))
            (when poller
              (setf (poller-seen poller) now
                    (poller-browser poller) id
                    (poller-instance poller) instance))
            (when name (setf bridge.client-name name))
            (when poll
              ;; A newer poll of this instance supersedes the old handler.
              (let ((old-waker (and known (poller-waker known))))
                (setf (gethash instance bridge.instances) poller
                      (poller-generation poller) (1+ (poller-generation poller))
                      (poller-waker poller) (bt2:make-semaphore
                                             :name (format nil "chrome-ready-~a-~a" id instance)))
                (when old-waker (bt2:signal-semaphore old-waker))))
            (values t id instance poller
                    (and poller (poller-waker poller))
                    (and poller (poller-generation poller))))
          (progn (setf bridge.foreign-seen (get-universal-time)
                       bridge.foreign-name name)
                 (values nil nil nil nil nil nil))))))

(defun client-gone-p (env)
  "Whether the client behind ENV's connection has hung up."
  ;; A long-poll client sends nothing after its request, so a zero-byte peek
  ;; is its EOF and a reset signals. The socket is the one clack's hunchentoot
  ;; handler keeps on the :CLACK.IO client (unexported); without it the answer
  ;; is NIL, as before the check. Windows has no MSG_DONTWAIT: there a dead
  ;; poll still takes one command.
  #+win32 (declare (ignore env))
  #-win32
  (nlk:when-let (socket (ignore-errors
                         (usocket:socket (clack.handler.hunchentoot::client-socket
                                          (getf env :clack.io)))))
    (handler-case
        (eql 0 (nth-value 1 (sb-bsd-sockets:socket-receive
                             socket (make-array 1 :element-type '(unsigned-byte 8)) 1
                             :peek t :dontwait t)))
      (sb-bsd-sockets:socket-error () t))))

(defun make-bridge-app (bridge)
  "The clack application: a closed table over method and path."
  (lambda (env)
    (let* ((method (getf env :request-method))
           (uri (or (getf env :request-uri) ""))
           (path (subseq uri 0 (or (position #\? uri) (length uri))))
           (origin (or (request-header env "origin") ""))
           ;; CORS only for an extension Origin; without expose-headers the version handshake no-ops.
           (cors (when (uiop:string-prefix-p "chrome-extension://" origin)
                   (list :access-control-allow-origin origin
                         :access-control-allow-methods "GET,POST,OPTIONS"
                         :access-control-allow-headers "content-type, authorization"
                         :access-control-expose-headers "x-pi-chrome-version"
                         :vary "origin")))
           (version bridge.version))
      (cond
        ;; pi-chrome isBrowserOriginAllowed: an extension's Origin, else sec-fetch-site none/same-origin.
        ((and (or (eq method :options)
                  (and (eq method :get) (string= path "/next"))
                  (and (eq method :post) (string= path "/result")))
              (if (plusp (length origin))
                  (null cors)
                  (not (member (or (request-header env "sec-fetch-site") "") '("" "none" "same-origin")
                               :test #'string=))))
         (refusal 403 "browser origin not allowed"))
        ((eq method :options)
         (apply #'json-response 200 (nlk:json-object "ok" t) cors))
        ((and (eq method :get) (string= path "/status"))
         (let ((authorized (authorized-p bridge env)))
           (json-response 200 (bt2:with-lock-held ((bridge-lock bridge))
                                (let ((profiles (%live-profiles bridge)))
                                  (nlk:json-object
                                   "url" (bridge-url bridge)
                                   "version" version
                                   "mode" "server"
                                   "protocol" 2
                                   "capabilities" #("browser-routing" "profile-routing")
                                   "authorized" (if authorized t :false)
                                   "browser" (bridge-browser bridge)
                                   "connected" (if (bridge-connected-p bridge) t :false)
                                   "lastSeenAt" (or bridge.last-seen :null)
                                   "clientName" (or bridge.client-name :null)
                                   "clientBrowser" (or (bridge-client-browser bridge) :null)
                                   "chromeProfiles" (length profiles)
                                   "browsers" (status-browsers-json profiles)
                                   "instances" (status-instances-json profiles)
                                   "foreignClient" (or (and (foreign-polling-p bridge)
                                                            bridge.foreign-name)
                                                       :null)
                                   "foreignOriginSeenAt" (or bridge.foreign-origin-seen :null)
                                   "unauthorizedPollAt" (or bridge.unauthorized-seen :null)
                                   "queuedCommands" (length bridge.queue)
                                   "pendingCommands" (hash-table-count bridge.pending)))))))
        ;; A poll without the secret takes nothing. It hears "none" at once,
        ;; with the version, so an extension older than the secret reloads onto
        ;; the build that sends it (it reads the header only on a 2xx).
        ((and (eq method :get) (string= path "/next") (not (authorized-p bridge env)))
         (bt2:with-lock-held ((bridge-lock bridge))
           (setf bridge.unauthorized-seen (get-universal-time)))
         (apply #'json-response 200 (nlk:json-object "type" "none"
                                                     "reason" "unauthorized"
                                                     "expectedExtensionVersion" version)
                :x-pi-chrome-version version cors))
        ((and (eq method :post) (string= path "/result") (not (authorized-p bridge env)))
         (refusal 401 "the bridge secret is missing or wrong" cors))
        ((and (or (and (eq method :get) (string= path "/next"))
                  (and (eq method :post) (string= path "/result")))
              (foreign-origin-p bridge origin))
         (refusal 403 "another extension holds this bridge" cors))
        ((and (eq method :get) (string= path "/next"))
         ;; The long poll: the oldest queued command deliverable to this poller
         ;; (exact profile instance when targeted, else the browser's only live
         ;; profile), else park on this poller's waker; "none" at the deadline.
         (let ((deadline (nlk:deadline-after *long-poll-seconds*)))
           (multiple-value-bind (ours poll-browser poll-instance poller waker generation)
               (note-seen bridge env :poll t)
             (labels ((answer (object)
                        (apply #'json-response 200 object
                               :x-pi-chrome-version version cors))
                      (none ()
                        (answer (nlk:json-object "type" "none"
                                                 "expectedExtensionVersion" version)))
                      (remaining ()
                        (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)))
               (if (not ours)
                   ;; Another extension's poll waits out its deadline without a
                   ;; command: answered at once, it would poll again at once.
                   (progn
                     (loop until (or bridge.stopping-p (client-gone-p env) (<= (remaining) 0))
                           do (sleep (min 0.5 (max 0 (remaining)))))
                     (none))
                   (progn
                     (loop
                       ;; A poll whose connection was killed or restarted stays
                       ;; parked here up to the deadline; it must not take a
                       ;; command nobody will run (the send would wait out its
                       ;; whole timeout). A newer /next for this same instance
                       ;; bumped GENERATION and signalled our waker: the stale
                       ;; handler exits without taking work.
                       (when (client-gone-p env)
                         (return (none)))
                       (let ((pending
                               (bt2:with-lock-held ((bridge-lock bridge))
                                 (if (or (/= (poller-generation poller) generation)
                                         (not (eq (gethash poll-instance bridge.instances) poller)))
                                     :stale
                                     (take-pending-for bridge poller poll-browser)))))
                         (cond
                           ((eq pending :stale) (return (none)))
                           (pending
                            (return (answer (nlk:json-object
                                             "type" "command"
                                             "command" (nlk:json-object
                                                        "id" pending.id
                                                        "action" pending.action
                                                        "params" pending.params)
                                             "expectedExtensionVersion" version))))
                           (t
                            (let ((remaining (remaining)))
                              (when (or bridge.stopping-p
                                        (<= remaining 0)
                                        (not (bt2:wait-on-semaphore
                                              waker :timeout (float remaining 1d0))))
                                (return (none))))))))))))))
        ((and (eq method :post) (string= path "/result"))
         ;; Settle the PENDING the body names, atomically: a result racing
         ;; STOP-BRIDGE or the sender's timeout settles once, the loser sees
         ;; no pending here.
         (nlk:bind (((body status text) (read-body-json env))
                    (id (nlk:json-value body :string "id")))
           (when body (note-seen bridge env))
           (cond
             ((null body) (refusal status text cors))
             ((null id) (refusal 404 "unknown command id" cors))
             (t
              (let ((settled
                      (bt2:with-lock-held ((bridge-lock bridge))
                        (nlk:when-let (pending (gethash id bridge.pending))
                          (if (nlk:json-value body :boolean "ok")
                              (%settle-pending bridge pending
                                               :result (nlk:json-value body :any "result")
                                               :refresh-seen t)
                              (%settle-pending bridge pending
                                               :error-text (or (nlk:json-value body :text "error")
                                                               "Chrome extension command failed")
                                               :refresh-seen t))))))
                (if settled
                    (apply #'json-response 200 (nlk:json-object "ok" t) cors)
                    (refusal 404 "unknown command id" cors)))))))
        ;; Host-to-host, pi-chrome isLocalProcessRequest: no Origin, no sec-fetch-site.
        ((and (eq method :post) (string= path "/command")
              (or (request-header env "origin") (request-header env "sec-fetch-site")))
         (refusal 403 "Chrome commands are accepted only from local processes"))
        ((and (eq method :post) (string= path "/command") (not (authorized-p bridge env)))
         (refusal 401 "the bridge secret is missing or wrong"))
        ((and (eq method :post) (string= path "/command"))
         (multiple-value-bind (body status text) (read-body-json env)
           (let ((action (nlk:json-value body :text "action"))
                 (params (nlk:json-value body :object "params"))
                 (browser (nlk:json-value body :text "browser"))
                 (profile (normalize-profile (nlk:json-value body :text "profile")))
                 (timeout (nlk:if-let (ms (nlk:json-value body :number "timeoutMs"))
                            (/ ms 1000) *send-timeout-seconds*)))
             (cond
               ((null body) (refusal status text))
               ((null action) (refusal 400 "Missing command action"))
               (t
                (nlk:with-handlers ((chrome-error (condition)
                                      ;; KIND and DETAIL: a relay signals what this send did.
                                      (json-response 504 (nlk:json-object
                                                          "ok" :false
                                                          "error" (princ-to-string condition)
                                                          "kind" (error-kind condition)
                                                          "detail" (or (chrome-error-detail condition)
                                                                       :null)))))
                  (json-response
                   200 (nlk:json-object
                        "ok" t
                        "result" (or (bridge-send bridge action params :timeout timeout
                                                  :browser browser :profile profile)
                                     :null)))))))))
        (t (json-response 404 (nlk:json-object "error" "not found")))))))

;;; --- lifecycle ------------------------------------------------------------

(defun start-bridge (&key (port *bridge-port*) (version "0.0.0")
                          (name "Nodecode Chrome Connector")
                          (secret (make-bridge-secret))
                          (browser "chrome")
                          extension-origin)
  "Start the acceptor on 127.0.0.1:PORT advertising VERSION (the vendored
manifest's — advertising a newer one makes the extension reload itself in a
loop), handing commands to a poll whose client name starts with NAME (the
manifest's) and whose ?browser= is BROWSER (the cell passes chrome.browser),
and moving a command only for a request that carries SECRET as its Bearer
(the cell passes BRIDGE-TOKEN; the default is a fresh one nobody else knows).
EXTENSION-ORIGIN, when given, is the only Origin such a request may carry;
without it the first one to authenticate is pinned."
  ;; Returns the live BRIDGE. NLE:SERVE-LOCAL signals rather than answering a
  ;; bridge nobody serves: a bound port, an acceptor that never answers. A
  ;; Ctrl-C during START-CELLS lands in its acceptance latch, before the
  ;; cell is recorded as started, and takes the acceptor with it.
  (let ((bridge (%make-bridge :port port :version version :name name
                               :browser (normalize-browser browser)
                               :secret secret :extension-origin extension-origin)))
    (setf bridge.handler
          (handler-case (nle:serve-local (make-bridge-app bridge) :port port)
            (usocket:address-in-use-error ()
              (error 'bridge-port-taken :port port))))
    bridge))

(defun stop-bridge (bridge)
  "Fail every pending send, wake parked pollers so they answer \"none\" now
instead of at their deadline, stop the acceptor, and wait for the port to
close. A relay stops relaying and watching. Idempotent."
  (when (relay-p bridge)
    (return-from stop-bridge (stop-relay bridge)))
  (let ((wakers '()))
    (bt2:with-lock-held ((bridge-lock bridge))
      (setf bridge.stopping-p t)
      (dolist (pending (loop for pending being the hash-values of bridge.pending collect pending))
        (%settle-pending bridge pending :error-text "Chrome bridge stopped"))
      (clrhash bridge.pending)
      (setf bridge.queue '())
      (setf wakers (loop for poller being the hash-values of bridge.instances
                         when (poller-waker poller) collect (poller-waker poller))))
    (dolist (waker wakers)
      (bt2:signal-semaphore waker :count 16))
    (nlk:when-let (handler (shiftf bridge.handler nil))
      (nle:stop-clack-handler handler)))
  t)

;;; --- a second process: the relay -----------------------------------------

(defparameter *reclaim-seconds* 5
  "How often a relay tries to take the port over. Tests shorten it.")

(defun open-bridge (&rest arguments &key (port *bridge-port*) (secret (make-bridge-secret))
                                           (browser "chrome") &allow-other-keys)
  "Serve PORT with START-BRIDGE's ARGUMENTS => the BRIDGE; when another
process serves it, => a RELAY through that one, watching the port. BROWSER
is the preferred browser id commands target; a relay carries it per command
and on takeover."
  (let ((arguments (list* :port port :secret secret :browser browser arguments)))
    (handler-case (apply #'start-bridge arguments)
      (bridge-port-taken ()
        (let ((relay (%make-relay :port port :secret secret
                                  :browser (normalize-browser browser)
                                  :start-arguments arguments)))
          (nlk:spawn "chrome-bridge-reclaim" (watch-port relay))
          relay)))))

(defun set-bridge-browser (bridge browser)
  "Point BRIDGE (a bridge or relay, or *BRIDGE* when BRIDGE is NIL) at BROWSER
for its next commands; a relay carries it to the owner and on takeover.
Serialized under *BRIDGE-LOCK*; if BRIDGE is a relay that already stood down
for a live *BRIDGE* on the same port, that live bridge is updated too."
  (let ((id (normalize-browser browser)))
    (bt2:with-lock-held (*bridge-lock*)
      (let ((target (or bridge *bridge*)))
        (when target
          (if (relay-p target)
              (progn
                (setf (relay-browser target) id)
                (when (and (relay-stopping-p target)
                           *bridge* (bridge-p *bridge*)
                           (eql (bridge-port *bridge*) (relay-port target))
                           (not (bridge-stopping-p *bridge*)))
                  (bt2:with-lock-held ((bridge-lock *bridge*))
                    (setf (bridge-browser *bridge*) id))))
              (bt2:with-lock-held ((bridge-lock target))
                (setf (bridge-browser target) id))))))
    id))

(defun watch-port (relay)
  "Until RELAY stops or stands down, try its port every *RECLAIM-SECONDS*."
  ;; An error starting the bridge leaves the relay as it was, for the next try.
  (loop until (or relay.stopping-p
                  (bt2:wait-on-semaphore relay.wake :timeout *reclaim-seconds*)
                  relay.stopping-p)
        do (nlk:with-handlers ((error () nil))
             (take-over relay))))

(defun take-over (relay)
  "When RELAY's port binds now, the bridge started on it replaces RELAY as
*BRIDGE* and RELAY stands down. => what *BRIDGE* holds after."
  (bt2:with-lock-held (*bridge-lock*)
    (when (and (eq *bridge* relay) (not relay.stopping-p))
      ;; Any refusal leaves the relay relaying, for the next try. The relay's
      ;; current preferred browser wins over the one it started with.
      (handler-case (progn
                      (setf *bridge* (apply #'start-bridge
                                            (list* :browser (relay-browser relay)
                                                   relay.start-arguments))
                            relay.stopping-p t)
                      (bt2:signal-semaphore relay.wake))
        (error () nil)))
    *bridge*))

(defun live-bridge (&aux (bridge *bridge*))
  "*BRIDGE*, once a relay whose port is free now has taken it over."
  (if (relay-p bridge) (take-over bridge) bridge))

(defun stop-relay (relay)
  (bt2:with-lock-held (*bridge-lock*)
    (setf relay.stopping-p t))
  (bt2:signal-semaphore relay.wake)
  t)

(defun close-bridge ()
  "Stop the one live bridge or relay, if there is one."
  (nlk:when-let (bridge (bt2:with-lock-held (*bridge-lock*)
                          (let ((current (shiftf *bridge* nil)))
                            (when (relay-p current)
                              (setf (relay-stopping-p current) t))
                            current)))
    (stop-bridge bridge)))

(defun relay-url (relay path)
  (format nil "http://127.0.0.1:~d~a" relay.port path))

(defun error-kind (condition)
  "CONDITION's class as POST /command names it, for a relay to signal again."
  (typecase condition
    (chrome-timeout "timeout")
    (chrome-command-failed "command-failed")
    (chrome-offline "offline")
    (t "error")))

(defun refused-secret-text (relay)
  (format nil "127.0.0.1:~d is served by a Chrome bridge in another process that refuses ~
               this machine's secret: a pi-chrome host, or a nodecode whose connector ~
               predates the shared one. Chrome works from the process that serves it."
          relay.port))

(defun relay-transport-error-p (condition)
  "Whether CONDITION is the owner's connection going away or breaking mid-exchange.
Socket timeouts never retry: the owner may already have delivered the command."
  (and (not (typep condition 'usocket:timeout-error))
       (or (typep condition 'usocket:socket-error)
           (typep condition 'sb-bsd-sockets:socket-error)
           (typep condition 'stream-error))))

(defun relay-capability-p (status capability)
  "Whether the owner's /status advertises CAPABILITY (absent on older builds)."
  (let ((caps (nlk:json-value status :array "capabilities")))
    (and caps (some (lambda (entry) (equal entry capability)) (coerce caps 'list)))))

(defun check-relay-target (relay status action browser profile)
  "Fail loudly when the owner is too old for the requested target: newer
relays must never let an older owner silently run the wrong browser/profile."
  (when status
    (when (and profile (not (relay-capability-p status "profile-routing")))
      (error 'chrome-command-failed
             :action action
             :detail (format nil "The bridge on 127.0.0.1:~d is an older build without profile ~
                                  routing; update nodecode there to target profile '~a'."
                             relay.port profile)))
    (when (and (not (relay-capability-p status "browser-routing"))
               (not (string-equal browser
                                  (or (nlk:json-value status :text "browser") "chrome"))))
      (error 'chrome-command-failed
             :action action
             :detail (format nil "The bridge on 127.0.0.1:~d is an older build without browser ~
                                  routing; update nodecode there to target ~a."
                             relay.port (browser-label browser))))))

(defun relay-send (relay action params &key (timeout *send-timeout-seconds*) browser profile)
  "Send ACTION/PARAMS through the owner's POST /command => the decoded result,
signalling what the owner's own send signalled. BROWSER and PROFILE ride in
the request body; the owner targets them for this command, and takes them over
as its own target when the port is reclaimed. An owner gone or reset, the port
is taken over and the command sent from here; a takeover lost to another owner
retries once against that new owner (re-checking its secret and capabilities).
A relay that stood down while *BRIDGE* is now a live bridge forwards to it
transparently."
  (let* ((browser (normalize-browser (or browser (preferred-browser relay))))
         (profile (normalize-profile profile)))
    (flet ((live-replacement (candidate)
             (and candidate (bridge-p candidate)
                  (eql (bridge-port candidate) (relay-port relay))
                  (not (bridge-stopping-p candidate))))
           (post ()
             (nlk:http :post (relay-url relay "/command")
                       :headers (list (cons "authorization" (format nil "Bearer ~a" relay.secret))
                                      (cons "content-type" "application/json"))
                       :content (nlk:encode-json-object
                                 (nlk:json-object "action" action
                                                  "params" (or params (nlk:make-json-object))
                                                  "browser" browser
                                                  :when profile "profile" profile
                                                  "timeoutMs" (round (* timeout 1000))))
                       ;; The owner holds the exchange for the whole send.
                       :timeout (+ timeout 10) :connect-timeout 5)))
      (loop with retried = nil
            do (multiple-value-bind (stopping live)
                   (bt2:with-lock-held (*bridge-lock*) (values relay.stopping-p *bridge*))
                 (when stopping
                   (if (live-replacement live)
                       (return-from relay-send
                         (bridge-send live action params :timeout timeout
                                      :browser browser :profile profile))
                       (error 'chrome-offline))))
               (multiple-value-bind (owner accepted) (relay-owner relay)
                 (when owner
                   (unless accepted
                     (error 'chrome-offline :detail (refused-secret-text relay)))
                   (check-relay-target relay owner action browser profile)))
               (let ((reply
                       (handler-case (multiple-value-list (post))
                         ((or sb-sys:deadline-timeout usocket:timeout-error) () :timeout)
                         (error (condition)
                           (if (relay-transport-error-p condition)
                               :transport
                               (error condition))))))
                 (cond
                   ((eq reply :timeout)
                    (error 'chrome-timeout
                           :detail (format nil "Timed out after ~as: the process serving ~
                                                127.0.0.1:~d did not answer."
                                           timeout relay.port)))
                   ((eq reply :transport)
                    (let ((now (take-over relay)))
                      (cond
                        ((live-replacement now)
                         (return-from relay-send
                           (bridge-send now action params :timeout timeout
                                        :browser browser :profile profile)))
                        ((bt2:with-lock-held (*bridge-lock*) relay.stopping-p)
                         (error 'chrome-offline))
                        (retried
                         (error 'chrome-offline
                                :detail (format nil "The process serving 127.0.0.1:~d is gone ~
                                                   and another owns the port; retry."
                                                relay.port)))
                        (t (setf retried t)))))
                   (t
                    (destructuring-bind (text status &rest ignored) reply
                      (declare (ignore ignored))
                      (let ((body (ignore-errors (nlk:decode-json text))))
                        (flet ((field (key) (and (hash-table-p body) (nlk:json-value body :text key))))
                          (return-from relay-send
                            (cond
                              ((and (eql status 200) (hash-table-p body))
                               (nlk:json-value body :any "result"))
                              ((eql status 401)
                               (error 'chrome-offline :detail (refused-secret-text relay)))
                              (t
                               (let ((detail (or (field "detail") (field "error")
                                                 (format nil "the bridge on 127.0.0.1:~d answered HTTP ~d"
                                                         relay.port status))))
                                 (nlk:dispatch (field "kind") equal
                                   ("timeout" (error 'chrome-timeout :detail detail))
                                   ("offline" (error 'chrome-offline :detail detail))
                                   (t (error 'chrome-command-failed :action action :detail detail)))))))))))))))))

(defun relay-owner (relay)
  "What the process serving RELAY's port says => (values STATUS ACCEPTED):
its /status object or NIL when it answers none, and whether it takes this
home's secret. One authenticated GET /status; an older owner that does not
report AUTHORIZED is probed through POST /command as before."
  (let* ((headers (list (cons "authorization" (format nil "Bearer ~a" relay.secret))))
         (reply (ignore-errors
                 (multiple-value-list (nlk:http :get (relay-url relay "/status")
                                                :headers headers
                                                :timeout 3 :connect-timeout 2)))))
    (let ((object (and reply (eql (second reply) 200)
                       (let ((decoded (ignore-errors (nlk:decode-json (first reply)))))
                         (and (hash-table-p decoded) decoded)))))
      (multiple-value-bind (authorized present) (if object
                                                     (gethash "authorized" object)
                                                     (values nil nil))
        (values object
                (if present
                    (eq authorized t)
                    (and reply
                         (eql 400 (second (ignore-errors
                                           (nlk:http :post (relay-url relay "/command")
                                                     :headers (append headers
                                                                      (list (cons "content-type" "application/json")))
                                                     :content "{}"
                                                     :timeout 3 :connect-timeout 2)))))))))))
