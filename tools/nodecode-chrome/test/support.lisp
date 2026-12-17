;;;; support.lisp --- chrome cell test runner and shared helpers.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Chrome tests register into the SAME nodecode.test registry (the core
;;;; DEFTEST, with its hermetic machine-state posture) under a CHROME-CELL- name
;;;; prefix; RUN-CHROME-TESTS runs exactly that slice, so this system's
;;;; test-op never re-runs the core suite and `just test` never runs
;;;; chrome tests.
;;;;
;;;; The bridge is a real acceptor on an ephemeral port: CHROME::*BRIDGE-PORT*
;;;; is SETF'd (WITH-SAVED-GLOBALS), never LET-bound, because hunchentoot's
;;;; worker threads read it. START-FAKE-EXTENSION is the extension's poll
;;;; loop in twenty lines: GET /next, run the handler, POST /result.

(in-package #:nodecode.test)

;; CHROME-CELL-, not CHROME-: the TUI suite owns chrome-* names already
;; (test/tui/chrome-test.lisp, window chrome), and a bare CHROME prefix
;; would pull those into this runner.
(define-test-slice "chrome" "CHROME-CELL-" :start chrome:start-cell)

(defparameter +fake-origin+ "chrome-extension://abcdefghijklmnopabcdefghijklmnop")

(defun bridge-http (port method path &key origin body headers secret (timeout 10))
  "(values STATUS BODY-OBJECT RESPONSE-HEADERS) against the bridge."
  ;; ORIGIN rides as the Origin header, SECRET as the Bearer credential;
  ;; BODY (a JSON object) is encoded. A
  ;; 4xx/5xx arrives as values too, never as a signal.
  (multiple-value-bind (response status response-headers)
      (nlk:http method (format nil "http://127.0.0.1:~d~a" port path)
                :headers (append (when origin (list (cons "origin" origin)))
                                 (when secret (list (cons "authorization"
                                                          (format nil "Bearer ~a" secret))))
                                 (when body (list (cons "content-type" "application/json")))
                                 headers)
                :content (and body (nlk:encode-json-object body))
                :timeout timeout :connect-timeout timeout)
    (values status
            (ignore-errors (and (stringp response) (plusp (length response))
                                (shasht:read-json response)))
            response-headers)))

(defun start-fake-extension (port handler &key (origin (or (and chrome::*bridge*
                                                                (chrome::bridge-extension-origin chrome::*bridge*))
                                                           +fake-origin+))
                                               (name "Nodecode Chrome Connector fake")
                                               (instance nil)
                                               (browser nil)
                                               (secret (and chrome::*bridge*
                                                            (chrome::bridge-secret chrome::*bridge*)))
                                               &aux (stop nil))
  "A thread playing the extension: poll /next, run (HANDLER COMMAND) =>
(values OK RESULT-OR-ERROR), post /result. BROWSER rides as &browser= when
given (an extension build before the handshake omits it)."
  ;; Returns a stop thunk that ends the loop at its next poll.
  (nlk:spawn "chrome-fake-extension"
    (loop until stop
          do (nlk:with-handlers ((error () (sleep 0.05)))
               (multiple-value-bind (status payload)
                   (bridge-http port :get (format nil "/next?name=~a~@[&instance=~a~]~@[&browser=~a~]"
                                                  (quri:url-encode name) instance browser)
                                :origin origin :secret secret :timeout 40)
                 (when (and (eql status 200)
                            (equal (nlk:json-value payload :text "type") "command"))
                   (let ((command (nlk:json-value payload :object "command")))
                     (multiple-value-bind (ok value) (funcall handler command)
                       (bridge-http port :post "/result"
                                    :origin origin :secret secret
                                    :body (nlk:json-object "id" (gethash "id" command)
                                                           "ok" (if ok t :false)
                                                           :when ok "result" value
                                                           :when (not ok) "error" value)))))))))
  (lambda () (setf stop t)))

(defmacro with-fake-extension ((port handler &rest keys) &body body)
  "Run BODY with a fake extension polling PORT and answering through HANDLER
(START-FAKE-EXTENSION's KEYS), stopped on unwind."
  `(with-cell-stop ((start-fake-extension ,port ,handler ,@keys))
     ,@body))

(defmacro with-chrome-session ((session-var) &body body)
  "A temp store with one durable session, SESSION-VAR bound to its id."
  `(with-temp-store ()
     (let ((,session-var (ensure-durable-session "s-chrome")))
       ,@body)))

(defmacro with-chrome-bridge ((port-var bridge-var &key (version "0.15.46")
                                             (browser "chrome")) &body body)
  "Start a real bridge on an ephemeral port, bound as CHROME::*BRIDGE* too
so SEND finds it, preferring BROWSER; stop it on unwind."
  `(let ((,port-var (temp-gateway-port))
         (,bridge-var nil))
     (declare (ignorable ,port-var ,bridge-var))
     (with-saved-globals (chrome::*bridge* (chrome::*bridge-port* ,port-var)
                          (chrome::*browser-installed-p*
                           (lambda (id) (declare (ignore id)) t))
                          (chrome::*browser-running-p*
                           (lambda (id) (declare (ignore id)) t))
                          (chrome::*extension-profile-status*
                           (lambda (id) (declare (ignore id)) nil)))
       (nlk:with-cleanup ((when ,bridge-var (chrome::stop-bridge ,bridge-var))
                          (setf chrome::*bridge* nil))
         (setf ,bridge-var (chrome::start-bridge :port ,port-var :version ,version
                                                 :browser ,browser)
               chrome::*bridge* ,bridge-var)
         ,@body))))

;;; --- a foreign process holding a folder lock ---------------------------------

(defun folder-lock-holder-argv (path)
  "The argv of a child that takes the exclusive lock on PATH the way
WITH-FOLDER-LOCK's lock-folder does, prints `locked' and holds it 30 s."
  #-win32
  (list "python3" "-c"
        "import fcntl,sys,time
f=open(sys.argv[1],'w')
fcntl.lockf(f,fcntl.LOCK_EX|fcntl.LOCK_NB)
print('locked',flush=True)
time.sleep(30)"
        (namestring path))
  #+win32
  (list "powershell" "-NoProfile" "-Command"
        (format nil "$f = [IO.File]::Open(~a, 'OpenOrCreate', 'ReadWrite', 'None'); [Console]::Out.Write('locked' + [char]10); [Console]::Out.Flush(); Start-Sleep 30"
                (let ((quoted (with-output-to-string (out)
                                (write-char #\' out)
                                (loop for char across (uiop:native-namestring path)
                                      do (when (char= char #\') (write-char char out))
                                         (write-char char out))
                                (write-char #\' out))))
                  quoted))))

(defmacro with-folder-lock-holder ((path) &body body)
  "Run BODY while a child process holds the exclusive lock on PATH, after
asserting it took it; the child is ended on unwind."
  (let ((holder (gensym "HOLDER")))
    `(let ((,holder (uiop:launch-program (folder-lock-holder-argv ,path) :output :stream)))
       (nlk:with-cleanup ((uiop:terminate-process ,holder) (uiop:wait-process ,holder))
         (is (equal "locked" (read-line (uiop:process-info-output ,holder) nil)) "the foreign lock holder took the lock")
         ,@body))))
