---- MODULE ChromeBridgeStop ----
EXTENDS Naturals, TLC

\* bridge.lisp:bridge-send checks bridge.stopping-p, makes PENDING, then takes
\* bridge-lock and rechecks stopping-p before appending to bridge.queue.
\* stop-bridge takes the same lock to set stopping-p, fail pending sends and
\* clear the queue.
VARIABLES stopping, sender, pending, queued, outcome
vars == <<stopping, sender, pending, queued, outcome>>

Init ==
  /\ stopping = FALSE
  /\ sender = "idle"
  /\ pending = FALSE
  /\ queued = 0
  /\ outcome = "none"

\* bridge.lisp:bridge-send precheck: (when (or (null bridge) bridge.stopping-p) error)
SendPrecheck ==
  /\ sender = "idle"
  /\ stopping = FALSE
  /\ sender' = "checked"
  /\ UNCHANGED <<stopping, pending, queued, outcome>>

\* bridge.lisp:stop-bridge: lock, set stopping-p, set pending.error-text,
\* signal done, clear queue; then stop acceptor.
Stop ==
  /\ stopping = FALSE
  /\ stopping' = TRUE
  /\ queued' = 0
  /\ pending' = FALSE
  /\ outcome' = IF sender = "waiting" THEN "done-error" ELSE outcome
  /\ sender' = IF sender = "waiting" THEN "done" ELSE sender

\* bridge.lisp:bridge-send enqueue under bridge-lock: recheck stopping-p, then
\* add pending and append queue.
SendEnqueue ==
  /\ sender = "checked"
  /\ stopping = FALSE
  /\ pending = FALSE
  /\ pending' = TRUE
  /\ queued' = queued + 1
  /\ sender' = "waiting"
  /\ UNCHANGED <<stopping, outcome>>

\* bridge.lisp:bridge-send's recheck found bridge.stopping-p true; it signals
\* CHROME-OFFLINE and the with-cleanup removes the never-queued pending.
AbortStopped ==
  /\ sender = "checked"
  /\ stopping = TRUE
  /\ outcome' = "offline"
  /\ sender' = "done"
  /\ UNCHANGED <<stopping, pending, queued>>

Next ==
  \/ SendPrecheck
  \/ Stop
  \/ SendEnqueue
  \/ AbortStopped

Spec == Init /\ [][Next]_vars

NoEnqueueAfterStop ==
  (stopping = TRUE) => (queued = 0)

StagesAgree ==
  /\ (sender = "idle") => (pending = FALSE /\ queued = 0)
  /\ (sender = "checked") => (pending = FALSE /\ queued = 0)
  /\ (sender = "waiting") => (stopping = FALSE /\ pending = TRUE /\ queued = 1)
  /\ (sender = "done") => (stopping = TRUE /\ pending = FALSE /\ queued = 0
                           /\ outcome \in {"done-error", "offline"})
====
