---- MODULE ChromeCurrentSettle ----
EXTENDS Naturals, TLC

\* Models CURRENT bridge.lisp:/result (lines 813-830) vs stop-bridge (lines 898-904)
\* vs bridge-send (lines 505-521).
\* /result looks up pending under bridge-lock, releases lock, then writes pending.result
\* and signals pending.done WITHOUT removing pending from bridge.pending.
\* stop-bridge locks, sets pending.error-text, signals pending.done, clears bridge.pending.
\* bridge-send wakes on pending.done and reads pending.error-text / pending.result unlocked.

VARIABLES
  inTable,        \* pending is in bridge.pending
  resultSet,      \* pending.result written ("none" | "ok")
  errorSet,       \* pending.error-text written ("none" | "stopped")
  doneCount,      \* semaphore count of pending.done
  resultPc,       \* "idle" | "looked_up" | "wrote" | "done"
  stopPc,         \* "idle" | "done"
  senderOutcome   \* "waiting" | "ok" | "error" | "corrupt"

vars == <<inTable, resultSet, errorSet, doneCount, resultPc, stopPc, senderOutcome>>

Init ==
  /\ inTable = TRUE
  /\ resultSet = "none"
  /\ errorSet = "none"
  /\ doneCount = 0
  /\ resultPc = "idle"
  /\ stopPc = "idle"
  /\ senderOutcome = "waiting"

\* bridge.lisp:817-818: /result reads (gethash id bridge.pending) under lock, releases lock
ResultLookup ==
  /\ resultPc = "idle"
  /\ inTable = TRUE
  /\ resultPc' = "looked_up"
  /\ UNCHANGED <<inTable, resultSet, errorSet, doneCount, stopPc, senderOutcome>>

\* bridge.lisp:825: /result writes pending.result unlocked
ResultWrite ==
  /\ resultPc = "looked_up"
  /\ resultSet' = "ok"
  /\ resultPc' = "wrote"
  /\ UNCHANGED <<inTable, errorSet, doneCount, stopPc, senderOutcome>>

\* bridge.lisp:829: /result signals pending.done unlocked
ResultSignal ==
  /\ resultPc = "wrote"
  /\ doneCount' = doneCount + 1
  /\ resultPc' = "done"
  /\ UNCHANGED <<inTable, resultSet, errorSet, stopPc, senderOutcome>>

\* bridge.lisp:898-904: stop-bridge locks, overwrites pending.error-text for everything in
\* bridge.pending, signals done, clears bridge.pending
StopBridge ==
  /\ stopPc = "idle"
  /\ stopPc' = "done"
  /\ IF inTable THEN
       /\ errorSet' = "stopped"
       /\ doneCount' = doneCount + 1
       /\ inTable' = FALSE
     ELSE
       UNCHANGED <<errorSet, doneCount, inTable>>
  /\ UNCHANGED <<resultSet, resultPc, senderOutcome>>

\* bridge.lisp:517-521: bridge-send consumes one signal, reads error-text/result, then cleanup remhashes
SenderWake ==
  /\ senderOutcome = "waiting"
  /\ doneCount > 0
  /\ doneCount' = doneCount - 1
  /\ inTable' = FALSE
  /\ senderOutcome' = IF resultSet = "ok" /\ errorSet = "stopped"
                      THEN "corrupt"
                      ELSE IF errorSet /= "none" THEN "error"
                      ELSE "ok"
  /\ UNCHANGED <<resultSet, errorSet, resultPc, stopPc>>

Next ==
  \/ ResultLookup
  \/ ResultWrite
  \/ ResultSignal
  \/ StopBridge
  \/ SenderWake

Spec == Init /\ [][Next]_vars

\* Promise 1: pending.done is signaled at most once (bridge.lisp:210 comment!).
SignaledAtMostOnce ==
  (doneCount + (IF senderOutcome = "waiting" THEN 0 ELSE 1)) <= 1

\* Promise 2: a settled ok result is never overwritten by stop-bridge before sender reads it.
NoMixedSettlement ==
  senderOutcome /= "corrupt"

====
