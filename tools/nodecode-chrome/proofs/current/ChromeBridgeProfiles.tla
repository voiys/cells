---- MODULE ChromeBridgeProfiles ----
EXTENDS Naturals, FiniteSets, TLC

\* Two Chrome profiles of the chosen browser. Each live profile is a polling
\* client recorded in bridge.instances by note-seen (bridge.lisp /next).
Profiles == {"a", "b"}

\* sender: idle -> checked (bridge-send's live-profiles precheck passed) ->
\* waiting (pending appended to queue).
\* pending: idle -> queued -> delivered.
VARIABLES live, sender, pending, takenBy, takenWith
vars == <<live, sender, pending, takenBy, takenWith>>

Init ==
  /\ live = {}
  /\ sender = "idle"
  /\ pending = "idle"
  /\ takenBy = "none"
  /\ takenWith = 0

\* bridge.lisp:note-seen: a poll arrives, the profile joins bridge.instances.
PollStart(p) ==
  /\ p \in Profiles
  /\ p \notin live
  /\ live' = live \cup {p}
  /\ UNCHANGED <<sender, pending, takenBy, takenWith>>

\* bridge.lisp:%live-profiles: a quiet profile past 35s is forgotten.
PollExpire(p) ==
  /\ p \in Profiles
  /\ p \in live
  /\ live' = live \ {p}
  /\ UNCHANGED <<sender, pending, takenBy, takenWith>>

\* bridge.lisp:bridge-send first live-profiles check: exactly one chosen profile
\* is live, so it passes and proceeds to build/enqueue the pending command.
SendCheck ==
  /\ sender = "idle"
  /\ Cardinality(live) = 1
  /\ sender' = "checked"
  /\ UNCHANGED <<live, pending, takenBy, takenWith>>

\* bridge.lisp:bridge-send second lock: append pending to bridge.queue.
SendEnqueue ==
  /\ sender = "checked"
  /\ pending = "idle"
  /\ pending' = "queued"
  /\ sender' = "waiting"
  /\ UNCHANGED <<live, takenBy, takenWith>>

\* bridge.lisp:/next: any live poller of the chosen browser takes the pending
\* command (take-pending-for) after note-seen, without rechecking profile count.
PollTake(p) ==
  /\ p \in live
  /\ Cardinality(live) = 1
  /\ pending = "queued"
  /\ pending' = "delivered"
  /\ takenBy' = p
  /\ takenWith' = Cardinality(live)
  /\ sender' = "done"
  /\ UNCHANGED <<live>>

Finish ==
  /\ sender = "done"
  /\ sender' = "idle"
  /\ pending' = "idle"
  /\ takenBy' = "none"
  /\ takenWith' = 0
  /\ UNCHANGED <<live>>

Next ==
  \/ \E p \in Profiles : PollStart(p)
  \/ \E p \in Profiles : PollExpire(p)
  \/ SendCheck
  \/ SendEnqueue
  \/ \E p \in Profiles : PollTake(p)
  \/ Finish

Spec == Init /\ [][Next]_vars

\* The promise: a command delivered to an extension is delivered while exactly
\* one profile of the chosen browser is polling, so tab ids are unambiguous.
SingleProfileAtDelivery ==
  (pending = "delivered") => /\ takenWith = 1
                               /\ takenBy \in Profiles
                               /\ sender = "done"

StagesAgree ==
  /\ (sender = "checked") => (pending = "idle")
  /\ (sender = "waiting") => (pending = "queued")
  /\ (sender = "done") => (pending = "delivered")
  /\ (pending /= "delivered") => (takenWith = 0 /\ takenBy = "none")
  /\ (sender \in {"idle", "checked", "waiting", "done"})

InterestingStates == pending = "delivered"
====
