---- MODULE ChromeCurrentBusyEvict ----
EXTENDS Integers, FiniteSets, TLC

\* Models CURRENT bridge.lisp:note-seen + %live-profiles + /next + bridge-send.
\* Timing scaled:
\*   *long-poll-seconds*     = 2  (real: 25s)
\*   *profile-quiet-seconds* = 3  (real: 35s)
\*   command runtime         = 2  (real: 15-25s)
\*
\* Promise: a live, busy Chrome profile is never evicted as dead while holding an
\* in-flight command (so neither a false wrong-browser refusal nor a 2-profile
\* misdelivery can happen).

Profiles == {"c1", "c2"}
MaxTime == 6

VARIABLES
  now,
  \* c1 and c2 state: "off" | "polling" | "busy"
  pState,
  \* recorded poller-seen timestamp (-1 if not in bridge.instances)
  pSeen,
  \* brave is polling
  braveLive,
  \* outcome of a second Chrome send: "none" | "ok" | "wrong_browser" | "delivered_with_two"
  send2Outcome

vars == <<now, pState, pSeen, braveLive, send2Outcome>>

LiveInTable(p) == pSeen[p] >= 0 /\ (now - pSeen[p]) < 3
LiveChrome == {p \in Profiles : LiveInTable(p)}
ActuallyActiveChrome == {p \in Profiles : pState[p] \in {"polling", "busy"}}

Init ==
  /\ now = 0
  /\ pState = [p \in Profiles |-> IF p = "c1" THEN "polling" ELSE "off"]
  /\ pSeen = [p \in Profiles |-> IF p = "c1" THEN 0 ELSE -1]
  /\ braveLive = TRUE
  /\ send2Outcome = "none"

\* Time advances by 1 tick.
Tick ==
  /\ now < MaxTime
  /\ now' = now + 1
  /\ UNCHANGED <<pState, pSeen, braveLive, send2Outcome>>

\* bridge.lisp:/next lines 787-806: c1 wakes after parking (e.g. at now=2) and takes cmd1.
\* BUG: poller.seen is NOT refreshed on delivery!
C1TakesCmd1 ==
  /\ pState["c1"] = "polling"
  /\ now = 2
  /\ pState' = [pState EXCEPT !["c1"] = "busy"]
  /\ UNCHANGED <<now, pSeen, braveLive, send2Outcome>>

\* Second Chrome profile c2 starts polling while c1 is busy (bridge.lisp:note-seen).
C2StartsPolling ==
  /\ pState["c2"] = "off"
  /\ pState' = [pState EXCEPT !["c2"] = "polling"]
  /\ pSeen' = [pSeen EXCEPT !["c2"] = now]
  /\ UNCHANGED <<now, braveLive, send2Outcome>>

\* bridge.lisp:bridge-send + /next for a second Chrome command while c1 is busy!
\* Evicts stale entries per %live-profiles (now - seen >= 3).
Send2Chrome ==
  /\ send2Outcome = "none"
  /\ pState["c1"] = "busy"
  /\ LET live == LiveChrome IN
     \/ /\ Cardinality(live) = 0
        /\ braveLive
        /\ send2Outcome' = "wrong_browser"
     \/ /\ Cardinality(live) = 1
        /\ "c2" \in live
        /\ send2Outcome' = "delivered_with_two"
  /\ UNCHANGED <<now, pState, pSeen, braveLive>>

Next ==
  \/ Tick
  \/ C1TakesCmd1
  \/ C2StartsPolling
  \/ Send2Chrome

Spec == Init /\ [][Next]_vars

\* Promise 1: never falsely claim "Chrome is not polling; Brave is" while c1 is active!
NoFalseWrongBrowser == send2Outcome /= "wrong_browser"

\* Promise 2: never deliver an untargeted command to c2 while c1 is also active!
NoSplitProfileDelivery == send2Outcome /= "delivered_with_two"

====
