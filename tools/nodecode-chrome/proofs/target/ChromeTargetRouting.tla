---- MODULE ChromeTargetRouting ----
EXTENDS Integers, FiniteSets, TLC

\* Proposed target design for bridge.lisp (multi-browser + multi-profile + atomic settle):
\* - Pollers keyed by instance ("" kept for legacy too), storing browser, seen, inFlight, gen.
\* - Targeted commands carry [browser, inst]; untargeted carry [browser, "any"].
\* - Delivery refreshes poller.seen + increments inFlight; %live-profiles keeps inFlight > 0
\*   live so a busy poller is never evicted mid-command.
\* - Reconnecting /next bumps poller.gen; stale /next handlers check gen = pGen[p] before taking.
\* - /result and stop-bridge settle & remhash atomically under bridge-lock (settle at most once).

Pollers == {"c1", "c2", "b1"}
PollerBrowser == [p \in Pollers |-> IF p = "b1" THEN "brave" ELSE "chrome"]
Senders == {1, 2}
Targets == { [browser |-> "chrome", inst |-> "any"],
             [browser |-> "chrome", inst |-> "c1"],
             [browser |-> "chrome", inst |-> "c2"],
             [browser |-> "brave",  inst |-> "any"] }
MaxTime == 3
QuietWindow == 2

VARIABLES
  now,
  stopping,
  pSeen,                \* p -> -1..MaxTime
  pInFlight,            \* p -> 0..2
  pGen,                 \* p -> 0..1 (0 = disconnected, 1 = active)
  sTarget,              \* s -> [browser, inst]
  sState,               \* s -> "idle" | "queued" | "delivered" | "settled_ok" | "settled_err"
  sAssigned,            \* s -> "none" | p
  sDeliveredWithCount,  \* s -> 0..2
  sSettleCount          \* s -> 0..2

vars == <<now, stopping, pSeen, pInFlight, pGen,
          sTarget, sState, sAssigned, sDeliveredWithCount, sSettleCount>>

PollerLive(p) ==
  pSeen[p] >= 0 /\ (pInFlight[p] > 0 \/ (now - pSeen[p]) < QuietWindow)

LiveOfBrowser(b) ==
  {p \in Pollers : PollerBrowser[p] = b /\ PollerLive(p)}

AllLive == {p \in Pollers : PollerLive(p)}

Init ==
  /\ now = 0
  /\ stopping = FALSE
  /\ pSeen = [p \in Pollers |-> -1]
  /\ pInFlight = [p \in Pollers |-> 0]
  /\ pGen = [p \in Pollers |-> 0]
  /\ sTarget = [s \in Senders |-> [browser |-> "chrome", inst |-> "any"]]
  /\ sState = [s \in Senders |-> "idle"]
  /\ sAssigned = [s \in Senders |-> "none"]
  /\ sDeliveredWithCount = [s \in Senders |-> 0]
  /\ sSettleCount = [s \in Senders |-> 0]

Tick ==
  /\ now < MaxTime
  /\ now' = now + 1
  /\ UNCHANGED <<stopping, pSeen, pInFlight, pGen,
                 sTarget, sState, sAssigned, sDeliveredWithCount, sSettleCount>>

\* bridge.lisp:note-seen on GET /next
PollConnect(p) ==
  /\ ~stopping
  /\ pSeen[p] < now
  /\ pSeen' = [pSeen EXCEPT ![p] = now]
  /\ pGen' = [pGen EXCEPT ![p] = 1]
  /\ UNCHANGED <<now, stopping, pInFlight,
                 sTarget, sState, sAssigned, sDeliveredWithCount, sSettleCount>>

\* bridge.lisp:bridge-send enqueue under bridge-lock
Enqueue(s, tgt) ==
  /\ ~stopping
  /\ sState[s] = "idle"
  /\ LET b == tgt.browser
         inst == tgt.inst
         mine == LiveOfBrowser(b)
     IN
     /\ IF inst = "any"
        THEN /\ Cardinality(mine) <= 1
             /\ ~(Cardinality(mine) = 0 /\ Cardinality(AllLive) > 0)
        ELSE inst \in mine
  /\ sTarget' = [sTarget EXCEPT ![s] = tgt]
  /\ sState' = [sState EXCEPT ![s] = "queued"]
  /\ UNCHANGED <<now, stopping, pSeen, pInFlight, pGen,
                 sAssigned, sDeliveredWithCount, sSettleCount>>

\* bridge.lisp:/next delivery under bridge-lock
Deliver(p, s) ==
  /\ ~stopping
  /\ PollerLive(p)
  /\ pGen[p] = 1
  /\ sState[s] = "queued"
  /\ LET b == sTarget[s].browser
         inst == sTarget[s].inst
         mine == LiveOfBrowser(b)
     IN
     /\ PollerBrowser[p] = b
     /\ \/ inst = p
        \/ (inst = "any" /\ Cardinality(mine) <= 1)
     /\ sDeliveredWithCount' = [sDeliveredWithCount EXCEPT ![s] = Cardinality(mine)]
  /\ pSeen' = [pSeen EXCEPT ![p] = now]
  /\ pInFlight' = [pInFlight EXCEPT ![p] = @ + 1]
  /\ sState' = [sState EXCEPT ![s] = "delivered"]
  /\ sAssigned' = [sAssigned EXCEPT ![s] = p]
  /\ UNCHANGED <<now, stopping, pGen, sTarget, sSettleCount>>

\* bridge.lisp:/result atomic settle under bridge-lock
ResultSettle(s) ==
  /\ sState[s] = "delivered"
  /\ LET p == sAssigned[s] IN
     /\ pSeen' = [pSeen EXCEPT ![p] = now]
     /\ pInFlight' = [pInFlight EXCEPT ![p] = @ - 1]
  /\ sState' = [sState EXCEPT ![s] = "settled_ok"]
  /\ sSettleCount' = [sSettleCount EXCEPT ![s] = @ + 1]
  /\ UNCHANGED <<now, stopping, pGen, sTarget, sAssigned, sDeliveredWithCount>>

\* bridge.lisp:%settle-pending from bridge-send timeout/unwind (atomic under
\* bridge-lock): settles an unsettled queued/delivered pending as an error
\* WITHOUT refreshing pSeen, so a crashed poller is not kept falsely alive.
\* If /result or stop-bridge already settled it this action cannot fire.
TimeoutSettle(s) ==
  /\ sState[s] \in {"queued", "delivered"}
  /\ LET p == sAssigned[s] IN
     /\ IF sState[s] = "delivered"
        THEN /\ pInFlight' = [pInFlight EXCEPT ![p] = @ - 1]
        ELSE /\ UNCHANGED pInFlight
  /\ sState' = [sState EXCEPT ![s] = "settled_err"]
  /\ sSettleCount' = [sSettleCount EXCEPT ![s] = @ + 1]
  /\ UNCHANGED <<now, stopping, pSeen, pGen, sTarget, sAssigned, sDeliveredWithCount>>

\* bridge.lisp:stop-bridge atomic settle under bridge-lock
StopBridge ==
  /\ ~stopping
  /\ stopping' = TRUE
  /\ sState' = [s \in Senders |->
                  IF sState[s] \in {"queued", "delivered"} THEN "settled_err" ELSE sState[s]]
  /\ sSettleCount' = [s \in Senders |->
                        IF sState[s] \in {"queued", "delivered"}
                        THEN sSettleCount[s] + 1 ELSE sSettleCount[s]]
  /\ pInFlight' = [p \in Pollers |-> 0]
  /\ UNCHANGED <<now, pSeen, pGen, sTarget, sAssigned, sDeliveredWithCount>>

Next ==
  \/ Tick
  \/ \E p \in Pollers : PollConnect(p)
  \/ \E s \in Senders, tgt \in Targets : Enqueue(s, tgt)
  \/ \E p \in Pollers, s \in Senders : Deliver(p, s)
  \/ \E s \in Senders : ResultSettle(s)
  \/ \E s \in Senders : TimeoutSettle(s)
  \/ StopBridge

Spec == Init /\ [][Next]_vars

DeliveredMatchesTarget ==
  \A s \in Senders :
    (sState[s] \in {"delivered", "settled_ok"}) =>
      /\ sAssigned[s] \in Pollers
      /\ PollerBrowser[sAssigned[s]] = sTarget[s].browser
      /\ (sTarget[s].inst /= "any" => sAssigned[s] = sTarget[s].inst)

UntargetedNeverAmbiguous ==
  \A s \in Senders :
    (sState[s] \in {"delivered", "settled_ok"} /\ sTarget[s].inst = "any") =>
      sDeliveredWithCount[s] <= 1

NoBusyEviction ==
  \A p \in Pollers : (pInFlight[p] > 0) => PollerLive(p)

SettledExactlyOnce ==
  \A s \in Senders :
    /\ sSettleCount[s] <= 1
    /\ ((sState[s] \in {"settled_ok", "settled_err"}) => (sSettleCount[s] = 1))

InFlightMatchesDelivered ==
  \A p \in Pollers :
    (pInFlight[p] > 0 \/ \E s \in Senders : sState[s] = "delivered" /\ sAssigned[s] = p) =>
      pInFlight[p] = Cardinality({s \in Senders : sState[s] = "delivered" /\ sAssigned[s] = p})

StoppedDrainsPending ==
  stopping => \A s \in Senders : sState[s] \notin {"queued", "delivered"}

MultiProfileTargetedWitness ==
  /\ sState[1] \in {"delivered", "settled_ok"} /\ sAssigned[1] = "c1"
  /\ sState[2] \in {"delivered", "settled_ok"} /\ sAssigned[2] = "c2"

CrossBrowserWitness ==
  /\ sState[1] \in {"delivered", "settled_ok"} /\ sAssigned[1] = "c1"
  /\ sState[2] \in {"delivered", "settled_ok"} /\ sAssigned[2] = "b1"
====
