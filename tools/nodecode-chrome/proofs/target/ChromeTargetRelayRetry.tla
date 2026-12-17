---- MODULE ChromeTargetRelayRetry ----
EXTENDS Naturals, TLC

\* Target bridge.lisp relay-send + watch-port/take-over behavior with three
\* processes on one machine:
\*   - home 1 owns the port, homes 2 and 3 are relays.
\*   - home 1 exits; homes 2/3 race to take over the port (one wins).
\*   - home 2's caller captured a relay reference before the race.
\* Target rules:
\*   - if that relay ref is stopping-p and our *bridge* is now a live bridge
\*     (home 2 won), relay-send transparently forwards to the local bridge;
\*   - otherwise the POST /command to the old owner fails with connection
\*     refused/reset, so relay-send retries POST /command ONCE against the new
\*     owner (home 3) instead of surfacing a spurious CHROME-OFFLINE;
\*   - with no owner and no local bridge it fails loudly (offline) after that
\*     single retry, never retries forever.

Homes == {1, 2, 3}
Relays == {2, 3}
TerminalPc == {"done_ok", "done_offline", "done_incompatible"}

VARIABLES
  owner,             \* 0 (port free) | 1 | 2 | 3
  role,              \* h -> "owner" | "relay" | "down"
  relayStopping,     \* h -> BOOLEAN (watch-port superseded h's old relay ref)
  owner3Compatible,  \* BOOLEAN: whether home 3 advertises the needed routing capability
  callerPc,          \* "idle" | "read" | "retry" | "done_ok" | "done_offline" | "done_incompatible"
  callerRefKind,     \* "none" | "relay" | "bridge" (what home 2's caller read)
  callerReadOwner,   \* owner seen when the caller captured its ref
  retryCount,        \* number of POST /command retries (target: at most 1)
  servedBy           \* "none" | "current_owner" | "local_bridge" | "retry_owner"

vars == <<owner, role, relayStopping, owner3Compatible, callerPc, callerRefKind,
          callerReadOwner, retryCount, servedBy>>

Init ==
  /\ owner = 1
  /\ role = [h \in Homes |-> IF h = 1 THEN "owner" ELSE "relay"]
  /\ relayStopping = [h \in Homes |-> FALSE]
  /\ owner3Compatible \in BOOLEAN
  /\ callerPc = "idle"
  /\ callerRefKind = "none"
  /\ callerReadOwner = 0
  /\ retryCount = 0
  /\ servedBy = "none"

\* Old owner exits, freeing the port. Once the command has a terminal outcome we
\* freeze the world so invariants describe the state at that outcome.
OwnerStops ==
  /\ owner = 1
  /\ callerPc \notin TerminalPc
  /\ owner' = 0
  /\ role' = [role EXCEPT ![1] = "down"]
  /\ UNCHANGED <<relayStopping, owner3Compatible, callerPc, callerRefKind,
                 callerReadOwner, retryCount, servedBy>>

\* One of the remaining relays binds the freed port. Its old relay ref becomes
\* stopping-p; the loser stays a relay (possibly routing to the winner).
TakeOver(h) ==
  /\ h \in Relays
  /\ owner = 0
  /\ role[h] = "relay"
  /\ callerPc \notin TerminalPc
  /\ owner' = h
  /\ role' = [role EXCEPT ![h] = "owner"]
  /\ relayStopping' = [relayStopping EXCEPT ![h] = TRUE]
  /\ UNCHANGED <<owner3Compatible, callerPc, callerRefKind, callerReadOwner,
                 retryCount, servedBy>>

\* surface.lisp:call-action reads *bridge* without the lock. Home 2 captures
\* either the relay ref (with its current owner) or, if it already owns the
\* port, its own bridge.
CallerRead ==
  /\ callerPc = "idle"
  /\ callerPc' = "read"
  /\ callerRefKind' = IF role[2] = "owner" THEN "bridge" ELSE "relay"
  /\ callerReadOwner' = owner
  /\ UNCHANGED <<owner, role, relayStopping, owner3Compatible, retryCount, servedBy>>

\* relay-send first attempt:
\*   - home 2 owns the port now: *bridge* is a live bridge, so a captured old
\*     relay ref that is stopping-p forwards locally (also covers a fresh ref);
\*   - the cached owner is still the live owner: normal delivery (owner 1 is
\*     assumed compatible; if owner 3 already held the port, check its caps);
\*   - cached owner changed or is gone: connection error -> one retry.
CallerSend ==
  /\ callerPc = "read"
  /\ LET localBridge == role[2] = "owner"
         connected == owner /= 0 /\ callerReadOwner = owner
         compat == owner /= 3 \/ owner3Compatible
     IN
     /\ callerPc' = IF localBridge THEN "done_ok"
                    ELSE IF connected /\ compat THEN "done_ok"
                    ELSE IF connected /\ ~compat THEN "done_incompatible"
                    ELSE "retry"
     /\ servedBy' = IF localBridge THEN "local_bridge"
                    ELSE IF connected /\ compat THEN "current_owner"
                    ELSE "none"
     /\ UNCHANGED <<owner, role, relayStopping, owner3Compatible, callerRefKind,
                    callerReadOwner, retryCount>>

\* relay-send retry: re-checks the new owner's capabilities before sending the
\* single POST /command retry. An incompatible new owner fails loudly without
\* delivery; no owner surfaces offline.
CallerRetry ==
  /\ callerPc = "retry"
  /\ retryCount = 0
  /\ retryCount' = 1
  /\ IF owner = 0
     THEN /\ callerPc' = "done_offline"
          /\ servedBy' = "none"
     ELSE IF owner = 3 /\ ~owner3Compatible
     THEN /\ callerPc' = "done_incompatible"
          /\ servedBy' = "none"
     ELSE /\ callerPc' = "done_ok"
          /\ servedBy' = "retry_owner"
  /\ UNCHANGED <<owner, role, relayStopping, owner3Compatible, callerRefKind, callerReadOwner>>

Next ==
  \/ OwnerStops
  \/ \E h \in Relays : TakeOver(h)
  \/ CallerRead
  \/ CallerSend
  \/ CallerRetry

Spec == Init /\ [][Next]_vars

TypeOK ==
  /\ owner \in {0, 1, 2, 3}
  /\ \A h \in Homes : role[h] \in {"owner", "relay", "down"}
  /\ \A h \in Homes : relayStopping[h] \in BOOLEAN
  /\ owner3Compatible \in BOOLEAN
  /\ callerPc \in {"idle", "read", "retry", "done_ok", "done_offline", "done_incompatible"}
  /\ callerRefKind \in {"none", "relay", "bridge"}
  /\ callerReadOwner \in {0, 1, 2, 3}
  /\ retryCount \in {0, 1}
  /\ servedBy \in {"none", "current_owner", "local_bridge", "retry_owner"}

RetriesAtMostOnce ==
  (callerPc /= "idle") => (retryCount <= 1)

\* No spurious CHROME-OFFLINE: the command reports offline only when no live
\* owner/bridge exists at its terminal state.
NoSpuriousOffline == (callerPc = "done_offline") => (owner = 0)

\* Every terminal success was served by a live owner/bridge.
DoneImpliesLiveOwner == (callerPc = "done_ok") => (owner /= 0)

\* The explicit retry witness: a retried command reached a live compatible owner.
RetryDelivers ==
  (callerPc = "done_ok" /\ servedBy = "retry_owner") =>
    (retryCount = 1 /\ owner /= 0 /\ (owner /= 3 \/ owner3Compatible))

\* An incompatible new owner never receives a silently misrouted command.
RetryNeverRunsOnIncompatibleOwner ==
  (callerPc = "done_ok") => (owner /= 3 \/ owner3Compatible)
====
