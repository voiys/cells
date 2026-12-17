---- MODULE ChromeCurrentTakeover ----
EXTENDS Naturals, TLC

\* Models CURRENT bridge.lisp + cell.lisp + surface.lisp races during relay takeover:
\* - surface.lisp:call-action reads *bridge* unlocked, then calls bridge-send -> relay-send
\* - cell.lisp:save-browser reads *bridge* unlocked, then calls set-bridge-browser
\* - bridge.lisp:watch-port -> take-over swaps *bridge* under *bridge-lock* and sets relay.stopping-p = TRUE
\*
\* Two concrete promises checked:
\* 1. LiveBridgeNeverOffline: a call-action in a process whose bridge is live never fails CHROME-OFFLINE.
\* 2. BrowserSwitchSticks: once save-browser completes, the active *bridge* carries the chosen browser.

Browsers == {"chrome", "brave"}

VARIABLES
  ownerUp,        \* TRUE while the other process holds port 17318
  curKind,        \* "relay" | "bridge" (what *bridge* currently points to)
  relayStopping,  \* relay.stopping-p
  relayBrowser,   \* relay.browser
  bridgeBrowser,  \* new bridge.browser (valid when curKind = "bridge")
  callerPc,       \* "idle" | "read_relay" | "ok" | "offline"
  switchPc,       \* "idle" | "read_relay" | "done"
  desiredBrowser  \* browser save-browser wants to set

vars == <<ownerUp, curKind, relayStopping, relayBrowser, bridgeBrowser,
          callerPc, switchPc, desiredBrowser>>

Init ==
  /\ ownerUp = TRUE
  /\ curKind = "relay"
  /\ relayStopping = FALSE
  /\ relayBrowser = "chrome"
  /\ bridgeBrowser = "chrome"
  /\ callerPc = "idle"
  /\ switchPc = "idle"
  /\ desiredBrowser = "chrome"

\* Other process exits or stops, freeing port 17318.
OwnerStops ==
  /\ ownerUp = TRUE
  /\ ownerUp' = FALSE
  /\ UNCHANGED <<curKind, relayStopping, relayBrowser, bridgeBrowser,
                 callerPc, switchPc, desiredBrowser>>

\* surface.lisp:call-action line 109: reads *bridge* (sees relay) before entering bridge-send.
CallerReadRelay ==
  /\ callerPc = "idle"
  /\ curKind = "relay"
  /\ callerPc' = "read_relay"
  /\ UNCHANGED <<ownerUp, curKind, relayStopping, relayBrowser, bridgeBrowser,
                 switchPc, desiredBrowser>>

\* bridge.lisp:relay-send line 1004: checks relay.stopping-p -> error CHROME-OFFLINE.
CallerEnterRelaySend ==
  /\ callerPc = "read_relay"
  /\ callerPc' = IF relayStopping THEN "offline" ELSE "ok"
  /\ UNCHANGED <<ownerUp, curKind, relayStopping, relayBrowser, bridgeBrowser,
                 switchPc, desiredBrowser>>

\* cell.lisp:save-browser line 876: reads *bridge* (sees relay) to switch to "brave".
SwitchReadRelay ==
  /\ switchPc = "idle"
  /\ curKind = "relay"
  /\ desiredBrowser' = "brave"
  /\ switchPc' = "read_relay"
  /\ UNCHANGED <<ownerUp, curKind, relayStopping, relayBrowser, bridgeBrowser, callerPc>>

\* bridge.lisp:set-bridge-browser line 937: mutates relay.browser on the relay ref it read.
SwitchWriteRelay ==
  /\ switchPc = "read_relay"
  /\ relayBrowser' = desiredBrowser
  /\ switchPc' = "done"
  /\ UNCHANGED <<ownerUp, curKind, relayStopping, bridgeBrowser, callerPc, desiredBrowser>>

\* bridge.lisp:watch-port -> take-over lines 955-964: binds free port, replaces *bridge*,
\* copies relay.browser into new bridge, sets relay.stopping-p = TRUE.
WatchTakeOver ==
  /\ ownerUp = FALSE
  /\ curKind = "relay"
  /\ relayStopping = FALSE
  /\ curKind' = "bridge"
  /\ bridgeBrowser' = relayBrowser
  /\ relayStopping' = TRUE
  /\ UNCHANGED <<ownerUp, relayBrowser, callerPc, switchPc, desiredBrowser>>

Next ==
  \/ OwnerStops
  \/ CallerReadRelay
  \/ CallerEnterRelaySend
  \/ SwitchReadRelay
  \/ SwitchWriteRelay
  \/ WatchTakeOver

Spec == Init /\ [][Next]_vars

TypeOK ==
  /\ ownerUp \in BOOLEAN
  /\ curKind \in {"relay", "bridge"}
  /\ relayStopping \in BOOLEAN
  /\ relayBrowser \in Browsers
  /\ bridgeBrowser \in Browsers
  /\ callerPc \in {"idle", "read_relay", "ok", "offline"}
  /\ switchPc \in {"idle", "read_relay", "done"}
  /\ desiredBrowser \in Browsers

\* Promise 1: call-action never fails CHROME-OFFLINE while our bridge/relay is alive.
LiveBridgeNeverOffline ==
  callerPc /= "offline"

\* Promise 2: after save-browser finishes, the active *bridge* targets desiredBrowser.
BrowserSwitchSticks ==
  (switchPc = "done") =>
    (IF curKind = "bridge" THEN bridgeBrowser = desiredBrowser
                           ELSE relayBrowser = desiredBrowser)

====
