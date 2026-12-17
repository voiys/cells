---- MODULE ChromeTargetRelayAndStart ----
EXTENDS Naturals, TLC

\* Proposed target design for multi-home cold start + relay takeover + browser switch:
\* - install-extension (upgrade-only semver) + bridge-token run inside nlk:with-folder-lock.
\* - take-over and set-bridge-browser serialize under *bridge-lock*.
\* - bridge-send resolves *bridge* and retries on a superseded relay (never spurious CHROME-OFFLINE).

Homes == {1, 2}
BuildVer == [h \in Homes |-> IF h = 1 THEN 2 ELSE 1]
Browsers == {"chrome", "brave"}

VARIABLES
  folderLock,     \* 0 (free) | 1 | 2
  diskExtVer,     \* 0 | 1 | 2
  diskSecret,     \* 0 | 1 | 2
  pc,             \* h -> "init" | "got_lock" | "ext_done" | "sec_done" | "running" | "stopped"
  secret,         \* h -> 0 | 1 | 2
  role,           \* h -> "none" | "owner" | "relay"
  owner,          \* 0 | 1 | 2
  ownerVer,       \* 0 | 1 | 2
  h2RelayBrowser, \* browser on h2's relay record
  h2OwnerBrowser, \* browser on h2's bridge record once it takes over
  callerPc,       \* "idle" | "read_relay" | "done_ok" | "done_offline"
  switchPc,       \* "idle" | "captured_relay" | "done"
  desiredBrowser

vars == <<folderLock, diskExtVer, diskSecret, pc, secret, role, owner, ownerVer,
          h2RelayBrowser, h2OwnerBrowser, callerPc, switchPc, desiredBrowser>>

Init ==
  /\ folderLock = 0
  /\ diskExtVer = 0
  /\ diskSecret = 0
  /\ pc = [h \in Homes |-> "init"]
  /\ secret = [h \in Homes |-> 0]
  /\ role = [h \in Homes |-> "none"]
  /\ owner = 0
  /\ ownerVer = 0
  /\ h2RelayBrowser = "chrome"
  /\ h2OwnerBrowser = "chrome"
  /\ callerPc = "idle"
  /\ switchPc = "idle"
  /\ desiredBrowser = "chrome"

AcquireFolderLock(h) ==
  /\ pc[h] = "init"
  /\ folderLock = 0
  /\ folderLock' = h
  /\ pc' = [pc EXCEPT ![h] = "got_lock"]
  /\ UNCHANGED <<diskExtVer, diskSecret, secret, role, owner, ownerVer,
                 h2RelayBrowser, h2OwnerBrowser, callerPc, switchPc, desiredBrowser>>

\* cell.lisp:install-extension under lock: upgrade-only (diskExtVer < BuildVer[h])
InstallExtUnderLock(h) ==
  /\ pc[h] = "got_lock"
  /\ folderLock = h
  /\ diskExtVer' = IF diskExtVer < BuildVer[h] THEN BuildVer[h] ELSE diskExtVer
  /\ pc' = [pc EXCEPT ![h] = "ext_done"]
  /\ UNCHANGED <<folderLock, diskSecret, secret, role, owner, ownerVer,
                 h2RelayBrowser, h2OwnerBrowser, callerPc, switchPc, desiredBrowser>>

\* cell.lisp:bridge-token under lock: mint iff absent, else reuse
SecretUnderLock(h) ==
  /\ pc[h] = "ext_done"
  /\ folderLock = h
  /\ LET s == IF diskSecret = 0 THEN h ELSE diskSecret IN
     /\ diskSecret' = s
     /\ secret' = [secret EXCEPT ![h] = s]
  /\ folderLock' = 0
  /\ pc' = [pc EXCEPT ![h] = "sec_done"]
  /\ UNCHANGED <<diskExtVer, role, owner, ownerVer,
                 h2RelayBrowser, h2OwnerBrowser, callerPc, switchPc, desiredBrowser>>

\* bridge.lisp:open-bridge
OpenBridge(h) ==
  /\ pc[h] = "sec_done"
  /\ pc' = [pc EXCEPT ![h] = "running"]
  /\ IF owner = 0
     THEN /\ owner' = h
          /\ ownerVer' = BuildVer[h]
          /\ role' = [role EXCEPT ![h] = "owner"]
     ELSE /\ role' = [role EXCEPT ![h] = "relay"]
          /\ UNCHANGED <<owner, ownerVer>>
  /\ UNCHANGED <<folderLock, diskExtVer, diskSecret, secret,
                 h2RelayBrowser, h2OwnerBrowser, callerPc, switchPc, desiredBrowser>>

OwnerStops ==
  /\ owner = 1
  /\ pc[1] = "running"
  /\ pc[2] = "running"
  /\ owner' = 0
  /\ ownerVer' = 0
  /\ pc' = [pc EXCEPT ![1] = "stopped"]
  /\ role' = [role EXCEPT ![1] = "none"]
  /\ UNCHANGED <<folderLock, diskExtVer, diskSecret, secret,
                 h2RelayBrowser, h2OwnerBrowser, callerPc, switchPc, desiredBrowser>>

\* Home 2 caller reads *bridge* while it is a relay
CallerReadRelay ==
  /\ pc[2] = "running"
  /\ role[2] = "relay"
  /\ callerPc = "idle"
  /\ callerPc' = "read_relay"
  /\ UNCHANGED <<folderLock, diskExtVer, diskSecret, pc, secret, role, owner, ownerVer,
                 h2RelayBrowser, h2OwnerBrowser, switchPc, desiredBrowser>>

\* Home 2 watch-port takes over under *bridge-lock*: copies h2RelayBrowser into new bridge
Home2TakeOver ==
  /\ pc[2] = "running"
  /\ role[2] = "relay"
  /\ owner = 0
  /\ owner' = 2
  /\ ownerVer' = BuildVer[2]
  /\ role' = [role EXCEPT ![2] = "owner"]
  /\ h2OwnerBrowser' = h2RelayBrowser
  /\ UNCHANGED <<folderLock, diskExtVer, diskSecret, pc, secret,
                 h2RelayBrowser, callerPc, switchPc, desiredBrowser>>

\* Proposed bridge-send: if relay was superseded by takeover, re-reads *bridge* under *bridge-lock*
CallerSend ==
  /\ callerPc = "read_relay"
  /\ callerPc' = IF role[2] \in {"relay", "owner"} THEN "done_ok" ELSE "done_offline"
  /\ UNCHANGED <<folderLock, diskExtVer, diskSecret, pc, secret, role, owner, ownerVer,
                 h2RelayBrowser, h2OwnerBrowser, switchPc, desiredBrowser>>

\* A caller may capture a relay ref unlocked before calling set-bridge-browser.
Home2SwitchCaptureRelay ==
  /\ pc[2] = "running"
  /\ role[2] = "relay"
  /\ switchPc = "idle"
  /\ switchPc' = "captured_relay"
  /\ UNCHANGED <<folderLock, diskExtVer, diskSecret, pc, secret, role, owner, ownerVer,
                 h2RelayBrowser, h2OwnerBrowser, callerPc, desiredBrowser>>

\* set-bridge-browser / save-browser under *bridge-lock*: if a captured relay
\* already stood down for the live bridge on the same port, updates the live
\* bridge too so a browser switch racing takeover never drops.
Home2SwitchBrowser ==
  /\ pc[2] = "running"
  /\ switchPc \in {"idle", "captured_relay"}
  /\ desiredBrowser' = "brave"
  /\ IF role[2] = "owner"
     THEN /\ h2OwnerBrowser' = "brave"
          /\ h2RelayBrowser' = IF switchPc = "captured_relay" THEN "brave" ELSE h2RelayBrowser
     ELSE /\ h2RelayBrowser' = "brave"
          /\ UNCHANGED h2OwnerBrowser
  /\ switchPc' = "done"
  /\ UNCHANGED <<folderLock, diskExtVer, diskSecret, pc, secret, role, owner, ownerVer, callerPc>>

Next ==
  \/ \E h \in Homes : AcquireFolderLock(h)
  \/ \E h \in Homes : InstallExtUnderLock(h)
  \/ \E h \in Homes : SecretUnderLock(h)
  \/ \E h \in Homes : OpenBridge(h)
  \/ OwnerStops
  \/ CallerReadRelay
  \/ Home2TakeOver
  \/ CallerSend
  \/ Home2SwitchCaptureRelay
  \/ Home2SwitchBrowser

Spec == Init /\ [][Next]_vars

SecretAgreement ==
  \A h \in Homes :
    (pc[h] \in {"sec_done", "running"}) => (secret[h] = diskSecret /\ diskSecret /= 0)

NoExtensionDowngrade ==
  (owner /= 0) => (diskExtVer >= ownerVer /\ diskExtVer >= BuildVer[owner])

SingleOwnerConsistency ==
  /\ (owner /= 0) => (role[owner] = "owner" /\ pc[owner] = "running")
  /\ \A h \in Homes : (role[h] = "owner") => (owner = h)

LockMutualExclusion ==
  \A h \in Homes : (pc[h] \in {"got_lock", "ext_done"}) => (folderLock = h)

LiveBridgeNeverOffline ==
  (callerPc \in {"done_ok", "done_offline"}) => (callerPc = "done_ok")

BrowserSwitchSticks ==
  (switchPc = "done") =>
    (IF role[2] = "owner" THEN h2OwnerBrowser = desiredBrowser
                          ELSE h2RelayBrowser = desiredBrowser)

TakeoverAndSwitchWitness ==
  /\ role[2] = "owner"
  /\ callerPc = "done_ok"
  /\ switchPc = "done"
  /\ h2OwnerBrowser = "brave"
====
