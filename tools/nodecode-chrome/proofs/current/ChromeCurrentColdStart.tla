---- MODULE ChromeCurrentColdStart ----
EXTENDS Naturals, TLC

\* Models CURRENT cell.lisp:install-extension (lines 379-391) + bridge-token (lines 420-431)
\* + open-bridge when two homes/profiles start concurrently on the same machine.
\* Home 1 runs new build (v2), Home 2 runs old build (v1).

Homes == {1, 2}
BuildVer == [h \in Homes |-> IF h = 1 THEN 2 ELSE 1]

VARIABLES
  diskExtVer,    \* 0 (absent) | 1 | 2
  diskSecret,    \* 0 (absent) | 1 | 2  (minted by home 1 or 2)
  pc,            \* per home: "init" | "ext_checked" | "ext_done" | "sec_read" | "sec_done" | "running"
  readSecret,    \* per home: secret value read/minted
  owner,         \* 0 (none) | 1 | 2
  ownerSecret,   \* secret held in memory by owner
  ownerVer       \* extension version advertised by owner

vars == <<diskExtVer, diskSecret, pc, readSecret, owner, ownerSecret, ownerVer>>

Init ==
  /\ diskExtVer = 0
  /\ diskSecret = 0
  /\ pc = [h \in Homes |-> "init"]
  /\ readSecret = [h \in Homes |-> 0]
  /\ owner = 0
  /\ ownerSecret = 0
  /\ ownerVer = 0

\* cell.lisp:install-extension line 384: (unless (equal diskVer vendoredVer) copy)
ExtCheck(h) ==
  /\ pc[h] = "init"
  /\ pc' = [pc EXCEPT ![h] = IF diskExtVer = BuildVer[h] THEN "ext_done" ELSE "ext_checked"]
  /\ UNCHANGED <<diskExtVer, diskSecret, readSecret, owner, ownerSecret, ownerVer>>

ExtCopy(h) ==
  /\ pc[h] = "ext_checked"
  /\ diskExtVer' = BuildVer[h]
  /\ pc' = [pc EXCEPT ![h] = "ext_done"]
  /\ UNCHANGED <<diskSecret, readSecret, owner, ownerSecret, ownerVer>>

\* cell.lisp:bridge-token line 424: read secret-file unlocked
SecRead(h) ==
  /\ pc[h] = "ext_done"
  /\ readSecret' = [readSecret EXCEPT ![h] = diskSecret]
  /\ pc' = [pc EXCEPT ![h] = "sec_read"]
  /\ UNCHANGED <<diskExtVer, diskSecret, owner, ownerSecret, ownerVer>>

\* cell.lisp:bridge-token line 428: if absent, mint own secret h and write atomically
SecMintOrKeep(h) ==
  /\ pc[h] = "sec_read"
  /\ IF readSecret[h] = 0
     THEN /\ diskSecret' = h
          /\ readSecret' = [readSecret EXCEPT ![h] = h]
     ELSE /\ UNCHANGED <<diskSecret, readSecret>>
  /\ pc' = [pc EXCEPT ![h] = "sec_done"]
  /\ UNCHANGED <<diskExtVer, owner, ownerSecret, ownerVer>>

\* bridge.lisp:open-bridge: first binder becomes owner, second becomes relay
OpenBridge(h) ==
  /\ pc[h] = "sec_done"
  /\ pc' = [pc EXCEPT ![h] = "running"]
  /\ IF owner = 0
     THEN /\ owner' = h
          /\ ownerSecret' = readSecret[h]
          /\ ownerVer' = BuildVer[h]
     ELSE UNCHANGED <<owner, ownerSecret, ownerVer>>
  /\ UNCHANGED <<diskExtVer, diskSecret, readSecret>>

Next ==
  \E h \in Homes :
    \/ ExtCheck(h)
    \/ ExtCopy(h)
    \/ SecRead(h)
    \/ SecMintOrKeep(h)
    \/ OpenBridge(h)

Spec == Init /\ [][Next]_vars

\* Promise 1: once both homes are running, owner's in-memory secret matches disk (what extension reads)
\* and matches every running relay's secret.
SecretAgreement ==
  (\A h \in Homes : pc[h] = "running") =>
    /\ ownerSecret = diskSecret
    /\ \A h \in Homes : readSecret[h] = ownerSecret

\* Promise 2: once both homes are running, disk extension version is >= owner's advertised version
\* (otherwise extension reloads in an infinite loop!).
NoReloadLoop ==
  (\A h \in Homes : pc[h] = "running") =>
    diskExtVer >= ownerVer

====
