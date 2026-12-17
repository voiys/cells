# nodecode-chrome TLA+ proofs

Kept TLA+ / `ttla` models for the bridge, cell and surface behavior of
`nodecode-chrome`.  The `current/` models describe the branch state at
`nodecode-cells` `df06e59d` (`chrome-shared-connector`): the two already-fixed
races pass, while the remaining multi-nodecode/multi-browser bugs reproduce
their counterexamples.  The `target/` models describe the target design
(multi-browser/multi-profile routing, atomic settle, per-machine cold-start
locking and relay retry/protocol negotiation) and pass.

Verified with `ttla 0.12.2 (tiger-tla)`.

## Layout

- `current/` — models of the current implementation (`df06e59d`):
  - `ChromeBridgeProfiles` and `ChromeBridgeStop` are post-fix proofs for the
    two bridge races already closed at this commit; they pass.
  - `ChromeCurrentBusyEvict`, `ChromeCurrentColdStart`, `ChromeCurrentSettle`,
    `ChromeCurrentTakeover` are counterexample reproductions for the remaining
    bugs; every counterexample configuration exits 12.
- `target/` — verified target models; every spec and configuration exits 0 and
  `ttla quality` reports `PASS`.

Config variants keep their distinct invariant subsets (opaque `/tmp` suffixes
were renamed by invariant).  `ttla` uses `<Module>.cfg` by default; pass
`-config` for the other variants.

## Proof matrix

| Directory | Spec | Config | Kind / invariants | Verdict |
|---|---|---|---|---|
| `current` | `ChromeBridgeProfiles` | `ChromeBridgeProfiles.cfg` | Current post-fix proof. `SingleProfileAtDelivery`, `StagesAgree`: once two profiles of the chosen browser poll, delivery waits until one is live again. | PASS, exit 0 |
| `current` | `ChromeBridgeStop` | `ChromeBridgeStop.cfg` | Current post-fix proof. `NoEnqueueAfterStop`, `StagesAgree`: a send racing `stop-bridge` never enqueues after stop and settles as error/offline. | PASS, exit 0 |
| `current` | `ChromeCurrentBusyEvict` | `ChromeCurrentBusyEvict.cfg` | Counterexample. `NoFalseWrongBrowser`, `NoSplitProfileDelivery`: a busy poller's `seen` is not refreshed on delivery/in-flight, so it is evicted after the quiet window. | FAIL, exit 12 (`NoFalseWrongBrowser`) |
| `current` | `ChromeCurrentBusyEvict` | `ChromeCurrentBusyEvict.NoFalseWrongBrowser.cfg` | Counterexample variant. Busy `c1` expires and a Brave-only check falsely refuses Chrome. | FAIL, exit 12 |
| `current` | `ChromeCurrentBusyEvict` | `ChromeCurrentBusyEvict.NoSplitProfileDelivery.cfg` | Counterexample variant. Busy `c1` expires while `c2` starts polling; untargeted command is delivered with two profiles active. | FAIL, exit 12 |
| `current` | `ChromeCurrentColdStart` | `ChromeCurrentColdStart.cfg` | Counterexample. `SecretAgreement`, `NoReloadLoop`: unlocked extension copy/token with concurrent v2/v1 homes. | FAIL, exit 12 (`NoReloadLoop`) |
| `current` | `ChromeCurrentColdStart` | `ChromeCurrentColdStart.SecretAgreement.cfg` | Counterexample variant. Concurrent token minting gives homes different secrets. | FAIL, exit 12 |
| `current` | `ChromeCurrentColdStart` | `ChromeCurrentColdStart.NoReloadLoop.cfg` | Counterexample variant. Old home overwrites the newer extension, causing a downgrade/reload loop. | FAIL, exit 12 |
| `current` | `ChromeCurrentSettle` | `ChromeCurrentSettle.cfg` | Counterexample. `SignaledAtMostOnce`, `NoMixedSettlement`: `/result` and `stop-bridge` both settle the same pending; done can be signaled twice and result/error mix. | FAIL, exit 12 (`SignaledAtMostOnce`) |
| `current` | `ChromeCurrentTakeover` | `ChromeCurrentTakeover.cfg` | Counterexample. `TypeOK`, `LiveBridgeNeverOffline`, `BrowserSwitchSticks`: caller read the relay before takeover, then fails offline after the new bridge is live. | FAIL, exit 12 (`LiveBridgeNeverOffline`) |
| `current` | `ChromeCurrentTakeover` | `ChromeCurrentTakeover.BrowserSwitchSticks.cfg` | Counterexample variant. A browser switch writes the stale relay ref while takeover copied the old browser into the new bridge. | FAIL, exit 12 (`BrowserSwitchSticks`) |
| `target` | `ChromeTargetRouting` | `ChromeTargetRouting.cfg` | Target proof. `DeliveredMatchesTarget`, `UntargetedNeverAmbiguous`, `NoBusyEviction`, `SettledExactlyOnce`, `InFlightMatchesDelivered`, `StoppedDrainsPending`. | PASS, exit 0; quality PASS |
| `target` | `ChromeTargetRelayAndStart` | `ChromeTargetRelayAndStart.cfg` | Target proof. `SecretAgreement`, `NoExtensionDowngrade`, `SingleOwnerConsistency`, `LockMutualExclusion`, `LiveBridgeNeverOffline`, `BrowserSwitchSticks`. | PASS, exit 0; quality PASS |
| `target` | `ChromeTargetRelayRetry` | `ChromeTargetRelayRetry.cfg` | Target proof. `RetriesAtMostOnce`, `NoSpuriousOffline`, `DoneImpliesLiveOwner`, `RetryDelivers`, `RetryNeverRunsOnIncompatibleOwner`: local stopping-relay forwarding and one POST /command retry after lost takeover with capability re-check. | PASS, exit 0; quality PASS |
| `target` | `ChromeTargetProtocolMismatch` | `ChromeTargetProtocolMismatch.cfg` | Target proof. `NeverSilentlyWrong`, `FailsLoudlyWhenUnsupported`, `SupportedSucceeds`, `DefaultAlwaysServed`, `ErrorSendsNothing`, `UnauthorizedFailsLoudly`: protocol/capability check. | PASS, exit 0; quality PASS |

## What each model proves

### Current-branch passing proofs

- **`ChromeBridgeProfiles.tla`** — current `note-seen` / `%live-profiles` /
  `bridge-send` / `/next`: with two profiles of the chosen browser, an
  untargeted command is delivered only while exactly one profile is live, so
  tab ids stay unambiguous.  It does not prove busy-poller liveness (that is
  the counterexample in `ChromeCurrentBusyEvict`).
- **`ChromeBridgeStop.tla`** — current `bridge-send`'s `stopping-p` precheck and
  locked recheck against `stop-bridge`: no pending command is queued after
  stop, and a send that loses the race aborts offline.

### Current-branch counterexamples

- **`ChromeCurrentBusyEvict.tla`** — models `note-seen` (records `seen`),
  `%live-profiles` (evicts entries older than `*profile-quiet-seconds*`),
  `/next` delivery (does not refresh `poller.seen`) and `bridge-send`.  A
  busy poller with an in-flight command therefore expires: either the bridge
  falsely reports no Chrome while Brave polls, or a second Chrome profile can
  start polling and receive an untargeted command while the first is still
  busy.
- **`ChromeCurrentColdStart.tla`** — two homes (v2 and v1) race the unlocked
  `install-extension` copy and `bridge-token` read/mint.  Once both run, the
  extension on disk can be downgraded below the owner's advertised version
  (reload loop) and the homes can hold different secrets.
- **`ChromeCurrentSettle.tla`** — models `/result` (lookup under lock, then
  unlocked write and signal) against `stop-bridge` (sets error, signals, clears
  table) and `bridge-send` wake.  The same pending can signal `done` twice and
  a successful result can be overwritten by a stop error before the sender
  reads it.
- **`ChromeCurrentTakeover.tla`** — models unlocked `*bridge*` reads in
  `call-action` / `save-browser`, `watch-port` takeover (swaps `*bridge*` and
  sets relay `stopping-p`) and `set-bridge-browser`.  A caller that captured
  the old relay can fail `CHROME-OFFLINE` even though the new bridge is live,
  and a browser switch can write the old relay instead of the new bridge.

### Target proofs

- **`ChromeTargetRouting.tla`** — pollers are keyed by instance and carry a
  browser, `seen`, in-flight count and generation; pending commands carry
  `[browser, instance|"any"]`.  It proves:
  - targeted profile commands work with multiple profiles of the same browser;
  - untargeted commands never deliver while ambiguous (`<= 1` live profile of
    that browser);
  - a poller with `inFlight > 0` stays live past the quiet window
    (`NoBusyEviction`);
  - delivery refreshes `seen` and increments in-flight; `/result` refreshes
    `seen`, while `stop-bridge` and timeout/unwind settle atomically at most
    once without extending a dead poller's `seen` (`SettledExactlyOnce`,
    `InFlightMatchesDelivered`);
  - `stop-bridge` drains queued/delivered commands to a settled state
    (`StoppedDrainsPending`).
- **`ChromeTargetRelayAndStart.tla`** — two homes (v2 new, v1 old) share the
  extension folder lock: `install-extension` is semver upgrade-only,
  `bridge-token` reads and mints under the same lock, so secrets agree and the
  extension is never downgraded.  Only one port owner exists; takeover copies
  the relay browser, and a browser switch that captured a stale relay before
  takeover still updates the live bridge under `*bridge-lock*`.
- **`ChromeTargetRelayRetry.tla`** — three homes (owner 1, relays 2 and 3,
  where home 3 may be a compatible or older build).  When owner 1 exits,
  relays 2/3 race for takeover.  A caller that captured the old relay:
  - forwards to its own new `*bridge*` when its relay ref is stopping-p and
    its process won takeover;
  - otherwise sees the connection error, re-checks capabilities against the
    new owner (home 3), fails loudly if incompatible, and retries
    `POST /command` at most once when compatible;
  - surfaces offline only if no owner exists.
- **`ChromeTargetProtocolMismatch.tla`** — the relay queries `GET /status`
  with the bearer and learns capabilities (`browser-routing`,
  `profile-routing`) plus `authorized`.  A non-default browser/profile target
  whose capability is missing fails loudly with no command sent; targets the
  owner can serve (including defaults) succeed; unauthorized status also fails
  loudly.

## Rerun commands

From `tools/nodecode-chrome/proofs`:

```sh
cd tools/nodecode-chrome/proofs

# 1. Parse/typecheck every spec (expect exit 0)
for f in current/*.tla target/*.tla; do
  ttla typecheck "$f"
done

# 2. Lint (dry-run; expect 0 diagnostics, wrote=false, exit 0)
for f in current/*.tla target/*.tla; do
  ttla fix "$f"
done

# 3. Current-branch post-fix proofs (expect exit 0)
ttla current/ChromeBridgeProfiles.tla
ttla current/ChromeBridgeStop.tla

# 4. Current-branch counterexamples (expect exit 12)
ttla current/ChromeCurrentBusyEvict.tla
ttla current/ChromeCurrentBusyEvict.tla -config current/ChromeCurrentBusyEvict.NoFalseWrongBrowser.cfg
ttla current/ChromeCurrentBusyEvict.tla -config current/ChromeCurrentBusyEvict.NoSplitProfileDelivery.cfg
ttla current/ChromeCurrentColdStart.tla
ttla current/ChromeCurrentColdStart.tla -config current/ChromeCurrentColdStart.SecretAgreement.cfg
ttla current/ChromeCurrentColdStart.tla -config current/ChromeCurrentColdStart.NoReloadLoop.cfg
ttla current/ChromeCurrentSettle.tla
ttla current/ChromeCurrentTakeover.tla
ttla current/ChromeCurrentTakeover.tla -config current/ChromeCurrentTakeover.BrowserSwitchSticks.cfg

# 5. Target proofs (expect exit 0)
ttla target/ChromeTargetRouting.tla
ttla target/ChromeTargetRelayAndStart.tla
ttla target/ChromeTargetRelayRetry.tla
ttla target/ChromeTargetProtocolMismatch.tla

# 6. Target quality gates (expect Quality summary: PASS, exit 0)
ttla quality target/ChromeTargetRouting.tla
ttla quality target/ChromeTargetRelayAndStart.tla
ttla quality target/ChromeTargetRelayRetry.tla
ttla quality target/ChromeTargetProtocolMismatch.tla
```

`ttla fix` is run without `--write` / `--auto-cfg` so the hand-maintained cfg
variants are never overwritten.  All configurations use `CHECK_DEADLOCK FALSE`,
so terminal/stuttering states do not count as deadlocks.

## Bounds, assumptions and omissions

- All proofs check finite safety invariants only; there is no fairness or
  temporal liveness property.  Time is abstract ticks or omitted entirely.
- **`ChromeCurrentBusyEvict`**: 2 Chrome profiles (`c1`, `c2`), one Brave
  poller, `MaxTime = 6`, quiet window 3, scaled long-poll/command durations.
- **`ChromeCurrentColdStart`**: 2 homes (builds v2/v1), disk extension/secret
  values `0|1|2`, sequential interleavings of check/copy/read/mint/open.
- **`ChromeCurrentSettle`**: one pending and one stop/sender; signals counted,
  no duplicate `/result` delivery action.
- **`ChromeCurrentTakeover`**: 2 browsers, one caller, one browser switch,
  one owner stop and one takeover.
- **`ChromeTargetRouting`**: `MaxTime = 3`, quiet window 2; 3 pollers (`c1`,
  `c2` Chrome, `b1` Brave), 2 senders, 4 target shapes; commands are abstract
  per-pending records with no FIFO order between senders.  The `""` legacy
  poller is not represented separately, and although `pGen` is carried and
  required for delivery, the model does not add a concurrent stale `/next`
  handler action to exercise generation-supersede timing.  Per-browser
  `last-seen` timeout classification and foreign-origin 403 tracking are
  outside this spec.
- **`ChromeTargetRelayAndStart`**: 2 homes, 2 browsers; actions are serialized
  atomic steps; takeover and browser switch contend only through the modeled
  locks/roles.
- **`ChromeTargetRelayRetry`**: 3 homes (one owner, two relays, one caller in
  home 2); models definite connection errors and cached-owner mismatch, not
  ambiguous responses where the owner may have processed before a reset;
  terminal outcome freezes further world transitions.  Retry count is bounded
  to one.
- **`ChromeTargetProtocolMismatch`**: one `GET /status` read and one send
  decision; capabilities are independent booleans (stronger than protocol 2,
  which advertises both together); profile support is abstract (any explicit
  profile requires `profile-routing`).
- The specs model the stated target design and bridge/cell/surface invariants;
  they are not a mechanical refinement proof of the Lisp implementation
  (behavioral tests cover the concrete code).
