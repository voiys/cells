# nodecode-chrome

Lets the model drive the user's real, signed-in Chrome. `browser-extension/` is
pi-chrome's MV3 extension, vendored as the Nodecode Chrome Connector with the
changes its NOTICE lists (MIT). The host side is Lisp: an HTTP long-poll bridge
on `127.0.0.1:17318`, the port the extension's manifest hard-codes, and the
formatters that fit a page snapshot into a tool result.

There is no `chrome` tool. The model calls functions in the `chrome:` package
through `eval`, such as `(chrome:snapshot)`, `(chrome:click "el-12" :snapshot t)`
and `(chrome:navigate url)`, or `(chrome:send "page.scroll" :delta-y 800)` for
any extension action, and reads the full list from `(help :chrome)`. Without a
target, actions run in the session's own automation tab, never the user's
active one. `(chrome:screenshot)` saves a file and returns its path.

## Setup

The cell copies the extension to `~/.nodecode/chrome-extension/`, and
**Install the extension** in `/chrome` asks which Chromium browser to load it
in the first time (Chrome is the default; `/chrome browser` changes the choice
later), opens that browser's extensions page, and names the folder to load.
The browser dialog probes what is installed, running and the system default
(macOS app bundles and LaunchServices, Linux PATH executables and
`xdg-settings`, Windows install paths, PATH and `tasklist`) and marks each row
with what it found; when none can be detected every browser stays available.
Opening uses the resolved app bundle or executable where there is one
(`cmd /c start` on Windows), and a choice that is not installed answers a line
naming it and pointing at `/chrome browser`.
Loading the cell and the extension is the consent: every session may drive the
browser.

`/chrome` holds the operator's controls: **Status**, **Doctor**, **Install the
extension**, **Profile**, and for a session **Leave Chrome's focus alone** or
**Bring Chrome forward**, which decides whether its actions leave Chrome's
focus alone.

One process on the machine serves the port. Any other process that runs the
cell, such as a headless `nodecode rpc`, a bench, a second gateway or another
profile, sends its commands through that one, and takes the port over once
that one exits. The extension copy and its secret live under the default
home's `~/.nodecode/chrome-extension/` for every home on the machine, so any
profile speaks the same secret. `(chrome:status)` and any command say who
serves the port. The extension copy and secret are written under the
connector folder's lock, one file at a time through a temp and a rename, so
concurrent homes never see a half-written file; the copy is refreshed only
when the shipped version is newer (semver upgrade-only: an older build
starting never downgrades a newer copy), and the secret file is re-read
under the lock before minting, so two cold starts mint one secret.

Any Chromium-based browser works with the same folder and bridge: Chromium,
Brave, Microsoft Edge, Vivaldi and Arc load unpacked extensions and expose the
same `chrome.*` APIs, and each has its own extensions page (`chrome://extensions`,
`brave://extensions`, `edge://extensions`, `vivaldi://extensions`,
`arc://extensions`). The browser is remembered as `chrome.browser` in the
shared config.

When the extension is not polling, **Status** and **Doctor** name the chosen
browser's install, whether it is running, and (best effort, from Chromium's
Local State and profile `Preferences`/`Secure Preferences`) whether the
extension is enabled, disabled, missing, loaded in another browser, or an
older version, with one next step and the chosen browser's extensions page.
Unreadable profile files fall back to the bridge poll state and the folder to
load.

The extension reports its browser family on every poll (`?browser=`: chrome,
brave, edge, vivaldi, arc, or chromium; a build from before the handshake
counts as Chrome) and the bridge records it per profile (`?instance=`).
Commands go only to pollers of the chosen browser (`chrome.browser`); pollers
of other browsers wait while a command for the chosen browser is queued. If
the chosen browser is not polling but another one is, commands refuse at
once, naming what is polling and suggesting `/chrome browser <id>`, and
**Status** says the same. Several Chromium browsers can therefore keep the
extension loaded at once; `/chrome browser` re-points the running bridge.

Within the chosen browser, load the extension in one profile, or in several
and pick which one each call or session drives. Profiles of that browser
share its name and secret; each reports a `?instance=` UUID (kept in the
extension's own storage), and either the full UUID or its unambiguous short
prefix (shown in status and errors) is the profile target. While two profiles
of the chosen browser poll and nothing targets one, every untargeted command
is refused with the fix, and **Status** names both. Set `chrome.profile` for
the home's default target, or `/chrome profile <id>` for this session's own
(cleared back to the home choice with `/chrome profile auto`); status names
the effective browser and profile and where each came from. From EVAL,
`(chrome:use :browser "brave" :profile "p-2")` sets or clears (with nil)
the bound session's targets, and every chrome function takes `:browser` and
`:profile` for one call. `/chrome browser <id>` changes the home choice and
clears the current session's browser and profile overrides, so the new choice
applies there while other sessions keep theirs.

```jsonc
"chrome": {"enabled": true, "browser": "chrome", "profile": "",
           "background": true, "screenshot_dir": "~/.nodecode/chrome-screenshots"}
```

`browser` is one of `chrome` (default), `chromium`, `brave`, `edge`, `vivaldi`
or `arc`; it is the browser family commands target. `profile` is a profile
instance id (no spaces; blank or absent leaves any single polling profile of
the browser as the target) and must be one string; a malformed value refuses
the section at start like any other config problem.

## Threat model

The bridge listens on loopback only and refuses browser origins other than
the extension. A request that moves a command (`GET /next`, `POST /result`,
`POST /command`) must also carry the bridge secret as
`Authorization: Bearer <secret>`. The cell writes the secret, 0600, as
`bridge-secret.txt` into `~/.nodecode/chrome-extension/`, and the extension
reads it from there. So another user on the machine, or a process that cannot
read your home, can neither take a command, nor forge its result, nor drive
Chrome. The bridge also refuses any extension Origin but the one Chrome gives
the extension loaded from that folder. A process running as you can read the
secret, as it can read the rest of your home, so the bridge still does not
defend you against your own account.

An extension loaded before the secret existed hears the newer version on its
next poll and reloads itself. **Status** in `/chrome` names one that still polls
without the secret; reload it at the chosen browser's extensions page. An
 extension built before the browser handshake polls without `?browser=` and is
treated as Chrome, so the single-browser setup keeps working.

Another process's command relayed through the owner (`POST /command`) carries
its own preferred browser id and profile target in the body, so the owner
targets those for the relayed command even when its own `chrome.browser` /
`chrome.profile` differ. The owner's `/status` still reports the owner's
setting; the relaying process's status line shows its own. Relays and doctors
key their extension state (`sessionKey`) by a digest of the home, and each
`/chrome doctor` run uses a fresh key, so two homes or two concurrent doctors
never share automation tabs; another extension polling the same port is named
in the owner's `/status` (`foreignClient`) and in both local and relayed status
and doctor output.

Tests: `just chrome-check` in nodecode.
