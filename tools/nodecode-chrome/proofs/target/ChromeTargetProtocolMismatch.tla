---- MODULE ChromeTargetProtocolMismatch ----
EXTENDS Naturals, FiniteSets, TLC

\* Target bridge.lisp relay-owner protocol negotiation:
\*   - a per-command relay body carries desired browser and profile;
\*   - the relaying process does one GET /status with the shared bearer and
\*     reads protocol/capabilities ("browser-routing", "profile-routing") plus
\*     authorized;
\*   - if the owner lacks the capability needed by a non-default target, the
\*     relay must fail loudly instead of sending the command where the older
\*     owner would silently use its own browser or ignore the profile;
\*   - default targets and targets already matching the owner's browser keep
\*     working against an older owner;
\*   - an unauthorized status reply fails loudly too.

Browsers == {"chrome", "brave"}
BrowserChoices == {"default", "chrome", "brave"}
ProfileChoices == {"default", "p1"}
Outcomes == {"pending", "ok", "error"}

VARIABLES
  ownerBrowser,       \* owner's configured chrome.browser
  capBrowser,         \* owner advertises "browser-routing"
  capProfile,         \* owner advertises "profile-routing"
  authorized,         \* GET /status with the bearer was accepted
  reqBrowser,         \* relay's requested target browser ("default" = omit)
  reqProfile,         \* relay's requested target profile ("default" = nil)
  outcome,            \* "pending" | "ok" | "error" (loud failure)
  deliveredBrowser,   \* "none" until sent
  deliveredProfile    \* "none" until sent

vars == <<ownerBrowser, capBrowser, capProfile, authorized, reqBrowser,
          reqProfile, outcome, deliveredBrowser, deliveredProfile>>

Init ==
  /\ \E ob \in Browsers :
     /\ \E cb \in BOOLEAN :
        /\ \E cp \in BOOLEAN :
           /\ \E auth \in BOOLEAN :
              /\ ownerBrowser = ob
              /\ capBrowser = cb
              /\ capProfile = cp
              /\ authorized = auth
  /\ reqBrowser \in BrowserChoices
  /\ reqProfile \in ProfileChoices
  /\ outcome = "pending"
  /\ deliveredBrowser = "none"
  /\ deliveredProfile = "none"

ResolvedBrowser == IF reqBrowser = "default" THEN ownerBrowser ELSE reqBrowser
ResolvedProfile == IF reqProfile = "default" THEN "none" ELSE reqProfile

\* Capability needed by the request: omitting browser inherits ownerBrowser, and
\* naming the owner's own browser is already what an old owner would do; any
\* explicit profile needs profile-routing because an old owner sends untargeted.
RequiredCapsMet ==
  /\ (reqBrowser = "default" \/ reqBrowser = ownerBrowser \/ capBrowser)
  /\ (reqProfile = "default" \/ capProfile)

\* Single negotiation/send decision.
Decide ==
  /\ outcome = "pending"
  /\ IF ~authorized \/ ~RequiredCapsMet
     THEN /\ outcome' = "error"
          /\ UNCHANGED <<deliveredBrowser, deliveredProfile>>
     ELSE /\ outcome' = "ok"
          /\ deliveredBrowser' = ResolvedBrowser
          /\ deliveredProfile' = ResolvedProfile
  /\ UNCHANGED <<ownerBrowser, capBrowser, capProfile, authorized,
                 reqBrowser, reqProfile>>

Next == Decide

Spec == Init /\ [][Next]_vars

NeverSilentlyWrong ==
  (outcome = "ok") =>
    /\ deliveredBrowser = ResolvedBrowser
    /\ deliveredProfile = ResolvedProfile

\* Missing a capability required by a non-default target never completes.
FailsLoudlyWhenUnsupported ==
  (authorized /\ ~RequiredCapsMet) => (outcome /= "ok")

\* The relay does not over-reject targets the owner can serve (including defaults).
SupportedSucceeds ==
  (authorized /\ RequiredCapsMet) => (outcome /= "error")

\* Default target still works against an old owner with no routing capabilities.
DefaultAlwaysServed ==
  (authorized /\ reqBrowser = "default" /\ reqProfile = "default") =>
    (outcome /= "error")

ErrorSendsNothing ==
  (outcome = "error") =>
    /\ deliveredBrowser = "none"
    /\ deliveredProfile = "none"

UnauthorizedFailsLoudly ==
  (~authorized) => (outcome /= "ok")
====
