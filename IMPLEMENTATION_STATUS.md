# Implementation status

## Scope and sources

The authoritative source is COMP3038J Individual Assignment 2026 (seven pages), supplied by the user, together with the supplied report template and completion brief. The existing Scala 3.9.0 / sbt 2.1.2 project and immutable domain model are retained. Original CSV files must remain unchanged during verification.

## Baseline verified

- Existing project compiles.
- Four standalone assertion programs: 121/123 checks pass; two account-loading checks fail.
- `sbt test` initially discovers no tests.
- Confirmed defects: CSV role mapping rejects 11 accounts; draw/loss branches update wins; recent form selects future fixtures before looking for results.
- Existing work includes typed IDs, smart constructors, CSV loading, immutable League queries and reference checks, statistics functions.
- Missing: complete commands, fixture generation, authentication, persistence, application UI and regression suites.

## Implementation sequence

1. Repair original parsing, calculations and invariants; add functional League commands and regression tests.
2. Implement and independently test all schedule constraints, Argon2 authentication and transactional CSV persistence/archiving.
3. Connect one Scala application service to a complete CLI and a local HTTP/static Web interface with backend authorization.
4. Run automated, real-data, restart, CLI and browser checks against disposable data copies.
5. Write the English README and evidence-based appraisal, prepare a clean candidate ZIP and validate a fresh extraction.

## Acceptance matrix (in progress)

| Criteria | Planned evidence | Status |
|---|---|---|
| Structure, modelling, functional objects | Existing model plus immutable command tests | Implemented; tests passed |
| Pure calculations, higher-order functions | Exact PDF table, form/scorers and tie-break tests | Implemented; tests passed |
| Errors, methods, robust input | Typed failures and boundary tests | Implemented; tests passed; all 342 methods are camelCase and at most 26 non-blank lines |
| Menu, data, login | CLI, Argon2, HTTP, safe-save and restart tests | Passed; visual browser interaction pending |
| Table, fixtures, scorers, squad | Real-data and CLI/API tests | Passed; browser interaction pending |
| Registration and results | Role, ownership, limits, events and immutability tests | Implemented; tests passed |
| New season | All 90-fixture constraints and archive tests | Implemented; tests passed |
| Appraisal and extra credit | Template-based draft; working static Web resources and HTTP API | Draft saved; identity, visual QA and final PDF pending |

## Web design approval

The user requested real visual references before Web styling. The initial frontend task was paused. After comparing FotMob, the Premier League website and Sofascore, the user approved the recommendation: FotMob-like data-first layouts with original Riverside deep-green branding, light surfaces and clear tables. Implementation may now proceed; no copied league/team branding or external runtime assets.

## Delivery limitations

The user's confirmed name and UCD student number have not been supplied. The report will remain a review draft; no identity or independent-work claims will be fabricated. Final student-number filenames and a submission-ready PDF require user confirmation.

## Original CSV SHA-256

- events.csv: ceb929cdf03d43d91e94d7dd5dd9c00a88ccdd0c1ad26966806f38190ce497e5
- fixtures.csv: 7cfc0aa577d42b04dbd26c268ba451297f4f3918959de4fa0a99bdd28a501b59
- players.csv: 1472113063939f8b285f77f5c7c46c8d6fc85a4f2a6d1730883b830208c5958a
- results.csv: 27c3345bc9615a8c0edf8763443ff470d7c5d5f5000343e62b76ad28b6c8a80e
- staff.csv: 3ddc959c7c02bec6487367549a0780f87a5a7e1a42837502806e63de456b3c78
- teams.csv: a286d652f493316977123333e30eb6184651ca8c7958e2468c29ac87e1f4a4b5
- users.csv: b146975930fb38022d811828dd366584a0143f274dab8cbc744028cb7f5fda80

## Changes and reasons

- Preserved the original models, typed IDs and calculation structure; repaired draw/loss fields, played-match filtering and CSV role mapping.
- Expanded smart constructors and aggregate validation for safe fields, references, shirt uniqueness, squad limits and exact score/event consistency.
- Added immutable registration, recording and season commands with server-side role/ownership checks and externally supplied time.
- Added deterministic circle-based fixtures, mirrored venues and rotating referee assignments.
- Added real Argon2 authentication, canonical UTF-8 writers, temporary backups, rollback and non-clobbering archives.
- Added one application service so disk success precedes in-memory state replacement; incomplete loads cannot enter an interactive writable session.
- Added complete CLI and local HTTP/static Web adapters. HTTP uses HttpOnly/SameSite cookies, CSRF/origin/Host checks, bounded JSON and explicit safe response views.
- Fixed integration-only issues: MUnit Fixture name collisions, unavailable Queue dequeueOption API, fixture date limits, CLI clock alignment, archive-name validation, retry counter reset via cancellation, and two overly presentation-specific test assertions.
- Registered the original four assertion programs in LegacySuite rather than discarding the student's exercises.

## Executed verification — 6 December 2026

- JDK 25.0.1, Scala 3.9.0, sbt 2.1.2: integrated compilation passed.
- `sbt test`: 118 individual MUnit tests passed across seven suites, zero failures. Breakdown: Core 27, FixtureGenerator 38, Persistence 18, Authentication 6, Console 13, Web 12, Legacy 4. Legacy wraps the original 123 assertions, now all passing.
- `sbt "run --check"`: 10 teams, 160 players, 17 users, 90 fixtures, 45 results, 144 events; no errors.
- All 17 lecturer credentials were actually checked against Argon2 hashes; credentials and hashes were not logged by authentication.
- The full official example table and Glenarra DWWWD form pass exact regression checks.
- Native Main and the documented `sbt "run --cli"` both successfully performed real login, table display and normal exit; native Main also displayed the squad/form.
- Real HTTP tests covered authentication/lockout, protected reads, CSRF/origin, manager/referee/admin commands, score events, archives and restart, all using temporary data copies.
- `node --check src/main/resources/web/app.js`: passed. Actual root page and session endpoint return HTTP 200. Browser DOM shows the login screen; console reports no warnings/errors in that initial check.
- Interactive browser clicks/screenshots are blocked by `NATIVE_BROWSER_VIEWPORT_UNAVAILABLE`; the user was asked to open the conversation's Browser panel. No visual or end-to-end browser success is claimed yet.
- English README and a template-based DOCX appraisal are saved. The updated three-page review PDF covers all 19 criteria, extra credit, evidence and limitations; exported with Microsoft Word and visually checked for pagination. Confirmed name/UCD number are still required for submission-ready files.
- macOS arm64 / Java 17.0.14: all 119 MUnit tests across seven suites and `run --check` passed after the follow-up fixes (WebSuite now has 13 tests). SHA-256 values for all seven original CSV files match those listed above.
- Follow-up review repaired the skip link changing routes, stale account/CSRF state after another tab signs in, route changes retaining scroll position, and uncertain-save checks discarding unsaved player/result drafts. The state API now returns the current session token alongside its user.
- `node --test src/test/web.test.cjs`: 10 dependency-free state tests pass with a DOM test double, including unsaved/saved registration and result recovery, failed checks, account changes, navigation and password visibility. This is not a visual browser test.
- Web visual refinement uses the Quiet Workspace design skill: forest sidebar, warm canvas, accessible contrast, real-result spotlight, season progress, local club monograms, clearer tables/forms and a password-visibility control. No remote assets or extra runtime dependencies were added.
- Revised Web resources load through the real Scala server; JavaScript syntax and HTML-structure checks pass. The in-app Browser currently reports a 0-by-0 native viewport, so revised interactive/responsive visual QA remains pending rather than being counted as passed.
- Clean ZIP extraction/build verification is pending; the existing candidate ZIP predates the Mac visual refinement.

## Runtime limits

Local, single-process use is intended. Multi-file CSV rollback handles ordinary failures but does not guarantee atomicity during power loss. Multiple processes should not share a writable data directory. Web sessions are in-memory; deployment/HTTPS/account provisioning are outside this coursework scope.

- Method-length follow-up: `LeagueTable.teamStatistics` and `leagueTable`, `League.fromRecords` and the four stand-alone check programs were split into small named methods (shared `CheckReport` reporter; `LegacySuite` now asserts the 40/23/25/35 check counts). A scan of every `def` under `src` found 342 methods, all camelCase, the longest 26 non-blank lines. Re-run afterwards: 119 MUnit tests, `run --check`, `runMain dataLoaderTest` (35/35) and the 10 Node.js state tests all passed; original CSV files unchanged.
