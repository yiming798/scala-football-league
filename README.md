# Riverside Amateur Football League

A Scala 3 coursework application for a ten-team amateur football league. The immutable domain model and pure calculations are shared by a command-line interface and a local browser interface. League tables, form and scorers are derived on demand, never stored as CSV statistics.

## Requirements

- JDK 17 or newer (verified on macOS arm64 with Java 17.0.14 and previously on Windows with OpenJDK 25.0.1).
- sbt 2.1.2, pinned in `project/build.properties`.
- Scala 3.9.0, selected automatically by sbt.
- An internet connection for the first dependency download. Application operation thereafter does not require an online service.

There is no Node.js, Docker, database or frontend build requirement. Authentication uses the assignment's `com.outr:scalapass` 1.2.8 Argon2 implementation; JSON uses ujson and automated tests use MUnit.

## IntelliJ IDEA

1. Extract the project to a writable directory.
2. Open its `build.sbt` as an sbt project in IntelliJ IDEA with the Scala plugin installed.
3. Select JDK 17 or newer for both the project SDK and sbt JVM, and allow dependency import to finish.
4. Run the `Main` object with the project root as its working directory. Use `--cli` for the console or `--web` for the browser interface.
5. Alternatively, enter the commands below in the sbt shell, without the leading `sbt` executable.

## Run

From the project root:

```sh
sbt "run --check"
sbt "run --cli"
sbt "run --web"
```

The browser interface is available at **http://127.0.0.1:8080**. It listens only on the local machine. Stop it with Ctrl+C; successful changes are saved immediately, not delayed until shutdown.

Optional arguments:

```sh
sbt "run --web --port 8081 --data demo-data --archive demo-archive"
```

`--data` selects an existing directory containing the six league CSV files. `--archive` defaults to an `archive` directory beside the data directory. `--check` validates the complete dataset and prints only counts; it never saves changes. `--help` lists options.

For a non-destructive demonstration, first copy `data` to `demo-data`, then run with `--data demo-data --archive demo-archive`. Registration, result entry and season changes really persist: do not demonstrate writes against the original dataset unless intended.

## Test accounts

Use the **user IDs and test passwords supplied by the lecturer in `data/users.csv`**. This file is a test-credential reference only. Production login never reads it: passwords are verified against the complete Argon2 hashes in `data/staff.csv`.

- Administrator: view shared data and start/archive a season.
- Team manager: view the managed squad, individual goals and form, and register players only for that squad.
- Referee: view assigned fixtures and record eligible results with goal events.
- All roles: league table, fixtures/results by round or team, match events, and top scorers.

Three consecutive incorrect CLI password attempts terminate the run; cancelling and restarting sign-in does not reset that counter. Three failed Web credentials lock the current browser login workflow; a fresh browser session is needed to begin another. Logout is available after successful login. The CLI uses hidden password entry when a native console exists; an IDE/piped console may display typed input and explicitly warns about this limitation.

## Features and rules

- Full P/W/D/L/GF/GA/GD/Pts table: points, goal difference, goals scored, head-to-head points within the still-tied group, then alphabetical team name.
- Form is the last five **played** matches, oldest first. Fewer than five and empty seasons are supported.
- Goals and penalties count for the player's team; own goals count for the opposition and not the player's scorer tally.
- Registration enforces a maximum squad of 25, unique shirts from 1 to 99, valid names/dates/positions and a global incrementing padded player ID.
- Results require the assigned referee, a Scheduled fixture, kickoff strictly before the recording time, valid participants and minutes, and exact agreement between events and score. A 0:0 match has no goal events.
- New seasons contain 18 weekly Saturday rounds at 15:00, five matches per round, mirrored home/away halves, no three consecutive equal venues within either half, no referee double-booking per round, and exactly 15 appointments for each of the six supplied referees.
- Backend role and ownership checks apply regardless of visible buttons or client-supplied data.

## CSV storage and recovery

The original headerless column order is retained for `teams.csv`, `players.csv`, `staff.csv`, `fixtures.csv`, `results.csv` and `events.csv`. Dates use ISO 8601. Internal `Admin`/`Manager` roles map to `Administrator`/`TeamManager` on disk; the final staff field preserves hash commas. No derived statistics or plaintext passwords are written.

Rows with parsing errors are retained as structured errors while valid rows continue to parse. An interactive application refuses to open with any load error or inconsistent references, so a partial load cannot silently overwrite the original files.

A successful mutation is validated, staged and backed up before file replacement. Ordinary write failures attempt rollback and leave the in-memory league unchanged. If rollback itself fails, recovery files are retained and their path is reported. This is a local CSV application, not a database transaction: abrupt power loss across multiple file replacements is not claimed to be atomic. Keep backups and do not run multiple application processes against the same data directory.

Starting a season first copies the current `fixtures.csv`, `results.csv` and `events.csv` bytes into `archive/YYYY-YY/`. Existing archives are never overwritten. Only after archival and saving succeed is the application switched to the new season. Teams, players and staff are retained.

## Tests

```sh
sbt test
sbt "run --check"
```

The suites cover:

- Smart constructors, CSV errors, duplicate IDs, references and partial-load protection.
- Exact agreement with every statistic and rank in the assignment's example table, including head-to-head, and Glenarra's `DWWWD` form.
- Multi-team ties, empty data, own goals, immutable registration/results and permission boundaries.
- Independent checks of all schedule constraints over several team orders, dates and referee pool sizes.
- Real Argon2 verification for all 17 lecturer-supplied test accounts.
- Round-trip persistence, restart, archives, unsafe paths and ordinary save failures using disposable directories.
- Scripted CLI login, role menus, validation, cancellation and complete mutation flows.
- Real local HTTP requests for authentication limits, CSRF/origin checks, role enforcement, records, archives and restarts.

`LegacySuite` also runs the four original standalone assertion programs as ordinary tests. They remain available with `runMain csvParserTest`, `runMain entityParserTest`, `runMain validationTest` and `runMain dataLoaderTest` for comparison with the original coursework exercises. `dataLoadingTest` is a simple loading demonstration, not the application entry point.

The tests never update the supplied `data` directory. Optional frontend state tests use Node.js 20 or newer, with no package installation: `node --test src/test/web.test.cjs`. They exercise navigation, session refresh, password visibility and uncertain-save draft recovery with a small DOM test double; they do not replace interactive browser or responsive visual checks. Node.js is not required to run the application or Scala suites. See `IMPLEMENTATION_STATUS.md` for actual execution results and browser verification coverage.

## Package structure and functional design

| Package | Responsibility |
|---|---|
| `model` | Immutable typed IDs, enums, entities and calculated view records; smart constructors check fields |
| `validation` | Typed failures, reusable field validation and user-facing English messages |
| `core` | Immutable `League`; reference invariants, queries and functional business operations |
| `calculation` | Pure table, form, scorer and deterministic fixture-generation functions |
| `io` | UTF-8 CSV parsing/loading, safe fact-only persistence and season archival |
| `auth` | Real Argon2 verification without logging credentials |
| `app` | Serialized application updates; persist first, then replace the current immutable league |
| `cli` | Prompting, menus and rendering, separated from core rules |
| `web` | Loopback HTTP API, session/CSRF handling and safe JSON views without password fields |
| `src/main/resources/web` | Self-contained static HTML/CSS/JavaScript presentation |

Core commands return `Either[LeagueError, League]`; failed operations cannot partially mutate the previous object. Time is passed into business rules rather than read inside calculations. Queries use `Option`; file boundaries use `Try`/`Either`. Collection calculations use `map`, `filter`, `flatMap`, `foldLeft`, `groupBy` and sorting. Mutable state is confined to application/session/I/O and user-interaction boundaries.

## Scope and submission

This is a local coursework application, not a public hosting product: it has no HTTPS deployment, account provisioning, password reset or cross-process locking. Browser sessions are in-memory and end when the server is restarted. Desktop-first layouts also support smaller screens; the verification status records the actual browsers/viewports examined.

The report is based on the lecturer's template and must be reviewed by the student. The student's confirmed name and **UCD** student number are required before producing submission-ready `<UCD student number>.pdf` and `<UCD student number>.zip` files. Candidate deliverables are not ready to submit until these details and the appraisal are confirmed. No claim of independent authorship or personal learning history is inferred.
