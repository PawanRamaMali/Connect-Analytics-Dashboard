# Connect Analytics Dashboard

A read-only status board for a Posit Connect estate. It reads the whole content catalog with an administrator API key taken from an environment variable, and reports, for every application, **whether it has been migrated, is still to be migrated, or has not been decided yet** — alongside who owns it, what kind of content it is, and how much anybody has actually used it.

It is the interactive counterpart to the one-shot inventory and contact scripts this project grew out of: the same read-only API discipline, continuously visible instead of exported once into a spreadsheet.

## What it shows

| Tab | What it answers |
|---|---|
| **Phases** | The landing page: the phase table split across the migration and retirement pipeline, then one sub-tab per phase listing its applications with address, owner and status, plus the report downloads |
| **Overview** | Scope size, decisions taken, where the undecided backlog sits; and — once there are two snapshots — how progress is moving over time |
| **Usage** | Activity over time for the applications in scope, how much recorded traffic rides on each status, which applications are busiest, and which are quiet *and* undecided |
| **Applications** | Every application with its status, the source that decided it, a 12-week sparkline, and a full detail panel per row |
| **Decisions** | Record or change a decision; see the whole decision register |
| **Owners** | Per-owner rollup, ordered by the size of the undecided backlog |
| **Diagnostics** | Connection details, snapshot state, every environment variable in force, and a per-call API fetch log |

## Getting started

```sh
# 1. Point the dashboard at your server and give it an administrator key.
cp .Renviron.example .Renviron
#    ...then edit .Renviron

# 2. Install the packages it needs.
Rscript -e 'install.packages(c("shiny","bslib","htmltools","dplyr","reactable","httr","jsonlite","lubridate","openxlsx","pins"))'

# 3. Run it.
Rscript -e 'shiny::runApp(".", launch.browser = TRUE)'
```

`.Renviron` is already in `.gitignore`, so the API key never reaches the repository. The dashboard never writes the key to disk, never logs it, and redacts it from any error message it shows.

`pins` is optional — without it the dashboard reads the platform live on every load and keeps decisions in a CSV.

### Environment variables

| Variable | Required | Default | What it does |
|---|---|---|---|
| `CONNECT_SERVER` | yes | — | Base URL of the Connect server: scheme and host only |
| `CONNECT_API_KEY` | yes | — | **Administrator** API key. Used for GET requests only |
| `CONNECT_APP_TITLE` | no | `Connect Analytics Dashboard` | The name in the navbar and the browser tab. `APP_TITLE` is accepted too |
| `CONNECT_BASELINE_PATH` | no | `data/scope_baseline.csv` | The agreed scope; falls back to `data/scope_app_ids.json`. Set to `none` to report only what the catalog returns |
| `CONNECT_BASELINE_PIN` | no | — | Keep the scope baseline in a pin instead of a CSV |
| `CONNECT_SNAPSHOT_PIN` | no | — | Pin name for the estate snapshot. Turns on fast loading and the progress-over-time chart |
| `CONNECT_PIN_BOARD_PATH` | no | — | Use a local folder board instead of pinning to the Connect server |
| `CONNECT_SNAPSHOT_MAX_AGE_MINUTES` | no | `60` | How stale a snapshot may be before reading live. `0` always reads live |
| `CONNECT_SNAPSHOT_WRITE` | no | `true` | Set `false` to read snapshots without writing them |
| `CONNECT_SNAPSHOT_HISTORY` | no | `120` | How many history points to keep |
| `CONNECT_REGISTER_PIN` | no | — | Keep the decision register in a pin instead of a CSV |
| `CONNECT_REGISTER_PATH` | no | `data/migration_register.csv` | Where decisions are stored when no pin is set |
| `CONNECT_TARGET_SERVER` | no | — | The platform being migrated to: checked for already-migrated content, and deployed to by `tools/deploy_app.R` |
| `CONNECT_TARGET_API_KEY` | no | — | API key for that platform. Publishing rights are needed to deploy to it; reading is enough for the dashboard |
| `CONNECT_MIGRATION_TAG_CATEGORY` | no | `Migration` | Tag category whose values carry migration status |
| `CONNECT_USAGE_LOOKBACK_DAYS` | no | `90` | Usage window, in days (1–730) |
| `CONNECT_TIMEOUT_SECONDS` | no | `60` | Per-request timeout |
| `CONNECT_PAGE_SIZE` | no | `500` | Page size requested for paged endpoints; servers may cap it lower |
| `CONNECT_MAX_USAGE_PAGES` | no | `4000` | Safety cap on usage pages per stream |
| `CONNECT_CATALOG_MAX_PAGES` | no | `500` | Safety cap on content-list pages |
| `CONNECT_FETCH_DEADLINE_SECONDS` | no | `900` | Wall-clock budget for a full read |
| `CONNECT_FETCH_USAGE` | no | `true` | Set `false` to skip usage entirely |
| `CONNECT_ALLOW_REGISTER_EDIT` | no | `true` | Set `false` to make the dashboard strictly read-only |
| `CONNECT_REQUIRE_ADMIN` | no | `true` | Set `false` to allow a non-administrator key and a partial view |

The Diagnostics tab lists all of these with the values actually in force. The API key appears there only as a length and a four-character suffix, so two people can confirm they are using the same credential without it being on screen.

## The scope baseline

The catalog is not the scope. Content gets deleted while a review is running, and an application that disappears from the API has not been dealt with — it has stopped being counted, which is worse. So the dashboard tracks the union of the agreed scope and the live catalog:

| Where it appears | How it is reported |
|---|---|
| Baseline and catalog | A live application, enriched with its phase and outreach history |
| Baseline only | The GUID was not found. Reported as **Deleted**, still counted |
| Catalog only | Content created since the baseline was drawn up, shown as "Not in the baseline" |

The scope can live in three places. Which one you use is a question of what a deployed app is allowed to see:

| Where | Holds | Committed? |
|---|---|---|
| **A pin** (`CONNECT_BASELINE_PIN`) | the whole tracker: names, owners, addresses, outreach | No — it lives on the Connect server |
| `data/scope_baseline.csv` | the same, as a local file | No — gitignored and excluded from the bundle |
| `data/scope_app_ids.json` | GUIDs and phases only | **Yes** — opaque identifiers, nothing that names a person or an application |

A pin wins when one is configured, then the CSV, then the JSON.

**For a deployed app, use the pin.** It is the only option that gives a deleted application a real name, owner and address on screen while keeping all of that out of the repository: the data lives on the Connect server, read with the credential the dashboard already holds. The committed JSON is the fallback for when no pin is configured — it keeps the count honest, but a deleted application shows as a bare GUID because that is genuinely all it knows.

Without any of the three, a deployment has no scope at all and silently reports the catalog instead, which is the count that hides deleted applications.

Convert a tracker workbook into both files. Everything is set in the CONFIGURATION block at the top of `tools/import_tracker.R`; there are no command-line options. Edit it, then source the file in RStudio or run `Rscript tools/import_tracker.R`.

```r
TRACKER_FILE          <- "~/Downloads/Migration_Tracker.xlsx"
OUTPUT_CSV            <- file.path("data", "scope_baseline.csv")
OUTPUT_JSON           <- file.path("data", "scope_app_ids.json")
INCLUDE_NAMES_IN_JSON <- FALSE   # TRUE puts application names in the committed file
WRITE_TO_PIN          <- FALSE   # TRUE publishes the whole baseline to the pin
```

To publish to the pin the deployed app reads, set `WRITE_TO_PIN <- TRUE` and name the pin in the environment first:

```sh
export CONNECT_SERVER=https://connect.example.com
export CONNECT_API_KEY=...
export CONNECT_BASELINE_PIN=yourname/migration-scope
```

Then set `CONNECT_BASELINE_PIN` on the deployed content too, and re-run the importer whenever the tracker changes.

Not sure whether it is set up? Run `tools/check_pin.R`. It prints who the server thinks you are, what the pin should be called, whether it exists yet, and what each of the dashboard's pins actually holds — which is the quickest way to see why one of them looks like a single row when the estate has hundreds.

### Which pins create themselves

| Pin | Created by |
|---|---|
| `CONNECT_SNAPSHOT_PIN` and its `-history` and `-applications` companions | **The app**, on its first live read — or **you**, with `tools/build_pins.R` |
| `CONNECT_REGISTER_PIN` | **The app**, the first time somebody saves a decision |
| `CONNECT_BASELINE_PIN` | **You**, by running the importer with `WRITE_TO_PIN <- TRUE` |

The first two are the dashboard's own working state, so it writes them itself. The scope is not: it comes from the tracker workbook, which only exists on your machine, so the dashboard only ever reads that pin and never writes it. Deploying alone will not create it, and the Diagnostics tab says so if the pin is named but empty.

`INCLUDE_NAMES_IN_JSON <- TRUE` is the weaker alternative: it makes deleted applications readable without a pin, but it puts internal application names in the repository. Check what it writes first — names are not reliably neutral, and the importer warns about any containing an at-sign.

It reads every sheet that has a GUID column and an application name, takes the phase from the sheet name, and matches headings loosely so `Source GUID`, `source_guid` and `GUID` all work. See `data/scope_baseline.example.csv` for the shape.

The baseline carries real application names, owners and e-mail addresses, so `data/scope_baseline.csv` is in `.gitignore` and excluded from the deployment bundle. Delete those lines if your team decides otherwise.

Alongside the GUID and phase, the baseline can carry the decision already recorded against each application, which is what lets the dashboard open on the figures the tracker had rather than starting from zero. Its outreach columns — whether the owner replied, when they were contacted — are kept in the data and exported in the workbook, but nothing on screen counts them: every owner is written to, so a "contacted" figure would only restate the total.

## Moving an application across

`tools/deploy_app.R` takes one application from the source platform and deploys it to the target platform. Given a GUID, it downloads the bundle the platform is currently serving — the exact archive that was deployed, not a rebuild from source — creates content for it on the target platform, uploads that bundle and asks the target platform to deploy it. The build log is printed as it arrives, so a missing package shows up here rather than only in the target platform's own log.

Everything is set in the CONFIGURATION block at the top of the file; there are no command-line options. Edit it, then source the file in RStudio or run `Rscript tools/deploy_app.R`.

```r
APP_GUID       <- ""      # the application to move, as its GUID on the source platform
TARGET_NAME    <- ""      # empty keeps the source name
TARGET_TITLE   <- ""      # empty keeps the source title
REUSE_EXISTING <- FALSE   # TRUE deploys into content of that name already on the target
COPY_ACCESS    <- FALSE   # FALSE creates it private, whatever the source allowed
BUNDLE_FILE    <- ""      # empty uses a temporary file and deletes it afterwards
DOWNLOAD_ONLY  <- FALSE   # TRUE fetches the bundle and stops there
APPLY          <- FALSE   # until this is TRUE, nothing is created or deployed
WAIT_MINUTES   <- 30      # how long to watch the build for
```

`CONNECT_SERVER` and `CONNECT_API_KEY` are the platform to read from; `CONNECT_TARGET_SERVER` and `CONNECT_TARGET_API_KEY` are the one to deploy to — the same pair the dashboard uses to notice content that has already moved. Both are only ever read from the environment.

One application per run, on purpose: a migration is approved application by application, and a loop over a list is how the wrong thing gets moved quietly. Nothing on the source platform is changed — it is read, and only read — and with `APPLY <- FALSE` nothing is created on the target either: the script reads both platforms and prints exactly what it would do.

If something of that name is already on the target platform it stops and says so, rather than deploying into content you did not mean to touch. `REUSE_EXISTING <- TRUE` is how you say you did mean to: the uploaded bundle becomes that content's current one, and its earlier bundles are kept.

### What does not come across

The bundle is the application, not its surroundings. These stay behind:

| | Why |
|---|---|
| Environment variables | The API never returns their values. The script lists the names at the end, and the values are set by hand on the other side. |
| Who may open it | New content is created private unless `COPY_ACCESS <- TRUE`, so an application anyone could open stays shut until somebody opens it deliberately. |
| Schedules, tags and the vanity URL | None of it is in the bundle. |
| Past deployments | The target platform's history starts with this one. |

A failed build is usually a package, or an R or Python version, the target platform cannot provide. The content and the uploaded bundle stay where they are, so it can be deployed again once that is dealt with — the script prints the address to go and look at.

Then record the decision in the dashboard's register, so the review shows a migration rather than two copies of the same application.

## Locking the drafts

`tools/lock_drafts.R` locks every application in one phase of the scope, so visits stop and anybody who opens it sees a message instead. It is the gentlest step in a migration and the right one for the drafts phase: content nobody opens that still holds a schedule, a process slot and somebody's attention. Nothing is deleted, and the same file reverses it with `UNLOCK <- TRUE`.

```r
PHASE               <- "Drafts"   # which phase of the scope list to act on
GUIDS               <- ""         # or paste GUIDs to act on exactly those
SCOPE_FILE          <- file.path("data", "scope_app_ids.json")
LOCK_MESSAGE        <- "..."      # what a visitor sees; Markdown is supported
APPLY               <- FALSE      # FALSE prints the plan and changes nothing
UNLOCK              <- FALSE      # TRUE clears the lock and the message again
ONLY_NEVER_DEPLOYED <- FALSE      # TRUE ignores anything with a deployed bundle
CONFIRM_COUNT       <- NA         # set to the number about to change
```

What Connect does with a locked item, from [its documentation](https://docs.posit.co/connect/user/content-settings/): running processes are terminated, scheduled runs are paused, new deployments and new visits are blocked, and the item drops out of search unless the search uses `is:locked` or names the GUID. A lock **pauses** a schedule rather than clearing it, so content that is to stay locked for good should have its schedule removed as well — otherwise unlocking it later starts those runs again.

The guards:

- A dry run is the default. It reads the current state of every GUID, prints the plan and the message, writes both to a CSV, and changes nothing.
- The platform version is checked first. Locking arrived in Connect **2024.08.0**; on anything older the script stops rather than sending a request the server would accept and ignore.
- Applications already locked are skipped, so a lock somebody else set, with their own message, is never overwritten.
- `CONFIRM_COUNT` has to equal the number about to change. Left as `NA` it asks, when run interactively.
- Every change is read back from the server, so a 2xx that changed nothing is not recorded as a success.
- `ONLY_NEVER_DEPLOYED` narrows it to content the server itself says was never deployed. A phase is somebody's judgement; an absent bundle is the server's own record.

### What to say in the message

The message is the only thing the owner sees, and a locked page with no route back is how a migration earns its reputation. The default says four things, in this order: that it is **locked**, **why**, that **nothing has been deleted and it is reversible**, and **who to contact**. Markdown is supported, so a heading and a bold sentence survive.

> ### This application has been locked for the platform migration
>
> It was identified as a draft — no recorded use over the review window — so it has been locked rather than migrated or deleted. **Nothing has been deleted, and this can be undone the same day.**
>
> If you still need it, reply to the migration e-mail you were sent, or contact the platform team, and it will be unlocked or moved to the new server.

Avoid a deadline you cannot keep, avoid "contact your administrator" with no name attached, and avoid implying the content is gone: it is not, and saying so is what stops the escalation.

## Backing up and retiring applications

`tools/retire_apps.R` is the one script here that can remove content. It backs up first and deletes second, and the two are separate runs so there is time to look at what was captured.

Everything is set in the CONFIGURATION block at the top of the file; there are no command-line options. Edit it, then source the file in RStudio or run `Rscript tools/retire_apps.R`.

```r
GUIDS <- "
3c9ab5c8-9438-4104-b144-db75617f2c4f
https://connect.example.com/connect/#/apps/c5cf1972-7bb3-479b-8791-76aba7633837
"
BACKUP_DIR          <- file.path("backups", format(Sys.time(), "%Y%m%d_%H%M%S"))
DELETE_AFTER_BACKUP <- FALSE   # TRUE only once you have reviewed the backup
CONFIRM_DELETE      <- NA      # set to the number of applications to delete
ALLOW_NO_BUNDLE     <- FALSE   # TRUE to delete content that was never deployed
```

Paste whatever you have into `GUIDS`: bare GUIDs, full content URLs, commas or newlines between them, `#` comments and blank lines. Anything that is not a GUID is ignored.

Each application gets a folder holding the deployed `bundle.tar.gz`, a `metadata.json` with the content record, bundle list, permissions, tags, owner and environment variable **names**, and a `checksum.txt` with the size and SHA-256. A `backup_index.csv` records every application, whether it backed up, and later whether it was deleted.

The guards, in order:

- Backing up is the default. Nothing is deleted unless `DELETE_AFTER_BACKUP` is `TRUE`.
- An application is only deletable if its bundle downloaded and verified **in that same run**.
- `CONFIRM_DELETE` has to equal the number of applications about to go, which makes you count them first. Left as `NA` it asks, when run interactively.
- After each delete the server is asked whether the content is really gone, so a dropped connection is not recorded as a failure and a 2xx that changed nothing is not recorded as a success.
- Content that was never deployed has no bundle to capture. It is skipped unless `ALLOW_NO_BUNDLE` is `TRUE`, which deletes it on the strength of its metadata alone.

Two things the backup does not give you. Environment variable **values** are never read, so restoring means setting them again. And restoring is a redeployment: the content comes back with a new GUID and a new URL, not the old one.

Record the removals in the decision register afterwards, so the dashboard shows them as retired rather than merely missing.

## Server versions

Connect's API has changed across releases, and a migration usually means pointing this at two servers several versions apart. The dashboard reads `/v1/server_settings` first and adapts, rather than assuming one shape:

| Behaviour | Before 2025.04 | 2025.04 and later |
|---|---|---|
| Usage | two streams: `/v1/instrumentation/shiny/usage` and `/v1/instrumentation/content/visits` | one unified stream: `/v1/instrumentation/content/hits` |
| `include=owner,tags` on the content list | from 2024.06 | yes |

The reported version is treated as a hint, not a contract. If the preferred usage endpoint fails — a version that reports support but does not serve it, an endpoint disabled by an administrator — the dashboard falls back to the other set and says so on the Diagnostics tab.

Two details worth knowing, because both are easy to get wrong:

- **The visits stream excludes Shiny.** On an older server the two streams are disjoint, so adding them is correct and does not double-count. The Usage tab says which streams this server reported rather than naming ones it cannot have.
- **Whether `/v1/content` paginates is not assumed.** It differs between releases and is not stated for every version, so the dashboard asks for a second page and checks whether anything new comes back. A server that returns the whole list in one response is confirmed as such; a server that paginates is followed to the end, including one that paginates while still returning a bare array that looks like a complete list.

### When a view is incomplete

A short list is the one failure that looks exactly like good news, so it is never left in a log. If the content list or the usage window was cut short, a banner appears at the top of the Phases and Usage tabs naming the setting to raise. Counts are always of what was read, and a failed call is reported as unknown rather than as zero.

## How a status is decided

The API can describe what an application *is*. It cannot know what the team has decided to do with it. Status is therefore resolved from six sources, and the first one with an opinion wins:

1. **Decision register** — a row in the register pin or CSV. A deliberate human decision, so it outranks everything else.
2. **Scope baseline** — the decision imported from the tracker, so a review that has already run does not start again from zero.
3. **Platform tag** — a Connect tag under the `CONNECT_MIGRATION_TAG_CATEGORY` category, so decisions already recorded on the platform are honoured.
4. **Target platform** — an application with the same name or title already exists on `CONNECT_TARGET_SERVER`.
5. **Not on the platform** — in the baseline but absent from the catalog: reported as **Deleted**. It ranks last so that an application somebody deliberately retired still reads as retired rather than merely gone.
6. **Nothing yet** — reported as **Not decided**.

Every row on the Applications tab names the source that decided it, so a status is always traceable back to where it came from.

### Locked content

Posit Connect can lock content, after which it cannot be opened or run. That is how a retirement is carried out before anything is deleted — it is what `tools/lock_drafts.R` further down does — so the dashboard reads the catalog's `locked` field and reports locked applications as **Retired**.

The lock outranks the register, a tag and the baseline, because it is the act rather than the intention: an application recorded as *To migrate* but locked on the platform is reported as **Retired**, and the Applications tab names `Locked on the platform` as the deciding source. Two exceptions. An application already resolved as **Migrated** keeps that status, because locking the source after a successful migration is the end of that story rather than a different one. An application the catalog no longer returns is **Deleted**, whatever was last done to it.

Locking arrived in Connect 2024.08.0. A server that does not report the field is read as "nothing is locked", and the Diagnostics tab and the fetch log both say which of the two it was, since an unreported field and an estate with no locks look identical in a count.

### The front page

Phases opens on the table the tracker leads on: every phase of the review, split across the pipeline — **Migrate** (migrated, in progress or queued), **Retire**, **Retired**, **Deleted** and **Pending**. On hold rows stay in the total and in the bar beneath it without a column of their own, and outreach is not counted at all. Beneath it, one sub-tab per phase lists the applications in that phase with its address, its owner and where its decision stands, so the page can be worked from directly rather than only read. An application the platform no longer has keeps its row in its phase; it is named rather than linked, because a link to removed content would only 404.

The Overview is the shape of the whole estate rather than a working list: progress against the scope, the status split, who holds what, where the backlog sits, and the trend across snapshots.

### Scope exceptions

Where the agreed scope and the live catalog disagree, the Phases tab lists the rows rather than only counting them, because "15 were not found" is not something anybody can act on and fifteen GUIDs are. One sub-tab per direction:

- **Not on the platform** — in the baseline, not returned by the catalog. Usually the content was deleted, but it can also be a GUID that was never right or content this key cannot see, so each row carries what the baseline recorded: name, phase, owner, the decision already taken, and the **GUID confidence** that says whether the identifier came straight from the API or was matched by name and owner. A provisional match is the likeliest reason a GUID is "missing" without anything having been deleted.
- **Not in the baseline** — on the platform now, but nobody has been asked about it. These have no phase until somebody adds them to the tracker.

Both lists are also sheets in the downloaded workbook.

### Filtering

There is no filter panel. Every table filters itself: a row of boxes under the column headings narrows that table, and a search box above it looks across all of its columns at once. A filter applies to the table it is in and to nothing else, so no figure elsewhere on the page is quietly re-scoped by something typed in a corner.

Two columns read differently. A **Status** filter matches the status name even though the column sorts by pipeline order rather than alphabetically, so typing `retire` finds the retirements. A **number** filter reads as a threshold: `500` means 500 or more, and `>`, `<`, `<=` or `=` in front of it says which way.

### Downloading the report

Phases carries the report, because the front page is where somebody decides to send a list to an owner. Three downloads, each covering the whole scope rather than whatever a table is currently filtered to: the full workbook (Readme, Summary, By phase, Applications, Not on the platform, Not in the baseline, Usage by day, Register, Progress history, Fetch log), the applications as CSV, and the per-phase rollup as CSV.

### The status vocabulary

| Status | Meaning |
|---|---|
| **Migrated** | Running on the target platform; the source copy can be retired after sign-off |
| **In progress** | Build, test or validation under way |
| **To migrate** | Agreed to move, not yet started |
| **On hold** | Blocked or deferred: a dependency, an owner or an approval is outstanding |
| **Retire** | Agreed not to move: decommission, archive or replace instead. The decision, not the act |
| **Retired** | Locked on the platform, so it can no longer be opened or run: the retirement has been carried out. The content is still there until somebody deletes it |
| **Deleted** | Tracked in the baseline, but the GUID was not found: removed from the platform |
| **Not decided** | No decision recorded yet — the backlog the review has to clear |

Retirement is three statuses because it is three steps: **Retire** is the decision, **Retired** is the lock that carries it out, and **Deleted** is the content being gone. The first is something somebody types; the other two are read from the platform.

Tags and register entries are normalised onto this vocabulary, and tense decides where a word lands: an intention (`decommission`, `archive`, `do not migrate`) becomes **Retire**, while a completed act (`decommissioned`, `archived`, `locked`) becomes **Retired**. Anything unrecognised is reported as **Not decided** and listed in the fetch log rather than being silently dropped.

**Migrated**, **Retire** and **Deleted** all count as *settled* — the work is finished either way — which is what the headline progress figure measures. A retirement decision is not a completed retirement, though, and the dashboard says so wherever it reports one.

## Snapshots

Point `CONNECT_SNAPSHOT_PIN` at a pin name and the dashboard writes everything it read there, giving you three things:

- **Fast loading.** A viewer opening the dashboard gets the stored snapshot rather than waiting for a full read of the estate.
- **History.** Each snapshot appends one small row to a companion `<name>-history` pin. That is what the *Migration progress over time* chart plots; without it, progress can only ever be shown as of today.
- **A shared view.** Everyone looking at the dashboard sees the same figures, rather than each session reading the platform at a slightly different moment.

Three pins come out of this, and they are not interchangeable. `<name>` is the snapshot itself: a list of tables, because that is the shape the dashboard reads back, so opened on its own it shows a single record rather than an estate. `<name>-history` gains one row per snapshot, so after the first run it holds exactly one. `<name>-applications` is the one to open if you want to read the list: one row per application, in the columns of the tracker workbook, with a `Phase` column standing in for its sheets. It is written from the same rows as the snapshot every time, so the two never disagree.

The outreach columns are not in it. Every owner in scope is written to, so a recorded response is an intention rather than a fact; what the platform knows instead — whether the content is still there, and whether it has been locked — takes their place.

Decisions are deliberately *not* taken from the snapshot: the register is re-read and statuses re-resolved on load, so a decision recorded a minute ago is never hidden behind an hour-old snapshot. "Refresh" in the navbar always reads the platform live and writes a new snapshot.

### Building the pins yourself

`tools/build_pins.R` does the same read from wherever you run it — a Workbench session, a scheduled job — and writes all three pins itself. It is the better arrangement for a large estate, and the only one that gives a regular history:

```r
SNAPSHOT_PIN   <- Sys.getenv("CONNECT_SNAPSHOT_PIN", unset = "")   # or a literal
LOOKBACK_DAYS  <- Sys.getenv("CONNECT_USAGE_LOOKBACK_DAYS", unset = "90")
FETCH_USAGE    <- TRUE      # FALSE is much faster, and loses the activity columns
HISTORY_POINTS <- Sys.getenv("CONNECT_SNAPSHOT_HISTORY", unset = "120")
DRY_RUN        <- FALSE     # TRUE reads and reports without writing anything
```

Each one falls back to the environment variable the dashboard already uses, so a session that can run the dashboard can run this with nothing to fill in but the pin name. `CONNECT_SERVER` and `CONNECT_API_KEY` are only ever read from the environment.

Then on the deployed dashboard set `CONNECT_SNAPSHOT_PIN` to the same name, `CONNECT_SNAPSHOT_WRITE=false` so nothing but this file writes the pins, and `CONNECT_SNAPSHOT_MAX_AGE_MINUTES` to comfortably more than the gap between runs — otherwise the app decides the snapshot is stale and reads the estate itself, which is the thing you moved out of it.

The script prints those three lines for you when it finishes, and names the pin that reads like the tracker. It also reads every pin back through the dashboard's own loader before claiming success, because a pin that was written and a pin that can be read are not the same thing.

Run it where the scope baseline is. The snapshot carries the reconciliation with it — the phases, and the rows for applications the platform no longer has — so a deployment reading the snapshot needs no baseline of its own. It only needs one for the reads it does live.

## The decision register

Either a pin (`CONNECT_REGISTER_PIN`) or a CSV (`CONNECT_REGISTER_PATH`, default `data/migration_register.csv`). See `data/migration_register.example.csv` for the shape:

```csv
content_guid,migration_status,decision_date,decided_by,target_url,notes,updated_utc
```

Saving on the Decisions tab writes it and re-resolves every status immediately, without calling the platform again. The CSV backend writes through a temp file and a rename, so an interrupted save cannot leave half a register behind.

On a deployed application prefer the pin: a container's filesystem is not shared between processes and may be replaced without notice.

The CSV is in `.gitignore` by default because it carries real application GUIDs and reviewer names. Delete that line if your team would rather keep the register under version control.

## What it will not do

- **GET only.** No deployment, no permission change, no deletion, nothing written back to the platform. Decisions go to the register; snapshots go to a pin.
- **No secret values.** Environment-variable *values* set on content are never read.
- **A failed call is never read as a zero.** When a usage query fails the activity columns say `Usage unavailable` instead of reporting `0`, and the fetch log records what failed. A genuine zero means *no recorded events* — not proof that nobody uses an application, and never on its own a reason to switch something off.
- **Paging links are re-pinned.** A `next` link returned by the server is only followed if it points at the same host under `/__api__`, and it is always re-sent to the configured server, so the API key cannot be redirected elsewhere.

## Layout

```
app.R                              entry point: theme, tabs, shared state

R/00_utils.R                       formatting and small shared helpers
R/01_config.R                      environment variables and validation
R/02_api.R                         read-only API client, paging, fetch log
R/03_status.R                      the status vocabulary and its colours
R/04_pins.R                        pin board resolution, guarded read/write
R/05_register.R                    the decision register (CSV or pin backend)
R/06_usage.R                       usage collection, daily rollup, series
R/07_inventory.R                   catalog, owners, tags, status resolution
R/08_snapshot.R                    snapshot and history pins
R/09_baseline.R                    the scope baseline and reconciliation

R/10_viz.R                         figures and bar marks
R/11_charts.R                      line chart and sparkline SVG
R/12_table.R                       the table defaults and the column filters

R/20_mod_phases.R                  one Shiny module per tab
R/21_mod_overview.R
R/22_mod_usage.R
R/23_mod_applications.R
R/24_mod_decisions.R
R/25_mod_owners.R
R/26_mod_diagnostics.R

www/dashboard.css                  design tokens, light and dark
www/charts.js                      the chart crosshair and tooltip layer

tools/build_pins.R                 read the estate and write the snapshot pins
tools/deploy_app.R                 move one application to the target platform
tools/import_tracker.R             turn a tracker workbook into the baseline
tools/lock_drafts.R                lock a phase of the scope, reversibly
tools/retire_apps.R                back up, then delete
tools/check_pin.R                  diagnose pin storage
```

Each tab is a Shiny module taking one shared `state` object, so a tab can be added or removed without touching the others. `state$apps()` is the one set of applications they all report on; filtering happens inside each table, through the defaults in `cad_table()`.

## Notes on the charts

Charts are built as HTML, CSS and hand-written SVG rather than through a plotting library, so the mark geometry, the gaps between fills, the direct labels and both colour modes are exact and theme-aware.

- Every mark carries a hover and keyboard-focus tooltip and an accessible name.
- The time-series chart has a crosshair: hover it, or focus it and use the arrow keys, and it reports every series' value for that period.
- Every status travels with an icon and a label, so colour never carries meaning on its own.
- Every chart has a table view behind it on the Applications or Owners tab.
- The status palette was validated for colour-vision separation against both the light and the dark surface.
- Sessions and visits share one y axis because they are both counts of events. Nothing in this dashboard is drawn against a second y axis.

## Deploying to Connect

The dashboard is an ordinary Shiny application and can be published to Connect itself. Set `CONNECT_SERVER` and `CONNECT_API_KEY` as environment variables on the deployed content rather than committing them, set `CONNECT_SNAPSHOT_PIN` and `CONNECT_REGISTER_PIN` so that state survives the container, and restrict the deployed application's viewers: the key is an administrator credential, so anyone who can open the dashboard can see the whole estate.

`manifest.json` is checked in, so the app can be deployed straight from git. Regenerate it whenever the dependencies or the file list change:

```sh
Rscript -e 'rsconnect::writeManifest(appDir = ".", appPrimaryDoc = "app.R")'
```

It records the R version and every package the app resolves to, so regenerate it on a machine whose library matches what the server should install.

Two `.rscignore` files keep secrets and local state out of the bundle: the one in the project root excludes `.Renviron` and friends, and the one in `data/` excludes the live `migration_register.csv`. The second matters — `.rscignore` only matches names within its own directory, and without it a developer's local register would be bundled and would overwrite the server's on every deploy.
