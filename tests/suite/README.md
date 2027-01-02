# Changing the suite itself

Assumes `tests/README.md` and `tests/testthat/README.md`. Covers the code in this
folder, the core, CI and the hook. Paths are relative to this folder unless
they start with a top-level one. The full design and its reasons were
in a spec that has served its purpose. Comments such as `(spec: "CI")` name its
sections; read it with `git show 8cccb4d:for_devs/test_suite_spec.md`.

## What must stay true

- **The core is what Applr promises.** See *The core* below.
- **Missing a visible change is the failure that matters.** An unneeded reset
  to Unreviewed only costs a look. So fingerprint everything Applr controls
  that reaches the viewer, and draw views from the same object that was hashed.
- **Only the review server records human decisions.** No agent command may
  produce Human approved.
- **The rest of the suite never names an output type.** New kinds of output
  plug in through one contract. Sliders and animations are coming, and each
  should need only a new type, not special cases elsewhere.
- **Slow or hard-to-judge outputs never hold up quick, easy ones.** Any case
  runs alone, and each output is reviewed on its own.
- **Slow work happens only on change.** Fingerprinting draws a plot once as
  SVG text; PNGs and browser screenshots are made only for Unreviewed outputs.
- **None of it ships.** Only the cases and their helpers go to CRAN.

## After a change

```sh
Rscript tests/suite/test.R    # the suite's own unit tests, about 2 min
```

CI runs them too, on pushes to `main` that change what they test
(`suite-unit-tests.yaml`), so while working you can run only the files that matter:
`testthat::test_file("tests/suite/unit/test-server.R")`.

Then run the mutation check on Actions, not locally (*Testing the tests*).

Development needs `vdiffr`, `digest`, `processx`, `httpuv` and `yaml`, `png`
for the release audit, and, for screenshots of interactive states, `chromote`
with Chrome.

## The core

`expected_line()` in `tests/testthat/helper-core.R` states, once and in plain
words, what every line Applr draws must be: `predict()` with the x-axis
variable at each point and every other predictor held. Every numeric
expectation compares with it, so the maintainer trusts the numbers by reading
that one file instead of every test.

- Changing it changes what the package promises. Take it to the maintainer
  with the reason; never adjust it to make a test pass.
- It must stay independent of Applr's code, or it would only prove that Applr
  agrees with itself.
- It doesn't yet promise anything between data points when the x-axis combines
  several variables. Its comment says why.

## Review status and human decisions

`review_state.json` holds what the runner and agents record: fingerprint,
part hashes, the runner's or agent's status, notes. It never holds Human
approved. Human decisions live in `human_decisions.json`, one entry per
decision (output ID, fingerprint judged, approve or reject, note, date),
written only by the review server.

`review_records()` in `store.R` is the one place status is worked out: the
latest human decision for the current fingerprint wins, otherwise the status
in `review_state.json`. A decision for an older fingerprint has no effect, so
a changed output is Unreviewed again without anyone editing the decisions.
`list`, the agent commands and the review page all read status through it.

**Merging branches.** `.gitattributes` has git keep both branches' decisions
(`merge=union`). Run this once in each clone, or the merge looks clean but
leaves invalid JSON, which `read_decisions()` stops on:

```sh
git config merge.conflictStyle diff3
```

GitHub's merge button doesn't have the setting. If both branches have new
decisions, merge `main` into the branch locally first.

A human approval also keeps that version's form (`forms/approved/`) and views
(`tests/output/approved/`). They are what `diff` and the page's comparison are
taken against, so both always show what changed since the maintainer last
signed off. An agent approval keeps nothing.

## The review page

`Rscript tests/suite/review.R` starts a local server (httpuv, on
`127.0.0.1:7654`; pass a port to change it) and opens the page. From an R
session, `source("tests/suite/review.R")` leaves it running in the background
until `stop_review_server()`. Under `Rscript`, the server loads changes to the suite's
code by itself, keeping the old code if the new doesn't load. The page re-reads the review state on every
load, so a re-run or an agent decision shows on refresh. A decision updates only
the output it's about. Case files and `R/` are parsed again only when their contents
change (`memo.R`), because parsing them all takes many seconds.

To check a change to the page, run `Rscript tests/suite/review.R --sandbox` in
the background and open `http://127.0.0.1:7655`. It serves a throwaway copy of
the review state, so you can approve and send back freely.

- The suite overview is the default view, unless the link names an output. It has one
  row per group: each file's `# GROUP:` line, in the order of `case_groups.txt`. The case files
  decide which groups there are: `suite.R run` adds new ones to the bottom of that file and
  drops unused ones. Move its lines to reorder the rows.
  In a row, each case file is a block of tiles, the file with most tiles first (ties are
  alphabetical). Tiles are one per judged output, in the order the file declares them,
  coloured by status, with the file's name below, less any `look_`, `text_` or `widget_`. Hover that name
  for the full one and the comment that opens the file, or a tile for its title, a small
  preview of its first state and what it checks. The sidebar
  groups every output by status, with search; "your turn" is the inbox of
  Agent approved outputs. Both follow the overview's order (`overviewOrder()` in `app.js`).
  The page follows the system's light or dark setting.
- Each inbox item shows its `title` and what its case checks, the agent note ("Why it
  was made" or "Why it changed"), the output (an image with swipe or
  side-by-side comparison against the last human-approved render, a text
  diff, or sampled states plus the live widget) and beside it the code a
  user would type, with only the setup it needs. `case_outputs()` in
  `cases.R` reads all of that from the case file without running it, so
  cases build judged outputs as a user would. Below a plot or widget, *Console
  output* (open by default) shows the messages, warnings and printed text that
  code gives. Each run records it by running the code again (`console.R`); it's
  for viewing only and never fingerprinted. Code
  details, fingerprint, serialised form and who/when sit behind buttons.
- *Skip* moves an item to the end of your queue (kept for the browser tab's
  session) and opens the next. Approving or sending back moves on down the order too,
  and reaches skipped items only once nothing else is left. *Back* returns to the last page visited, as the
  browser's own back button does.
- Approve, or send back with a note (starter phrases offered). A Rejected output
  can still be approved from its own page, for when only its wording needed
  changing and its fingerprint is the same. Keys: `j`/`k`
  next/previous in the queue, `a` approve, `r` send back, `Ctrl+Enter` send
  the note, `Esc` cancel, `s` swipe/side by side, `o` overview, `[` sidebar.
- The wording page (`?view=wording`) lists every message in `R/`, one row
  per call site (`wording_sites()` in `wording.R`), filled in with real
  values from the condition outputs' forms or a scenario. Ticks go through
  `POST /api/wording` to `wording_review.json`, which only the server writes
  and the hook protects. `wording_roles.csv` says what each filled-in
  expression stands for (column, value, fn, model, response, cls); an
  expression missing from it stays as written.
- The numeric tests page (`?view=situations`) lists every `num_` case: its
  top comment, then each test's `# Title:` line and `test_that()` sentence.
- Sidebar pages: the overview, wording, numeric tests, suite
  health (latest `test.R` and `mutate.R` runs, with date and commit, and
  whether the mutation report is up to date with the suite's code), and, at
  the bottom, the guide (principles, structure) in `page/guide.html`.
- Deep links: `?output=<id>`, `?case=<case>`, `?view=overview|wording|situations|health|principles|structure`.
  `suite.R` prints the link for each output it names.

`server.R` accepts a decision only as JSON from the page's own origin
(`POST /api/decide`, with the fingerprint the page showed), checks the move
with `review_transition()`, and appends it to `human_decisions.json`. It serves
files only from `page/` and the view folder.

> The guide pages (`page/guide.html`) restate `tests/README.md`,
> `tests/testthat/README.md` and this file in plain language. Update them when any of those changes.

## The human-authority hook

Two entries in `.claude/settings.json` block any agent write to
`human_decisions.json` by path. A permission deny rule,
`Edit(tests/suite/human_decisions.json)`, covers the file-edit tools.
`.claude/hooks/protect_human_decisions.R`, a PreToolUse hook on `Bash` and
`PowerShell`, blocks commands that name the file, unless they only read it with
the likes of `cat`, `grep` and `git diff`, or stage and commit it. A script that merely mentions the file
is blocked too, so change such files with the edit tools. The project `.Rprofile` attaches devtools only in interactive
sessions, so the hook's `Rscript` starts quickly. It's a guardrail against careless agents, not a lock (spec: *Human
authority*). `unit/test-hook.R` shows a blocked edit, blocked shell writes,
allowed reads and an allowed `suite.R approve`.

## Output types

Every judged output has an output type, and every type is one registration
in its own file under `types/`. The runner, the review state and the review
page reach a type only through the contract in `types.R`, and never name one
(a unit test checks this).

```r
judged_output("plot", p)                                  # type worked out: a ggplot
judged_output("plot", function() slice_2d(m), type = "base_graphics")
judged_output("wording", function() geom_slice(m), type = "conditions")
judged_output("equation", lm_equation(m))                 # type worked out: a string
judged_output("widget", scatter_3d(m), states = list(top = list(eye = list(x = 0, y = 0, z = 2.5))))
```

`type` can be left out when the object alone says it (a ggplot, a plotly
widget); a function needs it, since it could be drawing code or a call whose
conditions are judged. `states` are the case's declared states, if the type
takes any.

A registration gives:

| Field | What it is |
|---|---|
| `serialise(object, states)` | Returns `list(parts, engine_version, view)`. `parts` is a named list of text; the core runs the common normalisation on each part and fingerprints them. `view` is what views are drawn from, so a view always comes from the build that was hashed. |
| `states(declared)` | The named list of states a reviewer sees, given what the case declared. |
| `render(view, state, file, live)` | Writes one state's view to `file`, as `format` (`"png"` or `"html"`). |
| `view` | How the review page shows it: `"image"` (one state, compared against the last approved render), `"text"` (a diff of the serialised form) or `"states"` (sampled states side by side, plus the live page if there is one). |
| `live(view, file)` | Optional. Writes an interactive page that defines `window.applrSetState(state)`, so screenshots of states are deterministic. |
| `detect(object)` | Optional. Claims an undeclared object. Leave it out when the object is ambiguous. |
| `mutations` | Named functions, each changing one input of `list(object, states)`. The shared tests assert that each one changes the fingerprint. |
| `demo` | The case the shared tests use. |

Registered: `static_plot`, `base_graphics`, `conditions`, `returned_text` and
`plotly_3d`, with demo cases `single_predictor_line`, `look_base`,
`condition_imputed_values`, `text_lm_equation_styles` and
`widget_scatter_3d`. `returned_text` is for strings a function
returns (an equation, a subtitle, a label), judged for wording like
condition text; a named vector shows several examples under `[name]`
headers. The review page typesets any example that is a `$$...$$` equation
under its source, with the KaTeX that R ships for its help pages, and shows
the error when it isn't valid LaTeX.

A run renders views only for Unreviewed outputs, when the fingerprint is new
or the views are missing. They stay in the folder that drew them, so a new
worktree has none, and a merge leaves the old ones. `suite.R draw`
(`draw_views()` in `store.R`) redraws them whatever the status. A human approval keeps a copy of them under
`tests/output/approved/` for comparison.

The review page draws each view kind generically: a state file ending in
`.png` is shown as an image and one ending in `.html` in a frame, so a new
type needs no page changes.

### Adding an output type

1. Write `types/<name>.R` with one `register_output_type()` call.
2. Write its demo case, `tests/testthat/test-case_<demo>.R`.
3. Give it mutations. `unit/test-contract.R` then runs the completeness,
   sensitivity and stability tests on it, with no other edits.

`unit/test-fake-type.R` shows the whole path for a type the suite has never
seen: a travel itinerary with four parts, five states and an HTML view,
defined only in that test file.

## Testing the tests

`mutate.R` applies known breaks to a temporary copy of the suite, one at a
time, and runs the unit tests on each copy. Every break must be caught; a
break that isn't means a test is missing. Add a break whenever a new rule is
added to the core or a type.

By default each broken copy stops at its first failing test, so the report
names one catching test per break. `--full` runs every test in every copy and
lists all that catch it, which helps when a break is caught for an unexpected
reason. The unbroken copy always runs in full, and if it fails the run stops.

The check takes a long time on one machine, so run it on Actions instead:
`.github/workflows/mutation-check.yaml`, started by hand with
`gh workflow run mutation-check.yaml --ref <branch>` (or *Run workflow* in
the Actions tab, once the workflow is on `main`). Its inputs are the number
of shards (default 8) and `full`. Each runner runs `mutate.R --shard i/n`:
every n-th break from the i-th, plus the unbroken copy, writing a partial
report to `mutation_shards/`. The last job runs `mutate.R --merge <dir>`,
which checks that the shards agree on `code`, `full` and the test count and
cover every break once, then writes `mutation_report.json` as a local run
would. Download it from the run's `mutation-report` artifact
(`gh run download <run> -n mutation-report -D tests/suite`) and commit it;
the job fails if any break was missed or crashed. A run takes about 5
minutes with the package cache warm, and 10 without.

Each runner starts one headless Chrome before the check and sets
`APPLR_CHROME_PORT`, so `screenshot_session()` (`views.R`) connects to it.
Copies starting their own Chrome at the same moment on a fresh runner
sometimes never got a debugging port. Locally, each copy still starts its
own, and retries once if that fails.

The report records `suite_code_hash()` (`stamp.R`): a hash of every `.R` file
here, the unit tests and break list included, plus the case files the unit
tests read (each type's demo and `helper-judged.R`). The suite health view
says whether the report is up to date with that code. Adding or editing other
cases doesn't change it, so the check is due only after changing the suite
itself, a demo case, or a type.

## CI and the release check

`.github/workflows/judged-outputs.yaml` runs `ci.R` on pull requests into
`main`, on Ubuntu, and on pushes to `main`, on Windows, macOS and Ubuntu. Each
runner installs `pins/versions.csv` (record it again with `pins/record.R`
after updating packages locally, then re-run the suite). `ci.R` runs every
case, fingerprints its outputs without writing the review state, and compares
each with `review_state.json`. The fingerprints recorded on the maintainer's
machine are authoritative on every platform (spec: *CI*). An output the state
records but no case produced, or one that fails to serialise, stops the run. `suite.R prune` deletes the records
of outputs that were renamed or removed (`prune_records()` in `store.R`).

| Status on that platform | CI |
|---|---|
| Human approved, or an approved platform variant of it | ✓ |
| Agent approved | warning |
| Unreviewed (new, changed, or an unapproved platform variant), Rejected | ✗ |
| Case expectations fail | ✗ |

A type registered with `inbox = FALSE` (conditions, i.e. wording) is reviewed
on the wording page instead: CI and the release check ignore its review
status, though its case must still pass, and the release check needs every
message ticked there (`wording_unticked()` in `wording.R`).

`check.R` holds the policy (`platform_status()`, `ci_verdict()`,
`release_verdict()`). An output whose fingerprint differs on a runner is a
**platform variant**: the run's artifact (`suite-<platform>`) holds its form
and views and a `report.json`. After downloading it
(`gh run download <run> -R saundersg/Applr -n suite-gha-ubuntu -D <bundle>`),
compare the form with `forms/<id>.txt` and approve with
`suite.R variant <bundle> <id> "<what differs>"`. That needs the original to
be Human approved, and records the variant under `variants.<platform>` in
`review_state.json`, tied to the original's fingerprint, so it lapses when
the original changes.

`release.R` runs on the machine the approvals were made on. It fails while
any output is anything but Human approved (or an approved variant), or its
fingerprint differs from the recorded one. It then runs the release audit:
every state is rendered again and compared with the view kept at its human
approval (`tests/output/approved/`), pixel for pixel for PNGs and byte for
byte otherwise. A changed view under an unchanged fingerprint means an input
is missing from the serialised form, which is a suite bug.
