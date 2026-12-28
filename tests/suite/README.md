# Judged-output suite (dev-only)

Not shipped in the package (`.Rbuildignore`). Needs `vdiffr`, `digest`,
`processx`, `httpuv` and `yaml`, `png` for the release audit, and, for
screenshots of interactive states, `chromote` with Chrome. Vocabulary: `GLOSSARY.md`; design:
`for_devs/test_suite_spec.md`.

> When you change this file, update the review page's suite guide pages
> (principles and structure) to match. They are the maintainer's plain-language
> version of it.

A case is `tests/testthat/test-case_<name>.R`: ordinary testthat expectations
(shipped, run by CRAN) plus `judged_output()` calls that declare what a
reviewer judges. Numeric expectations compare what Applr drew with
`expected_line()` in `tests/testthat/helper-core.R`, the one place the rule
for a correct line is written down (spec: *The core*). From the package root:

```sh
Rscript tests/suite/suite.R run                 # run cases, fingerprint outputs
Rscript tests/suite/suite.R list                # Unreviewed outputs, then Rejected ones with notes
Rscript tests/suite/suite.R diff <id>           # text diff vs last human-approved version
Rscript tests/suite/suite.R approve <id> "note" # agent approval (note required)
Rscript tests/suite/suite.R reject  <id> "note"
Rscript tests/suite/suite.R variant <bundle> <id> "what differs"  # platform variant, from CI
Rscript tests/suite/review.R [port]             # the review page, for the maintainer
Rscript tests/suite/test.R                      # unit tests for this module
Rscript tests/suite/mutate.R [workers] [--full] # mutation check of those tests
Rscript tests/suite/ci.R [out_dir]              # the CI check, without writing state
Rscript tests/suite/release.R                   # the release check, before CRAN
```

## Writing and approving judged outputs (agents)

Every judged output says what it **checks**: one line, a string literal in the
declaring call, giving the rule the output shows. It stays in the case file
for good and the review page shows it above the output, in a list with the
rest of its case. Cases not converted yet have a `purpose` line instead, and
`raises()` keeps `purpose`, since wording is reviewed on its own page.

```r
judged_output("band_named", band_named,
              checks = "When you pin a band's two levels, each line is labelled by its level.")
raises("no_inverse", call, "warning", "no inverse", purpose = "A response transform with no known inverse warns and plots on the transformed scale.")
```

When you approve, the note says why the output is right: what you looked at
and what it shows. When the output is **new** (never Human approved; the page
marks it), the note also says why it exists: what it catches that no other
output in its case or family already does, naming the closest one and how
this differs. If you can't say that, it doesn't earn its place: change it so
it does, or remove it, rather than approve it. Give every output you add a
`checks` line.

`suite.R list` also lists every Rejected output with who rejected it and the
note. A human rejection note is the maintainer's instruction: change the case
as it asks (the data, the call, the `checks` line, or removing the output) and run
again. A Rejected output stays Rejected until its fingerprint changes, so a
fix that only rewrites the `checks` line doesn't send it back for review; say
so to the maintainer instead.

`review_state.json`, `human_decisions.json`, `forms/`, `test_report.json` and
`mutation_report.json` are committed. Views (PNGs, HTML, screenshots, live
widget pages) go to the gitignored `tests/output/` and are for viewing only.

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

A human approval also keeps that version's form (`forms/approved/`) and views
(`tests/output/approved/`). They are what `diff` and the page's comparison are
taken against, so both always show what changed since the maintainer last
signed off. An agent approval keeps nothing.

## Writing cases

Judged outputs are built the way a user would type them, because the review
page shows that code beside the output: plain `ggplot()` calls (ggplot2 is
attached in `helper-judged.R`), no case-local helper functions, no
`suppressMessages()`. Base graphics are wrapped in `function() { ... }`,
which the page drops. Give each `judged_output()` a `title` of about three
words and a one-sentence `checks`. Returned text with several examples is
`c(name = <user code>, ...)`, wrapping plot code in a reader such as
`subtitle_of()` when the text lives on a plot. Each numeric test gets a
`# Title:` line directly above its `test_that()`, whose description is the
sentence the numeric tests page shows; numeric expectations compare with
`expected_line()` (`helper-core.R`).

Keep a case to one topic, because the review page lists everything it checks
as one box, "What this checks": its top comment, then each output's `checks`
line, then each test's `test_that()` description. So write both as rules a
user would recognise ("When full names no longer fit, factor terms shorten"),
not as today's numbers, and order the outputs so the list reads well.
`test-case_look_subtitles.R` and `test-case_look_wrapping.R` are the models.
Once one output in a case has a `checks` line, all of them need one (a unit
test requires it).

## The review page

`Rscript tests/suite/review.R` starts a local server (httpuv, on
`127.0.0.1:7654`; pass a port to change it) and opens the page. From an R
session, `source("tests/suite/review.R")` leaves it running in the background
until `stop_review_server()`. The page re-reads the review state on every
load, so a re-run or an agent decision shows on refresh.

- The suite overview (tiles by family, coloured by status, with a shared background for those from
  one case file; hover one for its title) is the default view, unless the link names an output. The sidebar
  groups every output by status, with search; "your turn" is the inbox of
  Agent approved outputs.
  The page follows the system's light or dark setting.
- Each inbox item shows its `title` and what its case checks, the agent note ("Why it
  was made" or "Why it changed"), the output (an image with swipe or
  side-by-side comparison against the last human-approved render, a text
  diff, or sampled states plus the live widget) and beside it the code a
  user would type, with only the setup it needs. `case_outputs()` in
  `inventory.R` reads all of that from the case file without running it, so
  cases build judged outputs as a user would (see *Writing cases*). Code
  details, fingerprint, serialised form and who/when sit behind buttons.
- *Skip* moves an item to the end of your queue (kept for the browser tab's
  session) and opens the next. *Back* returns to the last page visited, as the
  browser's own back button does.
- Approve, or send back with a note (starter phrases offered). Keys: `j`/`k`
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
- Sidebar pages: the overview, the behaviour inventory with coverage, suite
  health (latest `test.R` and `mutate.R` runs, with date and commit, and
  whether the mutation report is up to date with the suite's code), and, at
  the bottom, the guide (principles, structure) in `page/guide.html`.
- Temporary, for ticket 4: a Salvage audit page (`?view=salvage`) shows
  `for_devs/salvage_audit.yml` with each added test's code. The maintainer
  agrees or disagrees with each line (`POST /api/salvage`, same rules as
  decisions), and the server appends it to `salvage_review.json`, which the
  hook protects like `human_decisions.json`. All of it goes at the clean-up.
- Deep links: `?output=<id>`, `?case=<case>`, `?view=overview|inventory|health|principles|structure|salvage`.
  `suite.R` prints the link for each output it names.

`server.R` accepts a decision only as JSON from the page's own origin
(`POST /api/decide`, with the fingerprint the page showed), checks the move
with `review_transition()`, and appends it to `human_decisions.json`. It serves
files only from `page/` and the view folder.

> The guide pages (`page/guide.html`) restate this README and the spec in
> plain language. Update them when either changes.

## The human-authority hook

Two entries in `.claude/settings.json` block any agent write to
`human_decisions.json` by path. A permission deny rule,
`Edit(tests/suite/human_decisions.json)`, covers the file-edit tools.
`.claude/hooks/protect_human_decisions.R`, a PreToolUse hook on `Bash` and
`PowerShell`, blocks commands that name the file (even to read it; the Read
tool is fine). Agent commands never touch the file, so nothing legitimate is
blocked. The project `.Rprofile` attaches devtools only in interactive
sessions, so the hook's `Rscript` starts quickly. It's a guardrail against careless agents, not a lock (spec: *Human
authority*). `unit/test-hook.R` shows a blocked edit, a blocked shell write
and an allowed `suite.R approve`.

## Behaviour inventory

`for_devs/behaviour_inventory.yml` (temporary; ticket 2 writes it, ticket 4
deletes it) is read by `inventory.R`:

```yaml
functions:
  geom_slice:
    family: geom_slice        # overview row; defaults to the function name
    purpose: One line on what it's for.
    behaviours:
      - id: geom_slice.line-is-prediction    # stable, unique, lower case
        principle: The rule, in plain language.  # required
        source: "?geom_slice; R/geom_slice.R"
    edge_cases:
      - id: geom_slice.factor-x
        principle: ...
        source: ...
        options: ["Expectation: ...", "Judged output: ..."]
        deferred: Why it isn't covered yet.       # only if it isn't
shared:
  imputation:                 # behaviours that cut across functions
    purpose: ...
    functions: [geom_slice, slice_2d]
    behaviours: [...]
    edge_cases: [...]
```

A case cites what it covers with `covers("<id>", ...)` (string literals,
anywhere in the file); the page reads them without running the case. An ID
used twice, an entry with no principle, or a case citing an unknown ID is
flagged. A case's overview family is that of the first function entry it
cites.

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
`plotly_3d`, with demo cases `single_predictor_line`, `base_slice_2d`,
`condition_imputed_values`, `text_lm_equation_styles` and
`scatter_3d_two_predictors`. `returned_text` is for strings a function
returns (an equation, a subtitle, a label), judged for wording like
condition text; a named vector shows several examples under `[name]`
headers.

Views are rendered only for Unreviewed outputs, when the fingerprint is new
or the views are missing. A human approval keeps a copy of them under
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

`.github/workflows/judged-outputs.yaml` runs `ci.R` on pushes to
`test-suite-revision`, on Windows, macOS and Ubuntu. Each
runner installs `pins/versions.csv` (record it again with `pins/record.R`
after updating packages locally, then re-run the suite). `ci.R` runs every
case, fingerprints its outputs without writing the review state, and compares
each with `review_state.json`. The fingerprints recorded on the maintainer's
machine are authoritative on every platform (spec: *CI*). An output the state
records but no case produced, or one that fails to serialise, stops the run.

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
