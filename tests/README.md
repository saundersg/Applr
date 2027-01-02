# Running tests

Read `GLOSSARY.md` first: the statuses and terms below are defined there.
Adding or changing a test? Read `testthat/README.md` next. Modifying the test 
suite itself? Read `suite/README.md`.

## Why it works this way

Most suites only ask "does it pass?" As a graphing package, this one also has to 
answer "does it look right?", which creates three problems:

- **Agents need to iterate freely**, but drawing plots is slow and working
  through interactive ones is slower. So run few cases, and don't wait for the
  maintainer.
- **The maintainer needs to trust work they haven't watched.** So every
  approval records who looked and why.
- **Reviewing is tiring**, and a tired reviewer stops looking closely. So only
  outputs that are new or changed, and that an agent has already approved,
  reach them.

## What to trust

- **Passing isn't the same as reviewed.** Expectations settle what a computer
  can check. Judged outputs need someone to look: you first, then the
  maintainer.
- **A fingerprint only says whether an output changed**, never whether it's
  right. Same fingerprint, same review status, so nobody looks at the same
  thing twice.

## Choosing what to run

Being selective is what keeps this fast. Run the cases your change can affect:
search `tests/testthat/` for the function you changed, and use the prefixes.

| Case name | Checks |
|---|---|
| `num_` | numbers: lines, intervals, held values |
| `cond_` | errors, warnings and messages |
| `text_` | equations and LaTeX |
| `look_` | how plots look. These draw every plot, even unchanged ones, so they're the slowest, but most important when relevant |
| `widget_` | interactive 3D plots |

The few without a prefix (such as `single_predictor_line`) are each the
simplest example of one output type.

```sh
Rscript tests/suite/suite.R run <case> ...   # tests/testthat/test-case_<case>.R
Rscript tests/suite/suite.R run all          # about two minutes: only before pushing a broad change
```

`suite.R draw [<case> ...]` redraws the review page's pictures, approved outputs
included. It's slow and changes no review status, so you'll rarely need it unless
the maintainer asks.

`devtools::test()` runs the same cases without the judged outputs, made for GitHub 
CI and CRAN approval; not for local development.

## Reading the result

Take the first of these that applies:

1. **FAIL:** an expectation broke, and the reason is printed. Fix it; approving
   can't clear it. The case's judged outputs aren't checked until it passes.
   **ERROR** means an output couldn't be drawn: treat it the same way.
2. **Unreviewed:** a judged output is new or changed. Look at the files the run
   lists, and at `suite.R diff <id>` for what changed since the last human
   approval. Fix and rerun until it's right, then
   `suite.R approve <id> "why it's right"`. It's now Agent approved.
3. **Rejected:** `suite.R list` shows the note. The maintainer's note is an
   instruction: change the case or the code, then rerun.
4. **passed**, **Agent approved** or **Human approved:** nothing to do.

Renamed or removed a judged output or a case? Run `suite.R prune <case>` with the
old case's name. It deletes the records nothing produces any more, which CI stops on.

Commit the changes a run makes in `tests/suite/` along with your code, because
CI compares against them.

## What reaches the maintainer

- **The inbox:** plots, widgets and returned text, once you've approved them.
- **The wording page:** messages. They skip step 2, and you don't need to
  approve them.
- **Nothing to approve:** expectations.

Keep working once you've approved something: only a release waits for the
maintainer. They decide on the review page (`Rscript tests/suite/review.R`),
the only thing that may write their decisions. A hook blocks any other edit,
and any shell command that names those files.

On each pull request into `main`, CI runs every case on Ubuntu, and on each push
to `main` it does so on Windows and macOS too. Unreviewed or Rejected fails,
except for messages; Agent approved only warns. Wait for it before merging.
