# CLAUDE.md — Developer Guide for Claude Code

Live by `PRINCIPLES.md`. Read `GLOSSARY.md` and use its terms exactly.
“Expectation”, “judged output” and “Agent approved” each mean one
specific thing here.

A human may work parallel to you through the inbox, editing
`human_decisions.json`.

## Testing

Before you run any test, read `tests/README.md`. It says which cases to
run, what the results mean and what to do next. Run only the cases your
change can affect, with `Rscript tests/suite/suite.R run <case> ...`,
not
[`devtools::test()`](https://devtools.r-lib.org/reference/test.html).
