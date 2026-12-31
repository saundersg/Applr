# Adding and changing tests

Assumes `tests/README.md`. Changing how the suite itself works, or
`helper-core.R`? Read `tests/suite/README.md` next.

## Does it need a new test?

- **Test common ground once.** Functions share a lot (held values,
  back-transforms, intervals, validation), so test a shared behaviour in one
  case, not once per function that uses it.
- **Extend before you add.** Find the case on that topic and add an expectation
  to a plot it already builds. Start a new case only for a new topic.
- **A few high-level cases beat many granular ones.** Test what a user types
  and gets, not the helpers behind it. Trust comes from the variety of
  situations covered and the integrity of a shared core.
- **Every judged output costs the maintainer a look.** If you can't say what a
  new one catches that its closest neighbour doesn't, drop it.

## What the maintainer sees

The maintainer doesn't read case files. They see the code a user would type and
what it produces, and judge the case from that. So give every case enough to
represent what it tests. A `num_` case has nothing to look at, so its titles and
descriptions do that job.

## What kind of test?

Take the first row that fits. Each step down costs more to review.

| What you're checking | Write | Who reviews it |
|---|---|---|
| Anything computable: a value, a label's content, whether a plot builds | an expectation | nobody |
| An error, warning or message | `raises()` in a `cond_` case | the maintainer, on the wording page |
| How returned text reads | a judged output in a `text_` case | you, then the inbox |
| How a plot looks | a judged output in a `look_` case | you, then the inbox |
| How an interactive plot looks and feels | a judged output with `states`, in a `widget_` case | you from sampled states, then the maintainer with the live widget |

Test together what happens together: a warning that stops the plot from
drawing is a failure. `raises()` already checks the kinds of condition raised,
the text, the two-part format and that the plot still builds, so don't repeat
those.

## The shape of a case

One topic per file, `test-case_<name>.R`. `test-case_look_ribbons.R` is a good
model.

```r
# CASE: look_ribbons
# GROUP: geom_slice()
# The ribbons interval = "confidence" and interval = "prediction" add to a line.

model <- lm(hwy ~ displ, data = mpg)
confidence <- ggplot(mpg, aes(displ, hwy)) + geom_point() +
  geom_slice(model, interval = "confidence")

judged_output("confidence", confidence,
              title = "Confidence ribbon",
              checks = "A confidence ribbon is narrow where there's plenty of data and wider where there's little.")

test_that("The ribbon's edges are exactly the interval predict() gives.", {
  d <- slice_data(confidence)
  e <- expected_line(model, list(displ = d$x), interval = "confidence")
  expect_equal(d$ymin, e$ymin)
  expect_equal(d$ymax, e$ymax)
})
```

- **Name the group** the file sits under on the suite overview: the function it
  is about, or `Several functions`. `tests/suite/case_groups.txt` lists the
  ones in use. `suite.R run` updates it and tells you when a group is new, so
  check that for typos.
- **Declare judged outputs from the most basic to the most unusual.** The review
  page shows them in that order.
- **Compare numbers with `expected_line()`**, choosing its inputs from the
  model and the plot. Values pasted from Applr's output only prove that it
  hasn't changed.
- **Read the data a plot will draw**, with `slice_data()` and the other readers
  in `helper-slice.R`, rather than the drawing.
- **Build judged outputs as a user would type them.** The review page shows
  that code beside the output, so use no helpers of your own and no
  `suppressMessages()`. Wrap base graphics in `function() { ... }`. For several
  strings, use `c(name = ..., ...)`; readers such as `subtitle_of()`
  (`helper-judged.R`) get text off a plot.
- **Write `checks` lines and `test_that()` descriptions as rules a user would
  recognise.** The review page lists a case's together, so if one output has
  `checks`, they all need it. `raises()` takes a `purpose` instead.
- **In a `num_` case**, put a `# Title:` line directly above each
  `test_that()`, for the review page's list of numeric tests.
- **Keep expectations light.** They run on CRAN: about a minute in total, at
  most two threads, no browser.

## Approving your own output

When you approve a new output, the note also says what it catches that its
closest neighbour doesn't. If only the `checks` line of a Rejected output
changed, the output stays Rejected, because its fingerprint is the same. Tell
the maintainer, who can approve it from its page.
