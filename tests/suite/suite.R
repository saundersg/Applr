# Agent command line for the judged-output suite. Run from the package root:
#   Rscript tests/suite/suite.R run <case> ...
#   Rscript tests/suite/suite.R run all
#   Rscript tests/suite/suite.R list     Unreviewed, then Rejected with notes
#   Rscript tests/suite/suite.R diff <id>
#   Rscript tests/suite/suite.R approve <id> "<note>"
#   Rscript tests/suite/suite.R reject  <id> "<note>"
#   Rscript tests/suite/suite.R prune [<case> ...]
#   Rscript tests/suite/suite.R draw [<case> ...]
#   Rscript tests/suite/suite.R variant <bundle> <id> "<what differs>"
# `prune` deletes the records of outputs that were renamed or removed.
# `draw` redraws the review page's pictures, approved outputs included. It is
# slow and rarely needed unless the maintainer asks for it.
# `variant` approves a platform variant from a CI run's downloaded bundle.
# Each prints the review page link for the outputs it names; the page itself
# is started with tests/suite/review.R.

suppressMessages(pkgload::load_all(".", quiet = TRUE))
source("tests/suite/load.R")
load_suite("tests/suite")

args <- commandArgs(trailingOnly = TRUE)
cmd <- if (length(args)) args[[1]] else "list"
switch(cmd,
  run = {
    cases <- args[-1]
    if (!length(cases)) {
      stop("Name the cases that cover your change: suite.R run <case> ...\n",
           "`run all` runs every case, which takes about two minutes.", call. = FALSE)
    }
    r <- run_suite(cases = if (!identical(cases, "all")) cases)
    for (id in names(r)) cat(sprintf("%-40s %s\n", id, r[[id]]))
    nxt <- run_next_steps(r)
    if (length(nxt$lines)) cat("", nxt$lines, sep = "\n")
    gone <- leftover_records(r, if (!identical(cases, "all")) cases)
    if (length(gone)) {
      cat("\nNo case produces these recorded outputs any more, and CI stops on them.\n",
          "If you meant to rename or remove them, run `suite.R prune ",
          paste(unique(sub("/.*", "", gone)), collapse = " "), "`:\n",
          sprintf("  %s\n", gone), sep = "")
    }
    g <- update_case_groups("tests/testthat", "tests/suite/case_groups.txt")
    if (length(g$added)) {
      cat("\n", sprintf("New group \"%s\" added to tests/suite/case_groups.txt.\n", g$added),
          "If that's a typo, fix the case's GROUP line and run it again. Existing groups:\n",
          sprintf("  %s\n", setdiff(g$groups, g$added)), sep = "")
    }
    cat("\nReview page:", review_url(), "\n")
    if (nxt$failed) quit(status = 1)
  },
  list = {
    ids <- list_unreviewed()
    if (length(ids)) {
      cat("Unreviewed:\n")
      cat(sprintf("  %-40s %s\n", ids, vapply(ids, review_url, "")), sep = "")
    } else {
      cat("No Unreviewed outputs.\n")
    }
    rejected <- list_rejected()
    if (length(rejected)) {
      cat("\nRejected (change the case as the note asks, then run; it stays Rejected until its fingerprint changes):\n")
      for (id in names(rejected)) {
        r <- rejected[[id]]
        cat(sprintf("  %s\n    by %s, %s: %s\n", id, r$who, r$when, gsub("\n", "\n      ", r$note)))
      }
    }
  },
  diff = cat(diff_output(args[[2]]), sep = "\n"),
  approve = , reject = {
    note <- if (length(args) >= 3) args[[3]] else ""
    agent_decide(args[[2]], cmd, note)
    cat(args[[2]], "->", review_records()[[args[[2]]]]$status, "\n  ", review_url(args[[2]]), "\n")
  },
  prune = {
    p <- prune_records(cases = if (length(args) > 1) args[-1])
    if (length(p$deleted)) cat("Deleted:\n", sprintf("  %s\n", p$deleted), sep = "") else cat("Nothing to delete.\n")
    if (length(p$skipped)) {
      cat("Skipped, because their expectations fail:\n", sprintf("  %s\n", p$skipped), sep = "")
      quit(status = 1)
    }
  },
  draw = {
    d <- draw_views(cases = if (length(args) > 1) args[-1])
    for (id in names(d)) cat(sprintf("%-40s %s\n", id, d[[id]]))
    if (!length(d)) cat("Nothing to draw: these cases have no outputs for the inbox.\n")
    if (any(unlist(d) != "drawn")) quit(status = 1)
  },
  variant = {
    rec <- agent_approve_variant(args[[2]], args[[3]], if (length(args) >= 4) args[[4]] else "")
    cat(args[[3]], "-> platform variant approved for", names(rec$variants), "\n")
  },
  stop("Unknown command: ", cmd, call. = FALSE)
)
