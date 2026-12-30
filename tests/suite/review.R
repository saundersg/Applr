# Starts the review page on a local server and opens it. From the package
# root, either
#   Rscript tests/suite/review.R [port]     (Ctrl+C to stop)
# or, in an R session, source("tests/suite/review.R"), which leaves the
# server running in the background until stop_review_server().
#
# To try the page without touching real decisions, add --sandbox. It serves a
# throwaway copy on the next port, beside the maintainer's own server, and
# leaves the browser to you.

source("tests/suite/load.R")
load_suite("tests/suite")

args <- commandArgs(trailingOnly = TRUE)
sandbox <- "--sandbox" %in% args
port <- suppressWarnings(as.integer(setdiff(args, "--sandbox")[1]))
if (is.na(port)) port <- review_port() + sandbox
paths <- if (sandbox) sandbox_paths() else suite_paths()
start_review_server(port, open = !sandbox, paths = paths)

# The browser gets the page's files fresh on every load, so the server has to
# keep up with the suite's code too, or the two disagree about the rules. A change
# is loaded once the files have stayed the same for a second.
if (!interactive()) {
  message("Serving until Ctrl+C. Changes to the suite's code load by themselves.")
  tried <- seen <- suite_version()
  repeat {
    for (i in 1:4) httpuv::service(250)
    now <- suite_version()
    if (identical(now, seen) && !identical(now, tried)) {
      tried <- now
      running <- review_server$handle
      problem <- reload_suite()
      if (is.null(problem)) {
        httpuv::stopServer(running)
        start_review_server(port, open = FALSE, paths = paths)
        message("Loaded the suite's new code. Refresh the page.")
      } else {
        message("Still running the old code, because the new code doesn't load: ", problem)
      }
    }
    seen <- now
  }
}
