# Human decisions live in their own file, written only by human_decide()
# (the review server). Review status is derived from both files
# (spec: "Review state storage").

agent_approved <- function() {
  paths <- temp_paths()
  dir <- case_copy()
  run_suite(dir, paths)
  agent_decide(id, "approve", "Line follows the points.", paths)
  list(paths = paths, dir = dir, fp = read_state(paths)[[id]]$fingerprint)
}

test_that("a human approval of the current fingerprint makes it Human approved, in the decisions file only", {
  s <- agent_approved()
  human_decide(id, "approve", "", s$fp, s$paths)
  expect_equal(review_records(s$paths)[[id]]$status, "Human approved")
  expect_equal(review_records(s$paths)[[id]]$who, "human")
  expect_equal(read_state(s$paths)[[id]]$status, "Agent approved")
  d <- read_decisions(s$paths)
  expect_length(d, 1)
  expect_equal(d[[1]][c("id", "fingerprint", "decision")], list(id = id, fingerprint = s$fp, decision = "approve"))

  run_suite(s$dir, s$paths)
  expect_equal(review_records(s$paths)[[id]]$status, "Human approved")
  expect_equal(review_page_data(s$paths)[[id]]$status, "Human approved")
})

test_that("a human decision for an old fingerprint has no effect", {
  s <- agent_approved()
  human_decide(id, "approve", "", s$fp, s$paths)
  run_suite(renamed(), s$paths)
  expect_equal(review_records(s$paths)[[id]]$status, "Unreviewed")
  expect_equal(list_unreviewed(s$paths), id)
  expect_length(read_decisions(s$paths), 1)
})

test_that("a human rejection needs a note, sets Rejected and holds against the agent", {
  s <- agent_approved()
  expect_error(human_decide(id, "reject", " ", s$fp, s$paths), class = "review_transition_error")
  expect_false(file.exists(s$paths$decisions))

  human_decide(id, "reject", "Title clipped.", s$fp, s$paths)
  rec <- review_records(s$paths)[[id]]
  expect_equal(c(rec$status, rec$rejection_note, rec$who), c("Rejected", "Title clipped.", "human"))
  expect_error(agent_decide(id, "approve", "fine", s$paths), class = "review_transition_error")
  expect_length(read_decisions(s$paths), 1)
})

test_that("a human can approve what was sent back, without its fingerprint changing", {
  s <- agent_approved()
  human_decide(id, "reject", "Reword the check.", s$fp, s$paths)
  human_decide(id, "approve", "", s$fp, s$paths)
  expect_equal(review_records(s$paths)[[id]]$status, "Human approved")
  expect_length(list_rejected(s$paths), 0)
  expect_length(read_decisions(s$paths), 2)
})

test_that("the human can't decide on an output no agent has approved, or on a stale page", {
  paths <- temp_paths()
  run_suite(case_copy(), paths)
  fp <- read_state(paths)[[id]]$fingerprint
  expect_error(human_decide(id, "approve", "", fp, paths), class = "review_transition_error")
  agent_decide(id, "approve", "ok", paths)
  expect_error(human_decide(id, "approve", "", "000000000000", paths), class = "review_stale_error")
  expect_false(file.exists(paths$decisions))
})

test_that("a human approval keeps that version's form and views for comparison", {
  s <- agent_approved()
  approved_view <- file.path(s$paths$views, "approved", "single_predictor_line__plot", "plot.png")
  approved_form <- file.path(s$paths$approved, "single_predictor_line__plot.txt")
  expect_false(file.exists(approved_view))
  human_decide(id, "approve", "", s$fp, s$paths)
  expect_true(file.exists(approved_view))
  expect_equal(readLines(approved_form), readLines(file.path(s$paths$forms, "single_predictor_line__plot.txt")))

  run_suite(renamed(), s$paths)
  d <- diff_output(id, s$paths)
  expect_true(any(grepl("^-.*Single predictor", d)) && any(grepl("^\\+.*Renamed", d)))
  expect_false(is.na(review_page_data(s$paths)[[id]]$states$approved_file))
})

test_that("a human rejection's note reaches the agent, and changing the case sends it back for review", {
  s <- agent_approved()
  expect_true(review_page_data(s$paths)[[id]]$new)
  human_decide(id, "reject", "Use a factor predictor instead.", s$fp, s$paths)
  r <- list_rejected(s$paths)
  expect_named(r, id)
  expect_equal(r[[id]][c("who", "note")], list(who = "human", note = "Use a factor predictor instead."))

  run_suite(s$dir, s$paths)
  expect_named(list_rejected(s$paths), id)
  run_suite(renamed(), s$paths)
  expect_length(list_rejected(s$paths), 0)
  expect_equal(list_unreviewed(s$paths), id)
})

test_that("an output is new until a human approves it", {
  s <- agent_approved()
  human_decide(id, "approve", "", s$fp, s$paths)
  expect_false(review_page_data(s$paths)[[id]]$new)
})

test_that("a merge with the README's git setting keeps both branches' decisions", {
  skip_if(Sys.which("git") == "")
  decision <- function(id) list(id = id, fingerprint = paste0("f", id), decision = "approve", note = "", when = paste("at", id))
  repo <- withr::local_tempdir()
  paths <- suite_paths(repo)
  save <- function(ids) write_lf(jsonlite::toJSON(lapply(ids, decision), pretty = TRUE, auto_unbox = TRUE), paths$decisions)
  git <- function(...) {
    system2("git", c("-C", shQuote(repo), "-c user.name=t -c user.email=t@t -c core.autocrlf=false", ...),
            stdout = FALSE, stderr = FALSE)
  }
  merged <- function(style) {
    git("checkout -q -B merged ours")
    git("-c", paste0("merge.conflictStyle=", style), "merge -q --no-edit theirs")
    read_decisions(paths)
  }
  git("init -q")
  write_lf(paste(basename(paths$decisions), "merge=union"), file.path(repo, ".gitattributes"))
  save(c("a", "b")); git("add ."); git("commit -q -m base"); git("branch theirs")
  git("checkout -q -b ours"); save(c("a", "b", "o1", "o2")); git("commit -q -a -m ours")
  git("checkout -q theirs"); save(c("a", "b", "t1")); git("commit -q -a -m theirs")

  expect_setequal(vapply(merged("diff3"), `[[`, "", "id"), c("a", "b", "o1", "o2", "t1"))
  expect_error(merged("merge"), "git config merge.conflictStyle diff3", fixed = TRUE)
})

test_that("no agent command writes the decisions file", {
  paths <- temp_paths()
  dir <- case_copy()
  run_suite(dir, paths)
  list_unreviewed(paths)
  list_rejected(paths)
  diff_output(id, paths)
  agent_decide(id, "reject", "Needs a subtitle.", paths)
  run_suite(renamed(), paths)
  agent_decide(id, "approve", "Renamed as asked.", paths)
  expect_false(file.exists(paths$decisions))
})
