
test_that("running records Unreviewed, unchanged re-runs keep status, changes reset it", {
  paths <- temp_paths()
  dir <- case_copy()
  run_suite(dir, paths)
  rec <- read_state(paths)[[id]]
  expect_equal(rec$status, "Unreviewed")
  expect_equal(c(rec$case, rec$type, rec$view), c("single_predictor_line", "static_plot", "image"))
  expect_true(file.exists(view_file(paths)))
  expect_match(rec$engine_version, "^[0-9.]+$")

  agent_decide(id, "approve", "Line follows the points.", paths)
  expect_equal(read_state(paths)[[id]]$status, "Agent approved")

  run_suite(dir, paths)
  expect_equal(read_state(paths)[[id]]$status, "Agent approved")

  run_suite(renamed(), paths)
  expect_equal(read_state(paths)[[id]]$status, "Unreviewed")
  expect_equal(read_state(paths)[[id]]$agent_note, "")
})

test_that("only the named cases run, and an unknown name runs nothing", {
  paths <- temp_paths()
  dir <- case_copy(c("single_predictor_line", "base_slice_2d"))
  run_suite(dir, paths, cases = "base_slice_2d")
  expect_equal(names(read_state(paths)), "base_slice_2d/plot")

  paths <- temp_paths()
  expect_error(run_suite(dir, paths, cases = c("base_slice_2d", "nope")), "No such case: nope")
  expect_equal(read_state(paths), list())
})

test_that("views are rendered for Unreviewed outputs only", {
  paths <- temp_paths()
  dir <- case_copy()
  run_suite(dir, paths)
  unlink(view_file(paths))
  run_suite(dir, paths)
  expect_true(file.exists(view_file(paths)))

  agent_decide(id, "approve", "ok", paths)
  unlink(view_file(paths))
  run_suite(dir, paths)
  expect_false(file.exists(view_file(paths)))
})

test_that("a run names the files to look at for Unreviewed outputs only", {
  paths <- temp_paths()
  dir <- case_copy()
  nxt <- run_next_steps(run_suite(dir, paths), paths)
  expect_false(nxt$failed)
  expect_true(any(grepl(basename(view_file(paths)), nxt$lines, fixed = TRUE)))

  agent_decide(id, "approve", "ok", paths)
  expect_null(run_next_steps(run_suite(dir, paths), paths)$lines)
})

test_that("list and diff work; approval requires a note and rejection stores it", {
  paths <- temp_paths()
  run_suite(case_copy(), paths)
  expect_equal(list_unreviewed(paths), id)
  expect_match(diff_output(id, paths)[1], "no approved version")

  expect_error(agent_decide(id, "approve", "", paths), class = "review_transition_error")
  expect_equal(read_state(paths)[[id]]$status, "Unreviewed")
  agent_decide(id, "approve", "ok", paths)
  expect_equal(list_unreviewed(paths), character())

  # Only a human approval sets the version diffs are taken against.
  run_suite(renamed(), paths)
  expect_match(diff_output(id, paths)[1], "no approved version")

  agent_decide(id, "reject", "Title wrong.", paths)
  rec <- read_state(paths)[[id]]
  expect_equal(c(rec$status, rec$rejection_note, rec$who), c("Rejected", "Title wrong.", "agent"))
})

test_that("an agent's decisions never write Human approved", {
  paths <- temp_paths()
  run_suite(case_copy(), paths)
  agent_decide(id, "approve", "ok", paths)
  expect_equal(read_state(paths)[[id]]$status, "Agent approved")
  expect_error(agent_decide(id, "approve", "again", paths), class = "review_transition_error")
  expect_equal(read_state(paths)[[id]]$status, "Agent approved")
})

test_that("breaking the line fails the expectation and leaves review state untouched", {
  paths <- temp_paths()
  run_suite(case_copy(), paths)
  before <- read_state(paths)

  broken <- case_copy(edit = c("geom_slice(model)", "ggplot2::geom_line(ggplot2::aes(y = 0 * x))"))
  report <- run_suite(broken, paths)
  expect_match(report[["single_predictor_line"]], "^FAIL.*\n    .*not equal|^FAIL.*\n    .*[Ee]xpected")
  expect_true(run_next_steps(report, paths)$failed)
  expect_equal(read_state(paths), before)
})

test_that("a case with no expectations does not count as passed", {
  dir <- tempfile("case"); dir.create(dir)
  file.copy(file.path(case_dir, "helper-judged.R"), dir)
  writeLines("judged_output('plot', ggplot2::ggplot())", file.path(dir, "test-case_empty.R"))
  paths <- temp_paths()
  report <- run_suite(dir, paths)
  expect_match(report[["empty"]], "^FAIL")
  expect_false(file.exists(paths$state))
})

test_that("an error while serialising one case leaves the others' results intact", {
  dir <- case_copy()
  writeLines(c("judged_output('bad', ggplot2::ggplot() + ggplot2::geom_point(ggplot2::aes(nope)))",
               "test_that('ok', expect_true(TRUE))"),
             file.path(dir, "test-case_zz_bad.R"))
  paths <- temp_paths()
  report <- run_suite(dir, paths)
  expect_match(report[["zz_bad"]], "^ERROR")
  expect_equal(report[[id]], "Unreviewed (new fingerprint)")
  expect_named(read_state(paths), id)
})

test_that("the console text has what each step prints, in order, with warnings and errors", {
  expect_equal(console_text(list("x <- 2"), "message('one')\nx\nwarning('three')"),
               "one\n[1] 2\nWarning message:\nthree")
  expect_equal(console_text(list(), "x <- 1"), "")
  expect_equal(console_text(list(), "stop('no')"), "Error: no")
})

test_that("a run records the console text without touching the fingerprint, even once approved", {
  paths <- temp_paths()
  run_suite(case_copy(), paths)
  before <- read_state(paths)[[id]]$fingerprint
  expect_false(is.null(review_page_data(paths)[[id]]$console))
  agent_decide(id, "approve", "ok", paths)

  unlink(console_file(id, paths))
  run_suite(case_copy(), paths)
  expect_false(is.null(read_console(id, paths)))
  expect_equal(read_state(paths)[[id]][c("fingerprint", "status")],
               list(fingerprint = before, status = "Agent approved"))
})
