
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
  dir <- case_copy(c("single_predictor_line", "look_base"))
  run_suite(dir, paths, cases = "look_base")
  expect_equal(unique(dirname(names(read_state(paths)))), "look_base")

  paths <- temp_paths()
  expect_error(run_suite(dir, paths, cases = c("look_base", "nope")), "No such case: nope")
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

test_that("draw redraws an approved output and changes nothing but views", {
  paths <- temp_paths()
  dir <- case_copy()
  run_suite(dir, paths)
  agent_decide(id, "approve", "ok", paths)
  state <- readLines(paths$state)
  writeLines("an old picture", view_file(paths))

  expect_equal(draw_views(dir, paths), stats::setNames(list("drawn"), id))
  expect_equal(dim(png::readPNG(view_file(paths)))[1:2], c(600, 800))
  expect_false(is.null(read_console(id, paths)))
  expect_equal(readLines(paths$state), state)
})

test_that("draw skips an output that isn't the recorded one, and a case that fails", {
  paths <- temp_paths()
  run_suite(case_copy(), paths)
  unlink(view_file(paths))
  expect_match(draw_views(renamed(), paths)[[id]], "^skipped: not the recorded")
  broken <- case_copy(edit = c("geom_slice(model)", "ggplot2::geom_line(ggplot2::aes(y = 0 * x))"))
  expect_match(draw_views(broken, paths)[["single_predictor_line"]], "^skipped: its expectations")
  expect_false(file.exists(view_file(paths)))
  expect_error(draw_views(case_copy(), paths, "nope"), "No such case: nope")
})

test_that("prune deletes only records no case produces, with their forms and views", {
  paths <- temp_paths()
  run_suite(case_copy(), paths)
  old <- "single_predictor_line/old"
  state <- read_state(paths)
  state[[old]] <- state[[id]]
  state[["gone_case/plot"]] <- state[[id]]
  write_state(state, paths)
  write_form(paths$forms, old, "old")
  write_form(paths$approved, old, "old")

  report <- run_suite(case_copy(), paths)
  expect_setequal(leftover_records(report, paths = paths), c(old, "gone_case/plot"))
  expect_equal(leftover_records(report, "single_predictor_line", paths), old)

  expect_equal(prune_records(case_copy(), paths, "single_predictor_line")$deleted, old)
  expect_setequal(names(read_state(paths)), c(id, "gone_case/plot"))
  expect_equal(read_state(paths)[[id]], state[[id]])
  expect_equal(list.files(paths$forms, "[.]txt$", recursive = TRUE), "single_predictor_line__plot.txt")
  expect_true(file.exists(view_file(paths)))

  expect_equal(prune_records(case_copy(), paths)$deleted, "gone_case/plot")
  expect_error(prune_records(case_copy(), paths, "nope"), "No such case: nope")
})

test_that("prune keeps every record of a case that fails", {
  paths <- temp_paths()
  run_suite(case_copy(), paths)
  state <- read_state(paths)
  state[["single_predictor_line/old"]] <- state[[id]]
  write_state(state, paths)
  before <- read_state(paths)
  broken <- case_copy(edit = c("geom_slice(model)", "ggplot2::geom_line(ggplot2::aes(y = 0 * x))"))
  expect_equal(prune_records(broken, paths), list(deleted = character(), skipped = "single_predictor_line"))
  expect_equal(read_state(paths), before)
})

test_that("writing the review state back unchanged gives the same file", {
  paths <- temp_paths()
  write_state(list("a/w" = list(states = c("default", "top")), "b/p" = list(states = "plot")), paths)
  before <- readLines(paths$state)
  write_state(read_state(paths), paths)
  expect_equal(readLines(paths$state), before)
})

test_that("forms and the review state are written with LF line endings", {
  paths <- temp_paths()
  run_suite(case_copy(), paths)
  for (f in c(paths$state, file.path(paths$forms, "single_predictor_line__plot.txt"))) {
    expect_false(as.raw(13) %in% readBin(f, "raw", file.size(f)))
  }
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
