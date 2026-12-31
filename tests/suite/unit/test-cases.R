# What the review page reads from case files, without running them.

test_that("each output's purpose and code are read from its case file, with only the setup it depends on", {
  f <- tempfile(fileext = ".R")
  writeLines(c("base <- mtcars", "set.seed(1)", "unused <- 2", "m <- lm(mpg ~ wt, base)",
               "base$w2 <- base$wt^2", "p <- plot_of(m, base)",
               "judged_output('line', p, purpose = 'The plain case.')",
               "raises('warns', function() geom_slice(m), 'warning')",
               "test_that('t', stop('never run'))"), f)
  out <- case_outputs(f)
  expect_named(out, c("line", "warns"))
  expect_equal(out$line$purpose, "The plain case.")
  expect_equal(out$line$code, "judged_output('line', p, purpose = 'The plain case.')")
  expect_equal(unlist(out$line$setup),
               c("base <- mtcars", "set.seed(1)", "m <- lm(mpg ~ wt, base)", "base$w2 <- base$wt^2", "p <- plot_of(m, base)"))
  expect_equal(out$warns$purpose, "")
  expect_equal(unlist(out$warns$setup), c("base <- mtcars", "set.seed(1)", "m <- lm(mpg ~ wt, base)"))
})

test_that("each output's title and user-level code are read, unwrapping function() and splitting examples", {
  f <- tempfile(fileext = ".R")
  writeLines(c("m <- lm(mpg ~ wt, mtcars)", "unused <- 2", "p <- ggplot(mtcars, aes(wt, mpg)) +",
               "        geom_slice(m)",
               "judged_output('line', p, title = 'Plain line', purpose = 'P.')",
               "judged_output('base', function() {", "  plot(mpg ~ wt, mtcars)", "  add_slice_2d(m)",
               "}, type = 'base_graphics')",
               "texts <- c(eq = lm_equation(m),", "           sub = subtitle_of(p + geom_slice_subtitle()))",
               "judged_output('texts', texts, type = 'returned_text')"), f)
  out <- case_outputs(f)
  expect_equal(out$line$title, "Plain line")
  expect_equal(out$line$user$code, "ggplot(mtcars, aes(wt, mpg)) +
  geom_slice(m)")
  expect_equal(unlist(out$line$user$setup), "m <- lm(mpg ~ wt, mtcars)")
  expect_equal(out$base$user$code, "plot(mpg ~ wt, mtcars)
add_slice_2d(m)")
  ex <- out$texts$user$examples
  expect_named(ex, c("eq", "sub"))
  expect_equal(c(ex$eq$reader, ex$eq$code), c("", "lm_equation(m)"))
  expect_equal(c(ex$sub$reader, ex$sub$code), c("subtitle_of", "p + geom_slice_subtitle()"))
  expect_length(ex$sub$setup, 2)
})

test_that("a graphics device the case opens isn't shown as the user's code", {
  f <- tempfile(fileext = ".R")
  writeLines(c("pdf(NULL, width = 8)", "set.seed(1)", "p <- plot_of(mtcars)", "dev.off()",
               "judged_output('p', p + 1, checks = 'C.')"), f)
  expect_equal(unlist(case_outputs(f)$p$user$setup), c("set.seed(1)", "p <- plot_of(mtcars)"))
})

test_that("a case's checks are its outputs' lines, then its tests' descriptions", {
  f <- tempfile(fileext = ".R")
  writeLines(c("test_that('one and one is two', stop('never run'))",
               "judged_output('line', plot_of(mtcars), checks = 'It draws.')"), f)
  found <- case_checks(f)
  expect_equal(vapply(found, `[[`, "", "kind"), c("output", "test"))
  expect_equal(vapply(found, `[[`, "", "text"), c("It draws.", "one and one is two"))
  expect_equal(found[[1]]$output, "line")
  expect_match(found[[2]]$code, "never run")
  writeLines("judged_output('line', plot_of(mtcars), purpose = 'P.')\ntest_that('t', 1)", f)
  expect_length(case_checks(f), 0)
})

test_that("a case using checks has a line for every one of its outputs", {
  for (f in list.files(case_dir, pattern = "^test-case_.*[.]R$", full.names = TRUE)) {
    lines <- vapply(case_outputs(f), `[[`, "", "checks")
    if (any(nzchar(lines))) expect_true(all(nzchar(lines)), label = basename(f))
  }
})

test_that("the case index gives every case file's name, group and opening comment", {
  dir <- tempfile("case"); dir.create(dir)
  writeLines(c("# CASE: b", "# GROUP: autoplot()", "# What b is", "# about.", "", "1"), file.path(dir, "test-case_b.R"))
  writeLines("1", file.path(dir, "test-case_a.R"))
  writeLines("1", file.path(dir, "helper-a.R"))
  idx <- case_index(dir)
  expect_equal(vapply(idx, `[[`, "", "name"), c("a", "b"))
  expect_equal(vapply(idx, `[[`, "", "heading"), c("", "What b is about."))
  expect_equal(vapply(idx, `[[`, "", "group"), c("", "autoplot()"))
})

test_that("every real case opens with a comment saying what it's about", {
  for (case in case_index(case_dir)) expect_true(nzchar(case$heading), label = case$file)
})

test_that("every real case names a group", {
  for (case in case_index(case_dir)) expect_true(nzchar(case$group), label = case$file)
})

test_that("updating the group list adds and drops groups to match the cases, and keeps the order", {
  dir <- tempfile("case"); dir.create(dir)
  add <- function(name, ...) writeLines(c(...), file.path(dir, paste0("test-case_", name, ".R")))
  add("a", "# CASE: a", "# GROUP: autoplot()", "1")
  add("b", "# GROUP: scatter_3d()", "1")
  add("c", "# GROUP: diagnose()")
  add("d", "# A case with no group.", "1")
  file <- file.path(dir, "groups.txt")

  expect_equal(read_case_groups(file), character())
  expect_equal(update_case_groups(dir, file)$added, c("autoplot()", "scatter_3d()", "diagnose()"))

  writeLines(c("scatter_3d()", "gone()", "", "autoplot()"), file)
  g <- update_case_groups(dir, file)
  expect_equal(g$added, "diagnose()")
  expect_equal(g$groups, c("scatter_3d()", "autoplot()", "diagnose()"))
  expect_equal(readLines(file), g$groups)

  expect_equal(update_case_groups(dir, file)$added, character())
})
