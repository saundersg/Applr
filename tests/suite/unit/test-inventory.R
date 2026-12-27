# The behaviour inventory's format, and the coverage cases declare with
# covers().

write_yaml_lines <- function(lines) {
  f <- tempfile(fileext = ".yml")
  writeLines(lines, f)
  f
}

inventory_lines <- c(
  "functions:",
  "  geom_slice:",
  "    family: layers",
  "    behaviours:",
  "      - id: gs.line",
  "        principle: The line is the prediction.",
  "    edge_cases:",
  "      - id: gs.factor",
  "        principle: Factors are imputed as a level.",
  "        options: [one, two]",
  "        deferred: Package bug.",
  "shared:",
  "  imputation:",
  "    functions: [geom_slice, slice_2d]",
  "    behaviours:",
  "      - id: shared.message",
  "        principle: Each imputed predictor gets a message."
)

test_that("the inventory flattens to one entry per behaviour, with its group and family", {
  inv <- read_inventory(write_yaml_lines(inventory_lines))
  ids <- vapply(inv$entries, `[[`, "", "id")
  expect_equal(ids, c("gs.line", "gs.factor", "shared.message"))
  e <- inv$entries[[2]]
  expect_equal(e[c("group", "family", "kind", "deferred")],
               list(group = "geom_slice", family = "layers", kind = "edge case", deferred = "Package bug."))
  expect_equal(unlist(e$options), c("one", "two"))
  expect_true(inv$entries[[3]]$shared)
  expect_equal(unlist(inv$groups[[2]]$functions), c("geom_slice", "slice_2d"))
})

test_that("an inventory with a reused ID, a missing principle or a bad ID is refused", {
  dup <- c(inventory_lines, "      - id: gs.line", "        principle: Again.")
  expect_error(read_inventory(write_yaml_lines(dup)), "'gs.line' is used more than once")
  nop <- sub("principle: The line is the prediction.", "source: x", inventory_lines, fixed = TRUE)
  expect_error(read_inventory(write_yaml_lines(nop)), "'gs.line' has no principle")
  bad <- sub("id: gs.line", "id: GS Line", inventory_lines, fixed = TRUE)
  expect_error(read_inventory(write_yaml_lines(bad)), "no valid id")
})

test_that("covers() is read from anywhere in a case file, without running it", {
  f <- tempfile(fileext = ".R")
  writeLines(c("covers('gs.line')", "x <- mtcars[, 1]",
               "test_that('t', { covers('shared.message', 'gs.line'); stop('never run') })"), f)
  expect_equal(case_covers(f), c("gs.line", "shared.message"))
})

test_that("each output's purpose and code are read from its case file, with only the setup it depends on", {
  f <- tempfile(fileext = ".R")
  writeLines(c("base <- mtcars", "set.seed(1)", "unused <- 2", "m <- lm(mpg ~ wt, base)",
               "base$w2 <- base$wt^2", "p <- plot_of(m, base)", "covers('gs.line')",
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

test_that("each case gets its family from the first function entry it cites, and unknown IDs are flagged", {
  inv <- read_inventory(write_yaml_lines(inventory_lines))
  dir <- tempfile("case"); dir.create(dir)
  writeLines("covers('shared.message', 'gs.line')", file.path(dir, "test-case_a.R"))
  writeLines("covers('shared.message', 'nope')", file.path(dir, "test-case_b.R"))
  writeLines("1", file.path(dir, "test-case_c.R"))
  idx <- case_index(dir, inv)
  expect_equal(vapply(idx, `[[`, "", "family"), c("layers", "shared behaviours", "not in the inventory"))
  expect_equal(unlist(idx[[2]]$unknown), "nope")
})

test_that("the real inventory parses and every case cites only entries it has", {
  inv <- read_inventory(inventory_path(root))
  idx <- case_index(case_dir, inv)
  for (case in idx) expect_length(case$unknown, 0)
})
