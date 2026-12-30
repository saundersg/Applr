# CASE: text_latex
# Whether lm_latex() writes the same equation as lm_equation(), as LaTeX.

covers("lm_latex.format", "lm_latex.factor-styles", "lm_latex.special-characters",
       "lm_latex.prints-and-returns")

judged_output("simple", c(
  one_predictor = lm_latex(lm(mpg ~ wt, mtcars)),
  two_predictors = lm_latex(lm(mpg ~ disp + hp, mtcars)),
  transformed = lm_latex(lm(log(mpg) ~ wt + I(wt^2), mtcars))
), type = "returned_text",
              title = "Basic LaTeX equations",
              checks = "The prediction and each numbered X have a brace underneath with the variable's name, and powers are superscripts.")
judged_output("styles", c(
  default = lm_latex(lm(Sepal.Length ~ Sepal.Width * Species, iris)),
  prettier = lm_latex(lm(Sepal.Length ~ Sepal.Width * Species, iris), style = "prettier"),
  brackets = lm_latex(lm(Sepal.Length ~ Sepal.Width * Species, iris), style = "brackets"),
  raw = lm_latex(lm(Sepal.Length ~ Sepal.Width * Species, iris), style = "raw")
), type = "returned_text",
              title = "LaTeX factor styles",
              checks = "Factor terms are labelled under their braces in the same three styles as lm_equation(), and \"prettier\" is the default.")

test_that("With the LaTeX markup taken off, it is exactly lm_equation()'s equation, in every style.", {
  plain <- function(latex) {
    x <- gsub("$$", "", latex, fixed = TRUE)
    x <- gsub("\\textasciicircum{}", "^", x, fixed = TRUE)
    x <- sub("\\underbrace{\\hat{Y_i}}_{\\text{Pred. ", "\\text{", x, fixed = TRUE)
    x <- gsub("\\\\underbrace\\{X_\\{[0-9]+i\\}\\}_\\{", "*", x)
    gsub("\\\\text\\{|\\}", "", x)
  }
  models <- list(lm(mpg ~ wt, mtcars), lm(mpg ~ disp + hp, mtcars), lm(log(mpg) ~ wt + I(wt^2), mtcars),
                 lm(mpg ~ 0 + wt, mtcars), lm(mpg ~ wt + I(2 * wt), mtcars),
                 lm(mpg ~ disp + factor(cyl), mtcars), lm(Sepal.Length ~ Sepal.Width * Species, iris))
  capture.output(for (m in models) for (style in c("prettier", "brackets", "raw")) {
    expect_equal(plain(lm_latex(m, style)), lm_equation(m, style))
  })
})

test_that("The X's are numbered 1, 2, 3 in order, and the whole equation sits between $$ marks.", {
  capture.output(latex <- lm_latex(lm(Sepal.Length ~ Sepal.Width * Species, iris)))
  expect_equal(regmatches(latex, gregexpr("X_\\{[0-9]+i\\}", latex))[[1]], paste0("X_{", 1:5, "i}"))
  expect_match(latex, "^\\$\\$[^$]*\\$\\$$")
})

test_that("The equation is printed, and also returned without printing twice.", {
  out <- capture.output(v <- withVisible(lm_latex(lm(mpg ~ wt, mtcars))))
  expect_false(v$visible)
  expect_equal(out, v$value)
})

test_that("A power is typeset as a superscript, in terms, interactions and the response.", {
  latex <- function(f, ...) { capture.output(x <- lm_latex(lm(f, mtcars), ...)); x }
  expect_match(latex(mpg ~ wt + I(wt^2)), "_{\\text{wt}^2}$$", fixed = TRUE)
  expect_match(latex(mpg ~ I(wt^2):hp), "_{\\text{wt}^2\\text{:hp}}$$", fixed = TRUE)
  expect_match(latex(mpg ~ I(wt^0.5)), "_{\\text{wt}^{0.5}}$$", fixed = TRUE)
  expect_match(latex(mpg ~ I(wt^(1 / 3))), "_{\\text{wt}^{1/3}}$$", fixed = TRUE)
  expect_match(latex(mpg ~ I(wt^2^2)), "_{\\text{wt}^2{}^2}$$", fixed = TRUE)
  expect_match(latex(mpg^2 ~ wt), "_{\\text{Pred. mpg}^2}", fixed = TRUE)
})

test_that("Characters LaTeX treats specially are escaped, so they print as themselves.", {
  d <- transform(mtcars, wt_lb = wt * 1000, g = rep(c("a", "b^2", "c%"), length.out = 32))
  latex <- function(f, ...) { capture.output(x <- lm_latex(lm(f, d), ...)); x }
  expect_match(latex(mpg ~ wt_lb), "\\text{wt\\_lb}", fixed = TRUE)
  expect_match(latex(mpg ~ g), "\\text{(g=\"b\\textasciicircum{}2\")}", fixed = TRUE)
  expect_match(latex(mpg ~ g, style = "brackets"), "\\text{[c\\%]}", fixed = TRUE)
  expect_match(latex(mpg ~ I(wt^2), style = "raw"), "\\text{I(wt\\textasciicircum{}2)}", fixed = TRUE)
})
