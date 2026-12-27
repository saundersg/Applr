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
              checks = "The prediction and each numbered X have a brace underneath with the variable's name.")
judged_output("styles", c(
  prettier = lm_latex(lm(Sepal.Length ~ Sepal.Width * Species, iris)),
  brackets = lm_latex(lm(Sepal.Length ~ Sepal.Width * Species, iris), style = "brackets"),
  raw = lm_latex(lm(Sepal.Length ~ Sepal.Width * Species, iris), style = "raw")
), type = "returned_text",
              title = "LaTeX factor styles",
              checks = "Factor terms are labelled under their braces in the same three styles as lm_equation().")

test_that("With the LaTeX markup taken off, it is exactly lm_equation()'s equation, in every style.", {
  plain <- function(latex) {
    x <- gsub("$$", "", latex, fixed = TRUE)
    x <- sub("\\underbrace{\\hat{Y_i}}_{\\text{Pred. ", "\\text{", x, fixed = TRUE)
    x <- gsub("\\\\underbrace\\{X_\\{[0-9]+i\\}\\}_\\{", "*", x)
    gsub("\\\\text\\{(.*?)\\}\\}", "\\1", x, perl = TRUE)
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

test_that("Known issue: a name with an underscore isn't escaped, so it breaks when typeset.", {
  # KNOWN ISSUE (for_devs/known_issues.Rmd): LaTeX needs \_ inside \text{}.
  # When this fails, the name is escaped: expect \\_ instead.
  capture.output(latex <- lm_latex(lm(mpg ~ wt_lb, transform(mtcars, wt_lb = wt * 1000))))
  expect_match(latex, "\\text{wt_lb}", fixed = TRUE)
})
