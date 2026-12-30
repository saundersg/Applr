# CASE: text_lm_equation_styles
# How lm_equation() labels factor terms in each style.

model <- lm(Sepal.Length ~ Sepal.Width * Species, data = iris)
equations <- c(
  default = lm_equation(model),
  prettier = lm_equation(model, style = "prettier"),
  brackets = lm_equation(model, style = "brackets"),
  raw = lm_equation(model, style = "raw")
)

covers("lm_equation.style", "lm_equation.terms-from-coefficients", "lm_equation.response-and-term-names")

judged_output("equations", equations, type = "returned_text",
              title = "Equation styles",
              checks = "A factor term reads (Species=\"virginica\") with \"prettier\", which is the default, [virginica] with \"brackets\", and as R names it with \"raw\".")
judged_output("factor_in_formula", c(
  prettier = lm_equation(lm(mpg ~ disp + factor(cyl), mtcars), style = "prettier"),
  brackets = lm_equation(lm(mpg ~ disp + factor(cyl), mtcars), style = "brackets"),
  raw = lm_equation(lm(mpg ~ disp + factor(cyl), mtcars), style = "raw"),
  in_an_interaction = lm_equation(lm(mpg ~ wt * as.factor(am), mtcars))
), type = "returned_text",
              title = "Factors made in formulas",
              checks = "A factor made inside the formula is named by its variable, such as (cyl=\"6\"). Only \"raw\" shows the factor() call.")

test_that("Each style labels every level but the baseline, on its own and inside an interaction.", {
  labels <- list(prettier = c('(Species="versicolor")', '(Species="virginica")'),
                 brackets = c("[versicolor]", "[virginica]"),
                 raw = c("Speciesversicolor", "Speciesvirginica"))
  for (style in names(labels)) {
    for (label in labels[[style]]) {
      expect_match(equations[[style]], paste0("*", label), fixed = TRUE)
      expect_match(equations[[style]], paste0("*Sepal.Width:", label), fixed = TRUE)
    }
    expect_false(grepl("setosa", equations[[style]]))
  }
})

test_that("Only \"raw\" shows factor() or as.factor(), whatever is inside the call.", {
  equation <- function(f, ...) lm_equation(lm(f, mtcars), ...)
  expect_match(equation(mpg ~ factor(cyl)), "*(cyl=\"6\")", fixed = TRUE)
  expect_match(equation(mpg ~ factor(cyl), style = "brackets"), "*[6]", fixed = TRUE)
  expect_match(equation(mpg ~ factor(cyl), style = "raw"), "*factor(cyl)6", fixed = TRUE)
  expect_match(equation(mpg ~ wt * as.factor(am)), "*wt:(am=\"1\")", fixed = TRUE)
  expect_match(equation(mpg ~ factor(am, labels = c("auto", "manual"))), "*(am=\"manual\")", fixed = TRUE)
  expect_match(equation(mpg ~ factor(wt > 3)), "*((wt > 3)=\"TRUE\")", fixed = TRUE)
})

test_that("The style changes only the labels, never the numbers.", {
  numbers <- function(s) regmatches(s, gregexpr("[+-]? ?[0-9.]+(?=\\*| )", s, perl = TRUE))[[1]]
  expect_length(numbers(equations[["raw"]]), length(coef(model)))
  expect_equal(numbers(equations[["prettier"]]), numbers(equations[["raw"]]))
  expect_equal(numbers(equations[["brackets"]]), numbers(equations[["raw"]]))
})

test_that("A style can be shortened, such as \"b\" for \"brackets\".", {
  expect_equal(lm_equation(model, style = "b"), equations[["brackets"]])
})
