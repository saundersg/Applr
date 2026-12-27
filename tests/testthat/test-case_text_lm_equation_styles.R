# CASE: text_lm_equation_styles
# How lm_equation() labels factor terms in each style.

model <- lm(Sepal.Length ~ Sepal.Width * Species, data = iris)
equations <- c(
  prettier = lm_equation(model),
  brackets = lm_equation(model, style = "brackets"),
  raw = lm_equation(model, style = "raw")
)

covers("lm_equation.style", "lm_equation.terms-from-coefficients", "lm_equation.response-and-term-names")

judged_output("equations", equations, type = "returned_text",
              title = "Equation styles",
              checks = "A factor term reads (Species=\"virginica\") by default, [virginica] with \"brackets\", and as R names it with \"raw\".")
judged_output("factor_in_formula", c(
  factor_call = lm_equation(lm(mpg ~ disp + factor(cyl), mtcars)),
  in_an_interaction = lm_equation(lm(mpg ~ wt * as.factor(am), mtcars))
), type = "returned_text",
              title = "Factors made in formulas",
              checks = "A factor made inside the formula keeps its call in the label, such as (factor(cyl)=\"6\").")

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

test_that("The style changes only the labels, never the numbers.", {
  numbers <- function(s) regmatches(s, gregexpr("[+-]? ?[0-9.]+(?=\\*| )", s, perl = TRUE))[[1]]
  expect_length(numbers(equations[["raw"]]), length(coef(model)))
  expect_equal(numbers(equations[["prettier"]]), numbers(equations[["raw"]]))
  expect_equal(numbers(equations[["brackets"]]), numbers(equations[["raw"]]))
})

test_that("A style can be shortened, such as \"b\" for \"brackets\".", {
  expect_equal(lm_equation(model, style = "b"), equations[["brackets"]])
})
