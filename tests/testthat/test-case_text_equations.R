# CASE: text_equations
# Whether lm_equation() writes the right equation for the model.

covers("lm_equation.format", "lm_equation.terms-from-coefficients",
       "lm_equation.response-and-term-names", "lm_equation.no-intercept",
       "lm_equation.na-and-residue", "lm_equation.intercept-only")

judged_output("simple", c(
  one_predictor = lm_equation(lm(mpg ~ wt, mtcars)),
  two_predictors = lm_equation(lm(mpg ~ disp + hp, mtcars))
), type = "returned_text",
              title = "Basic equations",
              checks = "The response comes first, then the intercept and each coefficient*term, with negative terms written as a minus.")
judged_output("transformed", c(
  log_response = lm_equation(lm(log(mpg) ~ wt + I(wt^2), mtcars)),
  square_root = lm_equation(lm(sqrt(mpg) ~ log(hp), mtcars)),
  interaction = lm_equation(lm(mpg ~ wt * hp, mtcars))
), type = "returned_text",
              title = "Transformed terms",
              checks = "Transformed variables and interactions are named as the formula writes them, such as log(mpg) and wt:hp, but without I(): I(wt^2) reads wt^2.")
judged_output("unusual_models", c(
  no_intercept = lm_equation(lm(mpg ~ 0 + wt, mtcars)),
  repeated_term = lm_equation(lm(mpg ~ wt + I(2 * wt), mtcars)),
  perfect_fit = lm_equation(lm(y ~ x, data.frame(x = 1:5, y = 2 * (1:5))))
), type = "returned_text",
              title = "Unusual models",
              checks = "Unusual models still read cleanly: no intercept, a term R couldn't estimate, and a perfect fit whose intercept is 0.")

test_that("Every coefficient is the model's own, rounded to 3 significant figures.", {
  m <- lm(mpg ~ disp + hp, mtcars)
  co <- signif(coef(m), 3)
  expect_equal(lm_equation(m), paste0("mpg = ", co[[1]], " - ", abs(co[["disp"]]), "*disp - ",
                                      abs(co[["hp"]]), "*hp"))
})

test_that("The response and terms keep the names the formula gives them.", {
  response <- function(f) sub(" = .*", "", lm_equation(lm(f, mtcars)))
  expect_equal(response(1 / mpg ~ wt), "1/mpg")
  expect_equal(response(sqrt(mpg) ~ wt), "sqrt(mpg)")
  expect_equal(response(exp(mpg / 10) ~ wt), "exp(mpg/10)")
  expect_equal(response(mpg^2 ~ wt), "mpg^2")
  expect_match(lm_equation(lm(log(mpg) ~ wt + I(wt^2), mtcars)), "^log\\(mpg\\) = .*\\*wt\\^2$")
  expect_match(lm_equation(lm(mpg ~ wt:hp, mtcars)), "\\*wt:hp$")
  expect_match(lm_equation(lm(mpg ~ I(wt * hp), mtcars)), "\\*wt \\* hp$")
})

test_that("I() is left out, keeping its parentheses only where the equation would be wrong without them.", {
  equation <- function(f, ...) lm_equation(lm(f, mtcars), ...)
  expect_match(equation(mpg ~ I(wt + hp)), "[0-9]\\*\\(wt \\+ hp\\)$")
  expect_match(equation(mpg ~ I((wt - 3)^2)), "[0-9]\\*\\(wt - 3\\)\\^2$")
  expect_match(equation(mpg ~ I(wt^2):hp), "[0-9]\\*wt\\^2:hp$")
  expect_match(equation(mpg ~ I(wt * qsec):hp), "[0-9]\\*\\(wt \\* qsec\\):hp$")
  expect_match(equation(mpg ~ I(wt > 3)), "[0-9]\\*\\(wt > 3\\)TRUE$")
  expect_match(equation(I(mpg + hp) ~ wt), "^mpg \\+ hp = ")
  expect_match(equation(mpg ~ I(wt^2), style = "brackets"), "[0-9]\\*wt\\^2$")
  expect_match(equation(mpg ~ I(wt^2), style = "raw"), "[0-9]\\*I\\(wt\\^2\\)$")
})

test_that("A model without an intercept shows none, terms R couldn't estimate are dropped, and rounding residue shows as 0.", {
  expect_match(lm_equation(lm(mpg ~ 0 + wt, mtcars)), "^mpg = -?[0-9.]+\\*wt$")
  expect_equal(lm_equation(lm(mpg ~ wt + I(2 * wt), mtcars)), lm_equation(lm(mpg ~ wt, mtcars)))
  expect_equal(lm_equation(lm(y ~ x, data.frame(x = 1:5, y = 2 * (1:5)))), "y = 0 + 2*x")
})

test_that("Known bug: a model with only an intercept ends in a stray \"+ *\".", {
  # KNOWN BUG (for_devs/known_issues.Rmd): should be "mpg = 20.1".
  expect_equal(lm_equation(lm(mpg ~ 1, mtcars)), "mpg = 20.1 + *")
})
