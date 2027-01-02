# CASE: cond_scatter_3d
# GROUP: scatter_3d()
# scatter_3d()'s refusals, and that a good model builds with no plotly
# warnings.

built <- function(...) function() plotly::plotly_build(scatter_3d(...))

raises("one_predictor", built(lm(mpg ~ wt, mtcars)), "error", "needs two numeric predictors for its axes",
       purpose = "scatter_3d() refuses a one-predictor model, which has no surface to draw.")
raises("three_predictors", built(lm(mpg ~ wt + hp + qsec, mtcars), n = 10), "message", "Value for `qsec` not specified",
       purpose = "A third numeric predictor is held at its mean, announced as geom_slice() does.")
raises("colour_chosen", built(lm(mpg ~ wt + factor(cyl) + hp, mtcars), n = 10), "message", "one surface per level",
       purpose = "scatter_3d() says which predictor it coloured by and how to hold it at one value instead.")
raises("two_response_variables", built(lm(I(mpg + hp) ~ wt + qsec, mtcars)), "error",
       "needs a single response variable",
       purpose = "scatter_3d() refuses a response built from two variables, which has no single z-axis.")
raises("factor_predictor", built(lm(Sepal.Length ~ Sepal.Width + Species, iris)), "error",
       "but the model has 1",
       purpose = "With one numeric predictor and a factor there's no second axis, so scatter_3d() points to geom_slice().")
raises("factor_in_formula", built(lm(mpg ~ wt + factor(cyl), mtcars)), "error",
       "but the model has 1",
       purpose = "A number converted inside the formula, factor(cyl), counts as a factor, so it can't be the second axis.")
raises("axis_not_predictor", built(lm(mpg ~ wt + hp, mtcars), y = ~mpg), "error",
       "The y-axis `mpg` must use one numeric predictor",
       purpose = "Putting the response on y, as in a 2D plot, is refused with a note that it goes on z.")
raises("not_a_formula", built(lm(mpg ~ wt + hp, mtcars), x = wt), "error", "`x` must be a formula",
       purpose = "A variable without its `~` gets an error that shows how to write it.")
raises("held_on_axis", built(lm(mpg ~ wt + hp, mtcars), predict_vars = list(hp = 110), n = 10), "warning",
       "is ignored because it is on an axis",
       purpose = "Holding a predictor that's on an axis is ignored, and the hint offers `slice`.")
raises("slice_not_on_axis", built(lm(mpg ~ wt + hp, mtcars), slice = list(cyl = 6)), "error",
       "`slice` must be a named list",
       purpose = "`slice` only takes the predictors on the axes, and the error names them.")
raises("slice_out_of_range", built(lm(mpg ~ wt + hp, mtcars), slice = list(hp = 900), n = 10), "warning",
       "because no surface reaches it",
       purpose = "A slice beyond the data has no surface to lie on, so none is drawn and the warning gives the range.")
raises("unknown_argument", built(lm(mpg ~ wt + hp, mtcars), slcie = list(hp = 110)), "error", "Did you mean `slice`?",
       purpose = "`...` takes other spellings, so a misspelt argument must be refused, not dropped. The hint gives the nearest name.")
raises("argument_twice", built(lm(mpg ~ wt + hp, mtcars), slice = list(hp = 110), slices = list(hp = 200)), "error",
       "`slice` was given twice",
       purpose = "Two spellings of one argument could disagree, so giving both is refused.")
raises("shadow_unknown", built(lm(mpg ~ wt + hp, mtcars), shadow = "band"), "error", "`shadow` must be TRUE, FALSE, or any of",
       purpose = "`shadow` lists what can cast one.")
raises("shadow_on_not_a_wall", built(lm(mpg ~ wt + hp, mtcars), shadow = TRUE, shadow_on = mpg ~ cyl), "error",
       "`shadow_on` must name walls by the two axes they show",
       purpose = "A wall must be two of the plot's axes, and the hint spells out all three walls.")
raises("shadow_on_without_shadow", built(lm(mpg ~ wt + hp, mtcars), shadow_on = mpg ~ wt, n = 10), "warning",
       "`shadow_on` is ignored",
       purpose = "Choosing a wall casts nothing by itself, and the warning says what to add.")
raises("slice_color_not_a_color", built(lm(mpg ~ wt + hp, mtcars), slice = list(hp = 110), slice_color = "notacolor"), "error",
       "`slice_color` must be TRUE, FALSE, or a vector of colors",
       purpose = "A name R doesn't know as a color is refused by scatter_3d() itself, not by plotly.")
raises("residuals_held", built(lm(mpg ~ wt + hp + qsec, mtcars), predict_vars = list(qsec = 18), residuals = TRUE, n = 10),
       "warning", "Residuals are not drawn",
       purpose = "With a predictor held, the gap to the surface isn't a residual, so none are drawn.")
raises("not_a_model", built(NULL), "error", "needs a fitted model",
       purpose = "scatter_3d(NULL) names scatter_3d() in its error.")
raises("builds_quietly", built(lm(mpg ~ wt + hp, mtcars), n = 10), character(),
       purpose = "A good two-predictor model builds its widget with no plotly warnings.")

test_that("scatter_3d() checks `full_range` as geom_slice() does.", {
  expect_error(scatter_3d(lm(mpg ~ wt + hp, mtcars), full_range = "yes"), "must be TRUE or FALSE")
})
