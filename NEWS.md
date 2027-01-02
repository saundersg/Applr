# Applr 1.3.0

* `scatter_3d()` now takes any model with at least two numeric predictors.
  Predictors off the axes are held (`predict_vars`), drawn as one surface per
  level (`color`), spanned (`band`), or imputed with a message, as in
  `geom_slice()`. Choose variables with plotly-style formulas, such as
  `scatter_3d(model, x = ~wt, y = ~hp, color = ~factor(cyl))`. New arguments:
  `x`, `y`, `z`, `color`, `predict_vars`, `interval`, `band`, `slice`,
  `slice_color`, `surface`, `shadow`, `shadow_on`, `label`, `residuals`,
  `back_transform`, `full_range`, `opacity` and `subtitle`.
* `scatter_3d()`'s points are plain by default, as in the 2D plots, instead of
  shaded blue to yellow by the response. `colors` or a continuous
  `color` shades them.
* `scatter_3d()` draws an interval or a band as a closed shape.
* `scatter_3d()` labels the surfaces of several held values, and the two sides of
  a band, as `geom_slice_text()` labels lines. `label` chooses what is labelled;
  the rest is listed above the plot.
* `scatter_3d(slice = )` draws what `geom_slice()` does at that value: a line, or
  a sheet through an interval or band. `slice_color` colours them.
* `scatter_3d(shadow = )` casts the surfaces, slices or points onto the walls and
  floor. A slice's shadow on the wall is its `geom_slice()` plot.
* `scatter_3d()` also takes British and plural spellings of its arguments, such as
  `colour` and `slices`.
* `scatter_3d()` back-transforms a transformed response, so the surface and the
  points share a scale. Before, `lm(log(y) ~ ...)` drew them on different ones.
* `scatter_3d()`'s default grid is now 50 points per axis instead of 100.
* `autoplot(type = "3d")` passes its `mapping` and `interval` on to
  `scatter_3d()`.

# Applr 1.2.1

No changes to how the package behaves.

* Two README figures show equations as Applr now writes them, without `I()`.
* Internal changes to the test suite and its checks.

# Applr 1.2.0

## New features

* `slice_2d()` and `add_slice_2d()` catch up with `geom_slice()`, and now use
  the same code to work out their lines:
    * Giving a predictor several values, such as `hp = c(100, 200)`, draws one
      line per value.
    * `color = "group"` draws one line per value of that predictor, each in its
      own color, like `aes(color = group)`. `color = "red"` sets the color. `col`
      works the same way.
    * `band` draws a projection band, and `full_range` extends every line
      across the plot.
    * `y_axis` puts an expression of the response, such as `"log(mpg)"`, on the
      y-axis, and lines are drawn correctly on log axes.
    * `predict_vars` takes held values as a list, as in `geom_slice()`.
    * `labels` writes the held values at the end of each line, as
      `geom_slice_text()` does, and `legend` shows which color is which group.
      `labels = "value"` leaves out the predictor's name.
* `slice_2d()` passes any `plot()` argument on to its plot, such as `main`,
  `xlim`, `log`, `pch` or `las`, and warns about arguments nothing uses.

## Changes to slice_2d() and add_slice_2d()

* A factor you don't give a value for is held at its most common level, as in
  `geom_slice()`, not its first. **This can move the line in existing plots.**
  To keep the old line, name the level, such as `Species = "setosa"`.
* Lines are skyblue and slightly thicker by default, as in `geom_slice()`, not
  thin and black. Use `col = "black", lwd = 1` for the old lines. The points
  `slice_2d()` draws are black, not blue.
* Character predictors are supported.
* Back-transforming a response is announced in a message, and a response that
  can't be back-transformed gives a warning.
* The y-axis is tall enough to show the whole line.

# Applr 1.1.1

## Bug fixes

* `geom_slice()` and `slice_2d()` back-transform a response wrapped in `I()` or
  containing parentheses, such as `lm(I(1 / mpg) ~ wt)`. A `box_cox(y, lambda)`
  response is back-transformed along the whole line, not only at its first
  point.
* `lm_equation()` and `lm_latex()` write a model with only an intercept as
  `mpg = 20.1`, without a stray `+ *`.
* `geom_slice_subtitle()` and `geom_slice_caption()` no longer stop with
  "argument is of length zero" when the theme uses a font R's `pdf()` doesn't
  know, and no longer split a single held value from its name.
* `geom_slice_text()` no longer opens a graphics device when none is open.
* `scatter_3d()` names itself, not `geom_slice()`, when it is given something
  other than a model.

## Documentation

* The `geom_slice_subtitle()` help page says to set the theme before adding the
  subtitle, since the text is wrapped when it is added.

# Applr 1.1.0

## Changes to equations

* `lm_equation()`, `lm_latex()` and the annotations built on them leave out
  `I()`, `factor()` and `as.factor()`: `I(wt^2)` reads `wt^2` and
  `factor(cyl)6` reads `(cyl="6")`. Parentheses stay where the equation needs
  them. `style = "raw"` still prints the names exactly as R writes them.
* `lm_latex()` typesets powers as superscripts, and escapes characters LaTeX
  treats specially, such as `_`.

## Clearer warnings and errors

* `geom_slice_subtitle()` and `geom_slice_caption()` warn when their text can't
  fit the plot even after wrapping, since a cut-off equation can read as a
  different one.
* `geom_slice()` stops with an explanation when given more than one color, and
  points to `scale_color_manual()`.

# Applr 1.0.0

First stable release. The public API documented here is covered by a
stability promise: renames or removals after 1.0 go through a deprecation
cycle.

## New features

* `geom_slice()` — full rewrite as a proper ggplot2 `Layer` subclass. Draws
  slices of a fitted `lm` across the plot and its facets, with grouping,
  faceting, automatic back-transformation of transformed responses,
  multi-value `predict_vars` (values crossed into multiple lines), and
  `interval = "confidence"` / `"prediction"` bands.
* `geom_slice_caption()`, `geom_slice_subtitle()`, `geom_slice_text()` —
  annotation helpers that report the model, held values, and line labels.
* `autoplot()` method for `lm` objects — scatter + `geom_slice(..., interval = "confidence")` +
  `geom_slice_subtitle()` in one call, with model summary printed to console
  for easy exploration and iteration.
* `lm_equation()` / `lm_latex()` — plain-text and LaTeX model equations,
  with clearer factor formatting.

## Deprecations

* `geom_fit()` — removed; calling it errors with guidance to `geom_slice()`.
* `drawit()` — deprecated in favor of `slice_2d()` / `add_slice_2d()`.
