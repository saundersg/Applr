# Plot a linear model as an interactive 3D surface

`scatter_3d()` draws a fitted [`lm()`](https://rdrr.io/r/stats/lm.html)
as a surface you can turn, over the data it was fitted to. Two numeric
predictors go on the horizontal axes and the response goes up. It is the
3D counterpart of a
[`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md)
plot, and treats the predictors that aren't on an axis the same way:

## Usage

``` r
scatter_3d(
  model,
  n = 50,
  colors = NULL,
  x = NULL,
  y = NULL,
  z = NULL,
  color = NULL,
  predict_vars = list(),
  interval = "none",
  band = FALSE,
  slice = list(),
  slice_color = FALSE,
  surface = TRUE,
  shadow = FALSE,
  shadow_on = NULL,
  label = c("band", "predict_vars"),
  residuals = FALSE,
  back_transform = NULL,
  full_range = FALSE,
  opacity = 0.6,
  subtitle = TRUE,
  ...
)
```

## Arguments

- model:

  A linear model fitted by [`lm()`](https://rdrr.io/r/stats/lm.html)
  with at least two numeric predictors.

- n:

  Number of grid points along each horizontal axis (default 50). Larger
  values give a smoother surface and a larger plot.

- colors:

  Character vector of colors. When the plot is coloured by groups, one
  per group; otherwise a gradient that shades the points from low to
  high, by the response unless `color` says otherwise. By default the
  points are only shaded when `color` is a continuous variable.

- x, y:

  The predictors on the horizontal axes, as formulas in the style of
  [`plotly::plot_ly()`](https://rdrr.io/pkg/plotly/man/plot_ly.html):
  `x = ~wt`. Each may be an expression of one variable, such as
  `x = ~log(disp)`.

- z:

  The response, as a formula. Rarely needed: the model already says.

- color:

  What groups or shades the points, as a formula, such as
  `color = ~factor(cyl)`.

- predict_vars:

  A named list of values at which to hold predictors that aren't on an
  axis, such as `predict_vars = list(hp = 110)`. Several values draw one
  surface per value, labelled with it, and several such variables are
  crossed.

- interval:

  Draw an interval as a fainter closed shape around the surface:
  `"none"` (default), `"confidence"` or `"prediction"`. Cannot be
  combined with `band`.

- band:

  Draw the reach of one predictor as a closed shape between the surfaces
  at each end of its range, each labelled with its value. Takes the same
  values as in
  [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md).
  Raise `opacity` to 1 for a solid, which hides the points inside it.

- slice:

  A named list of values for the predictors on the axes, such as
  `slice = list(hp = 110)`. Each value draws what
  [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md)
  draws in 2D: a line on the surface, or an upright sheet through its
  interval or band. A surface that doesn't reach the value isn't sliced.

- slice_color:

  Colors for the slices: `FALSE` (default) for shades of the surface's
  own, `TRUE` for a different one each, or a vector of colors.

- surface:

  If `FALSE`, leave the surfaces out and keep everything else where it
  was. Useful with `slice` when an axis variable takes only a few
  values, because a surface also fills the gaps between them.

- shadow:

  What casts a shadow on the walls behind the plot: any of `"surface"`,
  `"slice"` and `"point"`, `TRUE` for all of them, or `FALSE` (default)
  for none. A slice's shadow is its
  [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md)
  plot. Shadows stay on their walls when you turn the plot.

- shadow_on:

  The walls that shadows fall on, each named by the two axes it shows,
  in either order. For a plot of `mpg` over `wt` and `hp`, `mpg ~ wt`
  and `mpg ~ hp` are walls and `hp ~ wt` is the floor. Give several as a
  [`list()`](https://rdrr.io/r/base/list.html). By default, the wall
  each slice faces and the floor.

- label:

  What to label on the plot with its value: any of `"slice"`, `"band"`
  and `"predict_vars"`, `TRUE` for all of them, or `FALSE` for none. By
  default slices aren't labelled, because you can read them off their
  axis. What isn't labelled is listed above the plot, and so is a
  predictor held at a single value.

- residuals:

  If `TRUE`, join each point to its own prediction. Needs every
  predictor to be on an axis or pinned by the colour, because otherwise
  the surface isn't the point's own prediction.

- back_transform:

  How to map predictions onto the z-axis when the model's response is
  transformed. Default `NULL` (and `TRUE`) detects it from the formula;
  a one-argument function (e.g. `exp`) or a name (as in
  [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md))
  applies that transformation; `FALSE` shows both the points and the
  surface on the model's own scale.

- full_range:

  If `TRUE`, every surface spans the whole plot instead of stopping at
  its own group's data range.

- opacity:

  How solid the surfaces are, from 0 to 1 (default 0.6).

- subtitle:

  If `TRUE` (default), describe the model above the plot: its equation,
  and the values that aren't labelled on it.

- ...:

  Other spellings of the arguments above: British (`colour`) or plural
  (`slices`, `slice_colors`, `labels`). Anything else is an error.

## Value

A plotly object (an interactive 3D plot). When printed — e.g. at the
console or in RStudio — it renders in the Viewer pane.

## Details

- Variables named in `predict_vars` are held at your chosen values.

- The predictor behind `color` is pinned to each level's own value: one
  surface per level, over that level's own data range.

- Anything left over is *imputed* (mean for numeric, most common value
  for factor/character), with a console message naming the value used.

If you don't choose them, the first two continuous predictors become the
axes, and the first predictor that groups into a few levels
(non-numeric, or numeric with at most five distinct values) becomes the
colour.

A transformed response, as in `lm(log(y) ~ x1 + x2)`, is
back-transformed onto the raw response, so the surface and the points
share one scale.

## See also

[`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md)
for the 2D view of the same model, and
[`autoplot.lm()`](https://saundersg.github.io/Applr/reference/autoplot.lm.md),
whose `type = "3d"` calls this function.

## Examples

``` r
if (interactive()) {
  # Transformed terms graph over their raw predictors
  model <- lm(mpg ~ wt + I(wt^2) + hp, data = mtcars)
  scatter_3d(model, residuals = TRUE)

  # What geom_slice() would draw at hp = 110, where it cuts the surface. Its
  # shadow on the wall is the 2D plot.
  scatter_3d(model, slice = list(hp = 110))
  scatter_3d(model, slice = list(hp = 110), interval = "confidence",
             shadow = c("slice", "point"))

  # A categorical predictor becomes one surface per level
  scatter_3d(lm(Sepal.Length ~ Sepal.Width * Species + Petal.Length, iris))

  # More predictors: hold them, or show the reach of one
  bigger <- lm(mpg ~ wt * qsec + hp, data = mtcars)
  scatter_3d(bigger, x = ~wt, y = ~qsec,
             predict_vars = list(hp = 110))
  scatter_3d(bigger, x = ~wt, y = ~qsec, band = "hp")
}
```
