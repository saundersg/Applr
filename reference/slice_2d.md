# 2D Slicer

Take a linear model and display a 2D slice in base R. This function
creates a new plot comparing the response y variable with one predictor
x variable and displaying a linear model line with all other predictor
variables held at constant values. For unspecified variables, the x_axis
is assumed to be the first predictor in the model and all other
variables are imputed (mean for numeric, most common value for factor or
character), as in
[`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md).

## Usage

``` r
slice_2d(
  model,
  x_axis = NULL,
  n = 100,
  caption = TRUE,
  back_transform = TRUE,
  interval = "none",
  ...,
  predict_vars = list(),
  color = NULL,
  band = FALSE,
  full_range = FALSE,
  y_axis = NULL,
  labels = TRUE,
  legend = TRUE,
  xaxis = NULL
)
```

## Arguments

- model:

  A linear model

- x_axis:

  A non-required specification of the x-axis variable; default is the
  first x var in the lm. May also be an expression of the model's
  predictors, such as `x_axis = "x * x_pos"`, in which case predictions
  are made at the model's own data points and placed at the expression's
  value.

- n:

  Number of points along each line; default is 100

- caption:

  Boolean to include caption with values of predictor variables not
  shown in the chart, TRUE by default

- back_transform:

  How to map predictions onto the y-axis when the model's response is
  transformed. Default `TRUE` auto-detects from the model formula (and
  says so in a message); `FALSE` turns back-transformation off; a
  one-argument function (e.g. `exp`) or a name (`"log"`, `"log10"`,
  `"log2"`, `"sqrt"`, `"exp"`, `"inverse"`) applies that transformation.

- interval:

  Draw a shaded band around each line: `"none"` (default), or
  `"confidence"` / `"prediction"` for the corresponding
  [`predict.lm()`](https://rdrr.io/r/stats/predict.lm.html) interval.
  Cannot be combined with `band`.

- ...:

  Values to hold predictors at, such as `hp = 110`, and graphical
  parameters for the lines (`col`, `lty`, `lwd`, etc.). Giving a
  predictor several values draws one line per value, and several such
  predictors are crossed: `hp = c(100, 200), wt = c(2, 3)` draws 4
  lines. Lines look alike unless you style them: give `col`, `lty` or
  `lwd` several values to style them one by one; with groups, `col`
  takes one color per group. Everything else goes to
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html), such as
  `main`, `xlab`, `ylim`, `log`, `pch`, `cex` or `las`. (To color the
  points, draw them with
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and use
  [`add_slice_2d()`](https://saundersg.github.io/Applr/reference/add_slice_2d.md).)

- predict_vars:

  A named list of values to hold predictors at, as in
  [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md).
  The same as naming them in `...`, but also works for a predictor that
  shares its name with an argument, such as `n`.

- color:

  The name of one predictor to group by, or a color. A predictor, such
  as `color = "drv"`, draws one line per value of it, in its own color,
  each spanning its own group's data, and colors the points to match. It
  is the same as `aes(color = drv)` with
  [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md).
  A color, such as `color = "red"`, sets the lines' color. The default
  is `"skyblue"`, as in
  [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md).
  `col` works the same way.

- band:

  Draw a *projection band*, two edge lines with shading between them,
  instead of a single line. `band = "variable"` spans that predictor:
  between the values you hold it at (e.g. `hp = c(100, 200)`), or its
  range in the data when you give none. `band = TRUE` infers the
  variable: the one given several values, or the single predictor not
  otherwise shown.

- full_range:

  If `TRUE`, every line spans the plot's whole x range instead of
  stopping at its own group's data. Has no effect when `x_axis` is an
  expression.

- y_axis:

  What the y-axis shows: `NULL` (default) for the response variable
  itself, or an expression of it such as `"log(mpg)"`.

- labels:

  If `TRUE`, write the held values at the right end of each line when a
  predictor has several, as
  [`geom_slice_text()`](https://saundersg.github.io/Applr/reference/geom_slice_text.md)
  does. `"value"` leaves out the predictor's name: `75`, not `hp: 75`.
  The x-axis is widened to fit them. Default `TRUE`.

- legend:

  A legend for the groups, if there are any. `TRUE` puts it in the
  emptiest corner, a position such as `"topright"` puts it there, and
  `FALSE` leaves it out. Default `TRUE`.

- xaxis:

  Deprecated; use `x_axis` instead.

## Value

A 2D graph of a sliced model

## See also

[`add_slice_2d()`](https://saundersg.github.io/Applr/reference/add_slice_2d.md)
to add slices to a plot you already have, such as the panels of
`par(mfrow = )`;
[`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md)
for the ggplot2 version.

## Examples

``` r
model <- lm(log(mpg) ~ disp + hp, data = mtcars)
slice_2d(model)
#> X-axis not specified - Used first x variable as x-axis
#>     To specify, use 'x_axis = "var_name"' such as 'x_axis = "disp"'
#> Value for `hp` not specified - Used mean: 146.7
#>     To choose a slice, use 'predict_vars = list(hp = 146.7)'.
#> Predictions of `log(mpg)` were back-transformed to match the `mpg` axis.
#>     To turn this off, use 'back_transform = FALSE'.


# Choose the x-axis, hold disp at a value, and style the line
slice_2d(model, x_axis = "hp", disp = 250, n = 150, col = "blue", lwd = 2)
#> Predictions of `log(mpg)` were back-transformed to match the `mpg` axis.
#>     To turn this off, use 'back_transform = FALSE'.


# With a 95% confidence band around the line
slice_2d(model, interval = "confidence")
#> X-axis not specified - Used first x variable as x-axis
#>     To specify, use 'x_axis = "var_name"' such as 'x_axis = "disp"'
#> Value for `hp` not specified - Used mean: 146.7
#>     To choose a slice, use 'predict_vars = list(hp = 146.7)'.
#> Predictions of `log(mpg)` were back-transformed to match the `mpg` axis.
#>     To turn this off, use 'back_transform = FALSE'.


# Several values draw one line each, labeled with its value
slice_2d(model, x_axis = "disp", hp = c(75, 150, 300))
#> Predictions of `log(mpg)` were back-transformed to match the `mpg` axis.
#>     To turn this off, use 'back_transform = FALSE'.

# ... or the same, spelled as in geom_slice()
slice_2d(model, x_axis = "disp", predict_vars = list(hp = c(75, 150, 300)))
#> Predictions of `log(mpg)` were back-transformed to match the `mpg` axis.
#>     To turn this off, use 'back_transform = FALSE'.

# A projection band shows the reach of a predictor
slice_2d(model, x_axis = "disp", band = "hp", hp = c(75, 300))
#> Predictions of `log(mpg)` were back-transformed to match the `mpg` axis.
#>     To turn this off, use 'back_transform = FALSE'.


# One line and color per group
iris_model <- lm(Sepal.Length ~ Petal.Length * Species, data = iris)
slice_2d(iris_model, x_axis = "Petal.Length", color = "Species")


# On a log axis, or with the response itself logged
slice_2d(model, x_axis = "disp", log = "x")
#> Value for `hp` not specified - Used mean: 146.7
#>     To choose a slice, use 'predict_vars = list(hp = 146.7)'.
#> Predictions of `log(mpg)` were back-transformed to match the `mpg` axis.
#>     To turn this off, use 'back_transform = FALSE'.

slice_2d(model, x_axis = "disp", y_axis = "log(mpg)")
#> Value for `hp` not specified - Used mean: 146.7
#>     To choose a slice, use 'predict_vars = list(hp = 146.7)'.

```
