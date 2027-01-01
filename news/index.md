# Changelog

## Applr 1.1.1

### Bug fixes

- [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md)
  and
  [`slice_2d()`](https://saundersg.github.io/Applr/reference/slice_2d.md)
  back-transform a response wrapped in
  [`I()`](https://rdrr.io/r/base/AsIs.html) or containing parentheses,
  such as `lm(I(1 / mpg) ~ wt)`. A `box_cox(y, lambda)` response is
  back-transformed along the whole line, not only at its first point.
- [`lm_equation()`](https://saundersg.github.io/Applr/reference/lm_equation.md)
  and
  [`lm_latex()`](https://saundersg.github.io/Applr/reference/lm_latex.md)
  write a model with only an intercept as `mpg = 20.1`, without a stray
  `+ *`.
- [`geom_slice_subtitle()`](https://saundersg.github.io/Applr/reference/geom_slice_subtitle.md)
  and
  [`geom_slice_caption()`](https://saundersg.github.io/Applr/reference/geom_slice_caption.md)
  no longer stop with “argument is of length zero” when the theme uses a
  font R’s [`pdf()`](https://rdrr.io/r/grDevices/pdf.html) doesn’t know,
  and no longer split a single held value from its name.
- [`geom_slice_text()`](https://saundersg.github.io/Applr/reference/geom_slice_text.md)
  no longer opens a graphics device when none is open.
- [`scatter_3d()`](https://saundersg.github.io/Applr/reference/scatter_3d.md)
  names itself, not
  [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md),
  when it is given something other than a model.

### Documentation

- The
  [`geom_slice_subtitle()`](https://saundersg.github.io/Applr/reference/geom_slice_subtitle.md)
  help page says to set the theme before adding the subtitle, since the
  text is wrapped when it is added.

## Applr 1.1.0

### Changes to equations

- [`lm_equation()`](https://saundersg.github.io/Applr/reference/lm_equation.md),
  [`lm_latex()`](https://saundersg.github.io/Applr/reference/lm_latex.md)
  and the annotations built on them leave out
  [`I()`](https://rdrr.io/r/base/AsIs.html),
  [`factor()`](https://rdrr.io/r/base/factor.html) and
  [`as.factor()`](https://rdrr.io/r/base/factor.html): `I(wt^2)` reads
  `wt^2` and `factor(cyl)6` reads `(cyl="6")`. Parentheses stay where
  the equation needs them. `style = "raw"` still prints the names
  exactly as R writes them.
- [`lm_latex()`](https://saundersg.github.io/Applr/reference/lm_latex.md)
  typesets powers as superscripts, and escapes characters LaTeX treats
  specially, such as `_`.

### Clearer warnings and errors

- [`geom_slice_subtitle()`](https://saundersg.github.io/Applr/reference/geom_slice_subtitle.md)
  and
  [`geom_slice_caption()`](https://saundersg.github.io/Applr/reference/geom_slice_caption.md)
  warn when their text can’t fit the plot even after wrapping, since a
  cut-off equation can read as a different one.
- [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md)
  stops with an explanation when given more than one color, and points
  to
  [`scale_color_manual()`](https://ggplot2.tidyverse.org/reference/scale_manual.html).

## Applr 1.0.0

CRAN release: 2026-10-22

First stable release. The public API documented here is covered by a
stability promise: renames or removals after 1.0 go through a
deprecation cycle.

### New features

- [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md)
  — full rewrite as a proper ggplot2 `Layer` subclass. Draws slices of a
  fitted `lm` across the plot and its facets, with grouping, faceting,
  automatic back-transformation of transformed responses, multi-value
  `predict_vars` (values crossed into multiple lines), and
  `interval = "confidence"` / `"prediction"` bands.
- [`geom_slice_caption()`](https://saundersg.github.io/Applr/reference/geom_slice_caption.md),
  [`geom_slice_subtitle()`](https://saundersg.github.io/Applr/reference/geom_slice_subtitle.md),
  [`geom_slice_text()`](https://saundersg.github.io/Applr/reference/geom_slice_text.md)
  — annotation helpers that report the model, held values, and line
  labels.
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  method for `lm` objects — scatter +
  `geom_slice(..., interval = "confidence")` +
  [`geom_slice_subtitle()`](https://saundersg.github.io/Applr/reference/geom_slice_subtitle.md)
  in one call, with model summary printed to console for easy
  exploration and iteration.
- [`lm_equation()`](https://saundersg.github.io/Applr/reference/lm_equation.md)
  /
  [`lm_latex()`](https://saundersg.github.io/Applr/reference/lm_latex.md)
  — plain-text and LaTeX model equations, with clearer factor
  formatting.

### Deprecations

- [`geom_fit()`](https://saundersg.github.io/Applr/reference/geom_fit.md)
  — removed; calling it errors with guidance to
  [`geom_slice()`](https://saundersg.github.io/Applr/reference/geom_slice.md).
- [`drawit()`](https://saundersg.github.io/Applr/reference/drawit.md) —
  deprecated in favor of
  [`slice_2d()`](https://saundersg.github.io/Applr/reference/slice_2d.md)
  /
  [`add_slice_2d()`](https://saundersg.github.io/Applr/reference/add_slice_2d.md).
