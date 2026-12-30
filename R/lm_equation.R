# Resolve `style` to one of the choices, partial matches included. Anything
# match.arg() rejects warns and falls back to the first choice.
check_equation_style <- function(style) {
  choices <- c("prettier", "brackets", "raw")
  tryCatch(match.arg(style, choices), error = function(e) {
    slice_warn(
      what = paste0("`style` must be one of ",
                    paste0('"', choices, '"', collapse = ", "),
                    ", so \"", choices[1], "\" was used."),
      hint = "For example, 'style = \"brackets\"' to label factor terms by level alone."
    )
    choices[1]
  })
}

# Shared core: coefficient values and display names for one fitted lm.
# Built from coef(model), NOT terms(model)'s term.labels — a factor expands
# into one coefficient per non-reference level (g -> gB, gC; x:g -> x:gB, ...),
# so term labels and coefficients don't line up (or even match in length).
# Coefficient names are the design-matrix column names and always align.
# NA coefficients (rank-deficient fits) are dropped: they contribute nothing
# to predictions and "NA*x" is not an equation. zapsmall() rounds
# floating-point residue (an exact fit's 2e-15 intercept) to 0, which would
# otherwise print as noise that differs between platforms.
lm_equation_parts <- function(model, style = c("prettier", "brackets", "raw")) {
  style <- check_equation_style(style)
  co <- coef(model)
  co <- zapsmall(co[!is.na(co)])
  has_intercept <- names(co)[1] == "(Intercept)"
  slopes <- signif(if (has_intercept) co[-1] else co, 3)
  if (style != "raw") {
    names(slopes) <- pretty_coef_names(names(slopes), model, style)
  }
  response <- deparse(formula(model)[[2]])
  if (style != "raw") response <- drop_identity(response, "response")
  list(
    response = response,
    intercept = if (has_intercept) signif(co[[1]], 3),
    slopes = slopes
  )
}

# Rewrite dummy-coefficient names using the factor levels the model was fit
# with: gB -> (g="B") for "prettier", or the shorter gB -> [B] for "brackets".
# Interaction terms are handled per ":"-separated piece, so x:gB ->
# x:(g="B"). factor(...) and I(...) lose the call, and other pieces are left
# untouched.
pretty_coef_names <- function(coef_names, model, style = "prettier") {
  xlevels <- model$xlevels
  rewrite_piece <- function(piece, within) {
    for (var in names(xlevels)) {
      for (lev in xlevels[[var]]) {
        if (piece == paste0(var, lev)) {
          return(if (style == "brackets") {
            paste0("[", lev, "]")
          } else {
            paste0("(", drop_factor_call(var), "=\"", lev, "\")")
          })
        }
      }
    }
    drop_identity(piece, within)
  }
  vapply(coef_names, function(nm) {
    pieces <- strsplit(nm, ":", fixed = TRUE)[[1]]
    within <- if (length(pieces) == 1) "term" else "interaction"
    paste(vapply(pieces, rewrite_piece, character(1), within = within), collapse = ":")
  }, character(1), USE.NAMES = FALSE)
}

# factor(cyl) -> cyl, and the same for as.factor(). The call only tells lm() to
# treat a variable as levels, which (cyl="6") already shows. An expression
# inside keeps parentheses: factor(wt > 3) -> (wt > 3).
drop_factor_call <- function(var) {
  call <- tryCatch(str2lang(var), error = function(e) NULL)
  if (!is.call(call) || !(identical(call[[1]], quote(factor)) || identical(call[[1]], quote(as.factor)))) {
    return(var)
  }
  definition <- if (identical(call[[1]], quote(factor))) base::factor else base::as.factor
  inner <- tryCatch(match.call(definition, call)$x, error = function(e) NULL)
  if (is.null(inner)) return(var)
  text <- paste(deparse(inner, width.cutoff = 500L, backtick = TRUE), collapse = " ")
  operator <- if (is.call(inner)) as.character(inner[[1]])[1] else ""
  if (operator %in% c("", "(") || make.names(operator) == operator) text else paste0("(", text, ")")
}

# I(wt^2) -> wt^2. I() only tells the formula parser to do arithmetic, so it
# means nothing in an equation. The parentheses stay where dropping them would
# change the maths: 3*(wt + hp) is not 3*wt + hp. Inside an interaction a product
# needs them too, (wt * hp):drv, and a response never does. A logical term's
# name ends in TRUE, as in I(wt > 3)TRUE, which is kept.
drop_identity <- function(name, within = c("term", "interaction", "response")) {
  within <- match.arg(within)
  suffix <- if (grepl("^I\\(.*\\)TRUE$", name)) "TRUE" else ""
  call <- tryCatch(str2lang(substr(name, 1, nchar(name) - nchar(suffix))),
                   error = function(e) NULL)
  if (!is.call(call) || !identical(call[[1]], quote(I)) || length(call) != 2) return(name)
  inner <- call[[2]]
  operator <- if (is.call(inner)) as.character(inner[[1]])[1] else ""
  safe <- c("^", "(", if (within == "term") c("*", "/"))
  bare <- within == "response" || make.names(operator) == operator || operator %in% c("", safe)
  text <- paste(deparse(inner, width.cutoff = 500L, backtick = TRUE), collapse = " ")
  paste0(if (bare) text else paste0("(", text, ")"), suffix)
}

# A term or response name as LaTeX: text, with powers as superscripts, so
# wt^2 -> \text{wt}^2. A ^ inside a quoted or bracketed factor level is part of
# the level's name, and "raw" keeps every name as R writes it, so there it
# stays a character.
latex_name <- function(name, style) {
  power <- "\\^(?:-?[0-9.]+|[A-Za-z.][A-Za-z0-9._]*|\\([^()]*\\))"
  literal <- "\"[^\"]*\"|\\[[^]]*\\]"
  tokens <- if (style == "raw") name else
    regmatches(name, gregexpr(paste0(literal, "|", power, "|."), name, perl = TRUE))[[1]]
  is_power <- style != "raw" & grepl(paste0("^", power, "$"), tokens, perl = TRUE)
  runs <- split(seq_along(tokens), cumsum(is_power | c(FALSE, is_power[-length(is_power)])))
  paste(vapply(runs, function(i) {
    if (!is_power[i[1]]) return(paste0("\\text{", escape_latex(paste(tokens[i], collapse = "")), "}"))
    exponent <- gsub("^\\^\\(?|\\)$", "", tokens[i])
    # LaTeX refuses two superscripts in a row, so an empty group parts them.
    base <- if (i[1] > 1 && is_power[i[1] - 1]) "{}" else ""
    if (grepl("^[0-9]$", exponent)) return(paste0(base, "^", exponent))
    if (!grepl("^[-0-9./ ]+$", exponent)) exponent <- paste0("\\text{", escape_latex(exponent), "}")
    paste0(base, "^{", exponent, "}")
  }, character(1)), collapse = "")
}

# Characters LaTeX gives a meaning to, written so they print as themselves in
# \text{}.
escape_latex <- function(x) {
  special <- c("\\" = "\\textbackslash{}", "{" = "\\{", "}" = "\\}", "$" = "\\$",
               "&" = "\\&", "#" = "\\#", "_" = "\\_", "%" = "\\%",
               "^" = "\\textasciicircum{}", "~" = "\\textasciitilde{}")
  chars <- strsplit(x, "", fixed = TRUE)[[1]]
  hit <- chars %in% names(special)
  chars[hit] <- special[chars[hit]]
  paste(chars, collapse = "")
}

# Whether "brackets" still says which factor each term came from. Two factors
# sharing a level "High" would print two `[High]` terms that cannot be told
# apart. The test is on the labels the model actually prints rather than on
# model$xlevels: a level shared only as the reference level of both factors
# never reaches a coefficient, while an interaction can push one level into
# two terms. FALSE too when the styles agree, since a model with no factor
# terms gains nothing by shortening.
brackets_unambiguous <- function(model) {
  co <- coef(model)
  nms <- names(co)[!is.na(co)]
  nms <- setdiff(nms, "(Intercept)")
  if (length(nms) == 0) return(FALSE)
  brief <- pretty_coef_names(nms, model, "brackets")
  if (identical(brief, pretty_coef_names(nms, model, "prettier"))) return(FALSE)
  !anyDuplicated(brief)
}

# The first coefficient the two styles disagree on, written both ways, so a
# message can show what the shortening did rather than describe it.
brackets_example <- function(model) {
  co <- coef(model)
  nms <- setdiff(names(co)[!is.na(co)], "(Intercept)")
  if (length(nms) == 0) return(NULL)
  long <- pretty_coef_names(nms, model, "prettier")
  short <- pretty_coef_names(nms, model, "brackets")
  i <- which(long != short)[1]
  if (is.na(i)) NULL else c(long = long[[i]], short = short[[i]])
}

#' Write out the equation of a linear model
#'
#' Takes a fitted linear model and returns a human-readable equation string
#' showing the relationship between the response variable and predictors.
#' Coefficients are rounded to 3 significant figures for readability. Terms
#' are named as in the fitted coefficients, so factor predictors show one term
#' per dummy level (e.g. `2.1*gB`) and models without an intercept print no
#' intercept. `I()` is left out, so `I(wt^2)` reads `wt^2`; its parentheses
#' stay only where the equation needs them, as in `2.1*(wt + hp)`. `factor()`
#' and `as.factor()` are left out too, so `factor(cyl)` reads `(cyl="6")`.
#'
#' Use it when you want to report or sanity-check a fitted model as an
#' equation rather than a coefficient table — for example when writing up
#' homework or checking which dummy terms a factor produced.
#'
#' @param model A linear model
#' @param style How factor terms are named. `"prettier"` (the default)
#'   spells out the factor name and level (e.g. `4.09*(Species="setosa")`),
#'   `"brackets"` shows the level alone (e.g. `4.09*[setosa]`), and `"raw"`
#'   keeps the design-matrix names (e.g. `4.09*Speciessetosa`), `I()` and
#'   `factor()` included.
#'
#' @return A character string of length 1 containing the fitted equation,
#'   e.g. `"mpg = 30.7 - 0.0248*disp - 0.0245*hp"`.
#'
#' @examples
#' # Simple regression
#' lm_equation(lm(mpg ~ wt, data = mtcars))
#'
#' # Multiple predictors
#' lm_equation(lm(mpg ~ disp + hp, data = mtcars))
#'
#' # Factor predictor: one term per non-reference level, spelled out by default
#' model <- lm(Sepal.Length ~ Sepal.Width + Species, data = iris)
#' lm_equation(model)
#'
#' # `style = "brackets"` shows just the level; `"raw"` keeps design-matrix names
#' lm_equation(model, style = "brackets")
#' lm_equation(model, style = "raw")
#'
#' # Transformed terms and interactions
#' lm_equation(lm(mpg ~ wt + I(wt^2), data = mtcars))
#' lm_equation(lm(Sepal.Length ~ Sepal.Width * Species, data = iris))
#'
#' # No-intercept models print no intercept
#' lm_equation(lm(mpg ~ 0 + wt, data = mtcars))
#'
#' @export
lm_equation <- function(model, style = c("prettier", "brackets", "raw")){
  parts <- lm_equation_parts(model, style = style)
  rhs <- paste0(parts$slopes, "*", names(parts$slopes), collapse = " + ")
  if (!is.null(parts$intercept)) rhs <- paste0(parts$intercept, " + ", rhs)
  # "+ -3*x" reads better as "- 3*x"
  gsub("\\+ -", "- ", paste0(parts$response, " = ", rhs))
}

#' Write out the equation of a linear model in LaTeX format
#'
#' Takes a fitted linear model and generates a properly formatted LaTeX
#' equation suitable for inclusion in R Markdown documents, academic papers,
#' or presentations. The output includes underbrace notation to clearly label
#' predicted values and predictor variables, making it ideal for educational
#' or presentation purposes. Coefficients are rounded to 3 significant
#' figures. Terms are named as in [lm_equation()], with powers typeset as
#' superscripts, and characters LaTeX treats specially, such as `_`, are
#' escaped.
#'
#' Use it when a model needs to appear as typeset math — in an R Markdown
#' chunk with `results = "asis"`, the LaTeX string prints ready to render.
#'
#' @param model A linear model
#' @param style How factor terms are labelled. `"prettier"` (the default)
#'   spells out the factor name and level (e.g. `(Species="setosa")`),
#'   `"brackets"` shows the level alone (e.g. `[setosa]`), and `"raw"` keeps
#'   the design-matrix names (e.g. `Speciessetosa`), `I()` and `factor()`
#'   included.
#'
#' @return A character string of length 1 containing the display-math LaTeX
#'   equation (wrapped in `$$...$$`), printed to the console with `cat()` and
#'   returned invisibly.
#'
#' @examples
#' # Simple regression
#' lm_latex(lm(mpg ~ wt, data = mtcars))
#'
#' # Multiple predictors and a transformed term
#' lm_latex(lm(mpg ~ disp + hp + I(hp^2), data = mtcars))
#'
#' # Factor predictor with interactions, spelled out by default
#' model <- lm(Sepal.Length ~ Sepal.Width * Species, data = iris)
#' lm_latex(model)
#'
#' # `style = "brackets"` shows just the level; `"raw"` keeps design-matrix names
#' lm_latex(model, style = "brackets")
#' lm_latex(model, style = "raw")
#'
#' # Capture the string instead of just printing it
#' eq <- lm_latex(lm(mpg ~ wt, data = mtcars))
#' nchar(eq)
#'
#' @export
lm_latex <- function(model, style = c("prettier", "brackets", "raw")){
  style <- check_equation_style(style)
  parts <- lm_equation_parts(model, style = style)

  # Each coefficient becomes coef*\underbrace{X_{ki}}_{\text{name}}: math
  # notation on top, the term's name labeled underneath.
  x_nums <- paste0("X_{", seq_along(parts$slopes), "i}")
  x_names <- vapply(names(parts$slopes), latex_name, character(1), style = style)
  x_under <- paste0("\\underbrace{", x_nums, "}_{", x_names, "}")
  rhs <- paste0(parts$slopes, x_under, collapse = " + ")
  if (!is.null(parts$intercept)) rhs <- paste0(parts$intercept, " + ", rhs)
  rhs <- gsub("\\+ -", "- ", rhs)

  respon <- paste0("\\underbrace{\\hat{Y_i}}_{",
                   latex_name(paste0("Pred. ", parts$response), style), "}")
  lat_equat <- paste0("$$", respon, " = ", rhs, "$$")

  cat(lat_equat)
  invisible(lat_equat)
}
