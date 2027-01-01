# What a user would see in the console on typing an output's code, for the
# review page. It runs the code the page shows (`user` from case_outputs()),
# because a message can come from any step: adding a layer, or drawing the plot.
# For viewing only: it's saved with the views and never fingerprinted.

# The console text of `code` after `setup`: printed values, messages and
# warnings, in order. Plots are drawn on an unseen device the size of the
# rendered views. Code that stops shows its error, as a console would.
console_text <- function(setup, code) {
  env <- new.env(parent = globalenv())
  old <- options(viewer = function(...) NULL)
  before <- grDevices::dev.cur()
  grDevices::pdf(NULL, width = 8, height = 6)
  on.exit({
    grDevices::dev.off()
    if (before > 1) grDevices::dev.set(before)
    options(old)
  })
  lines <- utils::capture.output(tryCatch(
    withCallingHandlers(
      for (e in parse(text = c(unlist(setup), code), keep.source = FALSE)) {
        value <- withVisible(eval(e, env))
        if (value$visible) print(value$value)
      },
      message = function(m) { cat(conditionMessage(m)); invokeRestart("muffleMessage") },
      warning = function(w) { cat("Warning message:\n", conditionMessage(w), "\n", sep = ""); invokeRestart("muffleWarning") }
    ),
    error = function(e) cat("Error: ", conditionMessage(e), "\n", sep = "")
  ))
  paste(lines, collapse = "\n")
}

console_file <- function(id, paths) file.path(view_dir(id, paths), "console.txt")

# Saves the console text of the inbox outputs among `ids`, all from the case in
# `file`. Returned text has none: what it prints is the output itself.
save_consoles <- function(file, ids, paths) {
  state <- read_state(paths)
  # A case that failed, or has no outputs, is reported under its own name.
  ids <- names(Filter(function(r) output_type(r$type)$inbox, state[intersect(ids, names(state))]))
  if (!length(ids)) return(invisible())
  declared <- once_per_version("case", file, read_case)$outputs
  for (id in ids) {
    user <- declared[[sub("^[^/]*/", "", id)]]$user
    if (is.null(user$code)) next
    dir.create(view_dir(id, paths), showWarnings = FALSE, recursive = TRUE)
    writeLines(enc2utf8(console_text(user$setup, user$code)), console_file(id, paths), useBytes = TRUE)
  }
}

# NULL when none was saved, so the page can tell that from printing nothing.
read_console <- function(id, paths) {
  file <- console_file(id, paths)
  if (!file.exists(file)) return(NULL)
  paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}
