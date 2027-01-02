# Review state, case runner and agent commands. Dev-only.
#
# Layout under `root` (default tests/suite):
#   review_state.json         one record per judged output: the runner's or
#                             agent's status, never a human's
#   human_decisions.json      every human decision; written only by the
#                             review server (server.R)
#   wording_review.json       the maintainer's ticks on the wording page;
#                             written only by the review server (wording.R)
#   case_groups.txt           the overview's groups, in its order (cases.R)
#   forms/<id>.txt            current serialised form
#   forms/approved/<id>.txt   form at the last human approval, for diffs
# Views go to `view_dir` (gitignored) and are for viewing only:
#   <id>/<state>.<ext>, <id>/live.html, approved/<id>/, lib/

suite_paths <- function(root = "tests/suite", view_dir = "tests/output") {
  list(state = file.path(root, "review_state.json"),
       decisions = file.path(root, "human_decisions.json"),
       wording = file.path(root, "wording_review.json"),
       forms = file.path(root, "forms"),
       approved = file.path(root, "forms", "approved"),
       views = view_dir)
}

file_id <- function(id) gsub("/", "__", id, fixed = TRUE)

read_state <- function(paths) {
  if (!file.exists(paths$state)) return(list())
  jsonlite::read_json(paths$state)
}

write_state <- function(state, paths) {
  dir.create(dirname(paths$state), showWarnings = FALSE, recursive = TRUE)
  state <- state[order(names(state))]
  # Read back, `states` is a list, which would be laid out differently
  state <- lapply(state, function(r) { r$states <- unlist(r$states); r })
  write_lf(jsonlite::toJSON(state, pretty = TRUE, auto_unbox = TRUE), paths$state)
}

# Writes LF line endings on every platform, as .gitattributes checks files out.
write_lf <- function(lines, path) {
  con <- file(path, "wb")
  on.exit(close(con))
  writeLines(lines, con, useBytes = TRUE)
}

read_decisions <- function(paths) {
  if (!file.exists(paths$decisions)) return(list())
  tryCatch(jsonlite::read_json(paths$decisions), error = function(e) {
    stop("human_decisions.json is not valid JSON, probably because branches were merged without this clone's git setting.\n",
         "Undo the merge, run `git config merge.conflictStyle diff3`, and merge again.\n",
         conditionMessage(e), call. = FALSE)
  })
}

# The one place an output's review status is worked out (spec: "Review state
# storage"). The latest human decision for the current fingerprint wins;
# otherwise the status is the runner's or agent's. A decision for an older
# fingerprint has no effect.
review_records <- function(paths = suite_paths()) {
  state <- read_state(paths)
  decisions <- read_decisions(paths)
  lapply(stats::setNames(names(state), names(state)), function(id) {
    rec <- state[[id]]
    rec$human_note <- ""
    mine <- Filter(function(d) identical(d$id, id) && identical(d$fingerprint, rec$fingerprint),
                   decisions)
    if (length(mine)) {
      d <- mine[[length(mine)]]
      rec$status <- if (identical(d$decision, "approve")) "Human approved" else "Rejected"
      rec$who <- "human"
      rec$when <- d$when
      rec$human_note <- d$note %||% ""
      if (rec$status == "Rejected") rec$rejection_note <- rec$human_note
    }
    rec
  })
}

write_form <- function(dir, id, form) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  write_lf(form, file.path(dir, paste0(file_id(id), ".txt")))
}

# Runs one case file under testthat. Returns whether every expectation
# passed, plus the judged outputs it declared.
case_name <- function(file) sub("^test-case_?", "", sub("\\.R$", "", basename(file)))

run_case_file <- function(file) {
  registry <- new.env()
  case <- case_name(file)
  old <- options(applr.judged_registry = registry, applr.judged_case = case)
  on.exit(options(old))
  res <- testthat::test_file(file, reporter = "silent", stop_on_failure = FALSE)
  df <- as.data.frame(res)
  bad <- df$failed > 0 | df$error
  failures <- unlist(lapply(res[bad], function(t) {
    msgs <- vapply(Filter(function(e) inherits(e, c("expectation_failure", "expectation_error")),
                          t$results), conditionMessage, "")
    paste0(t$test, ": ", msgs)
  }))
  list(case = case,
       passed = nrow(df) > 0 && !any(bad),
       failures = failures,
       outputs = as.list(registry))
}


# The case files in `dir`, or just the named ones. An unknown name stops before
# anything runs.
case_files <- function(dir, cases = NULL) {
  files <- list.files(dir, pattern = "^test-case_.*\\.R$", full.names = TRUE)
  if (is.null(cases)) return(files)
  known <- case_name(files)
  unknown <- setdiff(cases, known)
  if (length(unknown)) {
    stop("No such case: ", paste(unknown, collapse = ", "),
         "\nCases: ", paste(known, collapse = ", "), call. = FALSE)
  }
  files[known %in% cases]
}

# Runs the cases in `dir` (all, or the named ones) and applies each to the
# review state.
run_suite <- function(dir = "tests/testthat", paths = suite_paths(), cases = NULL) {
  report <- list()
  for (file in case_files(dir, cases)) {
    applied <- apply_case(run_case_file(file), paths)
    # After the views, whose folder rendering clears. Kept up to date for every
    # output, since a message can change while the plot stays the same.
    save_consoles(file, names(applied), paths)
    report <- c(report, applied)
  }
  invisible(report)
}

# Applies one run case to the review state. A case whose expectations fail
# leaves it untouched. Views are rendered only for Unreviewed outputs, when
# their fingerprint is new or their views are missing.
apply_case <- function(r, paths) {
  if (!r$passed) {
    why <- if (length(r$failures)) r$failures else "the case has no expectations"
    lines <- c("FAIL (expectations; review state untouched)",
               paste0("    ", unlist(strsplit(why, "\n", fixed = TRUE))))
    return(stats::setNames(list(paste(lines, collapse = "\n")), r$case))
  }
  # Serialise the whole case before touching state, then write it, so an
  # error in one case never loses or half-applies another's results.
  outs <- tryCatch(lapply(r$outputs, serialise_output), error = function(e) e)
  if (inherits(outs, "error")) {
    return(stats::setNames(list(paste("ERROR serialising:", conditionMessage(outs))), r$case))
  }
  if (!length(outs)) return(stats::setNames(list("passed"), r$case))
  report <- list()
  state <- read_state(paths)
  for (id in names(outs)) {
    out <- outs[[id]]
    old <- state[[id]]
    tr <- review_transition(
      if (is.null(old)) NULL else list(status = old$status, fingerprint = old$fingerprint),
      list(type = "run", fingerprint = out$fingerprint)
    )
    rec <- old %||% list()
    if (tr$reset) {
      rec$agent_note <- ""
      rec$rejection_note <- ""
      rec$who <- "runner"
      rec$when <- now_stamp()
    }
    rec$case <- r$case
    rec$type <- out$type$name
    rec$view <- out$type$view
    rec$states <- names(out$states)
    rec$fingerprint <- tr$fingerprint
    rec$parts <- out$part_hashes
    rec$engine_version <- out$engine_version
    rec$status <- tr$status
    state[[id]] <- rec
    write_form(paths$forms, id, out$form)
    note <- if (tr$reset) " (new fingerprint)" else ""
    if (tr$status == "Unreviewed" && (tr$reset || !views_present(out, id, paths))) {
      err <- tryCatch({ render_views(out, id, paths); NULL }, error = function(e) e)
      if (!is.null(err)) note <- paste0(note, "; views failed: ", conditionMessage(err))
    }
    report[[id]] <- paste0(tr$status, note)
  }
  write_state(state, paths)
  report
}

# What to do after a run: the files to look at for each Unreviewed output it
# left, and whether any case failed.
run_next_steps <- function(report, paths = suite_paths()) {
  look <- intersect(names(report), list_unreviewed(paths))
  files <- lapply(look, function(id) {
    c(paste0("  ", id), paste0("    ", list.files(view_dir(id, paths), full.names = TRUE)))
  })
  list(failed = any(grepl("^(FAIL|ERROR)", unlist(report))),
       lines = if (length(look)) {
         c("Look at each of these, then `suite.R approve <id> \"why it's right\"` or fix it and rerun:",
           unlist(files))
       })
}

# Inbox outputs only: wording is reviewed on its own page by the maintainer.
list_unreviewed <- function(paths = suite_paths()) {
  inbox <- function(r) is.null(r$type) || output_type(r$type)$inbox
  names(Filter(function(r) identical(r$status, "Unreviewed") && inbox(r), review_records(paths)))
}

# Rejected outputs with who rejected them and the note, for the agent fixing
# them. A human's note is read here, since agents never open the decisions.
list_rejected <- function(paths = suite_paths()) {
  rejected <- Filter(function(r) identical(r$status, "Rejected"), review_records(paths))
  lapply(rejected, function(r) list(who = r$who, when = r$when, note = r$rejection_note %||% ""))
}

# Text diff of the current form against the last human-approved one.
diff_output <- function(id, paths = suite_paths()) {
  now <- file.path(paths$forms, paste0(file_id(id), ".txt"))
  before <- file.path(paths$approved, paste0(file_id(id), ".txt"))
  if (!file.exists(now)) stop("No such judged output: ", id, call. = FALSE)
  if (!file.exists(before)) return(c("(no approved version yet)", readLines(now)))
  out <- suppressWarnings(system2("git", c("diff", "--no-index", "--no-color", "--ignore-cr-at-eol", "--",
                                           shQuote(before), shQuote(now)),
                                  stdout = TRUE, stderr = TRUE))
  if (length(out) == 0) "(identical to last approved version)" else out
}

# Agent decision. Only the agent events exist here: it writes review_state.json
# and never the human decisions, so Human approved can't come from it.
agent_decide <- function(id, decision = c("approve", "reject"), note, paths = suite_paths()) {
  decision <- match.arg(decision)
  current <- review_records(paths)[[id]]
  if (is.null(current)) stop("No such judged output: ", id, call. = FALSE)
  tr <- review_transition(list(status = current$status, fingerprint = current$fingerprint),
                          list(type = paste0("agent_", decision), note = note))
  state <- read_state(paths)
  rec <- state[[id]]
  rec$status <- tr$status
  rec$who <- "agent"
  rec$when <- now_stamp()
  if (decision == "approve") {
    rec$agent_note <- note
    rec$rejection_note <- ""
  } else {
    rec$rejection_note <- note
    rec$agent_note <- ""
  }
  state[[id]] <- rec
  write_state(state, paths)
  invisible(rec)
}

# Redraws the views of every inbox output of the named cases, or of all,
# whatever its review status, for a folder that never drew them or whose
# pictures a merge left behind. Writes only views. An output whose fingerprint
# isn't the recorded one is skipped, so a picture always matches the status
# shown beside it. Returns one result per output.
draw_views <- function(dir = "tests/testthat", paths = suite_paths(), cases = NULL) {
  state <- read_state(paths)
  inbox <- Filter(function(rec) output_type(rec$type)$inbox, state)
  files <- case_files(dir, cases)
  report <- list()
  for (file in files[case_name(files) %in% sub("/.*", "", names(inbox))]) {
    r <- run_case_file(file)
    if (!r$passed) report[[r$case]] <- "skipped: its expectations fail"
    for (id in if (r$passed) names(r$outputs)) {
      if (!is.null(state[[id]]) && is.null(inbox[[id]])) next
      report[[id]] <- tryCatch({
        drawn <- serialise_output(r$outputs[[id]])
        if (identical(drawn$fingerprint, state[[id]]$fingerprint)) {
          render_views(drawn, id, paths)
          "drawn"
        } else {
          "skipped: not the recorded output, so use `suite.R run`"
        }
      }, error = function(e) paste("failed:", conditionMessage(e)))
    }
    # After the views, whose folder rendering clears
    save_consoles(file, names(report)[report == "drawn" & startsWith(names(report), paste0(r$case, "/"))], paths)
  }
  report
}

# Recorded outputs their case no longer produces, because they were renamed or
# removed. CI stops on these. `report` is run_suite()'s; a failed case may not
# have reached all its outputs, so its records never count. `cases` are the ones
# that ran, or NULL for all.
leftover_records <- function(report, cases = NULL, paths = suite_paths()) {
  ids <- names(read_state(paths))
  case <- sub("/.*", "", ids)
  failed <- names(report)[grepl("^(FAIL|ERROR)", unlist(report))]
  ids[!ids %in% names(report) & !case %in% failed & (is.null(cases) | case %in% cases)]
}

# Deletes those records with their forms and views, after running the cases to
# be sure nothing produces them. Leaves the human decisions alone. Returns the
# ids deleted and the failed cases it skipped.
prune_records <- function(dir = "tests/testthat", paths = suite_paths(), cases = NULL) {
  recorded <- unique(sub("/.*", "", names(read_state(paths))))
  files <- case_files(dir)
  unknown <- setdiff(cases, c(recorded, case_name(files)))
  if (length(unknown)) stop("No such case: ", paste(unknown, collapse = ", "), call. = FALSE)
  report <- list()
  for (file in files[case_name(files) %in% (cases %||% recorded)]) {
    r <- run_case_file(file)
    found <- if (r$passed) names(r$outputs) else r$case
    report[found] <- if (r$passed) "produced" else "FAIL"
  }
  gone <- leftover_records(report, cases, paths)
  for (id in gone) {
    unlink(file.path(c(paths$forms, paths$approved), paste0(file_id(id), ".txt")))
    unlink(c(view_dir(id, paths), view_dir(id, paths, approved = TRUE)), recursive = TRUE)
  }
  state <- read_state(paths)
  if (length(gone)) write_state(state[setdiff(names(state), gone)], paths)
  list(deleted = gone, skipped = as.character(names(report)[unlist(report) == "FAIL"]))
}

# Keeps an output's current form and views as the last approved version, for
# diffs and the review page's comparison. Called on a human approval.
keep_approved <- function(id, paths) {
  write_form(paths$approved, id,
             readLines(file.path(paths$forms, paste0(file_id(id), ".txt")), warn = FALSE))
  keep_approved_views(id, paths)
}

keep_approved_views <- function(id, paths) {
  from <- view_dir(id, paths)
  to <- view_dir(id, paths, approved = TRUE)
  unlink(to, recursive = TRUE)
  if (!dir.exists(from)) return(invisible())
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(from, full.names = TRUE), to, recursive = TRUE)
  invisible(to)
}

# What the review page shows for each output, or just for those in `ids`.
review_page_data <- function(paths = suite_paths(), ids = NULL) {
  records <- review_records(paths)
  if (!is.null(ids)) records <- records[ids]
  lapply(stats::setNames(names(records), names(records)), function(id) {
    rec <- records[[id]]
    ext <- if (is.null(rec$type)) "png" else output_type(rec$type)$format
    files <- function(approved) {
      f <- file.path(view_dir(id, paths, approved), paste0(unlist(rec$states), ".", ext))
      ifelse(file.exists(f), f, NA_character_)
    }
    live <- file.path(view_dir(id, paths), "live.html")
    approved_form <- file.path(paths$approved, paste0(file_id(id), ".txt"))
    list(
      id = id, case = rec$case, type = rec$type, view = rec$view,
      inbox = is.null(rec$type) || output_type(rec$type)$inbox,
      status = rec$status, who = rec$who, when = rec$when,
      agent_note = rec$agent_note, rejection_note = rec$rejection_note,
      human_note = rec$human_note,
      fingerprint = rec$fingerprint, parts = names(rec$parts),
      states = data.frame(name = unlist(rec$states), file = files(FALSE),
                          approved_file = files(TRUE)),
      live = if (file.exists(live)) live else NA_character_,
      console = read_console(id, paths),
      form = file.path(paths$forms, paste0(file_id(id), ".txt")),
      approved_form = approved_form,
      new = !file.exists(approved_form)
    )
  })
}
