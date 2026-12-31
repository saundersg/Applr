# Reads the case files for the review page, without running them: what each
# case is about, what it checks, and the code behind each judged output.

# The comment that opens a case file, without its `#`s.
opening_comment <- function(lines) {
  sub("^#\\s?", "", lines[seq_len(match(FALSE, startsWith(lines, "#"), length(lines) + 1) - 1)])
}

# The group a case file names on its `# GROUP:` line, or "" when it names none.
case_group <- function(lines) {
  head <- opening_comment(lines)
  c(trimws(sub("^GROUP:", "", head[startsWith(head, "GROUP:")])), "")[1]
}

# The suite overview's groups, in its order: case_groups.txt, one per line. The
# case files decide which groups there are; the file only holds the order.
read_case_groups <- function(file) {
  if (!file.exists(file)) return(character())
  groups <- trimws(readLines(file, warn = FALSE, encoding = "UTF-8"))
  unique(groups[nzchar(groups)])
}

# Brings case_groups.txt in line with the case files: adds groups it lacks to
# the bottom, drops those no case names, and keeps the rest in their order.
# Returns the groups, and which are new.
update_case_groups <- function(case_dir, file) {
  files <- list.files(case_dir, pattern = "^test-case_.*\\.R$", full.names = TRUE)
  used <- vapply(files, function(f) case_group(readLines(f, warn = FALSE, encoding = "UTF-8")), "")
  used <- unique(unname(used[nzchar(used)]))
  before <- read_case_groups(file)
  added <- setdiff(used, before)
  groups <- c(intersect(before, used), added)
  if (!identical(groups, before)) writeLines(groups, file, useBytes = TRUE)
  list(groups = groups, added = added)
}

# Each judged output a case file declares, read without running it, keyed by
# name: its `title`, `checks` and `purpose`, the top-level call that declares it
# (`code`), and the top-level lines before that call it depends on (`setup`).
# Those are the definitions of the names it uses, followed back, and the plain
# calls (set.seed()) among them.
#
# `user` is what a reviewer is shown: the code a user would type to get the
# output, from the object's assignment or inline in the declaring call, with
# a function() wrapper dropped, and only the setup that code needs. Returned
# text built as c(name = ..., ...) gives one `examples` entry per element
# instead, each with its own setup; a reader around one (subtitle_of(), ...)
# is named apart from the plot code it reads.
declaring <- c("judged_output", "raises")
text_readers <- c("subtitle_of", "labels_of", "legend_key_of")

case_outputs <- function(file) {
  parsed <- parse(file, keep.source = TRUE)
  exprs <- as.list(parsed)
  src <- vapply(attr(parsed, "srcref"), function(s) paste(as.character(s), collapse = "\n"), "")
  all_pd <- utils::getParseData(parsed)
  top <- all_pd[all_pd$parent == 0, ]
  top <- top$id[order(top$line1, top$col1)]
  pd <- all_pd[all_pd$token != "COMMENT", ]
  pd <- pd[order(pd$line1, pd$col1), ]
  by_parent <- split(seq_len(nrow(pd)), pd$parent)
  kids <- function(id) pd[by_parent[[as.character(id)]] %||% integer(), ]
  text_of <- function(id) utils::getParseText(all_pd, id)
  head_of <- function(e) if (is.call(e) && is.name(e[[1]])) as.character(e[[1]]) else ""
  assigns <- vapply(exprs, function(e) head_of(e) %in% c("<-", "="), TRUE)
  defines <- lapply(seq_along(exprs), function(i) {
    if (!assigns[i]) return(character())
    lhs <- exprs[[i]][[2]]
    while (is.call(lhs)) lhs <- lhs[[2]]
    if (is.name(lhs)) as.character(lhs) else character()
  })
  uses <- lapply(seq_along(exprs), function(i) {
    e <- exprs[[i]]
    all.names(if (assigns[i] && is.name(e[[2]])) e[[3]] else e)
  })
  # Lines such as set.seed(); the graphics device a case opens for its own
  # layout is not the user's code.
  plain <- !assigns &
    !vapply(exprs, head_of, "") %in% c(declaring, "test_that", "pdf", "dev.off")

  setup_for <- function(need, k) {
    keep <- logical(k - 1)
    for (i in rev(seq_len(k - 1))) {
      if (length(intersect(defines[[i]], need))) {
        keep[i] <- TRUE
        need <- union(need, uses[[i]])
      }
    }
    if (any(keep)) keep <- keep | (plain[seq_len(k - 1)] & seq_len(k - 1) < max(which(keep)))
    as.list(src[which(keep)])
  }
  # An expression's source as a user would read it: continuation lines lose
  # the indentation they had inside the case's own call.
  tidy <- function(text) {
    lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
    if (length(lines) > 1) {
      rest <- lines[-1]
      cut <- min(nchar(sub("\\S.*", "",rest[nzchar(trimws(rest))])))
      lines[-1] <- paste0("  ", substring(rest, cut + 1))
    }
    paste(lines, collapse = "\n")
  }
  # The code of an expression, unwrapping function() { ... } to its body.
  code_of <- function(id) {
    k <- kids(id)
    if (nrow(k) && k$token[1] == "FUNCTION") {
      body <- k$id[nrow(k)]
      bk <- kids(body)
      if (bk$token[1] == "'{'") {
        inner <- bk$id[bk$token %in% c("expr", "equal_assign", "expr_or_assign_or_help")]
        return(paste(vapply(inner, function(i) tidy(text_of(i)), ""), collapse = "\n"))
      }
      return(tidy(text_of(body)))
    }
    tidy(text_of(id))
  }
  # The second positional argument of a call: the object of judged_output()
  # and raises().
  object_of <- function(id) {
    k <- kids(id)
    args <- k$id[k$token == "expr" & seq_len(nrow(k)) > 1 &
                   !c(FALSE, head(k$token, -1) == "EQ_SUB")]
    if (length(args) >= 2) args[[2]] else NA
  }
  names_in <- function(code) unique(unlist(lapply(parse(text = code, keep.source = FALSE), all.names)))
  call_name <- function(id) {
    k <- kids(id)
    if (!nrow(k) || k$token[1] != "expr") return("")
    f <- kids(k$id[1])
    if (nrow(f) == 1 && f$token == "SYMBOL_FUNCTION_CALL") f$text else ""
  }
  examples_of <- function(id, k) {
    a <- kids(id)
    subs <- which(a$token == "SYMBOL_SUB")
    lapply(stats::setNames(subs, a$text[subs]), function(j) {
      value <- a$id[j + 2]
      reader <- call_name(value)
      if (reader %in% text_readers) value <- object_of_first(value) else reader <- ""
      code <- code_of(value)
      list(reader = reader, code = code, setup = setup_for(names_in(code), k))
    })
  }
  object_of_first <- function(id) {
    k <- kids(id)
    k$id[k$token == "expr"][2]
  }
  user_view <- function(k) {
    obj <- object_of(top[k])
    if (is.na(obj)) return(list(setup = list(), code = ""))
    d <- k
    ok <- kids(obj)
    if (nrow(ok) == 1 && ok$token == "SYMBOL") {
      d <- Find(function(i) ok$text %in% defines[[i]] && assigns[i] && is.name(exprs[[i]][[2]]),
                rev(seq_len(k - 1)))
      if (is.null(d)) return(list(setup = list(), code = ok$text))
      obj <- kids(top[d])$id[3]
    }
    if (call_name(obj) == "c") return(list(examples = examples_of(obj, d)))
    code <- code_of(obj)
    list(setup = setup_for(names_in(code), d), code = code)
  }

  literal <- function(x) if (is.character(x)) x else ""
  out <- list()
  for (k in seq_along(exprs)) {
    e <- exprs[[k]]
    if (!head_of(e) %in% declaring || length(e) < 2 || !is.character(e[[2]])) next
    out[[e[[2]]]] <- list(title = literal(e$title), checks = literal(e$checks),
                          purpose = literal(e$purpose),
                          setup = setup_for(uses[[k]], k), code = src[k], user = user_view(k))
  }
  out
}

# The numeric cases as a plain-language list: per file, its top comment, and
# per test its `# Title:` line, its test_that() description as the sentence,
# and its code.
case_situations <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  head <- opening_comment(lines)
  head <- head[!grepl("^(CASE|GROUP):", head)]
  parsed <- parse(file, keep.source = TRUE)
  tests <- list()
  for (i in seq_along(parsed)) {
    e <- parsed[[i]]
    if (!is.call(e) || !identical(e[[1]], as.name("test_that"))) next
    first <- attr(parsed, "srcref")[[i]][1]
    above <- if (first > 1) lines[first - 1] else ""
    tests[[length(tests) + 1]] <- list(
      title = if (startsWith(above, "# Title: ")) substring(above, 10) else "",
      sentence = if (is.character(e[[2]])) e[[2]] else "",
      code = paste(as.character(attr(parsed, "srcref")[[i]]), collapse = "\n"))
  }
  list(name = case_name(file), file = basename(file), group = case_group(lines),
       heading = paste(head, collapse = " "), tests = tests)
}

situation_list <- function(case_dir, pattern = "^test-case_num_.*\\.R$") {
  lapply(list.files(case_dir, pattern = pattern, full.names = TRUE),
         function(f) once_per_version("situations", f, case_situations))
}

# What a case checks, for the list on the review page: the `checks` line of
# each judged output, then the description of each test, with its code. Empty
# for a case whose outputs still have a `purpose` instead.
case_checks <- function(file, outputs = case_outputs(file)) {
  outputs <- Filter(function(o) nzchar(o$checks), outputs)
  if (!length(outputs)) return(list())
  c(unname(Map(function(name, o) list(kind = "output", text = o$checks, output = name),
               names(outputs), outputs)),
    lapply(case_situations(file)$tests,
           function(t) list(kind = "test", text = t$sentence, code = t$code)))
}

# Everything case_index() reads from the case file itself.
read_case <- function(file) {
  outputs <- case_outputs(file)
  about <- case_situations(file)
  list(group = about$group, heading = about$heading,
       checks = case_checks(file, outputs), outputs = outputs)
}

# One record per case file, in name order: its group, top comment and checks,
# and what case_outputs() reads of each output.
case_index <- function(case_dir) {
  files <- list.files(case_dir, pattern = "^test-case_.*\\.R$", full.names = TRUE)
  lapply(files, function(f) c(list(name = case_name(f), file = basename(f)), once_per_version("case", f, read_case)))
}
