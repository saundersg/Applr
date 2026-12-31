# The review server's rules: what it serves, and that a decision reaches
# human_decisions.json only as JSON from the page, checked by
# review_transition().

served <- function() {
  paths <- temp_paths()
  dir <- case_copy()
  run_suite(dir, paths)
  agent_decide(id, "approve", "Line follows the points.", paths)
  list(paths = paths, app = test_app(paths, dir), fp = read_state(paths)[[id]]$fingerprint)
}
decide_body <- function(...) jsonlite::toJSON(list(id = id, ...), auto_unbox = TRUE)

test_that("the page, its data and the views are served", {
  s <- served()
  page <- call_app(s$app, "/")
  expect_equal(page$status, 200L)
  expect_match(page$headers[["Content-Type"]], "text/html")
  expect_match(rawToChar(page$body), "/page/app.js", fixed = TRUE)
  expect_equal(call_app(s$app, "/page/app.js")$status, 200L)

  data <- json_body(call_app(s$app, "/api/data"))
  out <- data$outputs[[1]]
  expect_equal(out[c("id", "status", "view", "agent_note")],
               list(id = id, status = "Agent approved", view = "image", agent_note = "Line follows the points."))
  png <- call_app(s$app, out$states[[1]]$url)
  expect_equal(png$headers[["Content-Type"]], "image/png")
  expect_equal(png$body[2:4], charToRaw("PNG"))
  expect_equal(data$cases[[1]]$name, "single_predictor_line")
  expect_match(data$cases[[1]]$heading, "geom_slice() at its simplest", fixed = TRUE)

  form <- json_body(call_app(s$app, "/api/form", query = paste0("?id=", utils::URLencode(id, reserved = TRUE))))
  expect_true(length(form$form) > 10)
  expect_null(form$diff)
})

test_that("R's own KaTeX is served for typesetting LaTeX, and nothing beside it", {
  skip_if_not(file.exists(file.path(katex_dir(), "katex.js")), "R ships no KaTeX here")
  app <- test_app(temp_paths(), case_copy())
  for (f in c("katex.js", "katex.css", "fonts/KaTeX_Main-Regular.woff2")) {
    expect_equal(call_app(app, paste0("/katex/", f))$status, 200L)
  }
  expect_equal(call_app(app, "/katex/../R.css")$status, 404L)
})

test_that("a decision from the page is checked and written to the decisions file", {
  s <- served()
  res <- call_app(s$app, "/api/decide", method = "POST", body = decide_body(decision = "approve", fingerprint = s$fp),
                  origin = "http://127.0.0.1:7654")
  expect_equal(res$status, 200L)
  expect_equal(json_body(res)$status, "Human approved")
  # The page shows this in place of its copy, so it must be what a reload gives.
  expect_equal(json_body(res)$output, json_body(call_app(s$app, "/api/data"))$outputs[[1]])
  expect_equal(read_decisions(s$paths)[[1]]$decision, "approve")
  again <- call_app(s$app, "/api/decide", method = "POST", body = decide_body(decision = "approve", fingerprint = s$fp))
  expect_equal(again$status, 409L)
  expect_length(read_decisions(s$paths), 1)
})

test_that("a rejection without a note, or on a stale page, is refused", {
  s <- served()
  expect_equal(call_app(s$app, "/api/decide", method = "POST",
                        body = decide_body(decision = "reject", note = "", fingerprint = s$fp))$status, 409L)
  expect_equal(call_app(s$app, "/api/decide", method = "POST",
                        body = decide_body(decision = "approve", fingerprint = "000000000000"))$status, 409L)
  expect_false(file.exists(s$paths$decisions))
  ok <- call_app(s$app, "/api/decide", method = "POST",
                 body = decide_body(decision = "reject", note = "Too tight.", fingerprint = s$fp))
  expect_equal(json_body(ok)$status, "Rejected")
})

test_that("only JSON from the page's own origin is accepted", {
  s <- served()
  body <- decide_body(decision = "approve", fingerprint = s$fp)
  expect_equal(call_app(s$app, "/api/decide", method = "POST", body = body,
                        type = "application/x-www-form-urlencoded")$status, 415L)
  expect_equal(call_app(s$app, "/api/decide", method = "POST", body = body,
                        origin = "http://evil.example")$status, 403L)
  expect_equal(call_app(s$app, "/api/decide", method = "POST", body = body,
                        host = "evil.example:7654", origin = "http://evil.example:7654")$status, 403L)
  expect_equal(call_app(s$app, "/api/decide", method = "GET", body = body)$status, 404L)
  expect_false(file.exists(s$paths$decisions))
})

test_that("nothing outside the page and view folders is served", {
  s <- served()
  expect_true(file.exists(s$paths$state))
  expect_equal(call_app(s$app, "/views/../review_state.json")$status, 404L)
  expect_equal(call_app(s$app, "/views/%2e%2e/review_state.json")$status, 404L)
  expect_equal(call_app(s$app, "/page/../store.R")$status, 404L)
  expect_equal(call_app(s$app, "/views/")$status, 404L)
})

test_that("deep links name one output or one page", {
  expect_equal(review_url(id, port = 7000), "http://127.0.0.1:7000/?output=single_predictor_line%2Fplot")
  expect_equal(review_url(view = "overview", port = 7000), "http://127.0.0.1:7000/?view=overview")
})

test_that("a case file is parsed again only when its contents change", {
  file <- tempfile(fileext = ".R")
  reads <- 0
  read <- function(f) { reads <<- reads + 1; readLines(f) }
  writeLines("x <- 1", file)
  expect_equal(once_per_version("test", file, read), "x <- 1")
  expect_equal(once_per_version("test", file, read), "x <- 1")
  expect_equal(reads, 1)
  writeLines("x <- 2", file)
  expect_equal(once_per_version("test", file, read), "x <- 2")
  expect_equal(reads, 2)
})

test_that("a decision in the sandbox leaves the real review state alone", {
  s <- served()
  before <- readLines(s$paths$state)
  copy <- sandbox_paths(s$paths)
  expect_true(file.exists(view_file(copy)))
  human_decide(id, "approve", "", read_state(copy)[[id]]$fingerprint, copy)
  expect_equal(review_records(copy)[[id]]$status, "Human approved")
  expect_false(file.exists(s$paths$decisions))
  expect_equal(readLines(s$paths$state), before)
  expect_false(file.exists(file.path(s$paths$approved, "single_predictor_line__plot.txt")))
})

test_that("reloading picks up new suite code, and keeps the old when it doesn't load", {
  dir <- tempfile("suite")
  dir.create(dir)
  file.copy(list.files(suite_dir, "\\.R$", full.names = TRUE), dir)
  file.copy(file.path(suite_dir, "types"), dir, recursive = TRUE)
  on.exit(reload_suite(suite_dir))
  status <- file.path(dir, "status.R")
  version <- suite_version(dir)

  cat("review_port <- function() 1L\n", file = file.path(dir, "check.R"), append = TRUE)
  expect_false(identical(suite_version(dir), version))
  expect_null(reload_suite(dir))
  expect_equal(get("review_port", globalenv())(), 1L)

  cat("review_port <- function() 2L\nreview_transition <- function(\n", file = status, append = TRUE)
  expect_match(reload_suite(dir), "unexpected end of input")
  expect_equal(get("review_port", globalenv())(), 1L)
  expect_true(exists("static_plot", envir = get("output_types", globalenv())))
})
