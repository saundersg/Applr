# Sources the suite into the global environment: the core, then every
# registered output type. `dir` is the suite folder, so a copy of the suite
# (as the mutation check makes) loads its own files.
load_suite <- function(dir = "tests/suite") {
  for (f in c("stamp", "memo", "fingerprint", "types", "status", "store", "views", "inventory", "console", "wording", "salvage", "server", "check")) {
    sys.source(file.path(dir, paste0(f, ".R")), envir = globalenv())
  }
  source_output_types(file.path(dir, "types"))
  invisible(dir)
}

# Changes whenever a file load_suite() reads does. Goes by size and time, since
# opening a file to read it can block someone else's write on Windows.
suite_version <- function(dir = "tests/suite") {
  file.info(list.files(c(dir, file.path(dir, "types")), "\\.R$", full.names = TRUE))[c("size", "mtime")]
}

# Loads the suite again over the version in use. If the new code doesn't load,
# puts the old one back and returns the error; NULL when it worked.
reload_suite <- function(dir = "tests/suite") {
  before <- as.list(globalenv(), all.names = TRUE)
  tryCatch({
    sys.source(file.path(dir, "load.R"), envir = globalenv())
    load_suite(dir)
    NULL
  }, error = function(e) {
    list2env(before, globalenv())
    conditionMessage(e)
  })
}
