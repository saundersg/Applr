# Reading a source file's parse data is slow, and the review page needs it for
# every case and every file in R/. `once_per_version()` keeps what `read(file)`
# returned for as long as the file's contents stay the same, so a page load
# re-reads only files edited since the last one. `what` names the reader;
# `read` must depend on nothing but the file.
file_memo <- new.env()

once_per_version <- function(what, file, read) {
  key <- paste(what, normalizePath(file, winslash = "/"))
  version <- unname(tools::md5sum(file))
  kept <- file_memo[[key]]
  if (is.null(kept) || !identical(kept$version, version)) {
    kept <- list(version = version, value = read(file))
    assign(key, kept, envir = file_memo)
  }
  kept$value
}
