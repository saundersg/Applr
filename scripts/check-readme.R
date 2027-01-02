# Fails when README.md and README.Rmd say different things, because one was
# edited without the other. Compares their prose and code but not code output or
# figures, so it needs only base R and never renders. Run from the package root:
#   Rscript scripts/check-readme.R [README.Rmd README.md]

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) args <- c("README.Rmd", "README.md")

# A file's prose, as words, and the code a reader sees, as lines.
read_parts <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (grepl("\\.Rmd$", path) && identical(lines[1], "---")) {
    lines <- lines[-seq_len(which(lines == "---")[2])]
  }
  fence <- grepl("^\\s*```", lines)
  block <- cumsum(fence)
  inside <- block %% 2 == 1 & !fence
  opener <- lines[fence][pmax(block, 1)]
  hidden <- grepl("(include|echo) *= *FALSE", opener)
  code <- trimws(lines[inside & !hidden & grepl("```\\s*\\{?r\\b", opener)])
  prose <- paste(lines[block %% 2 == 0 & !fence], collapse = "\n")
  # Figures appear only in README.md, apart from the logo in the heading.
  prose <- gsub("<img [^>]*README-[^>]*>", " ", prose)
  words <- regmatches(prose, gregexpr("[A-Za-z0-9]+", prose))[[1]]
  list(words = words, code = code[nzchar(code) & !startsWith(code, "#>")])
}

rmd <- read_parts(args[1])
md <- read_parts(args[2])

problems <- c(
  sprintf("code only in %s: %s", args[1], setdiff(rmd$code, md$code)),
  sprintf("code only in %s: %s", args[2], setdiff(md$code, rmd$code))
)
if (!identical(rmd$words, md$words)) {
  n <- min(length(rmd$words), length(md$words))
  at <- c(which(rmd$words[seq_len(n)] != md$words[seq_len(n)]), n + 1)[1]
  near <- function(w) paste(w[seq(max(1, at - 5), min(length(w), at + 5))], collapse = " ")
  problems <- c(problems, sprintf("prose differs, near\n    %s: %s\n    %s: %s",
                                  args[1], near(rmd$words), args[2], near(md$words)))
}
if (length(problems)) {
  cat("README.md doesn't match README.Rmd:\n", paste0("  ", problems, "\n"),
      "Make the change in README.Rmd, then re-render it ",
      "(.claude/skills/readme-is-generated/SKILL.md says how).\n", sep = "")
  quit(status = 1)
}
cat("README.md matches README.Rmd.\n")
