# Claude Code PreToolUse hook (spec: "Human authority"). Blocks any agent
# write to tests/suite/human_decisions.json, which only the review server
# writes: file-edit tools whose target is that file, and shell commands that
# name it, unless they only read. Exit status 2 blocks the tool call and shows
# the message to the agent. A guardrail against careless agents, not a lock.

input <- tryCatch(
  jsonlite::fromJSON(paste(readLines(file("stdin"), warn = FALSE), collapse = "\n"),
                     simplifyVector = FALSE),
  error = function(e) list()
)
tool <- input$tool_name %||% ""
ti <- input$tool_input %||% list()
target <- if (tool %in% c("Bash", "PowerShell")) {
  ti$command
} else if (tool %in% c("Edit", "MultiEdit", "Write", "NotebookEdit")) {
  c(ti$file_path, ti$notebook_path)
}

# TRUE when every command in the line is one known only to read, with nothing
# redirected to a file or run inside another command. Anything unfamiliar counts
# as a write.
only_reads <- function(command) {
  if (grepl("`|\\$\\(|\\\\[\"']", command)) return(FALSE)
  command <- gsub("'[^']*'|\"[^\"]*\"", "text", command)
  command <- gsub("2>(&1|/dev/null|\\$null)", "", command)
  if (grepl("[<>(){}]|--out", command)) return(FALSE)
  parts <- trimws(strsplit(command, "[|&;\n]+")[[1]])
    reader <- "^(cd|ls|cat|head|tail|wc|grep|echo|git (add|commit|diff|log|show|status)|Get-Content|Select-String)( |$)"
  all(grepl(reader, parts[nzchar(parts)]))
}

# wording_review.json (the maintainer's ticks on the wording page) is protected the same way.
if (any(grepl("(human_decisions|wording_review)\\.json", unlist(target), ignore.case = TRUE)) &&
    !(tool %in% c("Bash", "PowerShell") && only_reads(ti$command))) {
  message("Blocked: tests/suite/human_decisions.json and wording_review.json hold the maintainer's own review decisions. ",
          "Only the review server writes it, when the maintainer approves or rejects on the review page. ",
          "Use `Rscript tests/suite/suite.R approve|reject <id> \"<note>\"` for agent decisions, ",
          "and ask the maintainer to review on the page (Rscript tests/suite/review.R). ",
          "Nothing in this command ran, so rerun the rest of it without that file. ",
          "To read one, use the Read tool, or cat, grep or git diff in a command of its own. ",
          "To change another file that mentions one, use the Edit or Write tool.")
  quit(save = "no", status = 2)
}
