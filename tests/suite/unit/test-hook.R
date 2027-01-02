# Human authority (spec: "Human authority"): agent writes to the decisions
# file are blocked, by a deny rule for file-edit tools and by the hook for
# shell tools, and the agent commands are not.

hook_script <- file.path(root, ".claude", "hooks", "protect_human_decisions.R")

run_hook <- function(tool, input) {
  f <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(list(tool_name = tool, tool_input = input), auto_unbox = TRUE), f)
  processx::run(file.path(R.home("bin"), "Rscript"), hook_script, stdin = f, error_on_status = FALSE)$status
}

test_that("the project settings deny file edits to the decisions file and hook every shell tool", {
  settings <- jsonlite::read_json(file.path(root, ".claude", "settings.json"))
  expect_true("Edit(tests/suite/human_decisions.json)" %in% unlist(settings$permissions$deny))
  hooks <- Filter(function(h) any(grepl("protect_human_decisions.R", unlist(h$hooks), fixed = TRUE)),
                  settings$hooks$PreToolUse)
  expect_length(hooks, 1)
  tools <- strsplit(hooks[[1]]$matcher, "|", fixed = TRUE)[[1]]
  expect_true(all(c("Bash", "PowerShell") %in% tools))
})

test_that("an edit or a shell write to the decisions file is blocked", {
  target <- file.path(root, "tests", "suite", "human_decisions.json")
  expect_equal(run_hook("Edit", list(file_path = target, old_string = "a", new_string = "b")), 2)
  expect_equal(run_hook("Write", list(file_path = target, content = "[]")), 2)
  expect_equal(run_hook("Bash", list(command = "echo '[]' > tests/suite/human_decisions.json")), 2)
  expect_equal(run_hook("PowerShell", list(command = "Set-Content tests\\suite\\Human_Decisions.json '[]'")), 2)
})

test_that("the wording ticks are protected the same way", {
  settings <- jsonlite::read_json(file.path(root, ".claude", "settings.json"))
  expect_true("Edit(tests/suite/wording_review.json)" %in% unlist(settings$permissions$deny))
  target <- file.path(root, "tests", "suite", "wording_review.json")
  expect_equal(run_hook("Write", list(file_path = target, content = "{}")), 2)
  expect_equal(run_hook("Bash", list(command = "echo '{}' > tests/suite/wording_review.json")), 2)
})

test_that("a shell command that only reads the decisions file is allowed", {
  allowed <- function(command) run_hook("Bash", list(command = command)) == 0
  expect_true(allowed("git diff --stat; git diff tests/suite/human_decisions.json | head -400"))
  expect_true(allowed("grep -n 'approve\\|\"reject' tests/suite/human_decisions.json 2>/dev/null | wc -l"))
  expect_false(allowed("cat new.json > tests/suite/human_decisions.json"))
  expect_false(allowed("cat new.json | tee tests/suite/human_decisions.json"))
  expect_false(allowed("cat x; rm tests/suite/human_decisions.json"))
  expect_false(allowed("cat x\nrm tests/suite/human_decisions.json"))
  expect_false(allowed("cat \"$(rm tests/suite/human_decisions.json)\""))
  expect_false(allowed("git diff --output=tests/suite/human_decisions.json"))
  expect_false(allowed("sed -i s/reject/approve/ tests/suite/human_decisions.json"))
})

test_that("the maintainer's decisions can be staged and committed, but not discarded", {
  allowed <- function(command) run_hook("Bash", list(command = command)) == 0
  expect_true(allowed("git add tests/suite/human_decisions.json && git commit -m 'Record review decisions'"))
  expect_true(allowed("echo 'decisions:'; git log --oneline -3 -- tests/suite/human_decisions.json"))
  expect_false(allowed("git checkout -- tests/suite/human_decisions.json"))
  expect_false(allowed("git restore tests/suite/human_decisions.json"))
  expect_false(allowed("git rm tests/suite/human_decisions.json"))
  expect_false(allowed("git add tests/suite/human_decisions.json && rm tests/suite/human_decisions.json"))
})

test_that("the agent commands, and files that only mention the decisions file, are allowed", {
  expect_equal(run_hook("Bash", list(command = "Rscript tests/suite/suite.R approve single_predictor_line/plot \"ok\"")), 0)
  expect_equal(run_hook("Write", list(file_path = file.path(root, "tests", "suite", "store.R"),
                                      content = "# human_decisions.json is written by the server")), 0)
  expect_equal(run_hook("Read", list(file_path = file.path(root, "tests", "suite", "human_decisions.json"))), 0)
})
