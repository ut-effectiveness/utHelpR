# Claude Code PreToolUse hook: blocks any tool call that touches a path listed in
# the project's .aiignore, or a shell command containing a "cmd:" entry.
#
# Installed by utHelpR::use_ai_guardrails(). Runs with Rscript on Mac, Windows and
# Linux. Claude Code sends the tool call as JSON on stdin; exiting with status 2
# blocks the call, and the message written to stderr is shown to Claude.
#
# It reads .aiignore every time it runs, so edits take effect immediately.

block <- function(msg) {
  cat(msg, "\n", file = stderr(), sep = "")
  quit(save = "no", status = 2)
}

allow <- function() quit(save = "no", status = 0)

# Fail closed: if anything in this script errors, block the action instead of
# letting it through (Claude Code treats a crashed hook as "allow").
options(error = function() {
  cat("Blocked: the .aiignore check failed with an error, so this action could not be ",
      "checked. Ask the user to look at .claude/hooks/check_aiignore.R.\n",
      file = stderr(), sep = "")
  quit(save = "no", status = 2)
})

input_txt <- paste(readLines(file("stdin"), warn = FALSE), collapse = "\n")
if (!nzchar(trimws(input_txt))) allow()

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  block(paste(
    "Blocked: the .aiignore check needs the R package 'jsonlite', which is not installed,",
    "so this action could not be checked. Ask the user to run install.packages('jsonlite')."
  ))
}

input <- tryCatch(jsonlite::fromJSON(input_txt, simplifyVector = FALSE),
                  error = function(e) NULL)
if (is.null(input)) allow()

project_dir <- Sys.getenv("CLAUDE_PROJECT_DIR")
if (!nzchar(project_dir)) project_dir <- if (!is.null(input$cwd)) input$cwd else getwd()

aiignore_file <- file.path(project_dir, ".aiignore")
if (!file.exists(aiignore_file)) allow()

# ---- Read .aiignore ----------------------------------------------------------
lines <- trimws(readLines(aiignore_file, warn = FALSE))
lines <- lines[nzchar(lines) & !startsWith(lines, "#")]

is_cmd       <- grepl("^cmd:", lines, ignore.case = TRUE)
cmd_terms    <- trimws(sub("^cmd:", "", lines[is_cmd], ignore.case = TRUE))
cmd_terms    <- cmd_terms[nzchar(cmd_terms)]
path_globs   <- lines[!is_cmd & !startsWith(lines, "!")]   # negations aren't supported here

# ---- Turn a .gitignore-style pattern into a regex that finds it inside text ---
glob_to_regex <- function(p) {
  dir_only <- grepl("/$", p)
  p <- sub("/+$", "", p)
  p <- sub("^~/", "", p)        # home paths: match the part after ~/ anywhere
  p <- sub("^/", "", p)         # root-anchored: match anywhere (stricter, never looser)
  p <- sub("^(\\*\\*/)+", "", p)

  rx <- gsub("([][.+^$(){}|\\\\])", "\\\\\\1", p, perl = TRUE)   # escape regex characters
  rx <- gsub("\\*\\*", "\001", rx, fixed = FALSE, perl = TRUE)
  rx <- gsub("*", "[^/\\s'\"]*", rx, fixed = TRUE)
  rx <- gsub("?", "[^/\\s'\"]", rx, fixed = TRUE)
  rx <- gsub("\001", "[^\\s'\"]*", rx, fixed = TRUE)

  left  <- "(^|[\\s'\"=(,;:/])"
  right <- if (dir_only) "(/|$|[\\s'\"),;])" else "($|[\\s'\"),;/])"
  paste0(left, rx, right)
}

# ---- What this tool call touches ---------------------------------------------
tool  <- if (is.null(input$tool_name)) "" else input$tool_name
ti    <- if (is.null(input$tool_input)) list() else input$tool_input

fields <- c("command", "file_path", "path", "notebook_path", "glob")
if (identical(tool, "Glob")) fields <- c(fields, "pattern")

texts <- unlist(lapply(fields, function(f) {
  v <- ti[[f]]
  if (is.character(v)) v else NULL
}))
if (length(texts) == 0) allow()

texts <- gsub("\\\\", "/", texts)   # Windows paths

# ---- Check paths -------------------------------------------------------------
for (g in path_globs) {
  rx <- glob_to_regex(g)
  if (any(grepl(rx, texts, perl = TRUE, ignore.case = TRUE))) {
    block(paste0(
      "Blocked by .aiignore: this ", tool, " call touches a path matching '", g, "'. ",
      "Files listed in .aiignore must not be read, searched, run or changed by AI. ",
      "Do not try another way to reach them. If you need this data, ask the user ",
      "to provide a safe version (for example, without identifiers)."
    ))
  }
}

# ---- Check command text ------------------------------------------------------
command <- ti$command
if (is.character(command) && length(cmd_terms) > 0) {
  hit <- cmd_terms[vapply(cmd_terms, function(t) grepl(tolower(t), tolower(command), fixed = TRUE),
                          logical(1))]
  if (length(hit) > 0) {
    block(paste0(
      "Blocked by .aiignore: this command contains '", hit[1], "', which can reveal ",
      "secrets. Do not run it or work around it. Ask the user if a credential is needed."
    ))
  }
}

allow()
