#' Add AI guardrails to a project
#'
#' `use_ai_guardrails()` sets up a project so AI coding tools (Claude Code) stay
#' away from secrets and sensitive data. It is called by
#' [make_standard_folders()], and you can run it on its own to add guardrails to
#' an existing project. It is safe to run more than once: it only adds what is
#' missing and never overwrites files you have edited.
#'
#' It creates or updates:
#' * `.aiignore` -- the list of files, folders and commands AI must not touch
#'   (same syntax as `.gitignore`). This is the file you edit.
#' * `.gitignore`, `.rscignore` (Posit Connect deploys) and, for packages and
#'   golem apps, `.Rbuildignore` -- so sensitive files are never committed,
#'   deployed or built into the package.
#' * `.claude/hooks/check_aiignore.R` -- a hook that blocks any AI tool call or
#'   shell command touching something in `.aiignore`. Written in R so it works
#'   on Mac, Windows and Linux.
#' * `.claude/settings.json` -- Claude Code deny rules generated from
#'   `.aiignore`, and the hook registration. See [sync_aiignore()].
#' * `CLAUDE.md` -- project notes for AI assistants, including the privacy rules.
#'
#' @param path Project folder. Defaults to the current working directory.
#'
#' @return The project path, invisibly.
#' @export
#'
#' @importFrom fs dir_create file_copy file_exists path
use_ai_guardrails <- function(path = ".") {
  path <- fs::path(path)
  template <- function(f) system.file("ai", f, package = "utHelpR", mustWork = TRUE)

  # .aiignore and CLAUDE.md: create from templates, never overwrite
  copy_if_missing(template("aiignore"), fs::path(path, ".aiignore"))
  copy_if_missing(template("CLAUDE.md"), fs::path(path, "CLAUDE.md"))

  # Hook: always refresh, so projects pick up fixes from new utHelpR versions
  fs::dir_create(fs::path(path, ".claude", "hooks"))
  fs::file_copy(template("check_aiignore.R"),
                fs::path(path, ".claude", "hooks", "check_aiignore.R"),
                overwrite = TRUE)

  # Keep sensitive files out of git, Connect deploys and package builds
  add_lines_if_missing(fs::path(path, ".gitignore"),
                       c("sensitive/", ".Renviron", ".env", ".env.*",
                         ".claude/settings.local.json"))
  add_lines_if_missing(fs::path(path, ".rscignore"),
                       c("sensitive", ".Renviron", ".env", ".claude", ".aiignore", "CLAUDE.md"))

  if (fs::file_exists(fs::path(path, "DESCRIPTION"))) {
    add_lines_if_missing(fs::path(path, ".Rbuildignore"),
                         c("^sensitive$", "^\\.aiignore$", "^\\.claude$",
                           "^CLAUDE\\.md$", "^\\.rscignore$"))
  }

  sync_aiignore(path)

  message("AI guardrails are set up. Edit .aiignore to change what AI can't touch, ",
          "then run utHelpR::sync_aiignore().")
  invisible(path)
}

#' Update Claude Code settings from `.aiignore`
#'
#' Reads `.aiignore` and writes the matching Claude Code `Read()` deny rules
#' into `.claude/settings.json`, and makes sure the `.aiignore` hook is
#' registered. Run it after you edit `.aiignore`.
#'
#' Other settings in `.claude/settings.json` (your own allow or deny rules,
#' other hooks) are kept. Rules this function added earlier but that no longer
#' match a line in `.aiignore` are removed; the list of generated rules is kept
#' in `.claude/aiignore_rules.json`.
#'
#' The hook (`.claude/hooks/check_aiignore.R`) reads `.aiignore` directly, so it
#' blocks newly added patterns even before you run this function. The deny
#' rules add a second layer for Claude's built-in file tools.
#'
#' @param path Project folder. Defaults to the current working directory.
#'
#' @return The generated deny rules, invisibly.
#' @export
#'
#' @importFrom jsonlite read_json write_json
#' @importFrom fs dir_create file_exists path
sync_aiignore <- function(path = ".") {
  path <- fs::path(path)
  aiignore <- fs::path(path, ".aiignore")
  if (!fs::file_exists(aiignore)) {
    stop("No .aiignore in ", path, ". Run utHelpR::use_ai_guardrails() first.", call. = FALSE)
  }

  rules <- aiignore_to_deny_rules(readLines(aiignore, warn = FALSE))

  fs::dir_create(fs::path(path, ".claude"))
  settings_file <- fs::path(path, ".claude", "settings.json")
  record_file   <- fs::path(path, ".claude", "aiignore_rules.json")

  settings <- if (fs::file_exists(settings_file)) {
    jsonlite::read_json(settings_file, simplifyVector = FALSE)
  } else {
    list()
  }
  previous <- if (fs::file_exists(record_file)) {
    unlist(jsonlite::read_json(record_file, simplifyVector = FALSE))
  } else {
    character()
  }

  # Deny rules: keep the user's own, replace the ones generated last time
  existing_deny <- unlist(settings$permissions$deny)
  deny <- unique(c(setdiff(existing_deny, previous), rules))
  if (is.null(settings$permissions)) settings$permissions <- list()
  settings$permissions$deny <- as.list(deny)

  # Hook registration (added once)
  settings$hooks <- add_aiignore_hook(settings$hooks)

  jsonlite::write_json(settings, settings_file, auto_unbox = TRUE, pretty = TRUE)
  jsonlite::write_json(as.list(rules), record_file, auto_unbox = TRUE, pretty = TRUE)

  message("Updated .claude/settings.json with ", length(rules), " deny rule(s) from .aiignore.")
  invisible(rules)
}

# ---- Internal helpers ---------------------------------------------------------

#' Convert .aiignore lines to Claude Code Read() deny rules
#'
#' Claude Code Read rules use gitignore syntax: a bare name matches at any
#' depth, `/path` is relative to the project, `~/path` to the home folder.
#' A Read deny rule also blocks Edit and Write on the same path.
#'
#' @param lines Lines of a .aiignore file.
#' @return Character vector of rules such as `"Read(**/sensitive/**)"`.
#' @keywords internal
#' @noRd
aiignore_to_deny_rules <- function(lines) {
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  lines <- lines[!grepl("^cmd:", lines, ignore.case = TRUE)]  # command text, handled by the hook
  lines <- lines[!startsWith(lines, "!")]                      # negations: not supported

  rules <- vapply(lines, function(p) {
    dir_only <- grepl("/$", p)
    core <- sub("/+$", "", p)

    if (startsWith(core, "~/") || startsWith(core, "//")) {
      rule_path <- core                                        # home or absolute: as written
    } else if (startsWith(core, "/") || grepl("/", sub("^(\\*\\*/)+", "", core))) {
      rule_path <- paste0("/", sub("^/", "", core))            # anchored to the project root
    } else if (dir_only) {
      rule_path <- paste0("**/", sub("^(\\*\\*/)+", "", core)) # folder name at any depth
    } else {
      rule_path <- core                                        # bare file name: any depth
    }

    if (dir_only) rule_path <- paste0(rule_path, "/**")
    paste0("Read(", rule_path, ")")
  }, character(1), USE.NAMES = FALSE)

  unique(rules)
}

#' Add the .aiignore PreToolUse hook to a settings `hooks` list if missing
#' @keywords internal
#' @noRd
add_aiignore_hook <- function(hooks) {
  if (is.null(hooks)) hooks <- list()
  pre <- hooks$PreToolUse
  if (is.null(pre)) pre <- list()

  already <- any(vapply(pre, function(group) {
    any(vapply(group$hooks, function(h) grepl("check_aiignore.R", h$command %||% "", fixed = TRUE),
               logical(1)))
  }, logical(1)))

  if (!already) {
    pre[[length(pre) + 1]] <- list(
      matcher = "Bash|Read|Edit|Write|MultiEdit|NotebookEdit|Grep|Glob",
      hooks = list(list(
        type = "command",
        command = "Rscript \"${CLAUDE_PROJECT_DIR}/.claude/hooks/check_aiignore.R\"",
        timeout = 30
      ))
    )
  }
  hooks$PreToolUse <- pre
  hooks
}

#' Append lines to a file unless they are already there
#' @keywords internal
#' @noRd
add_lines_if_missing <- function(file, lines) {
  existing <- if (file.exists(file)) trimws(readLines(file, warn = FALSE)) else character()
  new <- setdiff(lines, existing)
  if (length(new) == 0) return(invisible(FALSE))

  # make sure we start on a new line
  size <- if (file.exists(file)) file.info(file)$size else 0
  if (size > 0) {
    raw <- readBin(file, "raw", size)
    if (raw[length(raw)] != as.raw(10)) cat("\n", file = file, append = TRUE)
  }
  cat(new, file = file, sep = "\n", append = TRUE)
  invisible(TRUE)
}

#' Copy a file only if the destination doesn't exist
#' @keywords internal
#' @noRd
copy_if_missing <- function(from, to) {
  if (!fs::file_exists(to)) fs::file_copy(from, to)
  invisible(to)
}

`%||%` <- function(x, y) if (is.null(x)) y else x
