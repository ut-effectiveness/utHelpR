#' Make a directory structure for a standard project
#'
#' `make_standard_folders()` will create our standard directory structure in the
#' file you are in when you run it. You should run this function when you are
#' setting up a project. When you run `make_standard_folders()` you should be in
#' the same directory as your .Rproj file.
#'
#' It is safe to run again on an existing project: folders and ignore entries
#' are only added if they are missing. Running it on an older project is the
#' easiest way to add the AI guardrails.
#'
#' @param ai_guardrails If `TRUE` (the default), also set up the AI guardrails:
#'   `.aiignore`, a Claude Code hook and settings, `CLAUDE.md`, and ignore entries
#'   that keep `sensitive/` out of git, Posit Connect deploys and package builds.
#'   See [use_ai_guardrails()]. These files do nothing for people who don't use
#'   AI coding tools, so leaving this on is harmless.
#'
#' @export
#'
#' @importFrom purrr map
#' @importFrom fs dir_ls dir_create file_create file_exists
#' @importFrom usethis use_git use_blank_slate
#' @importFrom here here

make_standard_folders <- function(ai_guardrails = TRUE) {
  usethis::use_blank_slate(scope = c("user", "project"))
  # Test to see if there is a .Rproj file in the present working directory.
  if( length(fs::dir_ls(".", glob = '*.Rproj')) != 1 ) {
    stop('There is no .Rproj file in the current directory. You should create a project in Rstudio before you create your directory structure. If you have already created a project, run getwd() in the console and check that your .Rproj file is in that directory. If you have further questions Slack Matt, or Craig.')
  }

  folders <- c('data', 'sensitive', 'markdown', 'R', 'sql')

  pitch <- purrr::map(folders, fs::dir_create)

  if (!file.exists(here::here(".gitignore"))) {
    usethis::use_git()
  }

  # Test file: should never show up in the git tab
  if (!fs::file_exists(here::here("sensitive/test"))) {
    fs::file_create(here::here("sensitive/test"))
    cat("Make sure that this file is not showing up in your git tab. ",
        file = here::here("sensitive/test"), append = TRUE)
  }

  add_lines_if_missing(here::here(".gitignore"), "sensitive/")

  if (ai_guardrails) {
    use_ai_guardrails(here::here())
  }

  invisible(here::here())
}
