# Project notes for AI assistants

## What this project is

<!-- One or two sentences: what it does, who uses it, where it runs (local, Posit Connect). -->

## Data and privacy rules

- `.aiignore` lists files, folders and commands that are off-limits. Never read, search,
  run, copy or change anything it matches, and never look for another way around it.
  If a task needs that data, stop and ask for a safe version.
- `sensitive/` holds identifiable or confidential data. It is in `.gitignore`,
  `.Rbuildignore`, `.rscignore` and `.aiignore`. Do not move files out of it.
- Never print raw rows that could contain names, IDs, SSNs, birthdates or emails.
  Inspect data with `names()`, `dplyr::glimpse()`, `dplyr::count()` or summaries.
- Never print, read or write secrets (API keys, passwords, tokens). Secrets come from
  environment variables or keyring at run time.

## Conventions

- R code uses magrittr pipes (`%>%`) and tidyverse style.
- SQL lives in `sql/`; run it with `utHelpR::get_data_from_sql_file("file_name.sql")`.
- Non-secret settings go in `config.yml`.

## Guardrails

`.claude/settings.json` and `.claude/hooks/check_aiignore.R` enforce `.aiignore`.
After editing `.aiignore`, run `utHelpR::sync_aiignore()`.
