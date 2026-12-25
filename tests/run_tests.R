#!/usr/bin/env Rscript
# Запуск автоматизированных тестов вычислительного модуля.
# Запускать через Rscript.exe по полному пути из config/runtime.local.json:
#   & "C:/Program Files/R/R-4.2.2/bin/x64/Rscript.exe" "tests/run_tests.R"

script_dir <- local({
  a <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", a[grep("^--file=", a)])
  if (length(f) > 0L) dirname(normalizePath(f[1], winslash = "/")) else normalizePath(getwd(), winslash = "/")
})
project_root <- dirname(script_dir)

runtime_file <- file.path(project_root, "config", "runtime.local.json")
if (!file.exists(runtime_file)) {
  stop("Не найден config/runtime.local.json", call. = FALSE)
}
runtime <- jsonlite::fromJSON(runtime_file)
if (is.null(runtime$rscript_path) || !nzchar(runtime$rscript_path)) {
  stop("В config/runtime.local.json не задан rscript_path", call. = FALSE)
}
if (!file.exists(runtime$rscript_path)) {
  stop(sprintf("Rscript.exe не найден по пути из config/runtime.local.json: %s", runtime$rscript_path), call. = FALSE)
}

if (!requireNamespace("testthat", quietly = TRUE)) {
  stop("Для запуска тестов требуется уже установленный пакет testthat.", call. = FALSE)
}

Sys.setenv(AAG_PROJECT_ROOT = project_root)
Sys.setenv(AAG_RSCRIPT_PATH = runtime$rscript_path)
setwd(project_root)

cat("R:", R.version.string, "\n")
cat("Проект:", project_root, "\n")
cat("Rscript из локальной конфигурации:", runtime$rscript_path, "\n")
cat("Пакет testthat:", as.character(utils::packageVersion("testthat")), "\n\n")

results <- testthat::test_dir(
  file.path(project_root, "tests", "testthat"),
  reporter = "summary",
  stop_on_failure = FALSE,
  stop_on_warning = FALSE
)

summary_df <- as.data.frame(results)
failed <- sum(summary_df$failed, na.rm = TRUE)
errors <- sum(summary_df$error, na.rm = TRUE)
passed <- sum(summary_df$passed, na.rm = TRUE)
skipped <- sum(summary_df$skipped, na.rm = TRUE)
warnings <- sum(summary_df$warning, na.rm = TRUE)

cat("\nИтог тестов:\n")
cat("  passed :", passed, "\n")
cat("  failed :", failed, "\n")
cat("  errors :", errors, "\n")
cat("  skipped:", skipped, "\n")
cat("  warnings:", warnings, "\n")

if (failed > 0L || errors > 0L) {
  quit(save = "no", status = 1L, runLast = FALSE)
}
quit(save = "no", status = 0L, runLast = FALSE)
