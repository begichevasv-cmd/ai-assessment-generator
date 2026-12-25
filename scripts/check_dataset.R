#!/usr/bin/env Rscript
# Проверка структуры, предпосылок и качества учебного набора данных.
# Использование:
#   Rscript scripts/check_dataset.R --task-id T1 --data <file.csv> [--out <check.json>]
# Коды завершения: 0 — проверка пройдена; 2 — проверка не пройдена; 1 — ошибка запуска/чтения.

script_dir <- local({
  a <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", a[grep("^--file=", a)])
  if (length(f) > 0L) dirname(normalizePath(f[1], winslash = "/")) else normalizePath(getwd(), winslash = "/")
})
source(file.path(script_dir, "lib", "common.R"), encoding = "UTF-8")
source(file.path(script_dir, "lib", "diagnostics.R"), encoding = "UTF-8")

opts <- parse_cli_args(commandArgs(trailingOnly = TRUE))
require_cli_args(opts, c("task-id", "data"), "check_dataset.R")
task_id <- as.character(opts[["task-id"]])
validate_task_id(task_id)

data <- read_csv_file(opts$data)
diag <- diagnose_dataset(task_id, data)

check_result <- list(
  schema_version = "1.0",
  check_type = "dataset_quality",
  task_id = task_id,
  data_file = normalize_path(opts$data),
  structure_valid = isTRUE(diag$structure_valid),
  selection_passed = isTRUE(diag$selection_passed),
  failures = diag$failures,
  diagnostics = diag
)

if (!is.null(opts$out)) {
  write_json_file(check_result, opts$out)
}

cat(sprintf(
  "Проверка %s (%s): structure_valid=%s, selection_passed=%s\n",
  task_id, normalize_path(opts$data), check_result$structure_valid, check_result$selection_passed
))
if (length(diag$failures) > 0L) {
  cat("Причины:\n")
  for (msg in diag$failures) {
    cat(" - ", msg, "\n", sep = "")
  }
}

if (isTRUE(diag$structure_valid) && isTRUE(diag$selection_passed)) {
  quit(save = "no", status = 0L, runLast = FALSE)
} else {
  quit(save = "no", status = 2L, runLast = FALSE)
}
