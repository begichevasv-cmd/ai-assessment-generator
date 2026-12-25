#!/usr/bin/env Rscript
# Независимое решение задания T1-T3 только по условию и CSV-файлу с данными.
# Использование:
#   Rscript scripts/solve_task.R --task <task.json> --data <file.csv> --out <solution.json>

script_dir <- local({
  a <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", a[grep("^--file=", a)])
  if (length(f) > 0L) dirname(normalizePath(f[1], winslash = "/")) else normalizePath(getwd(), winslash = "/")
})
source(file.path(script_dir, "lib", "common.R"), encoding = "UTF-8")
source(file.path(script_dir, "lib", "diagnostics.R"), encoding = "UTF-8")
source(file.path(script_dir, "lib", "statistics.R"), encoding = "UTF-8")
source(file.path(script_dir, "lib", "artifacts.R"), encoding = "UTF-8")

opts <- parse_cli_args(commandArgs(trailingOnly = TRUE))
require_cli_args(opts, c("task", "data", "out"), "solve_task.R")

task <- read_task_artifact(opts$task)
data <- read_csv_file(opts$data)
task_id <- as.character(task$task_id)

if (task_id == "T3") {
  parsed <- parse_t3_csv(data)
  if (!parsed$valid) {
    stop(sprintf("T3: некорректная структура CSV: %s", paste(parsed$errors, collapse = "; ")), call. = FALSE)
  }
  core <- solve_task(task_id, parsed$matrix, alpha = task$condition$alpha)
} else {
  core <- solve_task(task_id, data, alpha = task$condition$alpha)
}

solution <- list(
  schema_version = "1.0",
  run_id = as.character(task$run_id),
  variant_id = as.character(task$variant_id),
  task_id = task_id,
  artifact_id = as.character(task$artifact_id),
  r_version = r_version_string(),
  script = normalize_path("scripts/solve_task.R"),
  task_file = normalize_path(opts$task),
  data_file = normalize_path(opts$data),
  method = core$method,
  hypotheses = core$hypotheses,
  assumptions = core$assumptions,
  results = core$results,
  decision = core$decision,
  interpretation = core$interpretation,
  r_code = core$r_code,
  formatted = core$formatted
)
if (!is.null(core$warnings)) {
  solution$warnings <- core$warnings
}

write_solution_artifact(solution, opts$out)

cat(sprintf(
  "OK: %s (%s): statistic=%s, df=%s, p-value=%s (полное значение %.17g), решение: %s\n",
  solution$artifact_id,
  solution$task_id,
  solution$formatted$statistic,
  solution$formatted$df,
  solution$formatted$p_value,
  solution$results$p_value,
  solution$decision$text
))
