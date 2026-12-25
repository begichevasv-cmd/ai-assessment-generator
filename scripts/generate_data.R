#!/usr/bin/env Rscript
# Генерация учебного набора данных и внутренних метаданных генерации.
# Использование:
#   Rscript scripts/generate_data.R --request <request.json> --out-data <file.csv> --out-metadata <metadata.json>

script_dir <- local({
  a <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", a[grep("^--file=", a)])
  if (length(f) > 0L) dirname(normalizePath(f[1], winslash = "/")) else normalizePath(getwd(), winslash = "/")
})
source(file.path(script_dir, "lib", "common.R"), encoding = "UTF-8")
source(file.path(script_dir, "lib", "diagnostics.R"), encoding = "UTF-8")
source(file.path(script_dir, "lib", "statistics.R"), encoding = "UTF-8")
source(file.path(script_dir, "lib", "generation.R"), encoding = "UTF-8")
source(file.path(script_dir, "lib", "artifacts.R"), encoding = "UTF-8")

opts <- parse_cli_args(commandArgs(trailingOnly = TRUE))
require_cli_args(opts, c("request", "out-data", "out-metadata"), "generate_data.R")

request <- read_json_file(opts$request)
require_fields(request, c(
  "run_id", "variant_id", "task_id", "target_outcome", "base_seed", "params"
), "generation request")
validate_run_id(request$run_id)
validate_artifact_ids(request$variant_id, request$task_id)
max_attempts <- request$max_attempts %||% DEFAULT_MAX_ATTEMPTS
alpha <- request$alpha %||% MVP_ALPHA

result <- generate_dataset(
  task_type = as.character(request$task_id),
  params = request$params,
  target_outcome = as.character(request$target_outcome),
  base_seed = request$base_seed,
  max_attempts = max_attempts,
  alpha = alpha
)

out_data <- opts[["out-data"]]
out_metadata <- opts[["out-metadata"]]
write_csv_file(result$data, out_data)

metadata <- result$metadata
metadata$run_id <- as.character(request$run_id)
metadata$variant_id <- as.character(request$variant_id)
metadata$artifact_id <- make_artifact_id(as.character(request$variant_id), as.character(request$task_id))
metadata$data_file <- normalize_path(out_data)
metadata$data_md5 <- md5_file(out_data)
write_generation_metadata(metadata, out_metadata)

cat(sprintf(
  "OK: %s (%s), seed_used=%d, attempt=%d/%d, p-value основного критерия=%.10g, исход=%s\n",
  metadata$artifact_id,
  metadata$task_id,
  metadata$seed_used,
  metadata$attempt,
  metadata$max_attempts,
  metadata$main_test$p_value,
  metadata$main_test$decision_key
))
