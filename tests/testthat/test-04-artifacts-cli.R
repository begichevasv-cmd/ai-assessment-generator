test_that("JSON сохраняет полную точность чисел и корректно читается", {
  obj <- list(
    schema_version = "1.0",
    scalar = pi,
    fraction = 1 / 3,
    tiny = 1e-12,
    negative = -123456.78901234567,
    text = "Проверка русского текста",
    flag = TRUE,
    nested = list(a = 1L, b = "x"),
    values = c(pi, exp(1), sqrt(2))
  )
  path <- tempfile(fileext = ".json")
  write_json_file(obj, path)
  back <- read_json_file(path)

  expect_identical(back$schema_version, "1.0")
  expect_identical(back$scalar, pi)
  expect_identical(back$fraction, 1 / 3)
  expect_identical(back$tiny, 1e-12)
  expect_identical(back$negative, -123456.78901234567)
  expect_identical(back$text, "Проверка русского текста")
  expect_true(back$flag)
  expect_identical(back$nested$a, 1L)
  expect_identical(back$values[[1]], pi)
  expect_identical(back$values[[2]], exp(1))
  expect_identical(back$values[[3]], sqrt(2))
})

test_that("CSV сохраняет полную точность чисел и стабильно хешируется", {
  df <- data.frame(
    id = c("P01", "P02", "P03"),
    value = c(pi, 1 / 3, -123456.78901234567),
    count = c(10L, 20L, 30L),
    stringsAsFactors = FALSE
  )
  path1 <- tempfile(fileext = ".csv")
  path2 <- tempfile(fileext = ".csv")
  write_csv_file(df, path1)
  write_csv_file(df, path2)
  back <- read_csv_file(path1)

  expect_identical(back$id, df$id)
  expect_identical(back$value, df$value)
  expect_identical(back$count, df$count)
  expect_identical(md5_file(path1), md5_file(path2))
  expect_match(md5_file(path1), "^[0-9a-f]{32}$")

  df2 <- df
  df2$value[1] <- df2$value[1] + 1
  write_csv_file(df2, path2)
  expect_false(identical(md5_file(path1), md5_file(path2)))
})

test_that("Валидация спецификации учитывает режимы проверки", {
  expect_true(validate_specification(make_spec_fixture("full_review", variants = 5)))
  expect_true(validate_specification(make_spec_fixture("single_task")))
  expect_true(validate_specification(make_spec_fixture("smoke_test")))

  bad_single <- make_spec_fixture("single_task")
  bad_single$review_scope$artifacts <- list(
    list(variant_id = "V1", task_id = "T1"),
    list(variant_id = "V1", task_id = "T2")
  )
  expect_error(validate_specification(bad_single), "single_task")

  bad_full <- make_spec_fixture("full_review", variants = 5)
  bad_full$review_scope$artifacts <- bad_full$review_scope$artifacts[1:10]
  expect_error(validate_specification(bad_full), "full_review")

  bad_mode <- make_spec_fixture("full_review")
  bad_mode$mode <- "unknown"
  expect_error(validate_specification(bad_mode), "mode")

  bad_variants <- make_spec_fixture("full_review")
  bad_variants$variants <- 2L
  expect_error(validate_specification(bad_variants), "full_review")

  bad_tasks <- make_spec_fixture("full_review")
  bad_tasks$tasks <- bad_tasks$tasks[1:2]
  bad_tasks$tasks_per_variant <- 2L
  expect_error(validate_specification(bad_tasks), "full_review")
})

test_that("Условие задания не должно называть эталонный критерий", {
  for (task_id in c("T1", "T2", "T3")) {
    task <- make_task_fixture(task_id)
    expect_true(validate_task_artifact(task))
    expect_length(find_reference_test_names(task$condition$text), 0L)
  }

  t1_named <- make_task_fixture("T1", text = paste(student_text_for("T1"), "Используйте t-критерий Уэлча."))
  expect_error(validate_task_artifact(t1_named), "эталонный критерий")

  t2_named <- make_task_fixture("T2", text = paste(student_text_for("T2"), "Примените парный t-критерий."))
  expect_error(validate_task_artifact(t2_named), "эталонный критерий")

  t3_named <- make_task_fixture("T3", text = paste(student_text_for("T3"), "Используйте критерий хи-квадрат Пирсона."))
  expect_error(validate_task_artifact(t3_named), "эталонный критерий")

  expect_length(find_reference_test_names(
    "Самостоятельно выберите статистический критерий и проверьте достаточность ожидаемых частот."
  ), 0L)

  # Название критерия недопустимо и во вспомогательных полях условия.
  title_named <- make_task_fixture("T1")
  title_named$title <- "Проверка с помощью критерия Уэлча"
  expect_error(validate_task_artifact(title_named), "эталонный критерий")

  context_named <- make_task_fixture("T2")
  context_named$condition$research_context <- "Исследование с парным t-критерием."
  expect_error(validate_task_artifact(context_named), "эталонный критерий")

  format_named <- make_task_fixture("T3")
  format_named$condition$answer_format$note <- "Используйте хи-квадрат Пирсона."
  expect_error(validate_task_artifact(format_named), "эталонный критерий")
})

test_that("Валидация эталонного решения проверяет согласованность и форматирование", {
  res <- generate_dataset("T1", TEST_PARAMS$T1, "reject_h0", 20261225, 200)
  core <- solve_task("T1", res$data)
  sol <- build_solution_fixture(core, task_id = "T1")
  expect_true(validate_solution_artifact(sol))

  bad_decision <- sol
  bad_decision$decision$reject_h0 <- !sol$decision$reject_h0
  expect_error(validate_solution_artifact(bad_decision), "decision")

  bad_format <- sol
  bad_format$formatted$p_value <- "0,5"
  expect_error(validate_solution_artifact(bad_format), "formatted.p_value")

  bad_df <- sol
  bad_df$formatted$statistic <- "1,23"
  expect_error(validate_solution_artifact(bad_df), "formatted.statistic")

  path <- tempfile(fileext = ".json")
  write_solution_artifact(sol, path)
  back <- read_solution_artifact(path)
  expect_identical(back$results$p_value, sol$results$p_value)
  expect_identical(back$results$statistic, sol$results$statistic)
  expect_identical(back$results$df, sol$results$df)
})

test_that("Валидация отчёта Reviewer применяет статусы и правила общего статуса", {
  base_checks <- list(
    list(check_id = "CHK-01", category = "task_condition", status = "pass", mandatory = TRUE, comment = "ok"),
    list(check_id = "CHK-02", category = "comparability", status = "not_applicable", mandatory = FALSE, comment = "не применимо")
  )
  make_review <- function(overall, checks, findings = list()) {
    list(
      schema_version = "1.0",
      run_id = "test_run",
      cycle = 0L,
      mode = "smoke_test",
      overall_status = overall,
      summary = "Проверка выполнена",
      scope = list(required_artifacts = list(list(variant_id = "V1", task_id = "T1"))),
      checks = checks,
      findings = findings,
      verified_files = list("specs/test_run/specification.json")
    )
  }

  expect_true(validate_review_artifact(make_review("pass", base_checks)))

  fail_checks <- base_checks
  fail_checks[[1]]$status <- "fail"
  expect_true(validate_review_artifact(make_review("needs_fix", fail_checks)))
  expect_error(validate_review_artifact(make_review("pass", fail_checks)), "fail")

  not_verified_checks <- base_checks
  not_verified_checks[[1]]$status <- "not_verified"
  expect_error(validate_review_artifact(make_review("pass", not_verified_checks)), "not_verified")
  expect_true(validate_review_artifact(make_review("needs_fix", not_verified_checks)))

  # Необязательная проверка not_verified не мешает статусу pass.
  optional_not_verified <- base_checks
  optional_not_verified[[2]]$status <- "not_verified"
  expect_true(validate_review_artifact(make_review("pass", optional_not_verified)))

  major_finding <- list(list(
    id = "F-01", severity = "major", description = "Существенное замечание", recommendation = "Исправить"
  ))
  expect_error(validate_review_artifact(make_review("pass", base_checks, major_finding)), "critical/major")

  bad_status <- base_checks
  bad_status[[1]]$status <- "unknown"
  expect_error(validate_review_artifact(make_review("needs_fix", bad_status)), "недопустимый статус")

  missing_scope <- make_review("pass", base_checks)
  missing_scope$scope$required_artifacts <- NULL
  expect_error(validate_review_artifact(missing_scope), "required_artifacts")
})

test_that("CLI-скрипты выполняют полный цикл генерация -> проверка -> решение", {
  td <- tempfile("aag_cli_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE, force = TRUE), add = TRUE)

  for (task_id in c("T1", "T2", "T3")) {
    params <- TEST_PARAMS[[task_id]]
    if (task_id == "T3") {
      params_json <- list(cell_probs = list(as.numeric(params$cell_probs[1, ]), as.numeric(params$cell_probs[2, ])))
    } else {
      params_json <- params
    }
    request <- list(
      run_id = "cli_test",
      variant_id = "V1",
      task_id = task_id,
      target_outcome = "reject_h0",
      base_seed = 20261225,
      max_attempts = 200,
      alpha = 0.05,
      params = params_json
    )
    request_path <- file.path(td, sprintf("request_%s.json", task_id))
    data_path <- file.path(td, sprintf("V1_%s.csv", task_id))
    metadata_path <- file.path(td, sprintf("V1_%s_metadata.json", task_id))
    write_json_file(request, request_path)

    gen <- run_rscript_cli(
      "scripts/generate_data.R",
      c("--request", request_path, "--out-data", data_path, "--out-metadata", metadata_path)
    )
    expect_identical(gen$status, 0L)
    expect_true(any(grepl("^OK:", gen$output)))
    expect_true(file.exists(data_path))
    expect_true(file.exists(metadata_path))

    meta <- read_generation_metadata(metadata_path)
    expect_identical(meta$artifact_id, paste0("V1_", task_id))
    expect_identical(meta$seed_used, 20261225L)
    expect_identical(meta$target_outcome, "reject_h0")
    expect_identical(meta$main_test$decision_key, "reject_h0")
    expect_identical(meta$data_md5, md5_file(data_path))
    expect_true(meta$diagnostics$selection_passed)

    task <- make_task_fixture(task_id, run_id = "cli_test", variant_id = "V1")
    task_path <- file.path(td, sprintf("V1_%s_task.json", task_id))
    write_task_artifact(task, task_path)

    check_out <- file.path(td, sprintf("V1_%s_check.json", task_id))
    chk <- run_rscript_cli("scripts/check_dataset.R", c("--task-id", task_id, "--data", data_path, "--out", check_out))
    expect_identical(chk$status, 0L)
    check_json <- read_json_file(check_out)
    expect_true(check_json$structure_valid)
    expect_true(check_json$selection_passed)

    solution_path <- file.path(td, sprintf("V1_%s_solution.json", task_id))
    solved <- run_rscript_cli("scripts/solve_task.R", c("--task", task_path, "--data", data_path, "--out", solution_path))
    expect_identical(solved$status, 0L)
    expect_true(file.exists(solution_path))

    sol <- read_solution_artifact(solution_path)
    expect_identical(sol$artifact_id, paste0("V1_", task_id))
    expect_identical(sol$results$p_value, meta$main_test$p_value)
    expect_identical(sol$decision$decision_key, meta$main_test$decision_key)

    solution_text <- paste(readLines(solution_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_false(grepl("target_outcome", solution_text, fixed = TRUE))
    expect_false(grepl("целевой исход", solution_text, fixed = TRUE))

    task_text <- paste(readLines(task_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_length(find_reference_test_names(task$condition$text), 0L)
    expect_false(grepl("target_outcome", task_text, fixed = TRUE))
  }
})

test_that("CLI сообщает об ошибках и непройденной проверке качества", {
  td <- tempfile("aag_cli_err_")
  dir.create(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE, force = TRUE), add = TRUE)

  # Исчерпание попыток.
  request <- list(
    run_id = "cli_err",
    variant_id = "V1",
    task_id = "T1",
    target_outcome = "not_reject_h0",
    base_seed = 20261225,
    max_attempts = 1,
    params = IMPOSSIBLE_PARAMS$T1
  )
  request_path <- file.path(td, "request_impossible.json")
  write_json_file(request, request_path)
  gen <- run_rscript_cli(
    "scripts/generate_data.R",
    c(
      "--request", request_path,
      "--out-data", file.path(td, "bad.csv"),
      "--out-metadata", file.path(td, "bad_metadata.json")
    )
  )
  expect_true(gen$status != 0L)
  expect_true(any(grepl("Не удалось подобрать данные", gen$output)))
  expect_false(file.exists(file.path(td, "bad_metadata.json")))

  # Проверка качества не пройдена: постоянные значения в группе A.
  bad_data <- data.frame(group = rep(c("A", "B"), each = 30), value = c(rep(5, 30), seq_len(30)))
  bad_csv <- file.path(td, "bad_t1.csv")
  write_csv_file(bad_data, bad_csv)
  check_out <- file.path(td, "bad_check.json")
  chk <- run_rscript_cli("scripts/check_dataset.R", c("--task-id", "T1", "--data", bad_csv, "--out", check_out))
  expect_identical(chk$status, 2L)
  check_json <- read_json_file(check_out)
  expect_true(check_json$structure_valid)
  expect_false(check_json$selection_passed)

  # Отсутствующий файл данных.
  missing <- run_rscript_cli("scripts/check_dataset.R", c("--task-id", "T1", "--data", file.path(td, "missing.csv")))
  expect_true(missing$status != 0L)
})

test_that("Минимальные JSON-схемы артефактов существуют и корректно разбираются", {
  schema_files <- c(
    "specification.schema.json",
    "task.schema.json",
    "generation-metadata.schema.json",
    "solution.schema.json",
    "review.schema.json"
  )
  for (file in schema_files) {
    path <- project_path("docs", "schemas", file)
    expect_true(file.exists(path))
    schema <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    expect_true(is.list(schema))
    expect_true(!is.null(schema$`$schema`) || !is.null(schema$schema))
    expect_true(!is.null(schema$required))
  }
})
