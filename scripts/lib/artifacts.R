# Минимальные проверки форматов артефактов и функции чтения/записи JSON.
# Полные описания форматов находятся в docs/data-formats.md и docs/schemas/.

assert_object <- function(x, label) {
  if (!is.list(x)) {
    stop(sprintf("%s: ожидается JSON-объект (список).", label), call. = FALSE)
  }
  invisible(TRUE)
}

require_fields <- function(x, fields, label) {
  assert_object(x, label)
  missing <- setdiff(fields, names(x))
  if (length(missing) > 0L) {
    stop(sprintf("%s: отсутствуют обязательные поля: %s.", label, paste(missing, collapse = ", ")), call. = FALSE)
  }
  invisible(TRUE)
}

assert_true <- function(condition, message) {
  if (!isTRUE(condition)) {
    stop(message, call. = FALSE)
  }
  invisible(TRUE)
}

# Поиск названий эталонных критериев в тексте условия для студентов.
find_reference_test_names <- function(text) {
  if (!is.character(text) || length(text) != 1L) {
    stop("Текст условия должен быть одной строкой.", call. = FALSE)
  }
  lower <- tolower(text)
  patterns <- c(
    "уэлч" = "уэлч",
    "welch" = "welch",
    "стьюдент" = "стьюдент",
    "student" = "student",
    "t-критерий" = "t-критери",
    "т-критерий" = "т-критери",
    "t-тест" = "t-тест",
    "т-тест" = "т-тест",
    "парный t" = "парн[а-яё]*\\s+t",
    "paired t" = "paired[[:space:]-]+t",
    "хи-квадрат" = "хи[[:space:]-]*квадрат",
    "χ" = "χ",
    "пирсон" = "пирсон",
    "pearson" = "pearson",
    "chisq" = "chisq",
    "chi2" = "chi2",
    "chi-square" = "chi[[:space:]-]*square"
  )
  hits <- names(patterns)[vapply(patterns, function(p) grepl(p, lower, perl = TRUE), logical(1))]
  hits
}

# Собирает все текстовые значения из вложенного списка (например, answer_format).
collect_character_values <- function(x) {
  if (is.character(x)) {
    return(as.character(x))
  }
  if (is.list(x)) {
    return(unlist(lapply(x, collect_character_values), use.names = FALSE))
  }
  character(0)
}

validate_specification <- function(spec) {
  label <- "specification.json"
  require_fields(spec, c(
    "schema_version", "run_id", "mode", "alpha", "variants", "tasks_per_variant",
    "tasks", "review_scope", "numeric_format", "decision_rule", "student_materials",
    "data_selection", "grading", "comparability"
  ), label)
  validate_run_id(spec$run_id)
  assert_true(is.character(spec$mode) && length(spec$mode) == 1L && spec$mode %in% VALID_REVIEW_MODES,
              sprintf("%s: mode должен быть одним из: %s.", label, paste(VALID_REVIEW_MODES, collapse = ", ")))
  check_alpha(spec$alpha)
  assert_true(is_scalar_number(spec$variants) && spec$variants >= 1 && spec$variants == floor(spec$variants),
              sprintf("%s: variants должно быть целым числом >= 1.", label))
  assert_true(is_scalar_number(spec$tasks_per_variant) && spec$tasks_per_variant >= 1 &&
                spec$tasks_per_variant == floor(spec$tasks_per_variant),
              sprintf("%s: tasks_per_variant должно быть целым числом >= 1.", label))
  assert_true(is.list(spec$tasks) && length(spec$tasks) >= 1L,
              sprintf("%s: tasks должен быть непустым списком.", label))
  task_ids <- vapply(spec$tasks, function(item) {
    require_fields(item, c("task_id"), paste0(label, ": tasks[]"))
    as.character(item$task_id)
  }, character(1))
  assert_true(all(task_ids %in% VALID_TASK_IDS) && !anyDuplicated(task_ids),
              sprintf("%s: tasks должен содержать уникальные task_id из T1, T2, T3.", label))
  assert_true(as.integer(spec$tasks_per_variant) == length(task_ids),
              sprintf("%s: tasks_per_variant должно совпадать с числом заданий в tasks.", label))
  if (identical(spec$mode, "full_review")) {
    assert_true(identical(as.integer(spec$variants), 5L) && identical(as.integer(spec$tasks_per_variant), 3L) &&
                  setequal(task_ids, VALID_TASK_IDS),
                sprintf("%s: режим full_review предусматривает 5 вариантов и задания T1, T2, T3.", label))
  }

  require_fields(spec$review_scope, c("artifacts"), paste0(label, ": review_scope"))
  artifacts <- spec$review_scope$artifacts
  assert_true(is.list(artifacts) && length(artifacts) >= 1L,
              sprintf("%s: review_scope.artifacts должен быть непустым списком.", label))
  artifact_ids <- vapply(artifacts, function(item) {
    require_fields(item, c("variant_id", "task_id"), paste0(label, ": review_scope.artifacts[]"))
    make_artifact_id(as.character(item$variant_id), as.character(item$task_id))
  }, character(1))
  assert_true(!anyDuplicated(artifact_ids), sprintf("%s: артефакты в review_scope не должны повторяться.", label))

  if (identical(spec$mode, "single_task")) {
    assert_true(length(artifact_ids) == 1L, sprintf("%s: в режиме single_task должен быть указан ровно один артефакт.", label))
  }
  if (identical(spec$mode, "smoke_test")) {
    assert_true(length(artifact_ids) >= 1L && length(artifact_ids) <= 3L,
                sprintf("%s: в режиме smoke_test допускается от 1 до 3 артефактов.", label))
  }
  if (identical(spec$mode, "full_review")) {
    expected_variants <- paste0("V", seq_len(as.integer(spec$variants)))
    expected_tasks <- vapply(spec$tasks, function(item) as.character(item$task_id), character(1))
    expected_ids <- as.vector(outer(expected_variants, expected_tasks, paste, sep = "_"))
    assert_true(
      length(artifact_ids) == length(expected_ids) && setequal(artifact_ids, expected_ids),
      sprintf("%s: full_review должен включать все сочетания вариантов и заданий (%d артефактов).", label, length(expected_ids))
    )
  }
  invisible(TRUE)
}

validate_task_artifact <- function(task) {
  label <- "task.json"
  require_fields(task, c(
    "schema_version", "run_id", "variant_id", "task_id", "artifact_id",
    "title", "condition"
  ), label)
  validate_run_id(task$run_id)
  expected_id <- make_artifact_id(as.character(task$variant_id), as.character(task$task_id))
  assert_true(identical(as.character(task$artifact_id), expected_id),
              sprintf("%s: artifact_id должен быть равен %s.", label, expected_id))
  require_fields(task$condition, c(
    "text", "research_context", "data_file", "data_description", "alpha", "answer_format"
  ), paste0(label, ": condition"))
  assert_true(is.character(task$condition$text) && length(task$condition$text) == 1L &&
                nzchar(task$condition$text),
              sprintf("%s: condition.text должно быть непустым текстом.", label))
  # Название эталонного критерия недопустимо ни в тексте условия, ни в заголовке,
  # описании ситуации/данных или требованиях к формату ответа.
  checked_texts <- c(
    as.character(task$title),
    as.character(task$condition$text),
    as.character(task$condition$research_context),
    as.character(task$condition$data_description),
    collect_character_values(task$condition$answer_format)
  )
  checked_texts <- checked_texts[!is.na(checked_texts) & nzchar(checked_texts)]
  hits <- unique(unlist(lapply(checked_texts, find_reference_test_names), use.names = FALSE))
  assert_true(length(hits) == 0L,
              sprintf("%s: условие для студентов не должно называть эталонный критерий/метод (найдено: %s).",
                      label, paste(hits, collapse = ", ")))
  assert_true(is.character(task$condition$data_file) && length(task$condition$data_file) == 1L &&
                grepl("^data/.+\\.csv$", task$condition$data_file),
              sprintf("%s: condition.data_file должен быть относительным путём к CSV в data/.", label))
  check_alpha(task$condition$alpha)
  invisible(TRUE)
}

validate_generation_metadata <- function(meta) {
  label <- "generation metadata"
  require_fields(meta, c(
    "schema_version", "run_id", "variant_id", "task_id", "artifact_id",
    "data_file", "data_md5", "r_version", "base_seed", "seed_used",
    "attempt", "max_attempts", "attempts_used", "target_outcome", "alpha",
    "rng_kind", "params", "selection_criteria", "diagnostics", "main_test",
    "interpretation_note"
  ), label)
  validate_run_id(meta$run_id)
  expected_id <- make_artifact_id(as.character(meta$variant_id), as.character(meta$task_id))
  assert_true(identical(as.character(meta$artifact_id), expected_id),
              sprintf("%s: artifact_id должен быть равен %s.", label, expected_id))
  assert_true(is.character(meta$data_file) && length(meta$data_file) == 1L &&
                grepl("\\.csv$", meta$data_file),
              sprintf("%s: data_file должен указывать на CSV-файл.", label))
  assert_true(is.character(meta$data_md5) && grepl("^[0-9a-f]{32}$", meta$data_md5),
              sprintf("%s: data_md5 должен быть MD5-хэшем из 32 шестнадцатеричных цифр.", label))
  assert_true(is.character(meta$target_outcome) && length(meta$target_outcome) == 1L &&
                meta$target_outcome %in% VALID_TARGET_OUTCOMES,
              sprintf("%s: target_outcome должен быть reject_h0 или not_reject_h0.", label))
  assert_true(is_scalar_number(meta$attempt) && is_scalar_number(meta$max_attempts) &&
                meta$attempt >= 1 && meta$attempt <= meta$max_attempts,
              sprintf("%s: attempt должен быть в диапазоне 1..max_attempts.", label))
  require_fields(meta$main_test, c("p_value", "decision_key", "reject_h0", "target_achieved", "forbidden_p_value_hit"),
                 paste0(label, ": main_test"))
  assert_true(identical(as.character(meta$main_test$decision_key), as.character(meta$target_outcome)),
              sprintf("%s: main_test.decision_key должен совпадать с target_outcome.", label))
  assert_true(isTRUE(meta$main_test$target_achieved),
              sprintf("%s: target_achieved должен быть TRUE для принятого набора.", label))
  assert_true(identical(meta$main_test$forbidden_p_value_hit, FALSE),
              sprintf("%s: p-value основного критерия не должен попадать в [0,04; 0,06].", label))
  invisible(TRUE)
}

validate_solution_artifact <- function(sol) {
  label <- "solution.json"
  require_fields(sol, c(
    "schema_version", "run_id", "variant_id", "task_id", "artifact_id",
    "r_version", "script", "task_file", "data_file", "method", "hypotheses",
    "assumptions", "results", "decision", "interpretation", "r_code", "formatted"
  ), label)
  validate_run_id(sol$run_id)
  expected_id <- make_artifact_id(as.character(sol$variant_id), as.character(sol$task_id))
  assert_true(identical(as.character(sol$artifact_id), expected_id),
              sprintf("%s: artifact_id должен быть равен %s.", label, expected_id))
  require_fields(sol$method, c("id", "title", "r_function"), paste0(label, ": method"))
  expected_methods <- c(T1 = "welch_t_test", T2 = "paired_t_test", T3 = "pearson_chi_square")
  assert_true(identical(as.character(sol$method$id), expected_methods[[as.character(sol$task_id)]]),
              sprintf("%s: method.id не соответствует типу задания.", label))
  require_fields(sol$hypotheses, c("h0", "h1"), paste0(label, ": hypotheses"))
  require_fields(sol$decision, c("reject_h0", "decision_key", "text"), paste0(label, ": decision"))
  require_fields(sol$formatted, c("statistic", "df", "p_value", "alpha", "decision_text"),
                 paste0(label, ": formatted"))
  require_fields(sol$results, c("statistic", "df", "p_value", "alpha"), paste0(label, ": results"))
  results <- sol$results
  for (field in c("statistic", "df", "p_value", "alpha")) {
    assert_true(is_scalar_number(results[[field]]), sprintf("%s: results.%s должно быть числом.", label, field))
  }
  assert_true(results$p_value >= 0 && results$p_value <= 1,
              sprintf("%s: results.p_value должно быть в [0, 1].", label))
  expected_decision <- decide_hypothesis(results$p_value, results$alpha)
  assert_true(identical(sol$decision$reject_h0, expected_decision$reject_h0) &&
                identical(as.character(sol$decision$decision_key), expected_decision$decision_key),
              sprintf("%s: decision не согласован с неокруглённым p-value и alpha.", label))
  assert_true(identical(as.character(sol$formatted$statistic), format_statistic(results$statistic)),
              sprintf("%s: formatted.statistic не соответствует правилу 3 знаков.", label))
  assert_true(identical(as.character(sol$formatted$df), format_df_for_task(as.character(sol$task_id), results$df)),
              sprintf("%s: formatted.df не соответствует правилу округления.", label))
  assert_true(identical(as.character(sol$formatted$p_value), format_p_value(results$p_value)),
              sprintf("%s: formatted.p_value не соответствует правилу 4 знаков.", label))
  invisible(TRUE)
}

validate_review_artifact <- function(review) {
  label <- "review.json"
  require_fields(review, c(
    "schema_version", "run_id", "cycle", "mode", "overall_status", "summary",
    "scope", "checks", "findings", "verified_files"
  ), label)
  validate_run_id(review$run_id)
  assert_true(is.character(review$mode) && length(review$mode) == 1L && review$mode %in% VALID_REVIEW_MODES,
              sprintf("%s: mode должен быть одним из: %s.", label, paste(VALID_REVIEW_MODES, collapse = ", ")))
  assert_true(is.character(review$overall_status) && length(review$overall_status) == 1L &&
                review$overall_status %in% VALID_OVERALL_STATUSES,
              sprintf("%s: overall_status должен быть одним из: %s.", label, paste(VALID_OVERALL_STATUSES, collapse = ", ")))
  assert_true(is_scalar_number(review$cycle) && review$cycle >= 0 && review$cycle == floor(review$cycle),
              sprintf("%s: cycle должен быть целым числом >= 0.", label))
  require_fields(review$scope, c("required_artifacts"), paste0(label, ": scope"))
  assert_true(is.list(review$scope$required_artifacts),
              sprintf("%s: scope.required_artifacts должен быть списком.", label))
  assert_true(is.list(review$checks) && length(review$checks) >= 1L,
              sprintf("%s: checks должен быть непустым списком.", label))
  check_ids <- vapply(review$checks, function(item) {
    require_fields(item, c("check_id", "category", "status", "mandatory", "comment"), paste0(label, ": checks[]"))
    assert_true(is.character(item$status) && length(item$status) == 1L && item$status %in% VALID_CHECK_STATUSES,
                sprintf("%s: недопустимый статус проверки '%s'.", label, as.character(item$status)))
    assert_true(is.logical(item$mandatory) && length(item$mandatory) == 1L,
                sprintf("%s: mandatory должен быть TRUE или FALSE.", label))
    as.character(item$check_id)
  }, character(1))
  assert_true(!anyDuplicated(check_ids), sprintf("%s: check_id должны быть уникальными.", label))

  if (length(review$findings) > 0L) {
    for (finding in review$findings) {
      require_fields(finding, c("id", "severity", "description", "recommendation"),
                     paste0(label, ": findings[]"))
      assert_true(as.character(finding$severity) %in% c("critical", "major", "minor"),
                  sprintf("%s: severity должен быть critical, major или minor.", label))
    }
  }

  if (identical(review$overall_status, "pass")) {
    statuses <- vapply(review$checks, function(item) as.character(item$status), character(1))
    mandatory <- vapply(review$checks, function(item) isTRUE(item$mandatory), logical(1))
    assert_true(!any(statuses == "fail"),
                sprintf("%s: overall_status='pass' невозможен при наличии статуса fail.", label))
    assert_true(!any(statuses == "not_verified" & mandatory),
                sprintf("%s: overall_status='pass' невозможен при not_verified по обязательной проверке.", label))
    if (length(review$findings) > 0L) {
      severities <- vapply(review$findings, function(item) as.character(item$severity), character(1))
      assert_true(!any(severities %in% c("critical", "major")),
                  sprintf("%s: overall_status='pass' невозможен при critical/major замечаниях.", label))
    }
  }
  invisible(TRUE)
}

read_specification <- function(path) {
  obj <- read_json_file(path)
  validate_specification(obj)
  obj
}

read_task_artifact <- function(path) {
  obj <- read_json_file(path)
  validate_task_artifact(obj)
  obj
}

read_generation_metadata <- function(path) {
  obj <- read_json_file(path)
  validate_generation_metadata(obj)
  obj
}

read_solution_artifact <- function(path) {
  obj <- read_json_file(path)
  validate_solution_artifact(obj)
  obj
}

read_review_artifact <- function(path) {
  obj <- read_json_file(path)
  validate_review_artifact(obj)
  obj
}

write_specification <- function(spec, path) {
  validate_specification(spec)
  write_json_file(spec, path)
  invisible(path)
}

write_task_artifact <- function(task, path) {
  validate_task_artifact(task)
  write_json_file(task, path)
  invisible(path)
}

write_generation_metadata <- function(meta, path) {
  validate_generation_metadata(meta)
  write_json_file(meta, path)
  invisible(path)
}

write_solution_artifact <- function(sol, path) {
  validate_solution_artifact(sol)
  write_json_file(sol, path)
  invisible(path)
}

write_review_artifact <- function(review, path) {
  validate_review_artifact(review)
  write_json_file(review, path)
  invisible(path)
}
