# Общие фикстуры и подключение модулей для тестов.
# Используются только синтетические данные.

PROJECT_ROOT <- normalizePath(
  Sys.getenv("AAG_PROJECT_ROOT", unset = getwd()),
  winslash = "/",
  mustWork = TRUE
)

project_path <- function(...) {
  file.path(PROJECT_ROOT, ...)
}

for (lib_file in c("common.R", "diagnostics.R", "statistics.R", "generation.R", "artifacts.R")) {
  source(project_path("scripts", "lib", lib_file), encoding = "UTF-8")
}

read_rscript_path <- function() {
  runtime_file <- project_path("config", "runtime.local.json")
  if (!file.exists(runtime_file)) {
    stop("Не найден config/runtime.local.json", call. = FALSE)
  }
  runtime <- jsonlite::fromJSON(runtime_file)
  if (is.null(runtime$rscript_path) || !nzchar(runtime$rscript_path)) {
    stop("В config/runtime.local.json не задан rscript_path", call. = FALSE)
  }
  runtime$rscript_path
}

RSCRIPT_PATH <- read_rscript_path()
if (!file.exists(RSCRIPT_PATH)) {
  stop(sprintf("Rscript.exe не найден по пути из config/runtime.local.json: %s", RSCRIPT_PATH), call. = FALSE)
}

# Параметры синтетических данных, соответствующие исследовательскому контексту.
TEST_PARAMS <- list(
  T1 = list(mu_a = 50, mu_b = 56, sd_a = 8, sd_b = 10),
  T2 = list(mu_before = 100, sd_before = 15, mu_diff = 6, sd_diff = 10),
  T3 = list(cell_probs = matrix(
    c(0.25, 0.15, 0.10,
      0.10, 0.15, 0.25),
    nrow = 2, byrow = TRUE
  ))
)

# Для проверки исчерпания попыток: сильный эффект и требование не отклонить H0.
IMPOSSIBLE_PARAMS <- list(
  T1 = list(mu_a = 0, mu_b = 100, sd_a = 5, sd_b = 5),
  T2 = list(mu_before = 100, sd_before = 15, mu_diff = 100, sd_diff = 10),
  T3 = list(cell_probs = matrix(
    c(0.45, 0.01, 0.04,
      0.04, 0.01, 0.45),
    nrow = 2, byrow = TRUE
  ))
)

student_text_for <- function(task_id) {
  if (task_id == "T1") {
    return(paste(
      "В рамках исследования сравниваются две независимые группы сотрудников по показателю",
      "удовлетворённости работой (условная шкала). В группе A — 30 наблюдений, в группе B — 30 наблюдений.",
      "Проверьте статистическую гипотезу о равенстве средних значений показателя в двух генеральных",
      "совокупностях при уровне значимости α = 0,05. Предпосылка о нормальности генеральной совокупности",
      "в каждой группе принимается выполненной. Самостоятельно выберите и обоснуйте статистический критерий,",
      "сформулируйте гипотезы, выполните расчёт в R и дайте содержательную интерпретацию."
    ))
  }
  if (task_id == "T2") {
    return(paste(
      "В исследовании измеряется показатель эффективности до и после тренинга для 30 сотрудников",
      "(30 пар наблюдений). Каждая пара образована наблюдениями одного сотрудника до и после тренинга.",
      "Проверьте статистическую гипотезу о равенстве средних значений показателя до и после тренинга",
      "при уровне значимости α = 0,05. Предпосылка о нормальности распределения разностей парных",
      "наблюдений принимается выполненной. Самостоятельно выберите и обоснуйте статистический критерий,",
      "сформулируйте гипотезы, выполните расчёт в R и дайте содержательную интерпретацию."
    ))
  }
  paste(
    "По результатам опроса 100 респондентов составлена таблица сопряжённости 2×3: две категории",
    "первой переменной (row_1, row_2) и три категории второй переменной (col_1, col_2, col_3).",
    "Проверьте статистическую гипотезу о независимости двух категориальных переменных при уровне",
    "значимости α = 0,05. Самостоятельно выберите и обоснуйте статистический критерий, проверьте",
    "достаточность ожидаемых частот, выполните расчёт в R и дайте содержательную интерпретацию."
  )
}

make_task_fixture <- function(task_id,
                              run_id = "test_run",
                              variant_id = "V1",
                              text = student_text_for(task_id),
                              alpha = 0.05) {
  artifact_id <- paste(variant_id, task_id, sep = "_")
  list(
    schema_version = "1.0",
    run_id = run_id,
    variant_id = variant_id,
    task_id = task_id,
    artifact_id = artifact_id,
    title = switch(
      task_id,
      T1 = "Сравнение двух независимых групп",
      T2 = "Сравнение показателей до и после",
      T3 = "Проверка связи категориальных переменных"
    ),
    condition = list(
      text = text,
      research_context = "Синтетические учебные данные для проверки статистических гипотез.",
      data_file = sprintf("data/%s/%s.csv", run_id, artifact_id),
      data_description = switch(
        task_id,
        T1 = "CSV с колонками group (A, B) и value; по 30 наблюдений в группе.",
        T2 = "CSV с колонками pair_id, before, after; 30 пар наблюдений.",
        T3 = "CSV с колонками row_category, col_1, col_2, col_3; таблица 2×3, сумма частот 100."
      ),
      alpha = alpha,
      answer_format = list(
        statistic = "3 знака после запятой",
        degrees_of_freedom = "целое число; 3 знака после запятой, если число дробное",
        p_value = "4 знака после запятой; при p-value < 0,0001 использовать запись «p < 0,0001»",
        alpha = alpha,
        decision = "отклонить H0 при p-value ≤ α; иначе указать «нет оснований отклонить H0»",
        interpretation = "содержательный вывод на русском языке"
      )
    )
  )
}

make_spec_fixture <- function(mode = "full_review", variants = 5) {
  task_ids <- c("T1", "T2", "T3")
  if (mode == "single_task") {
    artifacts <- list(list(variant_id = "V1", task_id = "T1"))
  } else if (mode == "smoke_test") {
    artifacts <- list(list(variant_id = "V1", task_id = "T1"))
  } else {
    artifacts <- list()
    for (v in seq_len(variants)) {
      for (tid in task_ids) {
        artifacts[[length(artifacts) + 1L]] <- list(variant_id = paste0("V", v), task_id = tid)
      }
    }
  }
  list(
    schema_version = "1.0",
    run_id = "test_run",
    mode = mode,
    alpha = 0.05,
    variants = variants,
    tasks_per_variant = 3L,
    tasks = lapply(task_ids, function(tid) list(task_id = tid)),
    review_scope = list(artifacts = artifacts),
    numeric_format = list(
      store_full_precision = TRUE,
      statistic_decimals = 3L,
      welch_df_decimals = 3L,
      integer_df_tasks = c("T2", "T3"),
      p_value_decimals = 4L,
      p_value_less_than = 0.0001
    ),
    decision_rule = list(
      reject_h0_if = "p_value <= alpha",
      otherwise = "нет оснований отклонить H0",
      use_unrounded_p_value = TRUE
    ),
    student_materials = list(
      forbid_reference_test_name = TRUE,
      normality_assumed_for = c("T1", "T2"),
      require_expected_frequency_check_for = "T3"
    ),
    data_selection = list(
      shapiro_wilk_p_greater_than = 0.05,
      max_abs_skewness = 1,
      tukey_outer_fence_iqr_multiplier = 3
    ),
    grading = list(max_per_task = 10, max_total = 30),
    comparability = list(forbidden_p_value_interval = c(0.04, 0.06), forbidden_applies_to = "main_test_only")
  )
}

build_solution_fixture <- function(sol_core, run_id = "test_run", variant_id = "V1", task_id = "T1") {
  artifact_id <- paste(variant_id, task_id, sep = "_")
  out <- list(
    schema_version = "1.0",
    run_id = run_id,
    variant_id = variant_id,
    task_id = task_id,
    artifact_id = artifact_id,
    r_version = r_version_string(),
    script = "scripts/solve_task.R",
    task_file = sprintf("tasks/%s/%s.json", run_id, artifact_id),
    data_file = sprintf("data/%s/%s.csv", run_id, artifact_id),
    method = sol_core$method,
    hypotheses = sol_core$hypotheses,
    assumptions = sol_core$assumptions,
    results = sol_core$results,
    decision = sol_core$decision,
    interpretation = sol_core$interpretation,
    r_code = sol_core$r_code,
    formatted = sol_core$formatted
  )
  if (!is.null(sol_core$warnings)) {
    out$warnings <- sol_core$warnings
  }
  out
}

run_rscript_cli <- function(script, args) {
  command <- RSCRIPT_PATH
  full_args <- c(project_path(script), args)
  output <- suppressWarnings(system2(
    command,
    args = vapply(full_args, shQuote, character(1)),
    stdout = TRUE,
    stderr = TRUE
  ))
  status <- attr(output, "status")
  if (is.null(status)) status <- 0L
  list(status = as.integer(status), output = output)
}
