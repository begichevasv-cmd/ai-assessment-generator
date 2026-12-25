# Генерация синтетических учебных наборов данных с подбором seed.
# Целевой статистический исход задаётся только для подбора учебного набора
# и не является доказательством истинности или ложности гипотезы.

# ---------------------------------------------------------------------------
# Нормализация параметров
# ---------------------------------------------------------------------------

normalize_t1_params <- function(params) {
  if (!is.list(params)) {
    stop("T1: params должен быть списком с полями mu_a, mu_b, sd_a, sd_b.", call. = FALSE)
  }
  required <- c("mu_a", "mu_b", "sd_a", "sd_b")
  missing <- setdiff(required, names(params))
  if (length(missing) > 0L) {
    stop(sprintf("T1: в params отсутствуют поля: %s.", paste(missing, collapse = ", ")), call. = FALSE)
  }
  for (field in required) {
    assert_scalar_number(params[[field]], paste0("params$", field))
  }
  if (params$sd_a <= 0 || params$sd_b <= 0) {
    stop("T1: стандартные отклонения sd_a и sd_b должны быть больше нуля.", call. = FALSE)
  }
  list(
    mu_a = as.numeric(params$mu_a),
    mu_b = as.numeric(params$mu_b),
    sd_a = as.numeric(params$sd_a),
    sd_b = as.numeric(params$sd_b)
  )
}

normalize_t2_params <- function(params) {
  if (!is.list(params)) {
    stop("T2: params должен быть списком с полями mu_before, sd_before, mu_diff, sd_diff.", call. = FALSE)
  }
  required <- c("mu_before", "sd_before", "mu_diff", "sd_diff")
  missing <- setdiff(required, names(params))
  if (length(missing) > 0L) {
    stop(sprintf("T2: в params отсутствуют поля: %s.", paste(missing, collapse = ", ")), call. = FALSE)
  }
  for (field in required) {
    assert_scalar_number(params[[field]], paste0("params$", field))
  }
  if (params$sd_before <= 0 || params$sd_diff <= 0) {
    stop("T2: стандартные отклонения sd_before и sd_diff должны быть больше нуля.", call. = FALSE)
  }
  list(
    mu_before = as.numeric(params$mu_before),
    sd_before = as.numeric(params$sd_before),
    mu_diff = as.numeric(params$mu_diff),
    sd_diff = as.numeric(params$sd_diff)
  )
}

normalize_t3_params <- function(params) {
  if (!is.list(params) || is.null(params$cell_probs)) {
    stop("T3: params должен содержать cell_probs — вероятности ячеек таблицы 2x3.", call. = FALSE)
  }
  raw <- params$cell_probs
  if (is.matrix(raw)) {
    if (!identical(as.integer(dim(raw)), as.integer(T3_DIM))) {
      stop("T3: матрица cell_probs должна иметь размерность 2x3.", call. = FALSE)
    }
    mat <- matrix(as.numeric(raw), nrow = 2L, ncol = 3L, byrow = FALSE)
  } else if (is.list(raw) && length(raw) == 2L) {
    rows <- lapply(raw, function(row) as.numeric(unlist(row)))
    if (any(vapply(rows, length, integer(1)) != 3L)) {
      stop("T3: каждая из двух строк cell_probs должна содержать 3 вероятности.", call. = FALSE)
    }
    mat <- matrix(c(rows[[1]], rows[[2]]), nrow = 2L, ncol = 3L, byrow = TRUE)
  } else {
    stop("T3: cell_probs должен быть матрицей 2x3 или списком из двух строк по 3 числа.", call. = FALSE)
  }
  if (anyNA(mat) || any(!is.finite(mat))) {
    stop("T3: cell_probs не должен содержать пропуски или неконечные значения.", call. = FALSE)
  }
  if (any(mat <= 0)) {
    stop("T3: все вероятности ячеек cell_probs должны быть больше нуля.", call. = FALSE)
  }
  if (abs(sum(mat) - 1) > 1e-8) {
    stop("T3: сумма вероятностей cell_probs должна быть равна 1.", call. = FALSE)
  }
  mat
}

normalize_params <- function(task_type, params) {
  validate_task_id(task_type)
  if (task_type == "T1") {
    return(normalize_t1_params(params))
  }
  if (task_type == "T2") {
    return(normalize_t2_params(params))
  }
  if (is.matrix(params)) {
    return(normalize_t3_params(list(cell_probs = params)))
  }
  normalize_t3_params(params)
}

params_to_json <- function(task_type, params) {
  normalized <- normalize_params(task_type, params)
  if (task_type == "T3") {
    return(list(cell_probs = list(
      as.numeric(normalized[1, ]),
      as.numeric(normalized[2, ])
    )))
  }
  normalized
}

# ---------------------------------------------------------------------------
# Генерация одной попытки (seed уже установлен)
# ---------------------------------------------------------------------------

generate_t1_candidate <- function(params) {
  p <- normalize_t1_params(params)
  data.frame(
    group = rep(c("A", "B"), each = T1_N_PER_GROUP),
    value = c(
      stats::rnorm(T1_N_PER_GROUP, mean = p$mu_a, sd = p$sd_a),
      stats::rnorm(T1_N_PER_GROUP, mean = p$mu_b, sd = p$sd_b)
    ),
    stringsAsFactors = FALSE
  )
}

generate_t2_candidate <- function(params) {
  p <- normalize_t2_params(params)
  before <- stats::rnorm(T2_PAIRS, mean = p$mu_before, sd = p$sd_before)
  differences <- stats::rnorm(T2_PAIRS, mean = p$mu_diff, sd = p$sd_diff)
  after <- before + differences
  data.frame(
    pair_id = sprintf("P%02d", seq_len(T2_PAIRS)),
    before = before,
    after = after,
    stringsAsFactors = FALSE
  )
}

generate_t3_candidate <- function(params) {
  cell_probs <- normalize_params("T3", params)
  # rmultinom ожидает вероятности в порядке обхода по столбцам, а cell_probs
  # задана по строкам, поэтому транспонируем матрицу.
  probs <- as.numeric(t(cell_probs))
  counts <- as.numeric(stats::rmultinom(1L, size = T3_N, prob = probs))
  mat <- matrix(counts, nrow = 2L, ncol = 3L, byrow = TRUE)
  data.frame(
    row_category = c("row_1", "row_2"),
    col_1 = as.integer(mat[, 1]),
    col_2 = as.integer(mat[, 2]),
    col_3 = as.integer(mat[, 3]),
    stringsAsFactors = FALSE
  )
}

generate_candidate <- function(task_type, params) {
  if (task_type == "T1") {
    return(generate_t1_candidate(params))
  }
  if (task_type == "T2") {
    return(generate_t2_candidate(params))
  }
  generate_t3_candidate(params)
}

# ---------------------------------------------------------------------------
# Оценка кандидата: качество данных, целевой исход и запрещённый интервал p
# ---------------------------------------------------------------------------

main_test_p_value <- function(task_type, data, alpha = MVP_ALPHA) {
  if (task_type == "T1") {
    structure <- check_t1_structure(data)
    fit <- stats::t.test(
      x = structure$data$group_a,
      y = structure$data$group_b,
      alternative = "two.sided",
      var.equal = FALSE,
      conf.level = 1 - alpha
    )
    return(unname(fit$p.value))
  }
  if (task_type == "T2") {
    structure <- check_t2_structure(data)
    fit <- stats::t.test(
      x = structure$data$after,
      y = structure$data$before,
      paired = TRUE,
      alternative = "two.sided",
      conf.level = 1 - alpha
    )
    return(unname(fit$p.value))
  }
  mat <- as.matrix(data[, c("col_1", "col_2", "col_3"), drop = FALSE])
  fit <- suppressWarnings(stats::chisq.test(x = mat, correct = FALSE))
  unname(fit$p.value)
}

evaluate_candidate <- function(task_type, data, target_outcome, alpha = MVP_ALPHA) {
  diag <- diagnose_dataset(task_type, data)
  if (!isTRUE(diag$structure_valid)) {
    return(list(
      accepted = FALSE,
      reason = paste(diag$structure_errors, collapse = "; "),
      diagnostics = diag,
      p_value = NA_real_,
      decision = NULL,
      target_achieved = FALSE,
      forbidden_p_value_hit = FALSE
    ))
  }
  if (!isTRUE(diag$selection_passed)) {
    return(list(
      accepted = FALSE,
      reason = paste(diag$failures, collapse = "; "),
      diagnostics = diag,
      p_value = NA_real_,
      decision = NULL,
      target_achieved = FALSE,
      forbidden_p_value_hit = FALSE
    ))
  }

  p_value <- main_test_p_value(task_type, data, alpha = alpha)
  decision <- decide_hypothesis(p_value, alpha)
  target_achieved <- identical(decision$decision_key, target_outcome)
  forbidden_hit <- is_forbidden_p_value(p_value)
  reasons <- character(0)
  if (!target_achieved) {
    reasons <- c(reasons, sprintf(
      "получен исход %s вместо требуемого %s",
      decision$decision_key, target_outcome
    ))
  }
  if (forbidden_hit) {
    reasons <- c(reasons, sprintf(
      "p-value основного критерия %.10g попадает в запрещённый интервал [0,04; 0,06]",
      p_value
    ))
  }
  list(
    accepted = target_achieved && !forbidden_hit,
    reason = paste(reasons, collapse = "; "),
    diagnostics = diag,
    p_value = p_value,
    decision = decision,
    target_achieved = target_achieved,
    forbidden_p_value_hit = forbidden_hit
  )
}

# ---------------------------------------------------------------------------
# Основная функция генерации с ограниченным числом попыток
# ---------------------------------------------------------------------------

generate_dataset <- function(task_type,
                             params,
                             target_outcome,
                             base_seed,
                             max_attempts = DEFAULT_MAX_ATTEMPTS,
                             alpha = MVP_ALPHA) {
  validate_task_id(task_type)
  check_alpha(alpha)
  validate_base_seed(base_seed)
  validate_max_attempts(max_attempts)
  assert_scalar_string(target_outcome, "target_outcome")
  if (!target_outcome %in% VALID_TARGET_OUTCOMES) {
    stop(sprintf(
      "target_outcome должен быть одним из: %s.",
      paste(VALID_TARGET_OUTCOMES, collapse = ", ")
    ), call. = FALSE)
  }
  normalized_params <- normalize_params(task_type, params)
  if (base_seed + max_attempts - 1 > .Machine$integer.max) {
    stop("Диапазон seed выходит за пределы максимального целого числа R.", call. = FALSE)
  }

  last_reason <- "попытки не выполнялись"
  for (attempt in seq_len(as.integer(max_attempts))) {
    seed <- derive_attempt_seed(base_seed, attempt)
    set_reproducible_seed(seed)
    candidate <- generate_candidate(task_type, normalized_params)
    evaluation <- evaluate_candidate(task_type, candidate, target_outcome, alpha = alpha)

    if (isTRUE(evaluation$accepted)) {
      metadata <- list(
        schema_version = "1.0",
        task_id = task_type,
        target_outcome = target_outcome,
        base_seed = as.integer(base_seed),
        seed_used = as.integer(seed),
        attempt = as.integer(attempt),
        max_attempts = as.integer(max_attempts),
        attempts_used = as.integer(attempt),
        alpha = alpha,
        r_version = r_version_string(),
        rng_kind = DEFAULT_RNG_KIND,
        params = params_to_json(task_type, normalized_params),
        selection_criteria = list(
          missing_values_allowed = FALSE,
          nonzero_variance_required = TRUE,
          shapiro_wilk_p_greater_than = SHAPIRO_ALPHA,
          max_abs_skewness = MAX_ABS_SKEWNESS,
          tukey_outer_fence_iqr_multiplier = TUKEY_IQR_MULTIPLIER,
          t3_min_expected_frequency = T3_MIN_EXPECTED,
          forbidden_p_value_interval = c(FORBIDDEN_P_LOWER, FORBIDDEN_P_UPPER),
          forbidden_p_value_interval_applies_to = "main_test_only"
        ),
        diagnostics = evaluation$diagnostics,
        main_test = list(
          p_value = evaluation$p_value,
          decision_key = evaluation$decision$decision_key,
          reject_h0 = evaluation$decision$reject_h0,
          target_outcome = target_outcome,
          target_achieved = isTRUE(evaluation$target_achieved),
          forbidden_p_value_hit = isTRUE(evaluation$forbidden_p_value_hit)
        ),
        interpretation_note = paste(
          "Целевой статистический исход задан для подбора учебного набора данных",
          "и не является доказательством истинности или ложности статистической гипотезы."
        )
      )
      return(list(data = candidate, metadata = metadata))
    }
    last_reason <- evaluation$reason
  }

  stop(sprintf(
    "Не удалось подобрать данные для %s: целевой исход %s не достигнут за %d попыток. Последняя причина: %s",
    task_type, target_outcome, as.integer(max_attempts), last_reason
  ), call. = FALSE)
}
