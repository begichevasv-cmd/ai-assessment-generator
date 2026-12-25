# Проверка структуры данных, предпосылок и качества учебных наборов данных.
# Пороговые значения (Шапиро — Уилка > 0,05, |асимметрия| <= 1, отсутствие
# выбросов за внешними границами Тьюки 3 IQR) — правила отбора учебных наборов,
# а не универсальные условия применимости t-критерия.

matrix_to_rows <- function(mat) {
  lapply(seq_len(nrow(mat)), function(i) as.numeric(mat[i, ]))
}

# ---------------------------------------------------------------------------
# Проверка структуры
# ---------------------------------------------------------------------------

check_t1_structure <- function(data) {
  errors <- character(0)
  if (!is.data.frame(data)) {
    return(list(valid = FALSE, errors = "Данные T1 должны быть data.frame с колонками group и value.", data = NULL))
  }
  if (!identical(names(data), c("group", "value"))) {
    errors <- c(errors, "Ожидаются колонки group и value в указанном порядке.")
  }
  if (nrow(data) != 2L * T1_N_PER_GROUP) {
    errors <- c(errors, sprintf("Ожидается ровно %d наблюдений (2 группы по %d).", 2L * T1_N_PER_GROUP, T1_N_PER_GROUP))
  }
  if (length(errors) == 0L) {
    if (anyNA(data$group) || !is.character(data$group)) {
      errors <- c(errors, "Колонка group должна быть текстовой и не содержать пропусков.")
    } else if (!setequal(unique(data$group), c("A", "B")) || length(unique(data$group)) != 2L) {
      errors <- c(errors, "Колонка group должна содержать ровно две группы с метками A и B.")
    } else {
      counts <- table(data$group)
      if (any(as.integer(counts[c("A", "B")]) != T1_N_PER_GROUP)) {
        errors <- c(errors, sprintf("В каждой группе должно быть по %d наблюдений.", T1_N_PER_GROUP))
      }
    }
    if (!is.numeric(data$value)) {
      errors <- c(errors, "Колонка value должна быть числовой.")
    } else if (anyNA(data$value) || any(!is.finite(data$value))) {
      errors <- c(errors, "Колонка value не должна содержать пропуски, NaN или бесконечные значения.")
    }
  }
  if (length(errors) > 0L) {
    return(list(valid = FALSE, errors = errors, data = NULL))
  }
  list(
    valid = TRUE,
    errors = character(0),
    data = list(
      group_a = data$value[data$group == "A"],
      group_b = data$value[data$group == "B"]
    )
  )
}

check_t2_structure <- function(data) {
  errors <- character(0)
  if (!is.data.frame(data)) {
    return(list(valid = FALSE, errors = "Данные T2 должны быть data.frame с колонками pair_id, before, after.", data = NULL))
  }
  if (!identical(names(data), c("pair_id", "before", "after"))) {
    errors <- c(errors, "Ожидаются колонки pair_id, before и after в указанном порядке.")
  }
  if (nrow(data) != T2_PAIRS) {
    errors <- c(errors, sprintf("Ожидается ровно %d пар наблюдений.", T2_PAIRS))
  }
  if (length(errors) == 0L) {
    if (anyNA(data$pair_id) || !is.character(data$pair_id) || any(!nzchar(data$pair_id))) {
      errors <- c(errors, "Колонка pair_id должна содержать непустые идентификаторы пар без пропусков.")
    } else if (anyDuplicated(data$pair_id)) {
      errors <- c(errors, "Идентификаторы pair_id не должны повторяться: каждая строка — отдельная пара.")
    }
    for (col in c("before", "after")) {
      if (!is.numeric(data[[col]])) {
        errors <- c(errors, sprintf("Колонка %s должна быть числовой.", col))
      } else if (anyNA(data[[col]]) || any(!is.finite(data[[col]]))) {
        errors <- c(errors, sprintf("Колонка %s не должна содержать пропуски, NaN или бесконечные значения.", col))
      }
    }
  }
  if (length(errors) > 0L) {
    return(list(valid = FALSE, errors = errors, data = NULL))
  }
  list(
    valid = TRUE,
    errors = character(0),
    data = list(
      before = data$before,
      after = data$after,
      differences = data$after - data$before
    )
  )
}

check_t3_structure <- function(mat) {
  errors <- character(0)
  if (!is.matrix(mat)) {
    return(list(valid = FALSE, errors = "Таблица сопряжённости T3 должна быть матрицей.", matrix = NULL))
  }
  if (!is.numeric(mat)) {
    errors <- c(errors, "Таблица сопряжённости должна содержать числа.")
  }
  if (!identical(as.integer(dim(mat)), as.integer(T3_DIM))) {
    errors <- c(errors, "Ожидается таблица сопряжённости размерности 2x3.")
  }
  if (length(errors) == 0L) {
    if (anyNA(mat) || any(!is.finite(mat))) {
      errors <- c(errors, "Таблица не должна содержать пропуски, NaN или бесконечные значения.")
    } else {
      if (any(mat < 0)) {
        errors <- c(errors, "Частоты не могут быть отрицательными.")
      }
      if (any(mat != floor(mat))) {
        errors <- c(errors, "Все частоты должны быть целыми неотрицательными числами.")
      }
      if (abs(sum(mat) - T3_N) > 1e-9) {
        errors <- c(errors, sprintf("Сумма частот должна быть равна %d.", T3_N))
      }
      if (any(rowSums(mat) <= 0) || any(colSums(mat) <= 0)) {
        errors <- c(errors, "Все суммы по строкам и столбцам должны быть положительными.")
      }
    }
  }
  if (length(errors) > 0L) {
    return(list(valid = FALSE, errors = errors, matrix = NULL))
  }
  list(valid = TRUE, errors = character(0), matrix = mat)
}

# Чтение CSV T3: row_category, col_1, col_2, col_3 (2 строки).
parse_t3_csv <- function(data) {
  errors <- character(0)
  if (!is.data.frame(data)) {
    return(list(valid = FALSE, errors = "CSV T3 должен читаться как data.frame.", matrix = NULL))
  }
  expected_names <- c("row_category", "col_1", "col_2", "col_3")
  if (!identical(names(data), expected_names)) {
    errors <- c(errors, "Ожидаются колонки row_category, col_1, col_2, col_3.")
  }
  if (nrow(data) != 2L) {
    errors <- c(errors, "Ожидаются ровно 2 строки таблицы сопряжённости.")
  }
  if (length(errors) == 0L) {
    if (anyNA(data$row_category) || !is.character(data$row_category) ||
        any(!nzchar(data$row_category)) || anyDuplicated(data$row_category)) {
      errors <- c(errors, "Колонка row_category должна содержать две различные непустые метки строк.")
    }
    for (col in c("col_1", "col_2", "col_3")) {
      if (!is.numeric(data[[col]])) {
        errors <- c(errors, sprintf("Колонка %s должна быть числовой.", col))
      }
    }
  }
  if (length(errors) > 0L) {
    return(list(valid = FALSE, errors = errors, matrix = NULL))
  }
  mat <- as.matrix(data[, c("col_1", "col_2", "col_3"), drop = FALSE])
  rownames(mat) <- data$row_category
  colnames(mat) <- c("col_1", "col_2", "col_3")
  checked <- check_t3_structure(mat)
  if (!checked$valid) {
    return(list(valid = FALSE, errors = checked$errors, matrix = NULL))
  }
  list(valid = TRUE, errors = character(0), matrix = checked$matrix)
}

# ---------------------------------------------------------------------------
# Диагностика распределения
# ---------------------------------------------------------------------------

# Коэффициент асимметрии (выборочный центральный момент):
# g1 = (1/n) * sum((x - mean(x))^3) / ((1/n) * sum((x - mean(x))^2))^(3/2).
compute_skewness <- function(x) {
  if (!is.numeric(x) || length(x) < 2L || anyNA(x) || any(!is.finite(x))) {
    return(NA_real_)
  }
  m <- mean(x)
  m2 <- mean((x - m)^2)
  if (!is.finite(m2) || m2 <= 0) {
    return(NA_real_)
  }
  m3 <- mean((x - m)^3)
  m3 / m2^(3 / 2)
}

# Эксцесс в избыточной форме: g2 = m4 / m2^2 - 3.
compute_excess_kurtosis <- function(x) {
  if (!is.numeric(x) || length(x) < 2L || anyNA(x) || any(!is.finite(x))) {
    return(NA_real_)
  }
  m <- mean(x)
  m2 <- mean((x - m)^2)
  if (!is.finite(m2) || m2 <= 0) {
    return(NA_real_)
  }
  m4 <- mean((x - m)^4)
  m4 / (m2^2) - 3
}

# Внешние границы Тьюки: Q1 - 3*IQR и Q3 + 3*IQR (квартили типа 7, как в R по умолчанию).
tukey_outer_fences <- function(x) {
  q <- stats::quantile(x, probs = c(0.25, 0.75), names = FALSE, type = 7)
  iqr <- q[2] - q[1]
  list(
    q1 = unname(q[1]),
    q3 = unname(q[2]),
    iqr = unname(iqr),
    lower = unname(q[1] - TUKEY_IQR_MULTIPLIER * iqr),
    upper = unname(q[2] + TUKEY_IQR_MULTIPLIER * iqr)
  )
}

find_tukey_outer_outliers <- function(x) {
  fences <- tukey_outer_fences(x)
  which(x < fences$lower | x > fences$upper)
}

# Диагностика одного числового вектора (группы T1 или разностей T2).
diagnose_vector <- function(x, label = "vector") {
  assert_scalar_string(label, "label")
  base <- list(
    label = label,
    n = length(x),
    numeric = is.numeric(x),
    missing_count = NA_integer_,
    non_finite_count = NA_integer_,
    variance = NA_real_,
    zero_variance = NA,
    shapiro = list(
      performed = FALSE,
      statistic = NA_real_,
      p_value = NA_real_,
      p_greater_than_0_05 = NA
    ),
    skewness = NA_real_,
    excess_kurtosis = NA_real_,
    abs_skewness_le_1 = NA,
    tukey_fences = NULL,
    outlier_count = NA_integer_,
    outlier_indices = integer(0),
    outlier_values = numeric(0),
    no_outer_outliers = NA,
    passes_selection = FALSE,
    selection_failures = character(0)
  )

  if (!is.numeric(x)) {
    base$missing_count <- sum(is.na(x))
    base$non_finite_count <- sum(!is.finite(x))
    base$numeric <- FALSE
    base$selection_failures <- "вектор не является числовым"
    return(base)
  }

  base$missing_count <- as.integer(sum(is.na(x)))
  base$non_finite_count <- as.integer(sum(!is.finite(x)))
  failures <- character(0)

  if (base$non_finite_count > 0L) {
    failures <- c(failures, "пропуски или неконечные значения")
  }
  if (length(x) < 3L) {
    failures <- c(failures, "недостаточно наблюдений для критерия Шапиро — Уилка")
  }
  if (length(failures) > 0L) {
    base$selection_failures <- failures
    return(base)
  }

  variance <- stats::var(x)
  base$variance <- variance
  # Из-за округления в double разности вида (before + 5) - before могут иметь
  # ненулевую, но исчезающе малую выборочную дисперсию. Считаем её нулевой,
  # если она не превышает допуск порядка 100 машинных эпсилон от масштаба данных.
  squared_scale <- mean(x^2)
  variance_tolerance <- 100 * .Machine$double.eps * max(squared_scale, .Machine$double.xmin)
  zero_variance <- !is.finite(variance) || variance <= variance_tolerance
  base$zero_variance <- zero_variance

  if (zero_variance) {
    failures <- c(failures, "нулевая дисперсия")
    base$tukey_fences <- tukey_outer_fences(x)
    base$outlier_count <- 0L
    base$outlier_indices <- integer(0)
    base$outlier_values <- numeric(0)
    base$no_outer_outliers <- TRUE
    base$selection_failures <- failures
    return(base)
  }

  shapiro <- stats::shapiro.test(x)
  shapiro_p <- unname(shapiro$p.value)
  base$shapiro <- list(
    performed = TRUE,
    statistic = unname(shapiro$statistic),
    p_value = shapiro_p,
    p_greater_than_0_05 = shapiro_p > SHAPIRO_ALPHA
  )

  skewness <- compute_skewness(x)
  kurtosis <- compute_excess_kurtosis(x)
  fences <- tukey_outer_fences(x)
  outliers <- find_tukey_outer_outliers(x)

  base$skewness <- skewness
  base$excess_kurtosis <- kurtosis
  base$abs_skewness_le_1 <- is.finite(skewness) && abs(skewness) <= MAX_ABS_SKEWNESS
  base$tukey_fences <- fences
  base$outlier_count <- as.integer(length(outliers))
  base$outlier_indices <- as.integer(outliers)
  base$outlier_values <- as.numeric(x[outliers])
  base$no_outer_outliers <- length(outliers) == 0L

  if (!base$shapiro$p_greater_than_0_05) {
    failures <- c(failures, "критерий Шапиро — Уилка: p-value <= 0,05")
  }
  if (!base$abs_skewness_le_1) {
    failures <- c(failures, "модуль коэффициента асимметрии больше 1")
  }
  if (!base$no_outer_outliers) {
    failures <- c(failures, sprintf("обнаружены выбросы за внешними границами Тьюки: %d", length(outliers)))
  }
  base$selection_failures <- failures
  base$passes_selection <- length(failures) == 0L
  base
}

# ---------------------------------------------------------------------------
# Диагностика наборов данных по типам заданий
# ---------------------------------------------------------------------------

diagnose_t1_data <- function(data) {
  structure <- check_t1_structure(data)
  if (!structure$valid) {
    return(list(
      task_id = "T1",
      structure_valid = FALSE,
      structure_errors = structure$errors,
      selection_passed = FALSE,
      failures = structure$errors,
      groups = NULL
    ))
  }
  diag_a <- diagnose_vector(structure$data$group_a, "group_A")
  diag_b <- diagnose_vector(structure$data$group_b, "group_B")
  failures <- character(0)
  if (length(diag_a$selection_failures) > 0L) {
    failures <- c(failures, paste0("group_A: ", diag_a$selection_failures))
  }
  if (length(diag_b$selection_failures) > 0L) {
    failures <- c(failures, paste0("group_B: ", diag_b$selection_failures))
  }
  list(
    task_id = "T1",
    structure_valid = TRUE,
    structure_errors = character(0),
    selection_passed = isTRUE(diag_a$passes_selection) && isTRUE(diag_b$passes_selection),
    failures = failures,
    groups = list(A = diag_a, B = diag_b)
  )
}

diagnose_t2_data <- function(data) {
  structure <- check_t2_structure(data)
  if (!structure$valid) {
    return(list(
      task_id = "T2",
      structure_valid = FALSE,
      structure_errors = structure$errors,
      selection_passed = FALSE,
      failures = structure$errors,
      differences = NULL
    ))
  }
  diag_diff <- diagnose_vector(structure$data$differences, "differences_after_minus_before")
  failures <- if (length(diag_diff$selection_failures) > 0L) {
    paste0("differences: ", diag_diff$selection_failures)
  } else {
    character(0)
  }
  list(
    task_id = "T2",
    structure_valid = TRUE,
    structure_errors = character(0),
    selection_passed = isTRUE(diag_diff$passes_selection),
    failures = failures,
    differences = diag_diff
  )
}

diagnose_t3_data <- function(mat) {
  structure <- check_t3_structure(mat)
  if (!structure$valid) {
    return(list(
      task_id = "T3",
      structure_valid = FALSE,
      structure_errors = structure$errors,
      selection_passed = FALSE,
      failures = structure$errors,
      observed = NULL,
      expected = NULL,
      min_expected = NA_real_,
      all_expected_ge_5 = FALSE
    ))
  }
  observed <- structure$matrix
  expected <- outer(rowSums(observed), colSums(observed)) / sum(observed)
  min_expected <- min(expected)
  all_ge_5 <- all(expected >= T3_MIN_EXPECTED)
  failures <- character(0)
  if (!all_ge_5) {
    failures <- c(failures, sprintf("минимальная ожидаемая частота %.4f меньше %.1f", min_expected, T3_MIN_EXPECTED))
  }
  list(
    task_id = "T3",
    structure_valid = TRUE,
    structure_errors = character(0),
    selection_passed = all_ge_5,
    failures = failures,
    observed = matrix_to_rows(observed),
    expected = matrix_to_rows(expected),
    min_expected = min_expected,
    all_expected_ge_5 = all_ge_5
  )
}

diagnose_t3_csv <- function(data) {
  parsed <- parse_t3_csv(data)
  if (!parsed$valid) {
    return(list(
      task_id = "T3",
      structure_valid = FALSE,
      structure_errors = parsed$errors,
      selection_passed = FALSE,
      failures = parsed$errors,
      observed = NULL,
      expected = NULL,
      min_expected = NA_real_,
      all_expected_ge_5 = FALSE
    ))
  }
  diagnose_t3_data(parsed$matrix)
}

# Универсальная точка входа для проверки качества набора данных.
# Для T3 допустимы как матрица, так и data.frame, прочитанный из CSV.
diagnose_dataset <- function(task_id, data) {
  validate_task_id(task_id)
  if (task_id == "T1") {
    return(diagnose_t1_data(data))
  }
  if (task_id == "T2") {
    return(diagnose_t2_data(data))
  }
  if (is.matrix(data)) {
    return(diagnose_t3_data(data))
  }
  diagnose_t3_csv(data)
}
