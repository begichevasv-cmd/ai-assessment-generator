# Независимое решение заданий T1-T3 стандартными функциями R.
# Численные результаты сохраняются с полной точностью; округлённые строки
# формируются отдельно в элементе formatted.

check_alpha <- function(alpha) {
  assert_scalar_number(alpha, "alpha")
  if (alpha <= 0 || alpha >= 1) {
    stop("alpha должно быть числом в интервале (0, 1).", call. = FALSE)
  }
  invisible(TRUE)
}

diagnostics_summary <- function(diag) {
  list(
    structure_valid = isTRUE(diag$structure_valid),
    structure_errors = diag$structure_errors,
    selection_passed = isTRUE(diag$selection_passed),
    selection_failures = diag$failures,
    details = diag
  )
}

solve_t1 <- function(data, alpha = MVP_ALPHA) {
  check_alpha(alpha)
  diag <- diagnose_t1_data(data)
  if (!isTRUE(diag$structure_valid)) {
    stop(sprintf(
      "T1: некорректная структура данных: %s",
      paste(diag$structure_errors, collapse = "; ")
    ), call. = FALSE)
  }
  if (isTRUE(diag$groups$A$zero_variance) || isTRUE(diag$groups$B$zero_variance)) {
    stop("T1: нулевая дисперсия в одной из групп — t-критерий не вычислим.", call. = FALSE)
  }

  # Извлекаем группы из проверенной структуры.
  structure <- check_t1_structure(data)
  group_a <- structure$data$group_a
  group_b <- structure$data$group_b

  fit <- stats::t.test(
    x = group_a,
    y = group_b,
    alternative = "two.sided",
    var.equal = FALSE,
    conf.level = 1 - alpha
  )

  statistic <- unname(fit$statistic)
  df <- unname(fit$parameter)
  p_value <- unname(fit$p.value)
  decision <- decide_hypothesis(p_value, alpha)
  alpha_text <- format_alpha(alpha)

  interpretation <- if (decision$reject_h0) {
    sprintf(
      "На уровне значимости %s есть основания отклонить H0: выявлены статистически значимые различия средних значений между группами A и B.",
      alpha_text
    )
  } else {
    sprintf(
      "На уровне значимости %s нет оснований отклонить H0: данные не дают достаточных оснований утверждать различия средних значений между группами A и B.",
      alpha_text
    )
  }

  list(
    task_id = "T1",
    method = list(
      id = "welch_t_test",
      title = "t-критерий Уэлча для двух независимых выборок (двусторонний)",
      r_function = "stats::t.test",
      r_arguments = list(
        alternative = "two.sided",
        var.equal = FALSE,
        conf.level = 1 - alpha
      )
    ),
    hypotheses = list(
      h0 = "μ_A = μ_B: средние значения в двух генеральных совокупностях равны",
      h1 = "μ_A ≠ μ_B: средние значения в двух генеральных совокупностях различаются",
      alternative = "two_sided"
    ),
    assumptions = diagnostics_summary(diag),
    results = list(
      statistic = statistic,
      df = df,
      p_value = p_value,
      alpha = alpha,
      conf_level = 1 - alpha,
      conf_int_low = unname(fit$conf.int[1]),
      conf_int_high = unname(fit$conf.int[2]),
      estimates = list(
        mean_a = unname(fit$estimate[1]),
        mean_b = unname(fit$estimate[2])
      ),
      mean_difference = unname(fit$estimate[1] - fit$estimate[2]),
      standard_error = unname(fit$stderr)
    ),
    decision = decision,
    interpretation = interpretation,
    r_code = sprintf(
      't.test(x = group_a, y = group_b, alternative = "two.sided", var.equal = FALSE, conf.level = %s)',
      format(1 - alpha, scientific = FALSE, trim = TRUE)
    ),
    formatted = list(
      statistic = format_statistic(statistic),
      df = format_df_for_task("T1", df),
      p_value = format_p_value(p_value),
      alpha = alpha_text,
      decision_text = decision$text
    )
  )
}

solve_t2 <- function(data, alpha = MVP_ALPHA) {
  check_alpha(alpha)
  diag <- diagnose_t2_data(data)
  if (!isTRUE(diag$structure_valid)) {
    stop(sprintf(
      "T2: некорректная структура данных: %s",
      paste(diag$structure_errors, collapse = "; ")
    ), call. = FALSE)
  }
  if (isTRUE(diag$differences$zero_variance)) {
    stop("T2: нулевая дисперсия разностей парных наблюдений — парный t-критерий не вычислим.", call. = FALSE)
  }

  structure <- check_t2_structure(data)
  before <- structure$data$before
  after <- structure$data$after

  fit <- stats::t.test(
    x = after,
    y = before,
    paired = TRUE,
    alternative = "two.sided",
    conf.level = 1 - alpha
  )

  statistic <- unname(fit$statistic)
  df <- unname(fit$parameter)
  p_value <- unname(fit$p.value)
  decision <- decide_hypothesis(p_value, alpha)
  alpha_text <- format_alpha(alpha)

  interpretation <- if (decision$reject_h0) {
    sprintf(
      "На уровне значимости %s есть основания отклонить H0: средняя разность показателей after и before статистически значимо отличается от нуля.",
      alpha_text
    )
  } else {
    sprintf(
      "На уровне значимости %s нет оснований отклонить H0: данные не дают достаточных оснований утверждать, что средняя разность показателей after и before отличается от нуля.",
      alpha_text
    )
  }

  list(
    task_id = "T2",
    method = list(
      id = "paired_t_test",
      title = "Парный t-критерий (двусторонний)",
      r_function = "stats::t.test",
      r_arguments = list(
        paired = TRUE,
        alternative = "two.sided",
        conf.level = 1 - alpha
      )
    ),
    hypotheses = list(
      h0 = "μ_d = 0, где d = after − before: средняя разность парных наблюдений равна нулю",
      h1 = "μ_d ≠ 0, где d = after − before: средняя разность парных наблюдений отличается от нуля",
      alternative = "two_sided"
    ),
    assumptions = diagnostics_summary(diag),
    results = list(
      statistic = statistic,
      df = df,
      p_value = p_value,
      alpha = alpha,
      conf_level = 1 - alpha,
      conf_int_low = unname(fit$conf.int[1]),
      conf_int_high = unname(fit$conf.int[2]),
      mean_difference = unname(fit$estimate),
      standard_error = unname(fit$stderr)
    ),
    decision = decision,
    interpretation = interpretation,
    r_code = sprintf(
      't.test(x = after, y = before, paired = TRUE, alternative = "two.sided", conf.level = %s)',
      format(1 - alpha, scientific = FALSE, trim = TRUE)
    ),
    formatted = list(
      statistic = format_statistic(statistic),
      df = format_df_for_task("T2", df),
      p_value = format_p_value(p_value),
      alpha = alpha_text,
      decision_text = decision$text
    )
  )
}

solve_t3 <- function(mat, alpha = MVP_ALPHA) {
  check_alpha(alpha)
  diag <- diagnose_t3_data(mat)
  if (!isTRUE(diag$structure_valid)) {
    stop(sprintf(
      "T3: некорректная структура таблицы сопряжённости: %s",
      paste(diag$structure_errors, collapse = "; ")
    ), call. = FALSE)
  }

  structure <- check_t3_structure(mat)
  observed <- structure$matrix
  expected <- outer(rowSums(observed), colSums(observed)) / sum(observed)
  all_ge_5 <- all(expected >= T3_MIN_EXPECTED)

  # Предупреждение о малых ожидаемых частотах отражается в поле warnings,
  # а не теряется и не подменяет результат.
  fit <- suppressWarnings(stats::chisq.test(x = observed, correct = FALSE))

  statistic <- unname(fit$statistic)
  df <- as.numeric(unname(fit$parameter))
  p_value <- unname(fit$p.value)
  decision <- decide_hypothesis(p_value, alpha)
  alpha_text <- format_alpha(alpha)

  warnings <- character(0)
  if (!all_ge_5) {
    warnings <- c(warnings, sprintf(
      "Ожидаемые частоты меньше %.1f (минимальная %.4f): приближение хи-квадрат может быть неточным.",
      T3_MIN_EXPECTED, min(expected)
    ))
  }

  interpretation <- if (decision$reject_h0) {
    sprintf(
      "На уровне значимости %s есть основания отклонить H0: выявлена статистически значимая связь между категориальными переменными.",
      alpha_text
    )
  } else {
    sprintf(
      "На уровне значимости %s нет оснований отклонить H0: данные не дают достаточных оснований утверждать наличие связи между категориальными переменными.",
      alpha_text
    )
  }

  list(
    task_id = "T3",
    method = list(
      id = "pearson_chi_square",
      title = "Критерий хи-квадрат Пирсона для проверки независимости (без поправки на непрерывность)",
      r_function = "stats::chisq.test",
      r_arguments = list(correct = FALSE)
    ),
    hypotheses = list(
      h0 = "Категориальные переменные независимы (связи нет)",
      h1 = "Категориальные переменные зависимы (связь есть)"
    ),
    assumptions = list(
      structure_valid = TRUE,
      structure_errors = character(0),
      selection_passed = isTRUE(diag$selection_passed),
      selection_failures = diag$failures,
      all_expected_ge_5 = all_ge_5,
      min_expected = min(expected),
      details = diag
    ),
    results = list(
      statistic = statistic,
      df = df,
      p_value = p_value,
      alpha = alpha,
      observed = matrix_to_rows(observed),
      expected = matrix_to_rows(expected),
      min_expected = min(expected),
      all_expected_ge_5 = all_ge_5
    ),
    warnings = warnings,
    decision = decision,
    interpretation = interpretation,
    r_code = "chisq.test(x = observed, correct = FALSE)",
    formatted = list(
      statistic = format_statistic(statistic),
      df = format_df_for_task("T3", df),
      p_value = format_p_value(p_value),
      alpha = alpha_text,
      decision_text = decision$text
    )
  )
}

solve_task <- function(task_id, data, alpha = MVP_ALPHA) {
  validate_task_id(task_id)
  check_alpha(alpha)
  if (task_id == "T1") {
    return(solve_t1(data, alpha = alpha))
  }
  if (task_id == "T2") {
    return(solve_t2(data, alpha = alpha))
  }
  if (is.matrix(data)) {
    return(solve_t3(data, alpha = alpha))
  }
  parsed <- parse_t3_csv(data)
  if (!parsed$valid) {
    stop(sprintf(
      "T3: некорректная структура CSV: %s",
      paste(parsed$errors, collapse = "; ")
    ), call. = FALSE)
  }
  solve_t3(parsed$matrix, alpha = alpha)
}
