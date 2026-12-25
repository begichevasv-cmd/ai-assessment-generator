test_that("Числовое форматирование соответствует принятым правилам", {
  expect_identical(format_statistic(1.23456), "1,235")
  expect_identical(format_statistic(-5.0891), "-5,089")
  expect_identical(format_statistic(1.23456, decimal_mark = "."), "1.235")

  expect_identical(format_df_welch(57.6804), "57,680")
  expect_identical(format_df_integer(29), "29")
  expect_identical(format_df_integer(2), "2")
  expect_error(format_df_integer(29.5), "целое")

  expect_identical(format_df_for_task("T1", 57.6804), "57,680")
  expect_identical(format_df_for_task("T2", 29), "29")
  expect_identical(format_df_for_task("T3", 2), "2")

  expect_identical(format_p_value(0.03267), "0,0327")
  expect_identical(format_p_value(0.5), "0,5000")
  expect_identical(format_p_value(0.0001), "0,0001")
  expect_identical(format_p_value(0.000099), "< 0,0001")
  expect_identical(format_p_value(0.0001, decimal_mark = "."), "0.0001")
  expect_identical(format_p_value(0.00005, decimal_mark = "."), "< 0.0001")
})

test_that("Статистическое решение принимается по неокруглённому p-value и правилу p <= alpha", {
  at_boundary <- decide_hypothesis(0.05, 0.05)
  expect_true(at_boundary$reject_h0)
  expect_identical(at_boundary$decision_key, "reject_h0")
  expect_match(at_boundary$text, "H0 отклоняется")

  above <- decide_hypothesis(0.0500001, 0.05)
  expect_false(above$reject_h0)
  expect_identical(above$decision_key, "not_reject_h0")
  expect_match(above$text, "Нет оснований отклонить H0")

  # Оба значения округляются до 0,0500, но решение различается:
  # оно принимается по неокруглённому p-value.
  low <- decide_hypothesis(0.04999, 0.05)
  high <- decide_hypothesis(0.05001, 0.05)
  expect_identical(format_p_value(0.04999), "0,0500")
  expect_identical(format_p_value(0.05001), "0,0500")
  expect_true(low$reject_h0)
  expect_false(high$reject_h0)
})

test_that("Запрет p-value в [0,04; 0,06] применяется только к основному критерию", {
  expect_true(is_forbidden_p_value(0.04))
  expect_true(is_forbidden_p_value(0.05))
  expect_true(is_forbidden_p_value(0.06))
  expect_false(is_forbidden_p_value(0.0399))
  expect_false(is_forbidden_p_value(0.0601))

  # Вектор, у которого p-value Шапиро — Уилка попадает в [0,04; 0,06],
  # но остальные критерии отбора выполнены, проходит диагностику.
  set_reproducible_seed(141)
  x <- rnorm(30)
  diag <- diagnose_vector(x, "diagnostic_probe")
  expect_true(is_forbidden_p_value(diag$shapiro$p_value))
  expect_true(diag$shapiro$p_greater_than_0_05)
  expect_true(diag$passes_selection)
  expect_length(diag$selection_failures, 0)
})

test_that("Идентификаторы артефактов стабильны и проверяются", {
  expect_identical(make_artifact_id("V1", "T2"), "V1_T2")
  expect_identical(make_artifact_id("V5", "T3"), "V5_T3")
  expect_error(validate_variant_id("1"), "V1")
  expect_error(validate_task_id("T4"), "Неизвестный")
  expect_error(validate_run_id("run/1"), "run_id")
  expect_error(validate_run_id(""), "run_id")
})

test_that("Seed воспроизводит генератор случайных чисел и сохраняет номер попытки", {
  expect_identical(derive_attempt_seed(1000, 1), 1000L)
  expect_identical(derive_attempt_seed(1000, 3), 1002L)
  expect_error(derive_attempt_seed(-1, 1), "base_seed")
  expect_error(derive_attempt_seed(1000, 0), "attempt")

  set_reproducible_seed(42)
  a <- rnorm(5)
  set_reproducible_seed(42)
  b <- rnorm(5)
  expect_identical(a, b)
})

test_that("Характеристики распределения и границы Тьюки считаются корректно", {
  x <- c(-1, 0, 1)
  expect_equal(compute_skewness(x), 0, tolerance = 1e-12)
  expect_equal(compute_excess_kurtosis(x), -1.5, tolerance = 1e-12)
  expect_true(is.na(compute_skewness(rep(5, 10))))
  expect_true(is.na(compute_excess_kurtosis(rep(5, 10))))

  x_out <- c(1:20, 1000)
  fences <- tukey_outer_fences(x_out)
  expect_equal(fences$q1, 6)
  expect_equal(fences$q3, 16)
  expect_equal(fences$iqr, 10)
  expect_equal(fences$upper, 46)
  expect_identical(find_tukey_outer_outliers(x_out), 21L)

  diag_out <- diagnose_vector(x_out, "with_extreme")
  expect_false(diag_out$passes_selection)
  expect_identical(diag_out$outlier_count, 1L)
  expect_identical(diag_out$outlier_values, 1000)
  expect_false(diag_out$no_outer_outliers)

  x_moderate <- c(1:20, 30)
  diag_moderate <- diagnose_vector(x_moderate, "moderate")
  expect_true(diag_moderate$no_outer_outliers)
  expect_identical(diag_moderate$outlier_count, 0L)
})

test_that("Пропуски и нулевая дисперсия отклоняются диагностикой", {
  diag_na <- diagnose_vector(c(1:10, NA), "with_na")
  expect_false(diag_na$passes_selection)
  expect_true(any(grepl("пропуски", diag_na$selection_failures)))

  diag_const <- diagnose_vector(rep(5, 30), "constant")
  expect_false(diag_const$passes_selection)
  expect_true(diag_const$zero_variance)
  expect_true(any(grepl("нулевая дисперсия", diag_const$selection_failures)))

  diag_inf <- diagnose_vector(c(1:30, Inf), "with_inf")
  expect_false(diag_inf$passes_selection)
})

test_that("T1 диагностируется отдельно по каждой группе", {
  set_reproducible_seed(141)
  normal_group <- rnorm(30)
  group_b <- normal_group
  group_b[30] <- 1000
  data <- data.frame(
    group = c(rep("A", 30), rep("B", 30)),
    value = c(normal_group, group_b),
    stringsAsFactors = FALSE
  )
  diag <- diagnose_t1_data(data)
  expect_true(diag$structure_valid)
  expect_false(diag$selection_passed)
  expect_true(diag$groups$A$passes_selection)
  expect_false(diag$groups$B$passes_selection)
  expect_true(diag$groups$B$outlier_count >= 1L)
  expect_true(any(grepl("group_B", diag$failures)))

  bad_labels <- data
  bad_labels$group[1] <- "C"
  expect_false(check_t1_structure(bad_labels)$valid)
  expect_false(check_t1_structure(data[1:59, ])$valid)
  bad_value <- data
  bad_value$value[1] <- NA
  expect_false(check_t1_structure(bad_value)$valid)
})

test_that("T2 диагностируется по разностям парных наблюдений", {
  set_reproducible_seed(141)
  before <- rnorm(30)
  constant_diff <- data.frame(
    pair_id = sprintf("P%02d", 1:30),
    before = before,
    after = before + 5,
    stringsAsFactors = FALSE
  )
  diag <- diagnose_t2_data(constant_diff)
  expect_true(diag$structure_valid)
  expect_false(diag$selection_passed)
  expect_true(diag$differences$zero_variance)

  duplicated <- constant_diff
  duplicated$pair_id[2] <- duplicated$pair_id[1]
  expect_false(check_t2_structure(duplicated)$valid)

  wrong_n <- constant_diff[1:29, ]
  expect_false(check_t2_structure(wrong_n)$valid)

  with_na <- constant_diff
  with_na$after[3] <- NA
  expect_false(check_t2_structure(with_na)$valid)
})

test_that("T3 проверяет размерность, целочисленность, объём и ожидаемые частоты", {
  valid <- matrix(c(20, 15, 15, 10, 20, 20), nrow = 2, byrow = TRUE)
  diag <- diagnose_t3_data(valid)
  expect_true(diag$structure_valid)
  expect_true(diag$selection_passed)
  expect_true(diag$all_expected_ge_5)
  expect_true(diag$min_expected >= 5)

  expect_false(check_t3_structure(matrix(1:6, nrow = 3, ncol = 2))$valid)
  expect_false(check_t3_structure(matrix(c(-1, 21, 20, 20, 20, 20), nrow = 2, byrow = TRUE))$valid)
  expect_false(check_t3_structure(matrix(c(20.5, 14.5, 15, 10, 20, 20), nrow = 2, byrow = TRUE))$valid)
  expect_false(check_t3_structure(matrix(c(20, 15, 15, 10, 20, 19), nrow = 2, byrow = TRUE))$valid)

  low_expected <- matrix(c(5, 0, 0, 0, 50, 45), nrow = 2, byrow = TRUE)
  diag_low <- diagnose_t3_data(low_expected)
  expect_true(diag_low$structure_valid)
  expect_false(diag_low$selection_passed)
  expect_false(diag_low$all_expected_ge_5)
  expect_lt(diag_low$min_expected, 5)

  csv_valid <- data.frame(
    row_category = c("row_1", "row_2"),
    col_1 = c(20, 10),
    col_2 = c(15, 20),
    col_3 = c(15, 20),
    stringsAsFactors = FALSE
  )
  parsed <- parse_t3_csv(csv_valid)
  expect_true(parsed$valid)
  expect_true(diagnose_t3_csv(csv_valid)$selection_passed)
  expect_false(parse_t3_csv(csv_valid[, c("row_category", "col_1", "col_2")])$valid)
  expect_false(parse_t3_csv(csv_valid[1, , drop = FALSE])$valid)
})
