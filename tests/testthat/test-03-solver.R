test_that("T1: результаты Solver совпадают с непосредственным вызовом t.test(var.equal = FALSE)", {
  res <- generate_dataset("T1", TEST_PARAMS$T1, "reject_h0", 20261225, 200)
  sol <- solve_task("T1", res$data)
  d <- res$data
  fit <- stats::t.test(
    x = d$value[d$group == "A"],
    y = d$value[d$group == "B"],
    alternative = "two.sided",
    var.equal = FALSE,
    conf.level = 0.95
  )

  expect_identical(sol$task_id, "T1")
  expect_identical(sol$method$id, "welch_t_test")
  expect_identical(sol$method$r_function, "stats::t.test")
  expect_false(sol$method$r_arguments$var.equal)
  expect_identical(sol$hypotheses$alternative, "two_sided")
  expect_identical(sol$results$statistic, unname(fit$statistic))
  expect_identical(sol$results$df, unname(fit$parameter))
  expect_identical(sol$results$p_value, unname(fit$p.value))
  expect_identical(sol$results$conf_int_low, unname(fit$conf.int[1]))
  expect_identical(sol$results$conf_int_high, unname(fit$conf.int[2]))
  expect_identical(sol$results$estimates$mean_a, unname(fit$estimate[1]))
  expect_identical(sol$results$estimates$mean_b, unname(fit$estimate[2]))
  expect_identical(sol$results$alpha, 0.05)
  expect_identical(sol$decision$reject_h0, unname(fit$p.value) <= 0.05)
  expect_true(sol$assumptions$selection_passed)
  expect_identical(
    sol$formatted$statistic,
    format_statistic(unname(fit$statistic))
  )
  expect_identical(sol$formatted$df, format_df_welch(unname(fit$parameter)))
  expect_identical(sol$formatted$p_value, format_p_value(unname(fit$p.value)))
  expect_match(sol$r_code, "var.equal = FALSE")
})

test_that("T2: результаты Solver совпадают с непосредственным вызовом t.test(paired = TRUE)", {
  res <- generate_dataset("T2", TEST_PARAMS$T2, "not_reject_h0", 20261225, 200)
  sol <- solve_task("T2", res$data)
  d <- res$data
  fit <- stats::t.test(
    x = d$after,
    y = d$before,
    paired = TRUE,
    alternative = "two.sided",
    conf.level = 0.95
  )

  expect_identical(sol$method$id, "paired_t_test")
  expect_true(sol$method$r_arguments$paired)
  expect_identical(sol$results$statistic, unname(fit$statistic))
  expect_identical(sol$results$df, unname(fit$parameter))
  expect_identical(unname(sol$results$df), 29)
  expect_identical(sol$results$p_value, unname(fit$p.value))
  expect_identical(sol$results$conf_int_low, unname(fit$conf.int[1]))
  expect_identical(sol$results$conf_int_high, unname(fit$conf.int[2]))
  expect_identical(sol$results$mean_difference, unname(fit$estimate))
  expect_true(sol$assumptions$selection_passed)
  expect_identical(sol$formatted$df, "29")
  expect_identical(sol$formatted$statistic, format_statistic(unname(fit$statistic)))
  expect_identical(sol$formatted$p_value, format_p_value(unname(fit$p.value)))
  expect_match(sol$r_code, "paired = TRUE")
})

test_that("T3: результаты Solver совпадают с непосредственным вызовом chisq.test(correct = FALSE)", {
  res <- generate_dataset("T3", TEST_PARAMS$T3, "reject_h0", 20261225, 200)
  mat <- as.matrix(res$data[, c("col_1", "col_2", "col_3")])
  sol_matrix <- solve_task("T3", mat)
  sol_csv <- solve_task("T3", res$data)
  fit <- stats::chisq.test(mat, correct = FALSE)

  expect_identical(sol_matrix$method$id, "pearson_chi_square")
  expect_identical(sol_matrix$results$statistic, unname(fit$statistic))
  expect_identical(sol_matrix$results$df, as.numeric(unname(fit$parameter)))
  expect_identical(unname(sol_matrix$results$df), 2)
  expect_identical(sol_matrix$results$p_value, unname(fit$p.value))
  expect_true(sol_matrix$assumptions$all_expected_ge_5)
  expect_true(sol_matrix$assumptions$selection_passed)
  expect_identical(sol_matrix$formatted$df, "2")
  expect_identical(sol_matrix$formatted$statistic, format_statistic(unname(fit$statistic)))
  expect_identical(sol_matrix$formatted$p_value, format_p_value(unname(fit$p.value)))
  expect_match(sol_matrix$r_code, "correct = FALSE")

  expect_identical(sol_csv$results$statistic, sol_matrix$results$statistic)
  expect_identical(sol_csv$results$p_value, sol_matrix$results$p_value)
})

test_that("T1: некорректные входные данные отклоняются", {
  res <- generate_dataset("T1", TEST_PARAMS$T1, "reject_h0", 20261225, 200)
  d <- res$data

  expect_error(solve_task("T1", d[, "group", drop = FALSE]), "некорректная структура")
  expect_error(solve_task("T1", d[1:59, ]), "некорректная структура")

  bad_group <- d
  bad_group$group[1] <- "C"
  expect_error(solve_task("T1", bad_group), "некорректная структура")

  with_na <- d
  with_na$value[1] <- NA
  expect_error(solve_task("T1", with_na), "некорректная структура")

  constant_a <- d
  constant_a$value[constant_a$group == "A"] <- 5
  expect_error(solve_task("T1", constant_a), "нулевая дисперсия")
})

test_that("T2: некорректные входные данные отклоняются", {
  res <- generate_dataset("T2", TEST_PARAMS$T2, "reject_h0", 20261225, 200)
  d <- res$data

  expect_error(solve_task("T2", d[, c("pair_id", "before")]), "некорректная структура")
  expect_error(solve_task("T2", d[1:29, ]), "некорректная структура")

  dup <- d
  dup$pair_id[2] <- dup$pair_id[1]
  expect_error(solve_task("T2", dup), "некорректная структура")

  with_na <- d
  with_na$after[2] <- NA
  expect_error(solve_task("T2", with_na), "некорректная структура")

  constant_diff <- d
  constant_diff$after <- constant_diff$before + 5
  expect_error(solve_task("T2", constant_diff), "нулевая дисперсия")
})

test_that("T3: некорректные входные данные отклоняются, а малые ожидаемые частоты фиксируются", {
  expect_error(solve_task("T3", matrix(1:6, nrow = 3)), "некорректная структура")
  expect_error(solve_task("T3", matrix(c(-1, 21, 20, 20, 20, 20), nrow = 2, byrow = TRUE)), "некорректная структура")
  expect_error(solve_task("T3", matrix(c(20.5, 14.5, 15, 10, 20, 20), nrow = 2, byrow = TRUE)), "некорректная структура")
  expect_error(solve_task("T3", matrix(c(20, 15, 15, 10, 20, 19), nrow = 2, byrow = TRUE)), "некорректная структура")

  bad_csv <- data.frame(row_category = c("row_1", "row_2"), col_1 = c(20, 10), col_2 = c(15, 20))
  expect_error(solve_task("T3", bad_csv), "некорректная структура CSV")

  low_expected <- matrix(c(5, 0, 0, 0, 50, 45), nrow = 2, byrow = TRUE)
  sol_low <- solve_task("T3", low_expected)
  fit_low <- suppressWarnings(stats::chisq.test(low_expected, correct = FALSE))
  expect_identical(sol_low$results$statistic, unname(fit_low$statistic))
  expect_identical(sol_low$results$p_value, unname(fit_low$p.value))
  expect_false(sol_low$assumptions$all_expected_ge_5)
  expect_false(sol_low$assumptions$selection_passed)
  expect_length(sol_low$warnings, 1L)
  expect_match(sol_low$warnings[1], "Ожидаемые частоты меньше")
})

test_that("Некорректные alpha и task_id отклоняются", {
  res <- generate_dataset("T1", TEST_PARAMS$T1, "reject_h0", 20261225, 200)
  expect_error(solve_task("T4", res$data), "Неизвестный")
  expect_error(solve_task("T1", res$data, alpha = 0), "alpha")
  expect_error(solve_task("T1", res$data, alpha = 1), "alpha")
})
