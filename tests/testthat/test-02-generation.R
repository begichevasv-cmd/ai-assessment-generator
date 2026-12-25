test_that("Генерация воспроизводима, сохраняет seed и даёт нужные размеры и структуру", {
  for (task in c("T1", "T2", "T3")) {
    res1 <- generate_dataset(
      task, TEST_PARAMS[[task]], "reject_h0",
      base_seed = 20261225, max_attempts = 200
    )
    res2 <- generate_dataset(
      task, TEST_PARAMS[[task]], "reject_h0",
      base_seed = 20261225, max_attempts = 200
    )
    expect_identical(res1$data, res2$data)
    expect_identical(res1$metadata, res2$metadata)

    meta <- res1$metadata
    expect_identical(meta$task_id, task)
    expect_identical(meta$base_seed, 20261225L)
    expect_true(meta$seed_used >= meta$base_seed)
    expect_true(meta$attempt >= 1L && meta$attempt <= meta$max_attempts)
    expect_identical(meta$attempts_used, meta$attempt)
    expect_identical(meta$target_outcome, "reject_h0")
    expect_identical(meta$main_test$decision_key, "reject_h0")
    expect_true(meta$main_test$target_achieved)
    expect_false(meta$main_test$forbidden_p_value_hit)
    expect_true(meta$diagnostics$selection_passed)
    expect_identical(meta$r_version, "4.2.2")

    # Фактически использованный seed воспроизводит тот же набор данных.
    set_reproducible_seed(meta$seed_used)
    raw <- generate_candidate(task, normalize_params(task, TEST_PARAMS[[task]]))
    expect_identical(raw, res1$data)

    # Повторный запуск с seed_used и одной попыткой даёт те же данные.
    res_repro <- generate_dataset(
      task, TEST_PARAMS[[task]], "reject_h0",
      base_seed = meta$seed_used, max_attempts = 1
    )
    expect_identical(res_repro$data, res1$data)
    expect_identical(res_repro$metadata$seed_used, meta$seed_used)
    expect_identical(res_repro$metadata$attempt, 1L)

    if (task == "T1") {
      expect_identical(nrow(res1$data), 60L)
      expect_identical(names(res1$data), c("group", "value"))
      expect_identical(as.integer(table(res1$data$group)[c("A", "B")]), c(30L, 30L))
      expect_true(check_t1_structure(res1$data)$valid)
    } else if (task == "T2") {
      expect_identical(nrow(res1$data), 30L)
      expect_identical(names(res1$data), c("pair_id", "before", "after"))
      expect_identical(length(unique(res1$data$pair_id)), 30L)
      expect_true(check_t2_structure(res1$data)$valid)
    } else {
      expect_identical(nrow(res1$data), 2L)
      expect_identical(names(res1$data), c("row_category", "col_1", "col_2", "col_3"))
      mat <- as.matrix(res1$data[, c("col_1", "col_2", "col_3")])
      expect_true(check_t3_structure(mat)$valid)
      expect_equal(sum(mat), 100)
      expected <- outer(rowSums(mat), colSums(mat)) / sum(mat)
      expect_true(all(expected >= 5))
      expect_true(meta$diagnostics$all_expected_ge_5)
    }
  }
})

test_that("Для каждого типа задания достижимы оба статистических исхода", {
  for (task in c("T1", "T2", "T3")) {
    for (target in c("reject_h0", "not_reject_h0")) {
      res <- generate_dataset(
        task, TEST_PARAMS[[task]], target,
        base_seed = 20261225, max_attempts = 200
      )
      meta <- res$metadata
      p <- meta$main_test$p_value

      expect_identical(meta$target_outcome, target)
      expect_identical(meta$main_test$decision_key, target)
      expect_true(meta$main_test$target_achieved)
      expect_false(meta$main_test$forbidden_p_value_hit)
      expect_true(meta$diagnostics$selection_passed)

      # Основной критерий не попадает в запрещённый интервал [0,04; 0,06].
      expect_false(is_forbidden_p_value(p))
      if (target == "reject_h0") {
        expect_true(p <= 0.05)
        expect_lt(p, 0.04)
      } else {
        expect_true(p > 0.05)
        expect_gt(p, 0.06)
      }

      # Сверка с непосредственным вызовом стандартных функций R.
      if (task == "T1") {
        d <- res$data
        fit <- stats::t.test(
          d$value[d$group == "A"], d$value[d$group == "B"],
          alternative = "two.sided", var.equal = FALSE
        )
      } else if (task == "T2") {
        d <- res$data
        fit <- stats::t.test(
          d$after, d$before,
          paired = TRUE, alternative = "two.sided"
        )
      } else {
        mat <- as.matrix(res$data[, c("col_1", "col_2", "col_3")])
        fit <- stats::chisq.test(mat, correct = FALSE)
      }
      expect_identical(p, unname(fit$p.value))
    }
  }
})

test_that("Исчерпание попыток даёт явную ошибку для каждого типа задания", {
  for (task in c("T1", "T2", "T3")) {
    expect_error(
      generate_dataset(
        task, IMPOSSIBLE_PARAMS[[task]], "not_reject_h0",
        base_seed = 20261225, max_attempts = 1
      ),
      "Не удалось подобрать данные"
    )
  }
})

test_that("Некорректные параметры генерации отклоняются с понятной ошибкой", {
  expect_error(
    generate_dataset("T1", list(mu_a = 50, mu_b = 50, sd_a = 0, sd_b = 10), "reject_h0", 1, 5),
    "sd_a"
  )
  expect_error(
    generate_dataset("T1", list(mu_a = 50, mu_b = 50, sd_a = 8), "reject_h0", 1, 5),
    "отсутствуют"
  )
  expect_error(
    generate_dataset("T2", list(mu_before = 1, sd_before = 1, mu_diff = 0, sd_diff = -1), "reject_h0", 1, 5),
    "sd_diff"
  )
  expect_error(
    generate_dataset("T3", list(cell_probs = matrix(rep(1 / 5, 6), nrow = 2)), "reject_h0", 1, 5),
    "сумма"
  )
  expect_error(
    generate_dataset("T3", list(cell_probs = matrix(c(0.5, 0.5, 0, 0, 0, 0), nrow = 2, byrow = TRUE)), "reject_h0", 1, 5),
    "больше нуля"
  )
  expect_error(
    generate_dataset("T1", TEST_PARAMS$T1, "unknown_outcome", 1, 5),
    "target_outcome"
  )
  expect_error(
    generate_dataset("T1", TEST_PARAMS$T1, "reject_h0", 1, 0),
    "max_attempts"
  )
  expect_error(
    generate_dataset("T4", TEST_PARAMS$T1, "reject_h0", 1, 5),
    "Неизвестный"
  )
})
