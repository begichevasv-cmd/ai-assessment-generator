# Общие константы и вспомогательные функции вычислительного модуля.
# Модуль использует только установленную R 4.2.2 и уже имеющиеся пакеты (jsonlite).

MVP_ALPHA <- 0.05
FORBIDDEN_P_LOWER <- 0.04
FORBIDDEN_P_UPPER <- 0.06
SHAPIRO_ALPHA <- 0.05
MAX_ABS_SKEWNESS <- 1.0
TUKEY_IQR_MULTIPLIER <- 3.0
DEFAULT_MAX_ATTEMPTS <- 100L

T1_N_PER_GROUP <- 30L
T2_PAIRS <- 30L
T3_N <- 100L
T3_DIM <- c(2L, 3L)
T3_MIN_EXPECTED <- 5.0

VALID_TASK_IDS <- c("T1", "T2", "T3")
VALID_TARGET_OUTCOMES <- c("reject_h0", "not_reject_h0")
VALID_REVIEW_MODES <- c("smoke_test", "single_task", "full_review")
VALID_CHECK_STATUSES <- c("pass", "fail", "not_applicable", "not_verified")
VALID_OVERALL_STATUSES <- c("pass", "needs_fix", "unresolved")

DEFAULT_RNG_KIND <- list(
  kind = "Mersenne-Twister",
  normal_kind = "Inversion",
  sample_kind = "Rejection"
)

# ---------------------------------------------------------------------------
# Проверки аргументов и идентификаторов
# ---------------------------------------------------------------------------

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

is_scalar_number <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x)
}

assert_scalar_number <- function(x, name) {
  if (!is_scalar_number(x)) {
    stop(sprintf("Параметр '%s' должен быть одним конечным числом.", name), call. = FALSE)
  }
  invisible(TRUE)
}

assert_scalar_string <- function(x, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    stop(sprintf("Параметр '%s' должен быть непустой строкой.", name), call. = FALSE)
  }
  invisible(TRUE)
}

validate_task_id <- function(task_id) {
  assert_scalar_string(task_id, "task_id")
  if (!task_id %in% VALID_TASK_IDS) {
    stop(sprintf(
      "Неизвестный идентификатор задания '%s'. Допустимы: %s.",
      task_id, paste(VALID_TASK_IDS, collapse = ", ")
    ), call. = FALSE)
  }
  invisible(task_id)
}

validate_run_id <- function(run_id) {
  assert_scalar_string(run_id, "run_id")
  if (!grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", run_id)) {
    stop(sprintf(
      "Некорректный run_id '%s': допустимы латинские буквы, цифры, '_' и '-'.",
      run_id
    ), call. = FALSE)
  }
  invisible(run_id)
}

validate_variant_id <- function(variant_id) {
  assert_scalar_string(variant_id, "variant_id")
  if (!grepl("^V[0-9]+$", variant_id)) {
    stop(sprintf("Некорректный variant_id '%s': ожидается формат V1, V2, ...", variant_id), call. = FALSE)
  }
  invisible(variant_id)
}

validate_artifact_ids <- function(variant_id, task_id) {
  validate_variant_id(variant_id)
  validate_task_id(task_id)
  invisible(TRUE)
}

make_artifact_id <- function(variant_id, task_id) {
  validate_artifact_ids(variant_id, task_id)
  paste(variant_id, task_id, sep = "_")
}

# ---------------------------------------------------------------------------
# Форматирование числовых ответов (только для материалов преподавателя и студентов)
# ---------------------------------------------------------------------------

# Числа в JSON и внутренних объектах хранятся с полной точностью.
# Эти функции используются только при подготовке представляемых строк.

normalize_decimal_mark <- function(decimal_mark) {
  if (!is.character(decimal_mark) || length(decimal_mark) != 1L || !decimal_mark %in% c(".", ",")) {
    stop("decimal_mark должен быть '.' или ','.", call. = FALSE)
  }
  decimal_mark
}

format_fixed <- function(x, digits, decimal_mark = ",") {
  assert_scalar_number(x, "x")
  normalize_decimal_mark(decimal_mark)
  s <- sprintf(paste0("%.", as.integer(digits), "f"), x)
  if (decimal_mark == ",") {
    s <- sub(".", ",", s, fixed = TRUE)
  }
  s
}

format_statistic <- function(x, decimal_mark = ",") {
  format_fixed(x, 3L, decimal_mark = decimal_mark)
}

# Число степеней свободы Уэлча — 3 знака после запятой.
format_df_welch <- function(df, decimal_mark = ",") {
  format_fixed(df, 3L, decimal_mark = decimal_mark)
}

# Число степеней свободы остальных критериев MVP — целое число.
format_df_integer <- function(df) {
  assert_scalar_number(df, "df")
  if (abs(df - round(df)) > 1e-9) {
    stop("Ожидалось целое число степеней свободы.", call. = FALSE)
  }
  sprintf("%d", as.integer(round(df)))
}

format_df_for_task <- function(task_id, df, decimal_mark = ",") {
  if (identical(task_id, "T1")) {
    return(format_df_welch(df, decimal_mark = decimal_mark))
  }
  format_df_integer(df)
}

# p-value — 4 знака после запятой; при p < 0,0001 — запись "< 0,0001".
format_p_value <- function(p, decimal_mark = ",") {
  assert_scalar_number(p, "p")
  if (p < 0 || p > 1) {
    stop("p-value должно находиться в интервале [0, 1].", call. = FALSE)
  }
  normalize_decimal_mark(decimal_mark)
  if (p < 0.0001) {
    return(paste0("< 0", decimal_mark, "0001"))
  }
  format_fixed(p, 4L, decimal_mark = decimal_mark)
}

format_alpha <- function(alpha = MVP_ALPHA, decimal_mark = ",") {
  assert_scalar_number(alpha, "alpha")
  s <- format(alpha, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
  if (decimal_mark == ",") {
    s <- sub(".", ",", s, fixed = TRUE)
  }
  s
}

# ---------------------------------------------------------------------------
# Статистическое решение
# ---------------------------------------------------------------------------

# H0 отклоняется при p-value <= alpha (по неокруглённому p-value).
decide_hypothesis <- function(p_value, alpha = MVP_ALPHA) {
  assert_scalar_number(p_value, "p_value")
  assert_scalar_number(alpha, "alpha")
  if (p_value < 0 || p_value > 1) {
    stop("p_value должно находиться в интервале [0, 1].", call. = FALSE)
  }
  reject <- p_value <= alpha
  list(
    reject_h0 = reject,
    decision_key = if (reject) "reject_h0" else "not_reject_h0",
    text = if (reject) {
      "H0 отклоняется, так как p-value ≤ α."
    } else {
      "Нет оснований отклонить H0, так как p-value > α."
    }
  )
}

# Запрет p-value в интервале [0,04; 0,06] относится только к основному критерию.
is_forbidden_p_value <- function(p_value,
                                 lower = FORBIDDEN_P_LOWER,
                                 upper = FORBIDDEN_P_UPPER) {
  assert_scalar_number(p_value, "p_value")
  p_value >= lower && p_value <= upper
}

# ---------------------------------------------------------------------------
# Seed и воспроизводимость
# ---------------------------------------------------------------------------

validate_base_seed <- function(base_seed) {
  if (!is_scalar_number(base_seed) || base_seed < 0 || base_seed != floor(base_seed)) {
    stop("base_seed должен быть неотрицательным целым числом.", call. = FALSE)
  }
  invisible(TRUE)
}

validate_max_attempts <- function(max_attempts) {
  if (!is_scalar_number(max_attempts) || max_attempts < 1 || max_attempts != floor(max_attempts)) {
    stop("max_attempts должен быть целым числом не меньше 1.", call. = FALSE)
  }
  invisible(TRUE)
}

# Фактически использованный seed для попытки attempt (нумерация с 1).
derive_attempt_seed <- function(base_seed, attempt) {
  validate_base_seed(base_seed)
  if (!is_scalar_number(attempt) || attempt < 1 || attempt != floor(attempt)) {
    stop("attempt должен быть целым числом не меньше 1.", call. = FALSE)
  }
  seed <- base_seed + attempt - 1
  if (seed > .Machine$integer.max) {
    stop("Фактически использованный seed превышает максимальное целое число R.", call. = FALSE)
  }
  as.integer(seed)
}

set_reproducible_seed <- function(seed) {
  suppressWarnings(RNGkind(
    kind = DEFAULT_RNG_KIND$kind,
    normal.kind = DEFAULT_RNG_KIND$normal_kind,
    sample.kind = DEFAULT_RNG_KIND$sample_kind
  ))
  set.seed(seed)
  invisible(TRUE)
}

r_version_string <- function() {
  paste(R.version$major, R.version$minor, sep = ".")
}

# ---------------------------------------------------------------------------
# Файлы: JSON, CSV, MD5
# ---------------------------------------------------------------------------

require_jsonlite <- function() {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Для работы с JSON требуется уже установленный пакет jsonlite.", call. = FALSE)
  }
  invisible(TRUE)
}

normalize_path <- function(path) {
  gsub("\\\\", "/", path)
}

ensure_parent_dir <- function(path) {
  parent <- dirname(path)
  if (!dir.exists(parent)) {
    dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  }
  invisible(TRUE)
}

write_json_file <- function(x, path) {
  require_jsonlite()
  ensure_parent_dir(path)
  json <- jsonlite::toJSON(
    x,
    auto_unbox = TRUE,
    pretty = TRUE,
    digits = 17,
    null = "null",
    na = "null"
  )
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(paste0(as.character(json), "\n"))), con)
  invisible(path)
}

read_json_file <- function(path) {
  require_jsonlite()
  if (!file.exists(path)) {
    stop(sprintf("Файл не найден: %s", path), call. = FALSE)
  }
  txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

csv_escape_field <- function(x) {
  x <- as.character(x)
  needs_quotes <- grepl('[",\r\n]', x)
  x[needs_quotes] <- paste0('"', gsub('"', '""', x[needs_quotes], fixed = TRUE), '"')
  x
}

# Запись CSV с сохранением полной точности чисел (17 значащих цифр).
write_csv_file <- function(df, path) {
  if (!is.data.frame(df)) {
    stop("write_csv_file ожидает data.frame.", call. = FALSE)
  }
  ensure_parent_dir(path)
  header <- paste(csv_escape_field(names(df)), collapse = ",")
  rows <- character(nrow(df))
  if (nrow(df) > 0L) {
    cols <- lapply(df, function(col) {
      if (is.integer(col)) {
        if (anyNA(col)) "NA" else as.character(col)
      } else if (is.numeric(col)) {
        ifelse(is.na(col), "NA", sprintf("%.17g", col))
      } else if (is.logical(col)) {
        ifelse(is.na(col), "NA", ifelse(col, "TRUE", "FALSE"))
      } else {
        ifelse(is.na(col), "NA", csv_escape_field(col))
      }
    })
    row_matrix <- do.call(cbind, cols)
    if (is.null(dim(row_matrix))) {
      row_matrix <- matrix(row_matrix, nrow = nrow(df), ncol = ncol(df))
    }
    rows <- apply(row_matrix, 1L, paste, collapse = ",")
  }
  lines <- c(header, rows)
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), "\n"))), con)
  invisible(path)
}

read_csv_file <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Файл не найден: %s", path), call. = FALSE)
  }
  utils::read.csv(
    path,
    header = TRUE,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    fileEncoding = "UTF-8"
  )
}

md5_file <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("Файл не найден: %s", path), call. = FALSE)
  }
  unname(as.character(tools::md5sum(path)))
}

# ---------------------------------------------------------------------------
# Разбор аргументов командной строки
# ---------------------------------------------------------------------------

parse_cli_args <- function(args) {
  if (length(args) == 0L) {
    return(list())
  }
  if (length(args) %% 2L != 0L) {
    stop("Аргументы командной строки должны передаваться парами --имя значение.", call. = FALSE)
  }
  keys <- args[seq(1L, length(args), by = 2L)]
  values <- args[seq(2L, length(args), by = 2L)]
  if (!all(grepl("^--[A-Za-z][A-Za-z0-9_-]*$", keys))) {
    stop("Каждый аргумент должен начинаться с '--'.", call. = FALSE)
  }
  opts <- as.list(values)
  names(opts) <- sub("^--", "", keys)
  opts
}

require_cli_args <- function(opts, required, script_name) {
  missing <- setdiff(required, names(opts))
  if (length(missing) > 0L) {
    stop(sprintf(
      "%s: не заданы обязательные аргументы: %s. Использование: --%s.",
      script_name,
      paste0("--", missing, collapse = ", "),
      paste(required, collapse = " <значение> --")
    ), call. = FALSE)
  }
  invisible(TRUE)
}

script_directory <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) == 0L) {
    return(normalizePath(getwd(), winslash = "/"))
  }
  dirname(normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/"))
}
