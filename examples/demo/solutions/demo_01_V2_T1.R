# ============================================================================
# Демонстрационный режим, вариант V2, задание T1
# Проверка гипотезы о равенстве средних двух независимых групп
# (t-критерий Уэлча для двух независимых выборок, двусторонний)
#
# ВНИМАНИЕ: в демонстрационном режиме этот скрипт НЕ запускался,
# численные результаты не вычислялись. Скрипт предназначен для
# ручного запуска преподавателем в R 4.2.2.
# ============================================================================

# Путь к CSV по умолчанию (относительно корня проекта)
default_data_path <- "examples/demo/data/demo_01_V2_T1.csv"

# Необязательный путь к CSV можно передать аргументом командной строки
args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1L && nzchar(args[1])) {
  data_path <- args[1]
} else {
  data_path <- default_data_path
}

if (!file.exists(data_path)) {
  stop("Файл данных не найден: ", data_path)
}

# Чтение CSV
dat <- read.csv(data_path, stringsAsFactors = FALSE, check.names = FALSE)

# Проверка структуры данных
required_cols <- c("group", "value")
if (!all(required_cols %in% names(dat))) {
  stop("В CSV должны быть столбцы group и value")
}

dat$group <- trimws(as.character(dat$group))

if (!is.numeric(dat$value)) {
  stop("Столбец value должен быть числовым")
}
if (any(is.na(dat$value)) || any(!is.finite(dat$value))) {
  stop("В столбце value обнаружены пропуски или нечисловые значения")
}
if (any(is.na(dat$group)) || any(!nzchar(dat$group))) {
  stop("В столбце group обнаружены пропуски")
}

unexpected_groups <- setdiff(unique(dat$group), c("A", "B"))
if (length(unexpected_groups) > 0L) {
  stop("Обнаружены неожиданные группы: ",
       paste(unexpected_groups, collapse = ", "))
}

# Разделение значений на две независимые группы
group_a <- dat$value[dat$group == "A"]
group_b <- dat$value[dat$group == "B"]

if (length(group_a) != 30L || length(group_b) != 30L) {
  stop("Ожидается по 30 наблюдений в группах A и B; получено: A = ",
       length(group_a), ", B = ", length(group_b))
}

# Проверка ненулевой дисперсии в каждой группе
if (stats::var(group_a) <= 0 || stats::var(group_b) <= 0) {
  stop("Дисперсия хотя бы одной из групп равна нулю")
}

# Основной критерий: t-критерий Уэлча, двусторонняя альтернатива, alpha = 0.05
alpha <- 0.05
test_res <- stats::t.test(
  x = group_a,
  y = group_b,
  alternative = "two.sided",
  var.equal = FALSE,
  conf.level = 1 - alpha
)

# Извлечение полных результатов
statistic_val <- unname(test_res$statistic)
df_val <- unname(test_res$parameter)
p_val <- test_res$p.value
ci_val <- test_res$conf.int
mean_a <- mean(group_a)
mean_b <- mean(group_b)

# Форматирование по правилам варианта (десятичный разделитель — запятая)
format_ru <- function(x, digits) {
  formatC(x, format = "f", digits = digits, decimal.mark = ",")
}

statistic_fmt <- format_ru(statistic_val, 3)

if (abs(df_val - round(df_val)) < sqrt(.Machine$double.eps)) {
  df_fmt <- sprintf("%d", as.integer(round(df_val)))
} else {
  df_fmt <- format_ru(df_val, 3)
}

if (p_val < 0.0001) {
  p_fmt <- "< 0,0001"
} else {
  p_fmt <- format_ru(p_val, 4)
}

ci_fmt <- paste0("[", format_ru(ci_val[1], 3), "; ",
                 format_ru(ci_val[2], 3), "]")

# Статистическое решение принимается по НЕокруглённому p-value
if (p_val <= alpha) {
  decision <- "H0 отклоняется, так как p-value ≤ α"
} else {
  decision <- "Нет оснований отклонить H0, так как p-value > α"
}

# Вывод полных значений
cat("Вариант V2, задание T1\n")
cat("t-критерий Уэлча для двух независимых выборок (двусторонний)\n")
cat("alpha =", format_ru(alpha, 2), "\n\n")

cat("Полные значения:\n")
cat("  statistic =", sprintf("%.17g", statistic_val), "\n")
cat("  df =", sprintf("%.17g", df_val), "\n")
cat("  p-value =", sprintf("%.17g", p_val), "\n")
cat("  95% ДИ = [", sprintf("%.17g", ci_val[1]), "; ",
    sprintf("%.17g", ci_val[2]), "]\n", sep = "")
cat("  среднее A =", sprintf("%.17g", mean_a), "\n")
cat("  среднее B =", sprintf("%.17g", mean_b), "\n\n")

# Вывод представления по правилам варианта
cat("Представление по правилам:\n")
cat("  statistic =", statistic_fmt, "\n")
cat("  df =", df_fmt, "\n")
cat("  p-value =", p_fmt, "\n")
cat("  95% ДИ =", ci_fmt, "\n\n")

# Вывод статистического решения по неокруглённому p-value
cat("Статистическое решение (по неокруглённому p-value):\n")
cat("  ", decision, "\n", sep = "")
