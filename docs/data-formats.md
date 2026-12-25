# Форматы артефактов и обмен данными

Документ фиксирует минимальные JSON-схемы и форматы CSV, режимы проверки, статусы и правила разделения материалов. Машиночитаемые схемы находятся в `docs/schemas/`.

## 1. Идентификаторы и именование файлов

| Понятие | Формат | Пример |
| --- | --- | --- |
| `run_id` | латинские буквы, цифры, `_`, `-` | `smoke_001`, `run_20261225_01` |
| `variant_id` | `V` + номер варианта | `V1` … `V5` |
| `task_id` | `T1`, `T2`, `T3` | `T2` |
| `artifact_id` | `<variant_id>_<task_id>` | `V1_T2` |

Идентификаторы стабильны в пределах прогона и используются в именах файлов и во всех JSON-артефактах. Язык ключей JSON — английский, содержательные значения и тексты — на русском языке. Файлы сохраняются в UTF-8.

## 2. Разделение материалов

| Раздел | Назначение | Пути | Кто пишет | Кому доступно |
| --- | --- | --- | --- | --- |
| Для студентов | Условия заданий и исходные данные | `tasks/<run_id>/<artifact_id>.json`, `data/<run_id>/<artifact_id>.csv` | Generator | студенты после утверждения; Coordinator, Solver, Reviewer |
| Внутренние метаданные системы | Спецификация, запросы и метаданные генерации | `specs/<run_id>/specification.json`, `generation/<run_id>/<artifact_id>_request.json` (обязателен при использовании `scripts/generate_data.R`), `generation/<run_id>/<artifact_id>_metadata.json` | Coordinator — спецификация; Generator — метаданные и запросы генерации | Coordinator, Reviewer; Generator — свои файлы; **Solver не читает `generation/`** |
| Для преподавателя | Эталонные решения, отчёты, итоговый комплект | `solutions/<run_id>/<artifact_id>_solution.json`, `reviews/<run_id>/review.json`, `reviews/<run_id>/review.md`, `reports/<run_id>/`, `output/` | Solver, Reviewer, Coordinator | преподаватель; Reviewer проверяет решения; Coordinator использует отчёты |

Правила разделения:

- В условиях заданий и CSV нет целевого статистического исхода, эталонных ответов, p-value основных критериев и внутренних заметок Generator.
- `target_outcome` (целевой исход подбора учебного набора) хранится только во внутренних метаданных и запросах генерации `generation/<run_id>/` и передаётся Coordinator только Generator. Solver не получает целевой исход, запросы и метаданные генерации, ожидаемые ответы и отчёты Reviewer.
- Solver получает только общую спецификацию (без конкретных `target_outcome` по артефактам), условия заданий и CSV-файлы; в его правах чтения каталог `generation/` отсутствует. Инструкции по доработке не раскрывают ожидаемый численный результат или `target_outcome`.
- Независимость Solver — информационно-организационная, а не независимость вычислительного алгоритма: общий модуль R не даёт независимой алгоритмической верификации.
- Целевой исход генерации — средство подбора учебного набора, а не доказательство истинности или ложности гипотезы. Воспроизводимость R-генерации не означает детерминированности поведения языковой модели.

## 3. Режимы проверки и статусы

| Режим | Объём | Обязательные материалы | Сопоставимость вариантов |
| --- | --- | --- | --- |
| `smoke_test` | 1–3 артефакта (обычно в пределах `V1`) | Спецификация и артефакты из `review_scope.artifacts` (условие, CSV, метаданные генерации, решение) | `not_applicable` |
| `single_task` | Ровно 1 артефакт `variant_id` + `task_id` | Спецификация и материалы выбранного артефакта | `not_applicable` |
| `full_review` | Все 15 артефактов: 5 вариантов × 3 задания | Спецификация, все условия, CSV, метаданные, решения; попарные проверки всех 5 вариантов | Обязательна |

Конкретный перечень обязательных артефактов фиксируется в `review_scope.artifacts` спецификации. Материалы, не предусмотренные текущим режимом (например, остальные варианты в `single_task` или сопоставимость в `smoke_test`), не считаются ошибкой: соответствующая проверка получает статус `not_applicable`.

Статусы отдельных проверок:

| Статус | Значение |
| --- | --- |
| `pass` | Проверка выполнена, нарушений не найдено |
| `fail` | Проверка выполнена, обнаружено нарушение |
| `not_applicable` | Проверка не применяется к текущему режиму, типу задания или материалу; это не ошибка |
| `not_verified` | Обязательную проверку невозможно выполнить доступными средствами: отсутствует обязательный материал, нет доступа к нему или для проверки требуются R/shell (например, фактическое вычисление MD5, перезапуск статистики, проверка работоспособности R-кода, подтверждение воспроизводимости); препятствует успешному завершению проверки |

Общий статус отчёта Reviewer полного MVP: `pass`, `needs_fix` или `unresolved`.

- `pass` возможен только при отсутствии `fail`, отсутствии `not_verified` по обязательным проверкам (`mandatory: true`) и отсутствии замечаний `critical`/`major`. Наличие `not_applicable` не мешает `pass`.
- Отсутствие обязательного материала или невозможность обязательной проверки не позволяет объявить проверку успешно завершённой: проверка получает `not_verified`, а общий статус — не `pass`.
- `needs_fix` — есть устранимые замечания; `unresolved` — проблема не устранена после третьего цикла или не может быть решена в рамках роли.
- Reviewer не имеет R/shell и не заявляет о фактическом вычислении MD5, перезапуске статистики, проверке работоспособности R-кода или подтверждении воспроизводимости, если они не выполнялись. Он проводит методическую экспертизу, читает оригиналы и сопоставляет имеющиеся доказательства вычислений. Отдельный вычислительный верификатор — перспектива развития.

Демонстрационный режим использует собственный набор статусов проверок (`config/demo.json`): `pass`, `fail`, `not_applicable`, `not_verified`, `requires_numeric_check` и итоговые статусы `methodological_pass_numeric_pending`, `needs_fix`, `unresolved`. `requires_numeric_check` применяется только к численным проверкам, отложенным из-за запрета R в демо-режиме; `not_verified` — к неподтверждённым обязательным методическим проверкам. `methodological_pass_numeric_pending` допустим только при прохождении обязательных методических проверок, отсутствии `fail`, `not_verified` по обязательным проверкам и критических/существенных замечаний. Исторические результаты `demo_01` сохраняются без переписывания.

## 4. Статистическое решение и числовые ответы

- H0 отклоняется при `p-value ≤ alpha`; иначе используется формулировка «нет оснований отклонить H0».
- Решение принимается по **неокруглённому** p-value.
- В JSON и внутренних объектах числа хранятся с полной доступной точностью R (17 значащих цифр при записи JSON/CSV).
- Округление выполняется только при формировании строк для материалов преподавателя и студентов (поле `formatted` решения и производные документы):
  - статистика критерия — 3 знака после запятой;
  - число степеней свободы — 3 знака после запятой для критерия Уэлча (T1), целое число для T2 и T3;
  - p-value — 4 знака после запятой; при `p-value < 0,0001` используется запись `< 0,0001`;
  - в русскоязычных представляемых строках десятичный разделитель — запятая.
- Запрет p-value в интервале `[0,04; 0,06]` относится только к основному статистическому критерию T1–T3. К диагностическим критериям (например, Шапиро — Уилка) он не применяется.

## 5. Спецификация `specs/<run_id>/specification.json`

Обязательные поля: `schema_version`, `run_id`, `mode`, `alpha`, `variants`, `tasks_per_variant`, `tasks`, `review_scope`, `numeric_format`, `decision_rule`, `student_materials`, `data_selection`, `grading`, `comparability`. Схема: `docs/schemas/specification.schema.json`.

Минимальный пример:

```json
{
  "schema_version": "1.0",
  "run_id": "smoke_001",
  "mode": "smoke_test",
  "alpha": 0.05,
  "variants": 1,
  "tasks_per_variant": 3,
  "tasks": [
    { "task_id": "T1" },
    { "task_id": "T2" },
    { "task_id": "T3" }
  ],
  "review_scope": {
    "artifacts": [
      { "variant_id": "V1", "task_id": "T1" }
    ]
  },
  "numeric_format": {
    "store_full_precision": true,
    "statistic_decimals": 3,
    "df_decimals": { "welch_t_test": 3, "paired_t_test": 0, "pearson_chi_square": 0 },
    "p_value_decimals": 4,
    "p_value_less_than_threshold": 0.0001
  },
  "decision_rule": {
    "reject_h0_if": "p_value <= alpha",
    "otherwise_text": "нет оснований отклонить H0",
    "use_unrounded_p_value_for_decision": true
  },
  "student_materials": {
    "forbid_reference_test_name": true,
    "normality_assumption_stated_as_met": ["T1", "T2"],
    "student_checks_expected_frequencies": ["T3"]
  },
  "data_selection": {
    "shapiro_wilk_p_greater_than": 0.05,
    "max_abs_skewness": 1,
    "tukey_outer_fence_iqr_multiplier": 3,
    "forbidden_p_value_interval": [0.04, 0.06],
    "forbidden_p_value_interval_applies_to": "main_test_only"
  },
  "grading": { "max_per_task": 10, "max_total": 30 },
  "comparability": {
    "forbidden_p_value_interval": [0.04, 0.06],
    "require_reject_and_not_reject_in_each_variant": true,
    "require_unique_datasets": true
  }
}
```

## 6. Условие задания `tasks/<run_id>/<artifact_id>.json`

Материал для студентов. Обязательные поля: `schema_version`, `run_id`, `variant_id`, `task_id`, `artifact_id`, `title`, `condition`; внутри `condition` — `text`, `research_context`, `data_file`, `data_description`, `alpha`, `answer_format`. Схема: `docs/schemas/task.schema.json`.

Требования к тексту `condition.text`:

- не называет эталонный статистический критерий или метод (не должно быть «t-критерий», «Уэлч», «парный t», «хи-квадрат», «Пирсон» и т. п.);
- студент должен самостоятельно выбрать и обосновать метод;
- для T1 и T2 допустимо указать, что предпосылка о нормальности принимается выполненной (фактическая диагностика нормальности выполняется системой по данным);
- для T3 студент должен проверить достаточность ожидаемых частот; альтернатива T3 — связь (зависимость) переменных (`association`) при H0 о независимости, понятие двусторонней альтернативы T1/T2 к T3 не применяется;
- независимость наблюдений объясняется дизайном исследования и контекстом, а не уникальностью идентификаторов;
- исследовательский контекст, единицы измерения, тип значений и допустимый диапазон значений содержательно согласованы между условием, описанием данных, CSV и внутренними параметрами;
- формат ответа включает правила округления и правило решения по неокруглённому p-value; обязательные элементы ответа студента отделяются от дополнительных методических сведений для преподавателя;
- методологически обоснованные альтернативные решения не считаются ошибочными автоматически только из-за несовпадения с эталонным методом.

Пример:

```json
{
  "schema_version": "1.0",
  "run_id": "smoke_001",
  "variant_id": "V1",
  "task_id": "T1",
  "artifact_id": "V1_T1",
  "title": "Сравнение двух независимых групп",
  "condition": {
    "text": "В рамках исследования сравниваются две независимые группы сотрудников по показателю удовлетворённости работой. В группе A — 30 наблюдений, в группе B — 30 наблюдений. Проверьте статистическую гипотезу о равенстве средних значений показателя в двух генеральных совокупностях при уровне значимости α = 0,05. Предпосылка о нормальности генеральной совокупности в каждой группе принимается выполненной. Самостоятельно выберите и обоснуйте статистический критерий, сформулируйте гипотезы, выполните расчёт в R и дайте содержательную интерпретацию.",
    "research_context": "Сравнение удовлетворённости работой в двух независимых группах сотрудников.",
    "data_file": "data/smoke_001/V1_T1.csv",
    "data_description": "CSV с колонками group (A, B) и value; по 30 наблюдений в группе.",
    "alpha": 0.05,
    "answer_format": {
      "statistic": "3 знака после запятой",
      "degrees_of_freedom": "целое число; 3 знака после запятой, если число дробное",
      "p_value": "4 знака после запятой; при p-value < 0,0001 использовать запись «p < 0,0001»",
      "decision": "отклонить H0 при p-value ≤ α; иначе указать «нет оснований отклонить H0»"
    }
  }
}
```

## 7. Форматы CSV

| Задание | Колонки | Строки | Примечание |
| --- | --- | --- | --- |
| T1 | `group,value` | 60 | `group` принимает значения `A` и `B`, по 30 наблюдений; `value` — число |
| T2 | `pair_id,before,after` | 30 | уникальные `pair_id` вида `P01`…`P30`; разность `d = after - before` |
| T3 | `row_category,col_1,col_2,col_3` | 2 | `row_category` — `row_1`, `row_2`; неотрицательные целые частоты; сумма 100 |

Пример T1:

```csv
group,value
A,50.1873...
B,56.2941...
```

Пример T2:

```csv
pair_id,before,after
P01,101.25...,107.31...
P02,95.40...,100.12...
```

Пример T3:

```csv
row_category,col_1,col_2,col_3
row_1,20,15,15
row_2,10,20,20
```

Числа в CSV записываются с полной точностью (17 значащих цифр) и при чтении восстанавливаются без потери точности. Недостающие значения не допускаются.

## 8. Внутренние метаданные генерации `generation/<run_id>/<artifact_id>_metadata.json`

Обязательные поля: `schema_version`, `run_id`, `variant_id`, `task_id`, `artifact_id`, `data_file`, `data_md5`, `r_version`, `base_seed`, `seed_used`, `attempt`, `max_attempts`, `attempts_used`, `target_outcome`, `alpha`, `rng_kind`, `params`, `selection_criteria`, `diagnostics`, `main_test`, `interpretation_note`. Схема: `docs/schemas/generation-metadata.schema.json`.

Ключевые поля:

- `base_seed` — базовый seed; `seed_used` — фактически использованный seed (`base_seed + attempt - 1`); `attempt` — номер успешной попытки; `max_attempts` — установленный предел попыток.
- `target_outcome` — `reject_h0` или `not_reject_h0` (цель подбора, не доказательство).
- `params` — параметры распределения: для T1 `mu_a, mu_b, sd_a, sd_b`; для T2 `mu_before, sd_before, mu_diff, sd_diff`; для T3 `cell_probs` (2×3).
- `diagnostics` — структура, диагностика нормальности/выбросов или ожидаемые частоты.
- `main_test` — p-value основного критерия, решение, достижение цели и попадание в запрещённый интервал; для принятого набора `target_achieved: true`, `forbidden_p_value_hit: false`.
- `data_md5` — MD5-хэш CSV-файла.

Пример (сокращённый):

```json
{
  "schema_version": "1.0",
  "run_id": "smoke_001",
  "variant_id": "V1",
  "task_id": "T1",
  "artifact_id": "V1_T1",
  "data_file": "data/smoke_001/V1_T1.csv",
  "data_md5": "0123456789abcdef0123456789abcdef",
  "r_version": "4.2.2",
  "base_seed": 20261225,
  "seed_used": 20261225,
  "attempt": 1,
  "max_attempts": 100,
  "attempts_used": 1,
  "target_outcome": "reject_h0",
  "alpha": 0.05,
  "rng_kind": {
    "kind": "Mersenne-Twister",
    "normal_kind": "Inversion",
    "sample_kind": "Rejection"
  },
  "params": { "mu_a": 50, "mu_b": 56, "sd_a": 8, "sd_b": 10 },
  "selection_criteria": {
    "shapiro_wilk_p_greater_than": 0.05,
    "max_abs_skewness": 1,
    "tukey_outer_fence_iqr_multiplier": 3,
    "forbidden_p_value_interval": [0.04, 0.06],
    "forbidden_p_value_interval_applies_to": "main_test_only"
  },
  "diagnostics": { "task_id": "T1", "structure_valid": true, "selection_passed": true },
  "main_test": {
    "p_value": 0.0000041090722662619595,
    "decision_key": "reject_h0",
    "reject_h0": true,
    "target_outcome": "reject_h0",
    "target_achieved": true,
    "forbidden_p_value_hit": false
  },
  "interpretation_note": "Целевой статистический исход задан для подбора учебного набора данных и не является доказательством истинности или ложности статистической гипотезы."
}
```

## 9. Эталонное решение `solutions/<run_id>/<artifact_id>_solution.json`

Обязательные поля: `schema_version`, `run_id`, `variant_id`, `task_id`, `artifact_id`, `r_version`, `script`, `task_file`, `data_file`, `method`, `hypotheses`, `assumptions`, `results`, `decision`, `interpretation`, `r_code`, `formatted`. Схема: `docs/schemas/solution.schema.json`.

- `results` содержит числа с полной точностью: `statistic`, `df`, `p_value`, `alpha`, а также доверительный интервал/оценки (T1, T2) или наблюдаемые и ожидаемые частоты (T3).
- `formatted` содержит только строки для представления: `statistic`, `df`, `p_value`, `alpha`, `decision_text`.
- `decision` — `reject_h0`, `decision_key` (`reject_h0` или `not_reject_h0`), `text`; согласован с неокруглённым `p_value` и `alpha`.
- `warnings` (необязательно) — например, предупреждение о малых ожидаемых частотах T3.
- В решении нет `target_outcome` и иных внутренних метаданных генерации.

Пример (сокращённый):

```json
{
  "schema_version": "1.0",
  "run_id": "smoke_001",
  "variant_id": "V1",
  "task_id": "T1",
  "artifact_id": "V1_T1",
  "r_version": "4.2.2",
  "script": "scripts/solve_task.R",
  "task_file": "tasks/smoke_001/V1_T1.json",
  "data_file": "data/smoke_001/V1_T1.csv",
  "method": {
    "id": "welch_t_test",
    "title": "t-критерий Уэлча для двух независимых выборок (двусторонний)",
    "r_function": "stats::t.test",
    "r_arguments": { "alternative": "two.sided", "var.equal": false, "conf.level": 0.95 }
  },
  "hypotheses": {
    "h0": "μ_A = μ_B: средние значения в двух генеральных совокупностях равны",
    "h1": "μ_A ≠ μ_B: средние значения в двух генеральных совокупностях различаются",
    "alternative": "two_sided"
  },
  "assumptions": { "structure_valid": true, "selection_passed": true },
  "results": {
    "statistic": -5.0890722662619595,
    "df": 57.68037123456789,
    "p_value": 0.0000041090722662619595,
    "alpha": 0.05,
    "conf_level": 0.95,
    "conf_int_low": -8.123456789012345,
    "conf_int_high": -3.876543210987654,
    "estimates": { "mean_a": 50.123456789012345, "mean_b": 56.0 },
    "mean_difference": -5.876543210987654
  },
  "decision": {
    "reject_h0": true,
    "decision_key": "reject_h0",
    "text": "H0 отклоняется, так как p-value ≤ α."
  },
  "interpretation": "На уровне значимости 0,05 есть основания отклонить H0: выявлены статистически значимые различия средних значений между группами A и B.",
  "r_code": "t.test(x = group_a, y = group_b, alternative = \"two.sided\", var.equal = FALSE, conf.level = 0.95)",
  "formatted": {
    "statistic": "-5,089",
    "df": "57,680",
    "p_value": "< 0,0001",
    "alpha": "0,05",
    "decision_text": "H0 отклоняется, так как p-value ≤ α."
  }
}
```

## 10. Отчёт о проверке `reviews/<run_id>/review.json` и `review.md`

Обязательные поля: `schema_version`, `run_id`, `cycle`, `mode`, `overall_status`, `summary`, `scope`, `checks`, `findings`, `verified_files`; дополнительно может присутствовать `comparability_checks`. Схема: `docs/schemas/review.schema.json`.

- Каждая проверка в `checks`: `check_id`, `category`, `status` (`pass`/`fail`/`not_applicable`/`not_verified`), `mandatory` (логический), `comment`; при необходимости `artifact_id`, `finding_ids`.
- `findings`: `id`, `severity` (`critical`/`major`/`minor`), `description`, `recommendation`; дополнительно `artifact_id`, `check_id`.
- `scope` фиксирует обязательные артефакты режима и проверенные артефакты.
- `verified_files` перечисляет фактически прочитанные оригинальные файлы (пути), а не пересказы.
- `review.md` — тот же отчёт на русском языке в читаемом виде для преподавателя.
- Reviewer не имеет R/shell: он проводит методическую экспертизу, читает оригиналы и сопоставляет уже имеющиеся доказательства вычислений, но не заявляет о вычислении MD5, перезапуске статистики, проверке работоспособности R-кода или подтверждении воспроизводимости, если они фактически не выполнялись. Неподтверждённые обязательные проверки получают `not_verified`; отдельный вычислительный верификатор в текущую версию не входит.

Пример:

```json
{
  "schema_version": "1.0",
  "run_id": "smoke_001",
  "cycle": 0,
  "mode": "smoke_test",
  "overall_status": "pass",
  "summary": "Проверка минимального набора артефактов выполнена.",
  "scope": {
    "required_artifacts": [{ "variant_id": "V1", "task_id": "T1" }],
    "reviewed_artifacts": [{ "variant_id": "V1", "task_id": "T1" }]
  },
  "checks": [
    {
      "check_id": "CHK-01",
      "category": "task_condition",
      "artifact_id": "V1_T1",
      "status": "pass",
      "mandatory": true,
      "comment": "Условие не называет эталонный критерий, метод выбирает студент."
    },
    {
      "check_id": "CHK-02",
      "category": "comparability",
      "status": "not_applicable",
      "mandatory": false,
      "comment": "Сопоставимость вариантов не проверяется в режиме smoke_test."
    }
  ],
  "comparability_checks": [],
  "findings": [],
  "verified_files": [
    "specs/smoke_001/specification.json",
    "tasks/smoke_001/V1_T1.json",
    "data/smoke_001/V1_T1.csv",
    "generation/smoke_001/V1_T1_metadata.json",
    "solutions/smoke_001/V1_T1_solution.json"
  ]
}
```

## 11. Схемы

- `docs/schemas/specification.schema.json`
- `docs/schemas/task.schema.json`
- `docs/schemas/generation-metadata.schema.json`
- `docs/schemas/solution.schema.json`
- `docs/schemas/review.schema.json`

Схемы минимальные: они фиксируют обязательные поля и допустимые значения статусов, режимов и методов; дополнительные поля не запрещены. Проверка обязательных полей и согласованности решений/отчётов реализована в `scripts/lib/artifacts.R` и покрыта тестами.

## 12. Демонстрационный режим (`config/demo.json`, `examples/demo/`)

Демонстрационный режим отделён от JSON-форматов и режимов проверки полного MVP. Он использует только Markdown, CSV и R; результаты сохраняются в `examples/demo/`:

| Путь | Формат | Назначение | Кто пишет |
| --- | --- | --- | --- |
| `examples/demo/specs/<run_id>.md` | Markdown | спецификация демонстрационного прогона: 2 варианта × 1 задание T1, α = 0,05, критерии, правила | Coordinator |
| `examples/demo/variants/<run_id>_<variant_id>_T1.md` | Markdown | условие задания для студентов без названия эталонного критерия, ответов и p-value | Generator |
| `examples/demo/data/<run_id>_<variant_id>_T1.csv` | CSV | синтетические данные T1: `group,value`, 30 A и 30 B, без пропусков | Generator |
| `examples/demo/generation/<run_id>_<variant_id>_T1.md` | Markdown | внутренние заметки Generator; не для студентов и Solver | Generator |
| `examples/demo/solutions/<run_id>_<variant_id>_T1.R` | R | полный исполняемый код решения; в демо-режиме не запускается | Solver |
| `examples/demo/solutions/<run_id>_<variant_id>_T1.md` | Markdown | гипотезы, обоснование метода, шаблон интерпретации с заполнителями | Solver |
| `examples/demo/reviews/<run_id>_review.md` | Markdown | методическая проверка, формальная сопоставимость, перечень `requires_numeric_check` | Reviewer |
| `examples/demo/reports/<run_id>_report.md` | Markdown | сводный отчёт Coordinator с оговоркой о невыполненных расчётах | Coordinator |

Правила демонстрационного режима:

- `variant_id` — `V1`, `V2`; `task_id` — только `T1`; `run_id` — `^[A-Za-z0-9][A-Za-z0-9_-]*$`;
- CSV имеет заголовок `group,value` и содержит 30 строк `A` и 30 строк `B`; наборы V1 и V2 различаются; числовые значения записываются с десятичной точкой;
- JSON-схемы `docs/schemas/*.schema.json` и JSON-артефакты полного MVP в демо-режиме не применяются;
- численные результаты не вычисляются, не выдумываются и не объявляются проверенными; в шаблоне интерпретации используются только заполнители (`<...>`); запрет R действует на уровне инструкций агентов, а не динамического отключения shell;
- статусы проверок демо-режима: `pass`, `fail`, `not_applicable`, `not_verified`, `requires_numeric_check`; `requires_numeric_check` — только для численных проверок, отложенных из-за демо-режима, `not_verified` — для неподтверждённых обязательных методических проверок; итоговый статус: `methodological_pass_numeric_pending` (только при прохождении обязательных методических проверок, отсутствии `fail`, `not_verified` по обязательным проверкам и критических/существенных замечаний, с обязательной оговоркой о невыполненной численной проверке), `needs_fix`, `unresolved`;
- формат отчёта Reviewer — только `review.md` (без `review.json`); проверки, требующие запуска R, перечисляются отдельным разделом и не считаются пройденными; Reviewer не заявляет о вычислении MD5, перезапуске расчётов или проверке R-кода;
- после демонстрационного прогона преподаватель может вручную запустить `scripts/check_dataset.R` на демонстрационном CSV и подготовленные R-скрипты Solver; ранее разработанные скрипты и тесты сохраняются; создание нового R-кода для преподавателя допускается, его самозапуск агентом требует явного разрешения преподавателя;
- запрет сетевых инструментов агентов не означает отсутствия сетевого взаимодействия OpenCode с провайдером языковой модели; права OpenCode и полномочия процесса R в ОС не являются песочницей.
