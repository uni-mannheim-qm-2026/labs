# ============================================================
# WEEK 13 -- CLASSROOM QUICK-REFERENCE
# ============================================================

# Setup

if (!require(pacman)) install.packages("pacman")
p_load(tidyverse, broom, modelsummary)

# ============================================================
# 1. DATA: SANTA'S LIST ----
# ============================================================
# Santa's delivery records for Christmas 2025: 900 children, seven countries
santa_list <- read_csv("w13/santa_list.csv")
santa_list

santa_list |>
  ggplot(aes(x = elf_rating, y = gift_value)) +
  geom_point(alpha = 0.4, color = "#2f7f93") +
  labs(
    title = "Niceness and presents",
    x     = "Elf rating",
    y     = "Gift value (€)"
  )

# ============================================================
# 2. THE MAIN MODEL ----
# ============================================================
gifts_model <- lm(gift_value ~ elf_rating + age + chimney, data = santa_list)
gifts_model |>
  tidy()

# one-row tibble of coefficients, read with pull(gifts_coefs, elf_rating)
gifts_coefs <- gifts_model |>
  tidy() |>
  mutate(term = str_remove_all(term, "[()]")) |>
  select(term, estimate) |>
  pivot_wider(names_from = term, values_from = estimate)
gifts_coefs

# ============================================================
# 3. ROBUSTNESS CHECK: PLACEBO OUTCOME ----
# ============================================================
# the elf rating can't affect tooth fairy money
placebo_model <- lm(tooth_fairy ~ elf_rating + age + chimney, data = santa_list)
placebo_model |>
  tidy()

placebo_p <- placebo_model |>
  tidy() |>
  filter(term == "elf_rating") |>
  pull(p.value)
placebo_p

format.pval(placebo_p, eps = 0.001, digits = 2)

# both models with household income
gifts_income_model <- lm(gift_value ~ elf_rating + income + age + chimney, data = santa_list)
gifts_income_model |>
  tidy()

gifts_income_coefs <- gifts_income_model |>
  tidy() |>
  mutate(term = str_remove_all(term, "[()]")) |>
  select(term, estimate) |>
  pivot_wider(names_from = term, values_from = estimate)
gifts_income_coefs

placebo_income_model <- lm(tooth_fairy ~ elf_rating + income + age + chimney, data = santa_list)
placebo_income_model |>
  tidy()

placebo_income_p <- placebo_income_model |>
  tidy() |>
  filter(term == "elf_rating") |>
  pull(p.value)
placebo_income_p

modelsummary(
  list(
    "Gifts"                = gifts_model,
    "Tooth fairy"          = placebo_model,
    "Gifts + income"       = gifts_income_model,
    "Tooth fairy + income" = placebo_income_model
  ),
  output   = "tinytable",
  coef_map = c(
    "elf_rating"  = "Elf rating",
    "income"      = "Income (1,000 €)",
    "age"         = "Age",
    "chimneyTRUE" = "Chimney",
    "(Intercept)" = "Intercept"
  ),
  stars    = TRUE,
  gof_map  = c("nobs", "r.squared"),
  fmt      = 3
)

# ============================================================
# 4. ROBUSTNESS CHECK: OUTLIERS ----
# ============================================================
# Cook's distance, rule of thumb: flag D_i > 4/N
cooks_threshold <- 4 / nrow(santa_list)
cooks_threshold

santa_cooks <- gifts_income_model |>
  augment(data = santa_list)

santa_cooks |>
  ggplot(aes(x = child_id, y = .cooksd)) +
  geom_point(alpha = 0.5, color = "#2f7f93") +
  geom_hline(aes(yintercept = cooks_threshold, linetype = "4/N"), color = "grey40") +
  scale_linetype_manual(values = c("4/N" = "dashed")) +
  labs(
    title    = "Cook's distance per child",
    x        = "Child ID",
    y        = "Cook's distance",
    linetype = NULL
  )

santa_cooks |>
  filter(.cooksd > cooks_threshold) |>
  select(name, country, elf_rating, income, gift_value, .fitted, .cooksd) |>
  arrange(desc(.cooksd))

# refit without the flagged children
santa_trimmed <- santa_cooks |>
  filter(.cooksd <= cooks_threshold) |>
  select(child_id:tooth_fairy)

trimmed_model <- lm(gift_value ~ elf_rating + income + age + chimney, data = santa_trimmed)
trimmed_model |>
  tidy()

trimmed_coefs <- trimmed_model |>
  tidy() |>
  mutate(term = str_remove_all(term, "[()]")) |>
  select(term, estimate) |>
  pivot_wider(names_from = term, values_from = estimate)
trimmed_coefs

modelsummary(
  list(
    "All children"      = gifts_income_model,
    "Without outliers"  = trimmed_model
  ),
  output   = "tinytable",
  coef_map = c(
    "elf_rating"  = "Elf rating",
    "income"      = "Income (1,000 €)",
    "age"         = "Age",
    "chimneyTRUE" = "Chimney",
    "(Intercept)" = "Intercept"
  ),
  stars    = TRUE,
  gof_map  = c("nobs", "r.squared"),
  fmt      = 3
)

# ============================================================
# 5. ROBUSTNESS CHECK: MEASUREMENT ----
# ============================================================
# one model per standardized niceness measure, without outliers
measure_labels <- tribble(
  ~measure,        ~measure_label,
  "elf_rating",    "Elf rating",
  "parent_rating", "Parent rating",
  "chores",        "Chores per week",
  "letter_words",  "Words in wish letter"
) |>
  mutate(measure_label = fct_inorder(measure_label))

measure_estimates <- santa_trimmed |>
  pivot_longer(
    c(elf_rating, parent_rating, chores, letter_words),
    names_to  = "measure",
    values_to = "niceness"
  ) |>
  group_by(measure) |>
  mutate(niceness_z = (niceness - mean(niceness)) / sd(niceness)) |>
  reframe(tidy(lm(gift_value ~ niceness_z + income + age + chimney, data = pick(everything())), conf.int = TRUE)) |>
  filter(term == "niceness_z") |>
  left_join(measure_labels, by = "measure")
measure_estimates

measure_estimates |>
  ggplot(aes(x = estimate, y = fct_rev(measure_label))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high), color = "#2f7f93") +
  labs(
    title = "One niceness effect per measure",
    x     = "Gift value (€) per SD of the measure, 95% CI",
    y     = NULL
  )

# ============================================================
# 6. REFERENCES IN BIBTEX ----
# ============================================================
# a .bib file holds one entry per reference, cited in Quarto as [@key] or @key;
# the YAML header names the file: bibliography: w13.bib

# R packages come with their own entry
citation("modelsummary") |>
  toBibtex()
