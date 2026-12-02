library(tidyverse)
library(survey)       # Weighted descriptives, correlations, t-tests, GLMs
library(jtools)       # Regression summaries & R-squared
library(interactions) # Simple slopes probing (PROCESS Model 1 equivalent)
library(lavaan)       # Exploratory mediation (PROCESS Model 4 equivalent)

dat <- readRDS("clean_data/atp_w144_clean.rds")

dat <- dat |>
  mutate(age_num = as.numeric(age_cat))

analysis_vars <- c(
  "avg_perceived_accuracy", "avg_uniqueness", "internet_freq",
  "identification", "age_num", "gender", "educ", "race", "WEIGHT_W144"
)

dat |>
  summarise(across(all_of(analysis_vars), ~ round(mean(is.na(.)) * 100, 1))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "pct_missing") |>
  print()

dat_complete <- dat |>
  drop_na(all_of(analysis_vars))

cat("N after exclusions & listwise deletion:", nrow(dat_complete), "\n")

# Z-score 5-point scales and remove outliers (|z| > 2.5)
dat_clean <- dat_complete |>
  mutate(
    z_acc  = as.numeric(scale(avg_perceived_accuracy)),
    z_freq = as.numeric(scale(internet_freq))
  ) |>
  filter(abs(z_acc) <= 2.5, abs(z_freq) <= 2.5)

cat("Outliers removed (|z| > 2.5):", nrow(dat_complete) - nrow(dat_clean), "\n")
cat("Final Analytic N:", nrow(dat_clean), "\n")

des_pre <- svydesign(ids = ~1, weights = ~WEIGHT_W144, data = dat_clean)

w_mean_freq <- as.numeric(svymean(~internet_freq, des_pre))
w_mean_age  <- as.numeric(svymean(~age_num, des_pre))
w_mean_educ <- as.numeric(svymean(~educ, des_pre))

dat_clean <- dat_clean |>
  mutate(
    internet_freq_c = internet_freq - w_mean_freq,
    age_c           = age_num - w_mean_age,
    educ_c          = educ - w_mean_educ
  )

# Final weighted survey design
des <- svydesign(ids = ~1, weights = ~WEIGHT_W144, data = dat_clean)

# ==============================================================================
# 3. CONFIRMATORY ANALYSES
# ==============================================================================

# ------------------------------------------------------------------------------
# H1b, H1c, H3a: Weighted Pearson Correlations (Bonferroni alpha = .017)
# ------------------------------------------------------------------------------
weighted_cor <- function(var1, var2, design) {
  f_std <- as.formula(paste0("scale(", var2, ") ~ scale(", var1, ")"))
  res   <- summary(svyglm(f_std, design = design))$coefficients[2, ]
  tibble(
    pair = paste(var1, "x", var2),
    r    = round(res["Estimate"], 3),
    se   = round(res["Std. Error"], 3),
    t    = round(res["t value"], 3),
    p    = res["Pr(>|t|)"],
    sig_017 = res["Pr(>|t|)"] < 0.017
  )
}

bind_rows(
  weighted_cor("internet_freq", "avg_perceived_accuracy", des), # H1b
  weighted_cor("internet_freq", "avg_uniqueness", des),         # H1c
  weighted_cor("avg_perceived_accuracy", "avg_uniqueness", des) # H3a
) |> print()

# ------------------------------------------------------------------------------
# H2a & H2b: Weighted Independent Samples t-tests (Bonferroni alpha = .025)
# ------------------------------------------------------------------------------
weighted_ttest <- function(outcome, design) {
  tt    <- svyttest(as.formula(paste0(outcome, " ~ identification")), design = design)
  means <- svyby(as.formula(paste0("~", outcome)), ~identification, design, svymean)
  vars  <- svyby(as.formula(paste0("~", outcome)), ~identification, design, svyvar)
  
  sd_pooled <- sqrt(mean(vars[[outcome]]))
  cohens_d  <- (means[[outcome]][2] - means[[outcome]][1]) / sd_pooled
  
  tibble(
    outcome  = outcome,
    rep_mean = round(means[[outcome]][1], 3),
    dem_mean = round(means[[outcome]][2], 3),
    t        = round(as.numeric(tt$statistic), 3),
    df       = round(as.numeric(tt$parameter), 1),
    p        = tt$p.value,
    sig_025  = tt$p.value < 0.025,
    cohens_d = round(cohens_d, 3)
  )
}

bind_rows(
  weighted_ttest("avg_perceived_accuracy", des), # H2a
  weighted_ttest("avg_uniqueness", des)          # H2b
) |> print()

# ------------------------------------------------------------------------------
# H4a & H4b: Weighted Moderated Multiple Regressions (Bonferroni alpha = .025)
# ------------------------------------------------------------------------------

# H4a: Perceived Accuracy
mod_h4a <- svyglm(
  avg_perceived_accuracy ~ internet_freq_c * identification + age_c + gender + educ_c + race,
  design = des
)
summ(mod_h4a, digits = 3, confint = TRUE)
sim_slopes(mod_h4a, pred = identification, modx = internet_freq_c, jnplot = FALSE)

# H4b: Perceived Uniqueness
mod_h4b <- svyglm(
  avg_uniqueness ~ internet_freq_c * identification + age_c + gender + educ_c + race,
  design = des
)
summ(mod_h4b, digits = 3, confint = TRUE)
sim_slopes(mod_h4b, pred = identification, modx = internet_freq_c, jnplot = FALSE)

# ==============================================================================
# 4. EXPLORATORY ANALYSES
# ==============================================================================

sites <- c("FB", "IG", "XT", "TT")

platform_acc_models <- map(sites, function(s) {
  acc_var <- paste0(s, "_acc")
  wt_var  <- paste0("WEIGHT_W144_", s)
  
  sub_dat <- dat_clean |> filter(!is.na(.data[[wt_var]]), !is.na(.data[[acc_var]]))
  sub_des <- svydesign(ids = ~1, weights = as.formula(paste0("~", wt_var)), data = sub_dat)
  
  f <- as.formula(paste0(acc_var, " ~ internet_freq_c * identification + age_c + gender + educ_c + race"))
  svyglm(f, design = sub_des)
}) |> set_names(sites)

lapply(platform_acc_models, summ, digits = 3)

cor_table <- bind_rows(
  weighted_cor("internet_freq", "avg_perceived_accuracy", des), # H1b
  weighted_cor("internet_freq", "avg_uniqueness", des),         # H1c
  weighted_cor("avg_perceived_accuracy", "avg_uniqueness", des) # H3a
)

ttest_table <- bind_rows(
  weighted_ttest("avg_perceived_accuracy", des), # H2a
  weighted_ttest("avg_uniqueness", des)          # H2b
)

library(modelsummary)
library(flextable)

dir.create("output", showWarnings = FALSE)

write_csv(cor_table, "output/correlations.csv")
write_csv(ttest_table, "output/ttests.csv")

modelsummary(
  list("Perceived Accuracy (H4a)" = mod_h4a, "Perceived Uniqueness (H4b)" = mod_h4b),
  stars = c("*" = .025, "**" = .01, "***" = .001),
  statistic = "({std.error}) [{conf.low}, {conf.high}]",
  gof_map = c("nobs", "r.squared"),
  output = "output/regression_tables.html"
)

library(interactions)
library(ggplot2)

dat_clean <- dat_clean |>
  mutate(
    party_label = factor(identification, levels = c(0, 1), labels = c("Republican / Lean Rep", "Democrat / Lean Dem"))
  )

des <- svydesign(ids = ~1, weights = ~WEIGHT_W144, data = dat_clean)

mod_h4a_plot <- svyglm(
  avg_perceived_accuracy ~ internet_freq_c * party_label + age_c + gender + educ_c + race,
  design = des
)

mod_h4b_plot <- svyglm(
  avg_uniqueness ~ internet_freq_c * party_label + age_c + gender + educ_c + race,
  design = des
)

# ------------------------------------------------------------------------------
# Plot H4a: Perceived Accuracy
# ------------------------------------------------------------------------------
p_h4a <- interact_plot(
  model = mod_h4a_plot,
  pred = internet_freq_c,
  modx = party_label,
  interval = TRUE,               # Adds 95% confidence ribbons
  int.type = "confidence",
  colors = c("#C0392B", "#2980B9"), # Red for Rep, Blue for Dem
  x.label = "Internet Use Frequency (Mean-Centered)",
  y.label = "Predicted Perceived Accuracy (1–5)",
  legend.main = "Party Identification"
) +
  labs(
    title = "Moderating Effect of Use Frequency on Perceived News Accuracy (H4a)",
    subtitle = "Weighted OLS regression controlling for age, gender, education, and race (95% CIs)"
  ) +
  theme_classic(base_size = 12) +
  theme(legend.position = "bottom")

print(p_h4a)
ggsave("output/h4a_interaction_plot.png", plot = p_h4a, width = 8, height = 5.5, dpi = 300)

# ------------------------------------------------------------------------------
# Plot H4b: Perceived Uniqueness
# ------------------------------------------------------------------------------
p_h4b <- interact_plot(
  model = mod_h4b_plot,
  pred = internet_freq_c,
  modx = party_label,
  interval = TRUE,
  int.type = "confidence",
  colors = c("#C0392B", "#2980B9"),
  x.label = "Internet Use Frequency (Mean-Centered)",
  y.label = "Predicted Perceived Uniqueness (1–3)",
  legend.main = "Party Identification"
) +
  labs(
    title = "Moderating Effect of Use Frequency on Perceived News Uniqueness (H4b)",
    subtitle = "Weighted OLS regression controlling for age, gender, education, and race (95% CIs)"
  ) +
  theme_classic(base_size = 12) +
  theme(legend.position = "bottom")

print(p_h4b)
ggsave("output/h4b_interaction_plot.png", plot = p_h4b, width = 8, height = 5.5, dpi = 300)

