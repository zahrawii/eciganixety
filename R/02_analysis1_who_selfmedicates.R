# ============================================================================
# 02_analysis1_who_selfmedicates.R — Analysis 1: Who Self-Medicates?
# Prevalence, MH dose-response, emmeans predictions
# ============================================================================

source(file.path("/mnt/c/Research/eciganixety", "R", "utils.R"))

# ── Load Processed Data ───────────────────────────────────────────────────
svy_analytic <- readRDS(file.path(data_out, "svy_analytic.rds"))
svy_current  <- readRDS(file.path(data_out, "svy_current.rds"))

# ============================================================================
# (a) Overall and MH-stratified prevalence of self-medication
# ============================================================================

# Overall weighted prevalence
prev_overall <- svymean(~self_med, svy_analytic, na.rm = TRUE)
prev_overall_ci <- confint(prev_overall)

message(sprintf("Self-medication prevalence: %.1f%% (%.1f-%.1f)",
                coef(prev_overall)["self_medTRUE"] * 100,
                prev_overall_ci["self_medTRUE", 1] * 100,
                prev_overall_ci["self_medTRUE", 2] * 100))

# Prevalence by MH burden category
prev_by_mh <- svyby(~self_med, ~mh_burden, svy_analytic, svymean,
                     vartype = "ci", na.rm = TRUE)

message("\nSelf-med prevalence by MH burden:")
print(prev_by_mh)

# ============================================================================
# (b) Modified Poisson: self_med ~ mh_burden + covariates
# ============================================================================

# Full model with 4-level MH burden
model_a1_cat <- svyglm(
  self_med ~ mh_burden + age + sex + race_eth + school_level +
    sexual_minority + hh_tobacco + acad_perf,
  design = svy_analytic,
  family = quasipoisson()
)

summary_a1 <- summary(model_a1_cat)
message("\n=== Analysis 1: Modified Poisson (categorical MH) ===")
print(summary_a1)

# Extract PRs for each MH level vs Neither Positive
pr_dep_only  <- extract_pr(model_a1_cat, "mh_burdenDepression Only")
pr_anx_only  <- extract_pr(model_a1_cat, "mh_burdenAnxiety Only")
pr_both      <- extract_pr(model_a1_cat, "mh_burdenBoth Positive")

a1_prs <- bind_rows(
  pr_dep_only %>% mutate(level = "Depression Only"),
  pr_anx_only %>% mutate(level = "Anxiety Only"),
  pr_both     %>% mutate(level = "Both Positive")
)

message("\nAdjusted PRs (ref: Neither Positive):")
for (i in seq_len(nrow(a1_prs))) {
  message(sprintf("  %s: PR = %s, p = %s",
                  a1_prs$level[i],
                  fmt_pr_ci(a1_prs$pr[i], a1_prs$ci_l[i], a1_prs$ci_u[i]),
                  fmt_pval(a1_prs$p[i])))
}

# ============================================================================
# (c) Adjusted predicted probabilities via emmeans
# ============================================================================

# emmeans on response scale for quasipoisson (log link)
emm_a1 <- emmeans(model_a1_cat, ~mh_burden, type = "response")
emm_df <- as.data.frame(emm_a1)
names(emm_df) <- c("mh_burden", "prob", "se", "df", "ci_l", "ci_u")

message("\nAdjusted predicted probabilities (emmeans):")
for (i in seq_len(nrow(emm_df))) {
  message(sprintf("  %s: %.1f%% (%.1f-%.1f)",
                  emm_df$mh_burden[i],
                  emm_df$prob[i] * 100,
                  emm_df$ci_l[i] * 100,
                  emm_df$ci_u[i] * 100))
}

# ============================================================================
# (d) P-for-trend: continuous composite MH score
# ============================================================================

model_a1_trend <- svyglm(
  self_med ~ composite_mh + age + sex + race_eth + school_level +
    sexual_minority + hh_tobacco + acad_perf,
  design = svy_analytic,
  family = quasipoisson()
)

trend_coef <- summary(model_a1_trend)$coefficients["composite_mh", ]
p_trend <- trend_coef["Pr(>|t|)"]
pr_per_unit <- exp(trend_coef["Estimate"])

message(sprintf("\nP for linear trend: %s", fmt_pval(p_trend)))
message(sprintf("PR per 1-unit increase in composite MH: %.3f", pr_per_unit))

# ============================================================================
# Save Analysis 1 results
# ============================================================================

a1_results <- list(
  prev_overall    = prev_overall,
  prev_overall_ci = prev_overall_ci,
  prev_by_mh      = prev_by_mh,
  model_cat       = model_a1_cat,
  prs             = a1_prs,
  emmeans_df      = emm_df,
  model_trend     = model_a1_trend,
  p_trend         = p_trend,
  pr_per_unit     = pr_per_unit
)

saveRDS(a1_results, file.path(data_out, "a1_results.rds"))

message("\n02_analysis1 complete.")
