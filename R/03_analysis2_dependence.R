# ============================================================================
# 03_analysis2_dependence.R — Analysis 2: Self-Med → Dependence
# Model A (Base) and Model B (Mediation-adjusted) via MICE-imputed data
# ============================================================================

source(file.path("/mnt/c/Research/eciganixety", "R", "utils.R"))

svy_mi_list <- readRDS(file.path(data_out, "svy_mi_list.rds"))

# ============================================================================
# Fit Model A / Model B across 20 MI datasets for 3 dependence outcomes
# ============================================================================

outcomes <- c("craving", "early_morning", "frequent_use")
outcome_labels <- c("Strong craving", "Early morning urge (\u226430 min)",
                     "Frequent use (\u226520 days)")

dep_results <- map2(outcomes, outcome_labels, function(out, lab) {
  message(sprintf("\nFitting MI models for: %s", lab))
  res <- fit_mi_ab(out, svy_mi_list)
  res$label <- lab
  res$outcome <- out

  for (i in 1:nrow(res$prs)) {
    r <- res$prs[i, ]
    message(sprintf("  %s: PR = %s, p = %s",
                    r$model,
                    fmt_pr_ci(r$pr, r$ci_l, r$ci_u),
                    fmt_pval(r$p)))
  }
  if (!is.na(res$attenuation)) {
    message(sprintf("  Attenuation A\u2192B: %.1f%%", res$attenuation))
  }

  res
})
names(dep_results) <- outcomes

# ============================================================================
# Weighted prevalences by self-med status (pooled across MI datasets)
# ============================================================================

dep_prev <- map_dfr(outcomes, function(out) {
  # Compute prevalence in each imputed dataset, then average
  prev_list <- lapply(svy_mi_list, function(d) {
    fml <- as.formula(paste0("~", out))
    prev <- svyby(fml, ~self_med, d, svymean, vartype = "ci", na.rm = TRUE)
    true_col <- paste0(out, "TRUE")
    tibble(
      outcome  = out,
      self_med = prev$self_med,
      est  = prev[[true_col]],
      ci_l = prev[[paste0("ci_l.", true_col)]],
      ci_u = prev[[paste0("ci_u.", true_col)]]
    )
  })
  # Average across imputations (simple mean of estimates; CIs approximate)
  bind_rows(prev_list) %>%
    group_by(outcome, self_med) %>%
    summarise(est = mean(est), ci_l = mean(ci_l), ci_u = mean(ci_u),
              .groups = "drop")
})

message("\n=== Weighted Prevalences (Dependence, MI-pooled) ===")
print(dep_prev)

# ============================================================================
# Days of use: quasipoisson (survey doesn't support negbin)
# ============================================================================

# Use MI datasets — fit on each, pool
models_days <- lapply(svy_mi_list, function(d) {
  svy_days <- subset(d, !is.na(days_ecig) & days_ecig >= 1)
  svyglm(as.formula(paste("days_ecig ~", covs_model_a)),
         design = svy_days, family = quasipoisson())
})

# Adjusted means via emmeans on first complete-case model (representative)
emm_days <- emmeans(models_days[[1]], ~self_med, type = "response")
emm_days_df <- as.data.frame(emm_days)
names(emm_days_df) <- c("self_med", "mean_days", "se", "df", "ci_l", "ci_u")

message("\nAdjusted mean days of use (emmeans, 1st imputation):")
print(emm_days_df)

# ============================================================================
# Save Analysis 2 results
# ============================================================================

a2_results <- list(
  dep_results = dep_results,
  dep_prev    = dep_prev,
  emm_days    = emm_days_df
)

saveRDS(a2_results, file.path(data_out, "a2_results.rds"))

message("\n03_analysis2 complete.")
