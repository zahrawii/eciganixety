# ============================================================================
# 04_analysis3_quit_paradox.R — Analysis 3: The Quit Paradox
# Model A (Base) and Model B (Mediation-adjusted) via MICE-imputed data
# ============================================================================

source(file.path("/mnt/c/Research/eciganixety", "R", "utils.R"))

svy_mi_list <- readRDS(file.path(data_out, "svy_mi_list.rds"))

# ============================================================================
# Fit Model A / Model B across 20 MI datasets for 3 quit outcomes
# ============================================================================

outcomes <- c("quit_intent", "quit_attempt", "relapse_cycling")
outcome_labels <- c("Any quit intention",
                     "\u22651 quit attempt",
                     "\u22653 quit attempts (relapse cycling)")

quit_results <- map2(outcomes, outcome_labels, function(out, lab) {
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
names(quit_results) <- outcomes

# ============================================================================
# Weighted prevalences by self-med status (pooled across MI datasets)
# ============================================================================

quit_prev <- map_dfr(outcomes, function(out) {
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
  bind_rows(prev_list) %>%
    group_by(outcome, self_med) %>%
    summarise(est = mean(est), ci_l = mean(ci_l), ci_u = mean(ci_u),
              .groups = "drop")
})

message("\n=== Weighted Prevalences (Quit, MI-pooled) ===")
print(quit_prev)

# ============================================================================
# Save Analysis 3 results
# ============================================================================

a3_results <- list(
  quit_results = quit_results,
  quit_prev    = quit_prev
)

saveRDS(a3_results, file.path(data_out, "a3_results.rds"))

message("\n04_analysis3 complete.")
