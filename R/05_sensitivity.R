# ============================================================================
# 05_sensitivity.R — Sensitivity Analyses
# Complete-case, exclusive vapers, HS-only, exclusive SM, continuous MH, E-values
# ============================================================================

source(file.path("/mnt/c/Research/eciganixety", "R", "utils.R"))

svy_analytic <- readRDS(file.path(data_out, "svy_analytic.rds"))  # complete-case
svy_mi_list  <- readRDS(file.path(data_out, "svy_mi_list.rds"))   # MI designs
a2           <- readRDS(file.path(data_out, "a2_results.rds"))
a3           <- readRDS(file.path(data_out, "a3_results.rds"))

# Key outcomes for sensitivity
key_outcomes <- c("craving", "frequent_use", "relapse_cycling")
key_labels   <- c("Strong craving", "Frequent use (\u226520 d)",
                   "Relapse cycling (\u22653 attempts)")

# ============================================================================
# S-CC: Complete-Case Analysis (old primary; now sensitivity eTable 3)
# ============================================================================
message("=== S-CC: Complete-Case Analysis (n = ", nrow(svy_analytic$variables), ") ===")

cc_results <- map2_dfr(key_outcomes, key_labels, function(out, lab) {
  res <- fit_single_ab(out, svy_analytic)
  bind_rows(
    res$prs %>% mutate(outcome = lab, analysis = "Complete-case (n=1,068)")
  )
})
print(cc_results)

# ============================================================================
# S-EV: Exclusive Vapers (no other tobacco product use)
# ============================================================================
message("\n=== S-EV: Exclusive Vapers ===")

# Subset MI designs to exclusive vapers
svy_excl_vape <- lapply(svy_mi_list, function(d) {
  subset(d, exclusive_vaper == TRUE)
})
n_excl <- nrow(svy_excl_vape[[1]]$variables)
message("  Exclusive vapers: n = ", n_excl)

ev_results <- map2_dfr(key_outcomes, key_labels, function(out, lab) {
  message("  Fitting: ", lab)
  res <- fit_mi_ab(out, svy_excl_vape)
  res$prs %>% mutate(outcome = lab, analysis = "Exclusive vapers")
})
print(ev_results)

# ============================================================================
# S-HS: High School Only (grades 9-12)
# ============================================================================
message("\n=== S-HS: High School Only ===")

svy_hs_list <- lapply(svy_mi_list, function(d) {
  subset(d, school_level == "High School")
})

# Drop school_level from covariates
covs_a_hs <- "self_med + age + sex + race_eth + sexual_minority + hh_tobacco + acad_perf"

hs_results <- map2_dfr(key_outcomes, key_labels, function(out, lab) {
  fa <- as.formula(paste(out, "~", covs_a_hs))
  models <- lapply(svy_hs_list, function(d) {
    tryCatch(svyglm(fa, design = d, family = quasipoisson()), error = function(e) NULL)
  })
  models <- Filter(Negate(is.null), models)
  pooled <- pool_svyglm(models)
  pr <- extract_pr_mi(pooled, "self_medTRUE")
  pr %>% mutate(outcome = lab, analysis = "High school only", model = "Model A")
})
print(hs_results)

# ============================================================================
# S-ESM: Exclusive Self-Medicators (no flavor/friend/buzz motive)
# ============================================================================
message("\n=== S-ESM: Exclusive Self-Medicators ===")

svy_esm_list <- lapply(svy_mi_list, function(d) {
  d_vars <- d$variables
  flav <- !is.na(d_vars$motive_flavor) & d_vars$motive_flavor %in% c(1, TRUE)
  frnd <- !is.na(d_vars$motive_friend) & d_vars$motive_friend %in% c(1, TRUE)
  buzz <- !is.na(d_vars$motive_buzz) & d_vars$motive_buzz %in% c(1, TRUE)
  has_other <- flav | frnd | buzz
  old_sm <- d_vars$self_med
  d_vars$self_med <- ifelse(!is.na(old_sm) & old_sm == TRUE & has_other,
                            FALSE, old_sm)
  d$variables <- d_vars
  d
})

n_esm <- sum(svy_esm_list[[1]]$variables$self_med == TRUE, na.rm = TRUE)
message("  Exclusive self-medicators: n = ", n_esm)

esm_results <- map2_dfr(key_outcomes, key_labels, function(out, lab) {
  res <- fit_mi_ab(out, svy_esm_list)
  res$prs %>% filter(model == "Model A") %>%
    mutate(outcome = lab, analysis = "Exclusive SM only")
})
print(esm_results)

# ============================================================================
# S-DR: Continuous Dose-Response (composite_mh -> craving)
# ============================================================================
message("\n=== S-DR: Continuous Dose-Response ===")

dr_models <- lapply(svy_mi_list, function(d) {
  svyglm(craving ~ composite_mh + age + sex + race_eth + school_level +
           sexual_minority + hh_tobacco + acad_perf,
         design = d, family = quasipoisson())
})
pooled_dr <- pool_svyglm(dr_models)
dr_pr <- extract_pr_mi(pooled_dr, "composite_mh")

dr_results <- dr_pr %>%
  mutate(outcome = "Craving per 1-unit MH",
         analysis = "Continuous composite MH",
         model = "Model A")

message(sprintf("  PR per unit: %s, p = %s",
                fmt_pr_ci(dr_pr$pr, dr_pr$ci_l, dr_pr$ci_u), fmt_pval(dr_pr$p)))

# ============================================================================
# Compile sensitivity table
# ============================================================================

primary <- bind_rows(
  a2$dep_results$craving$prs %>%
    filter(model == "Model A") %>%
    mutate(outcome = "Strong craving", analysis = "Primary (MI, Model A)"),
  a2$dep_results$frequent_use$prs %>%
    filter(model == "Model A") %>%
    mutate(outcome = "Frequent use (\u226520 d)", analysis = "Primary (MI, Model A)"),
  a3$quit_results$relapse_cycling$prs %>%
    filter(model == "Model A") %>%
    mutate(outcome = "Relapse cycling (\u22653 attempts)", analysis = "Primary (MI, Model A)")
)

sensitivity_table <- bind_rows(
  primary %>% dplyr::select(analysis, outcome, pr, ci_l, ci_u, p, model),
  cc_results %>% filter(model == "Model A") %>%
    dplyr::select(analysis, outcome, pr, ci_l, ci_u, p, model),
  ev_results %>% filter(model == "Model A") %>%
    dplyr::select(analysis, outcome, pr, ci_l, ci_u, p, model),
  hs_results %>% dplyr::select(analysis, outcome, pr, ci_l, ci_u, p, model),
  esm_results %>% dplyr::select(analysis, outcome, pr, ci_l, ci_u, p, model),
  dr_results %>% dplyr::select(analysis, outcome, pr, ci_l, ci_u, p, model)
) %>%
  mutate(
    pr_display = fmt_pr_ci(pr, ci_l, ci_u),
    p_display  = fmt_pval(p)
  )

# ============================================================================
# Save
# ============================================================================
saveRDS(sensitivity_table, file.path(data_out, "sensitivity_results.rds"))

message("\n05_sensitivity complete.")
