# ============================================================================
# 06_tables.R — Table 1 only (main text). Table 2 moved to supplement.
# ============================================================================

source(file.path("/mnt/c/Research/eciganixety", "R", "utils.R"))

svy_analytic <- readRDS(file.path(data_out, "svy_analytic.rds"))

# ============================================================================
# TABLE 1: Characteristics by Self-Medication Motive Status
# ============================================================================

message("=== Building Table 1 ===")

# ── Robust helpers that handle svyby column naming correctly ──

# For logical variables: svyby(~var) produces varFALSE / varTRUE columns
compute_bin_row <- function(svy, var_name, label, row_group, indent = FALSE) {
  tryCatch({
    fml <- as.formula(paste0("~", var_name))
    stats <- svyby(fml, ~self_med, svy, svymean, vartype = "ci", na.rm = TRUE)

    true_col <- paste0(var_name, "TRUE")
    ci_l_col <- paste0("ci_l.", true_col)
    ci_u_col <- paste0("ci_u.", true_col)

    nonsm <- stats[stats$self_med == FALSE, ]
    sm    <- stats[stats$self_med == TRUE, ]

    # p-value
    fml_tab <- as.formula(paste0("~", var_name, " + self_med"))
    p <- tryCatch(svychisq(fml_tab, svy)$p.value, error = function(e) NA_real_)

    tibble(
      row_group = row_group, label = label,
      non_selfmed = fmt_pct_ci(nonsm[[true_col]], nonsm[[ci_l_col]], nonsm[[ci_u_col]]),
      selfmed     = fmt_pct_ci(sm[[true_col]], sm[[ci_l_col]], sm[[ci_u_col]]),
      pval = fmt_pval(p), indent = indent
    )
  }, error = function(e) {
    message("  WARN: Failed to compute ", label, ": ", e$message)
    tibble(row_group = row_group, label = label,
           non_selfmed = "\u2014", selfmed = "\u2014", pval = "\u2014", indent = indent)
  })
}

# For continuous variables: svyby(~var) produces var column directly
compute_cont_row <- function(svy, var_name, label, row_group) {
  tryCatch({
    fml <- as.formula(paste0("~", var_name))
    stats <- svyby(fml, ~self_med, svy, svymean, vartype = "ci", na.rm = TRUE)

    ci_l_col <- paste0("ci_l.", var_name)
    ci_u_col <- paste0("ci_u.", var_name)

    nonsm <- stats[stats$self_med == FALSE, ]
    sm    <- stats[stats$self_med == TRUE, ]

    # p-value via regression
    fml_reg <- as.formula(paste0(var_name, " ~ self_med"))
    p <- tryCatch({
      m <- svyglm(fml_reg, design = svy)
      summary(m)$coefficients["self_medTRUE", "Pr(>|t|)"]
    }, error = function(e) NA_real_)

    tibble(
      row_group = row_group, label = label,
      non_selfmed = fmt_mean_ci(nonsm[[var_name]], nonsm[[ci_l_col]], nonsm[[ci_u_col]]),
      selfmed     = fmt_mean_ci(sm[[var_name]], sm[[ci_l_col]], sm[[ci_u_col]]),
      pval = fmt_pval(p), indent = FALSE
    )
  }, error = function(e) {
    message("  WARN: Failed to compute ", label, ": ", e$message)
    tibble(row_group = row_group, label = label,
           non_selfmed = "\u2014", selfmed = "\u2014", pval = "\u2014", indent = FALSE)
  })
}

# For character/factor categorical: compute each level using I(var == "level")
compute_cat_row <- function(svy, var_name, level_val, label, row_group,
                             p_val = "", indent = TRUE) {
  tryCatch({
    # Create indicator in design data
    svy$variables[[".tmp_ind"]] <- svy$variables[[var_name]] == level_val
    stats <- svyby(~.tmp_ind, ~self_med, svy, svymean, vartype = "ci", na.rm = TRUE)

    nonsm <- stats[stats$self_med == FALSE, ]
    sm    <- stats[stats$self_med == TRUE, ]

    tibble(
      row_group = row_group, label = label,
      non_selfmed = fmt_pct_ci(nonsm[["`.tmp_ind`TRUE"]] %||% nonsm[[".tmp_indTRUE"]],
                                nonsm[["ci_l..tmp_indTRUE"]],
                                nonsm[["ci_u..tmp_indTRUE"]]),
      selfmed     = fmt_pct_ci(sm[["`.tmp_ind`TRUE"]] %||% sm[[".tmp_indTRUE"]],
                                sm[["ci_l..tmp_indTRUE"]],
                                sm[["ci_u..tmp_indTRUE"]]),
      pval = p_val, indent = indent
    )
  }, error = function(e) {
    message("  WARN: Failed to compute ", label, ": ", e$message)
    tibble(row_group = row_group, label = label,
           non_selfmed = "\u2014", selfmed = "\u2014", pval = p_val, indent = indent)
  })
}

# Compute race/ethnicity p-value once
race_p <- tryCatch(
  fmt_pval(svychisq(~race_eth + self_med, svy_analytic)$p.value),
  error = function(e) "\u2014"
)

# ── Assemble all rows ──

tbl1_rows <- bind_rows(

  # === DEMOGRAPHICS ===
  compute_cont_row(svy_analytic, "age", "Age, mean y (95% CI)", "Demographics"),

  # Female %
  tryCatch({
    svy_analytic$variables$.female <- svy_analytic$variables$sex == "Female"
    stats <- svyby(~.female, ~self_med, svy_analytic, svymean, vartype = "ci", na.rm = TRUE)
    p <- tryCatch(svychisq(~sex + self_med, svy_analytic)$p.value, error = function(e) NA)
    nonsm <- stats[stats$self_med == FALSE, ]
    sm    <- stats[stats$self_med == TRUE, ]
    tibble(row_group = "Demographics", label = "Female sex, %",
           non_selfmed = fmt_pct_ci(nonsm[[".femaleTRUE"]], nonsm[["ci_l..femaleTRUE"]], nonsm[["ci_u..femaleTRUE"]]),
           selfmed     = fmt_pct_ci(sm[[".femaleTRUE"]], sm[["ci_l..femaleTRUE"]], sm[["ci_u..femaleTRUE"]]),
           pval = fmt_pval(p), indent = FALSE)
  }, error = function(e) {
    tibble(row_group = "Demographics", label = "Female sex, %",
           non_selfmed = "\u2014", selfmed = "\u2014", pval = "\u2014", indent = FALSE)
  }),

  # Race/ethnicity (parent header + 4 sub-rows)
  tibble(row_group = "Demographics", label = "Race/ethnicity",
         non_selfmed = "", selfmed = "", pval = race_p, indent = FALSE),

  compute_cat_row(svy_analytic, "race_eth", "NH White", "NH White, %", "Demographics", indent = TRUE),
  compute_cat_row(svy_analytic, "race_eth", "NH Black", "NH Black, %", "Demographics", indent = TRUE),
  compute_cat_row(svy_analytic, "race_eth", "Hispanic", "Hispanic, %", "Demographics", indent = TRUE),
  compute_cat_row(svy_analytic, "race_eth", "NH Other/Multiracial", "NH Other/Multiracial, %", "Demographics", indent = TRUE),

  # High school %
  tryCatch({
    svy_analytic$variables$.hs <- svy_analytic$variables$school_level == "High School"
    stats <- svyby(~.hs, ~self_med, svy_analytic, svymean, vartype = "ci", na.rm = TRUE)
    p <- tryCatch(svychisq(~school_level + self_med, svy_analytic)$p.value, error = function(e) NA)
    nonsm <- stats[stats$self_med == FALSE, ]
    sm    <- stats[stats$self_med == TRUE, ]
    tibble(row_group = "Demographics", label = "High school, %",
           non_selfmed = fmt_pct_ci(nonsm[[".hsTRUE"]], nonsm[["ci_l..hsTRUE"]], nonsm[["ci_u..hsTRUE"]]),
           selfmed     = fmt_pct_ci(sm[[".hsTRUE"]], sm[["ci_l..hsTRUE"]], sm[["ci_u..hsTRUE"]]),
           pval = fmt_pval(p), indent = FALSE)
  }, error = function(e) {
    tibble(row_group = "Demographics", label = "High school, %",
           non_selfmed = "\u2014", selfmed = "\u2014", pval = "\u2014", indent = FALSE)
  }),

  compute_bin_row(svy_analytic, "sexual_minority", "Sexual minority, %", "Demographics"),

  # === E-CIGARETTE USE ===
  compute_cont_row(svy_analytic, "days_ecig", "Days of use past 30 d, mean (95% CI)", "E-Cigarette Use"),
  compute_bin_row(svy_analytic, "nicotine_aware", "Aware product contains nicotine, %", "E-Cigarette Use"),

  # === MENTAL HEALTH ===
  compute_cont_row(svy_analytic, "phq2_score", "PHQ-2 score, mean (95% CI)", "Mental Health"),
  compute_cont_row(svy_analytic, "gad2_score", "GAD-2 score, mean (95% CI)", "Mental Health"),
  compute_bin_row(svy_analytic, "phq2_pos", "Positive PHQ-2 screen (\u22653), %", "Mental Health"),
  compute_bin_row(svy_analytic, "gad2_pos", "Positive GAD-2 screen (\u22653), %", "Mental Health"),

  # Both screens positive
  tryCatch({
    svy_analytic$variables$.both_pos <- svy_analytic$variables$phq2_pos &
                                         svy_analytic$variables$gad2_pos
    stats <- svyby(~.both_pos, ~self_med, svy_analytic, svymean, vartype = "ci", na.rm = TRUE)
    p <- tryCatch({
      svychisq(~.both_pos + self_med, svy_analytic)$p.value
    }, error = function(e) NA)
    nonsm <- stats[stats$self_med == FALSE, ]
    sm    <- stats[stats$self_med == TRUE, ]
    tibble(row_group = "Mental Health", label = "Both screens positive, %",
           non_selfmed = fmt_pct_ci(nonsm[[".both_posTRUE"]], nonsm[["ci_l..both_posTRUE"]], nonsm[["ci_u..both_posTRUE"]]),
           selfmed     = fmt_pct_ci(sm[[".both_posTRUE"]], sm[["ci_l..both_posTRUE"]], sm[["ci_u..both_posTRUE"]]),
           pval = fmt_pval(p), indent = FALSE)
  }, error = function(e) {
    tibble(row_group = "Mental Health", label = "Both screens positive, %",
           non_selfmed = "\u2014", selfmed = "\u2014", pval = "\u2014", indent = FALSE)
  }),

  # === DEPENDENCE MARKERS ===
  compute_bin_row(svy_analytic, "craving", "Strong craving, %", "Dependence Markers"),
  compute_bin_row(svy_analytic, "early_morning", "Time-to-first-use \u226430 min, %", "Dependence Markers"),
  compute_bin_row(svy_analytic, "frequent_use", "Frequent use (\u226520 d), %", "Dependence Markers"),

  # === QUIT BEHAVIOR ===
  compute_bin_row(svy_analytic, "quit_intent", "Any quit intention, %", "Quit Behavior"),
  compute_bin_row(svy_analytic, "quit_attempt", "\u22651 quit attempt, %", "Quit Behavior"),
  compute_bin_row(svy_analytic, "relapse_cycling", "\u22653 quit attempts, %", "Quit Behavior")
)

message(sprintf("Table 1: %d rows assembled", nrow(tbl1_rows)))

# ── Sample sizes ──
n_nonsm <- sum(svy_analytic$variables$self_med == FALSE, na.rm = TRUE)
n_sm    <- sum(svy_analytic$variables$self_med == TRUE, na.rm = TRUE)
N_nonsm <- round(sum(svy_analytic$variables$WT_analysis[svy_analytic$variables$self_med == FALSE], na.rm = TRUE))
N_sm    <- round(sum(svy_analytic$variables$WT_analysis[svy_analytic$variables$self_med == TRUE], na.rm = TRUE))

# ── Build gt Table 1 ──
tbl1_gt <- tbl1_rows %>%
  select(row_group, label, non_selfmed, selfmed, pval) %>%
  gt(rowname_col = "label", groupname_col = "row_group") %>%

  tab_header(
    title    = md("**Table 1.** Characteristics of US Adolescent Current E-Cigarette Users by Self-Medication Motive Status"),
    subtitle = "National Youth Tobacco Survey, 2023"
  ) %>%

  tab_spanner(
    label   = md("**Current E-Cigarette Users**"),
    columns = c(non_selfmed, selfmed)
  ) %>%

  cols_label(
    non_selfmed = md(sprintf("**Non-Self-Medicating**<br>(n = %s; N = %s)",
                              format(n_nonsm, big.mark = ","),
                              format(N_nonsm, big.mark = ","))),
    selfmed     = md(sprintf("**Self-Medicating**<br>(n = %s; N = %s)",
                              format(n_sm, big.mark = ","),
                              format(N_sm, big.mark = ","))),
    pval        = md("***P***")
  ) %>%

  cols_align(align = "center", columns = c(non_selfmed, selfmed)) %>%
  cols_align(align = "right",  columns = pval) %>%

  # Indent race sub-rows and any rows flagged for indent
  tab_style(
    style = cell_text(indent = px(20)),
    locations = cells_stub(
      rows = label %in% c("NH White, %", "NH Black, %", "Hispanic, %", "NH Other/Multiracial, %")
    )
  ) %>%

  # Footnotes
  tab_footnote(
    footnote = md("Values are survey-weighted percentage (95% CI) or mean (95% CI). *P* values from Rao-Scott \u03c7\u00b2 test (categorical) or survey-adjusted Wald test (continuous)."),
    locations = cells_column_labels(columns = pval)
  ) %>%
  tab_footnote(
    footnote = md("Self-medicating: endorsed 'Because I feel anxious, stressed, or depressed' as a reason for current e-cigarette use (QN12l)."),
    locations = cells_column_labels(columns = selfmed)
  ) %>%
  tab_footnote(
    footnote = md("Sexual minority: gay/lesbian, bisexual/pansexual/queer, or questioning. Respondents at non-SOGI schools coded as missing."),
    locations = cells_stub(rows = label == "Sexual minority, %")
  ) %>%
  tab_footnote(
    footnote = md("Strong craving and time-to-first-use items measure craving for any tobacco product, not e-cigarettes specifically."),
    locations = cells_stub(rows = label == "Strong craving, %")
  ) %>%

  tab_source_note(
    source_note = md("**Abbreviations:** CI, confidence interval; GAD-2, Generalized Anxiety Disorder 2-item; NH, non-Hispanic; PHQ-2, Patient Health Questionnaire 2-item.<br>n = unweighted sample size; N = survey-weighted estimated population.")
  ) %>%

  gt_jama_style()

save_gt(tbl1_gt, "table1", dir = table_dir)
message("Table 1 saved.")

message("\n06_tables complete.")
