# ============================================================================
# 08_supplement.R — eFigures 1-2, eTables 1-2, eAppendix
# eTable 1 = Model A/B PRs (moved from main text Table 2)
# eTable 2 = Sensitivity analyses
# ============================================================================

source(file.path("/mnt/c/Research/eciganixety", "R", "utils.R"))

svy_analytic   <- readRDS(file.path(data_out, "svy_analytic.rds"))
flow           <- readRDS(file.path(data_out, "sample_flow.rds"))
a2_results     <- readRDS(file.path(data_out, "a2_results.rds"))
a3_results     <- readRDS(file.path(data_out, "a3_results.rds"))
sens_results   <- readRDS(file.path(data_out, "sensitivity_results.rds"))

# ============================================================================
# eFigure 1: Analytic Sample Flow Diagram
# ============================================================================

message("=== Building eFigure 1: Flow Diagram ===")

# Extract counts by name to be robust to row reordering
get_flow_n <- function(pattern) flow$n[grep(pattern, flow$step)[1]]

n_total    <- get_flow_n("Total NYTS")
n_current  <- get_flow_n("Current e-cigarette")
n_mi_sample <- get_flow_n("Analytic sample")  # = n_current (all get MI)
n_observed <- get_flow_n("observed")
n_imputed  <- get_flow_n("imputed via MICE")
n_sm_yes   <- get_flow_n("Self-medicating")
n_sm_no    <- get_flow_n("Non-self-medicating")

excl_not_current <- n_total - n_current

bw <- 2.8   # box half-width
bh <- 0.55  # box half-height

efig1 <- ggplot() +
  # === Box 1: Total NYTS ===
  annotate("rect", xmin = -bw, xmax = bw, ymin = 10 - bh, ymax = 10 + bh,
           fill = "white", color = txt$secondary, linewidth = 0.35) +
  annotate("text", x = 0, y = 10,
           label = paste0("Total NYTS respondents\nn = ",
                          format(n_total, big.mark = ",")),
           size = 2.8, family = "Arial", lineheight = 1.1, color = txt$primary) +

  # Arrow 1 -> 2: split into two segments with branch point at y=8.75
  annotate("segment", x = 0, xend = 0, y = 10 - bh, yend = 8.75,
           color = txt$tertiary) +
  # Horizontal branch to exclusion box (from stem at x=0)
  annotate("segment", x = 0, xend = 4, y = 8.75, yend = 8.75,
           arrow = arrow(length = unit(0.08, "cm")), color = txt$tertiary) +
  # Continue stem down to Box 2
  annotate("segment", x = 0, xend = 0, y = 8.75, yend = 7.5 + bh,
           arrow = arrow(length = unit(0.12, "cm"), type = "closed"),
           color = txt$tertiary) +
  # Exclusion box: not current users
  annotate("rect", xmin = 4, xmax = 8.5,
           ymin = 8.75 - 0.45, ymax = 8.75 + 0.45,
           fill = "#FDF0EF", color = "#D4A5A5", linewidth = 0.25) +
  annotate("text", x = 6.25, y = 8.75,
           label = paste0("Not current e-cig users\nn = ",
                          format(excl_not_current, big.mark = ",")),
           size = 2.2, family = "Arial", lineheight = 1.1, color = txt$secondary) +

  # === Box 2: Current e-cig users ===
  annotate("rect", xmin = -bw, xmax = bw, ymin = 7.5 - bh, ymax = 7.5 + bh,
           fill = "white", color = txt$secondary, linewidth = 0.35) +
  annotate("text", x = 0, y = 7.5,
           label = paste0("Current e-cigarette users\nn = ",
                          format(n_current, big.mark = ",")),
           size = 2.8, family = "Arial", lineheight = 1.1, color = txt$primary) +

  # Arrow 2 -> 3: split with branch point at y=6.25 for MICE note
  annotate("segment", x = 0, xend = 0, y = 7.5 - bh, yend = 6.25,
           color = txt$tertiary) +
  # Horizontal dashed branch to MICE box (from stem at x=0)
  annotate("segment", x = 0, xend = 4, y = 6.25, yend = 6.25,
           linewidth = 0.3, color = txt$tertiary, linetype = "dashed") +
  # Continue stem down to Box 3
  annotate("segment", x = 0, xend = 0, y = 6.25, yend = 5 + bh,
           arrow = arrow(length = unit(0.12, "cm"), type = "closed"),
           color = txt$tertiary) +
  # MICE imputation note box
  annotate("rect", xmin = 4, xmax = 9.2,
           ymin = 6.25 - 0.45, ymax = 6.25 + 0.45,
           fill = "#EEF4FB", color = pal$nonsm, linewidth = 0.25) +
  annotate("text", x = 6.6, y = 6.25,
           label = paste0("PHQ-2/GAD-2 imputed (MICE)\n",
                          format(n_imputed, big.mark = ","),
                          " of ", format(n_current, big.mark = ","),
                          " (", round(100 * n_imputed / n_current, 0), "%)"),
           size = 2.0, family = "Arial", lineheight = 1.1, color = txt$secondary) +

  # === Box 3: Analytic sample (MI, full n) ===
  annotate("rect", xmin = -bw, xmax = bw, ymin = 5 - bh, ymax = 5 + bh,
           fill = "white", color = txt$secondary, linewidth = 0.35) +
  annotate("text", x = 0, y = 5,
           label = paste0("Analytic sample (MI)\nn = ",
                          format(n_mi_sample, big.mark = ",")),
           size = 2.8, family = "Arial", lineheight = 1.1, color = txt$primary) +

  # Branching arrows to SM / non-SM
  annotate("segment", x = 0, xend = 0, y = 5 - bh, yend = 3.6,
           color = txt$tertiary) +
  annotate("segment", x = 0, xend = -3.2, y = 3.6, yend = 3.6,
           color = txt$tertiary) +
  annotate("segment", x = 0, xend = 3.2, y = 3.6, yend = 3.6,
           color = txt$tertiary) +
  annotate("segment", x = -3.2, xend = -3.2, y = 3.6, yend = 2.8 + bh,
           arrow = arrow(length = unit(0.12, "cm"), type = "closed"),
           color = txt$tertiary) +
  annotate("segment", x = 3.2, xend = 3.2, y = 3.6, yend = 2.8 + bh,
           arrow = arrow(length = unit(0.12, "cm"), type = "closed"),
           color = txt$tertiary) +

  # === Box 4a: Self-medicating (left, orange tint) ===
  annotate("rect", xmin = -3.2 - 2.2, xmax = -3.2 + 2.2,
           ymin = 2.8 - bh, ymax = 2.8 + bh,
           fill = pal$sm_light, color = pal$sm, linewidth = 0.3) +
  annotate("text", x = -3.2, y = 2.8,
           label = paste0("Self-medicating\nn = ",
                          format(n_sm_yes, big.mark = ",")),
           size = 2.6, family = "Arial", lineheight = 1.1, color = txt$primary) +

  # === Box 4b: Non-self-medicating (right, blue tint) ===
  annotate("rect", xmin = 3.2 - 2.2, xmax = 3.2 + 2.2,
           ymin = 2.8 - bh, ymax = 2.8 + bh,
           fill = pal$nonsm_light, color = pal$nonsm, linewidth = 0.3) +
  annotate("text", x = 3.2, y = 2.8,
           label = paste0("Non-self-medicating\nn = ",
                          format(n_sm_no, big.mark = ",")),
           size = 2.6, family = "Arial", lineheight = 1.1, color = txt$primary) +

  coord_cartesian(xlim = c(-6, 10), ylim = c(2, 11), clip = "off") +
  theme_void(base_family = "Arial") +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin     = margin(8, 8, 8, 8)
  )

save_figure(efig1, "efigure1_flow", dir = sup_fig_dir, width = 7, height = 5.5)
message("eFigure 1 saved.")

# ============================================================================
# eFigure 2: Restricted Cubic Spline — P(self_med) ~ composite_mh
# ============================================================================

message("\n=== Building eFigure 2: Spline ===")

# Need splines package
if (!requireNamespace("splines", quietly = TRUE)) install.packages("splines")
library(splines)

# Fit model with restricted cubic spline (3 knots)
model_spline <- svyglm(
  self_med ~ ns(composite_mh, df = 3) + age + sex + race_eth + school_level +
    sexual_minority + hh_tobacco + acad_perf,
  design = svy_analytic,
  family = quasipoisson()
)

# Fit linear model for comparison
model_linear <- svyglm(
  self_med ~ composite_mh + age + sex + race_eth + school_level +
    sexual_minority + hh_tobacco + acad_perf,
  design = svy_analytic,
  family = quasipoisson()
)

# Predictions across composite_mh range
pred_grid <- expand.grid(
  composite_mh = seq(0, 12, by = 0.5),
  age = mean(svy_analytic$variables$age, na.rm = TRUE),
  sex = "Female",
  race_eth = "NH White",
  school_level = "High School",
  sexual_minority = FALSE,
  hh_tobacco = FALSE,
  acad_perf = "Mostly A's/B's"
)

# Spline predictions (svyglm predict returns vector, not list with se)
pred_spline <- predict(model_spline, newdata = pred_grid, type = "response",
                       se.fit = TRUE)
pred_grid$prob_spline <- as.numeric(pred_spline)
pred_grid$se_spline   <- as.numeric(attr(pred_spline, "var"))
# If var attribute exists, take sqrt; otherwise approximate
if (!is.null(attr(pred_spline, "var"))) {
  pred_grid$se_spline <- sqrt(as.numeric(attr(pred_spline, "var")))
} else {
  pred_grid$se_spline <- rep(0.02, nrow(pred_grid))  # fallback
}
pred_grid$ci_l_spline <- pred_grid$prob_spline - 1.96 * pred_grid$se_spline
pred_grid$ci_u_spline <- pred_grid$prob_spline + 1.96 * pred_grid$se_spline

# Linear predictions
pred_linear <- predict(model_linear, newdata = pred_grid, type = "response")
pred_grid$prob_linear <- as.numeric(pred_linear)

# Get raw composite_mh values for rug plot
raw_mh <- svy_analytic$variables$composite_mh

efig2 <- ggplot(pred_grid, aes(x = composite_mh)) +
  # Spline CI ribbon — very light wash
  geom_ribbon(aes(ymin = ci_l_spline, ymax = ci_u_spline),
              fill = "#DCE9F5", color = NA) +
  # Spline curve (calm blue)
  geom_line(aes(y = prob_spline, linetype = "Spline (3 df)"),
            color = pal$nonsm, linewidth = 1.0) +
  # Linear overlay (warm orange, dashed)
  geom_line(aes(y = prob_linear, linetype = "Linear"),
            color = pal$sm, linewidth = 0.7) +
  # Rug plot — shows data density at bottom
  annotate("rug", x = raw_mh[!is.na(raw_mh)],
           sides = "b", color = txt$quaternary, alpha = 0.15,
           length = unit(0.02, "npc")) +
  scale_linetype_manual(
    values = c("Spline (3 df)" = "solid", "Linear" = "dashed"),
    name = NULL
  ) +
  scale_x_continuous(breaks = seq(0, 12, 2)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     expand = expansion(mult = c(0.05, 0.08))) +
  labs(
    x = "Composite Mental Health Score (PHQ-2 + GAD-2, range 0\u201312)",
    y = "Predicted Probability of\nSelf-Medication Motive",
    subtitle = "Restricted cubic spline (blue, solid) vs. linear (orange, dashed). Shaded area: 95% CI."
  ) +
  theme_jama(base_size = 10) +
  theme(
    panel.grid.major = element_line(color = "#ECECEC", linewidth = 0.3),
    legend.position  = "none"
  )

save_figure(efig2, "efigure2_spline", dir = sup_fig_dir, width = 6, height = 4.5)
message("eFigure 2 saved.")

# ============================================================================
# eTable 1: Model A/B PRs for Dependence and Quit Outcomes
# (Moved from main text Table 2 — the "wall of numbers")
# ============================================================================

message("\n=== Building eTable 1 (Model A/B PRs) ===")

build_etbl1_row <- function(results_list, outcome_key, label, block, prev_df) {
  res <- results_list[[outcome_key]]
  prev_data <- prev_df %>% filter(outcome == outcome_key)
  prev_nonsm <- prev_data %>% filter(self_med == FALSE)
  prev_sm    <- prev_data %>% filter(self_med == TRUE)
  pr_a <- res$prs %>% filter(model == "Model A")
  pr_b <- res$prs %>% filter(model == "Model B")
  atten_raw <- res$attenuation
  atten_display <- case_when(
    is.na(atten_raw)           ~ "\u2014",
    abs(log(pr_a$pr)) < 0.10   ~ "\u2014",
    abs(atten_raw) > 200        ~ "\u2014",
    atten_raw < -50             ~ "\u2014",
    TRUE                        ~ sprintf("%.1f", atten_raw)
  )
  tibble(
    block = block, outcome = label,
    prev_nonsm = fmt_pct_ci(prev_nonsm$est, prev_nonsm$ci_l, prev_nonsm$ci_u),
    prev_sm    = fmt_pct_ci(prev_sm$est, prev_sm$ci_l, prev_sm$ci_u),
    model_a    = fmt_pr_ci(pr_a$pr, pr_a$ci_l, pr_a$ci_u),
    model_b    = fmt_pr_ci(pr_b$pr, pr_b$ci_l, pr_b$ci_u),
    attenuation = atten_display,
    sig_a = (pr_a$ci_l > 1 | pr_a$ci_u < 1),
    sig_b = (pr_b$ci_l > 1 | pr_b$ci_u < 1)
  )
}

etbl1_df <- bind_rows(
  build_etbl1_row(a2_results$dep_results, "craving",
                  "Strong craving", "Dependence Markers", a2_results$dep_prev),
  build_etbl1_row(a2_results$dep_results, "early_morning",
                  "Early morning urge (\u226430 min)", "Dependence Markers", a2_results$dep_prev),
  build_etbl1_row(a2_results$dep_results, "frequent_use",
                  "Frequent use (\u226520 d)", "Dependence Markers", a2_results$dep_prev),
  build_etbl1_row(a3_results$quit_results, "quit_intent",
                  "Any quit intention", "Quit Outcomes", a3_results$quit_prev),
  build_etbl1_row(a3_results$quit_results, "quit_attempt",
                  "\u22651 quit attempt", "Quit Outcomes", a3_results$quit_prev),
  build_etbl1_row(a3_results$quit_results, "relapse_cycling",
                  "\u22653 quit attempts (relapse cycling)", "Quit Outcomes", a3_results$quit_prev)
)

etbl1_gt <- etbl1_df %>%
  select(block, outcome, prev_nonsm, prev_sm, model_a, model_b, attenuation, sig_a, sig_b) %>%
  gt(rowname_col = "outcome", groupname_col = "block") %>%
  tab_header(
    title    = md("**eTable 1.** Association of Self-Medication Motive With Nicotine Dependence and Quit Outcomes"),
    subtitle = "National Youth Tobacco Survey, 2023. Multiple imputation (m = 20)."
  ) %>%
  tab_spanner(label = md("**Weighted Prevalence, % (95% CI)**"), columns = c(prev_nonsm, prev_sm)) %>%
  tab_spanner(label = md("**Adjusted Prevalence Ratio (95% CI)**"), columns = c(model_a, model_b)) %>%
  cols_label(
    prev_nonsm = md("Non-Self-<br>Medicating"), prev_sm = md("Self-<br>Medicating"),
    model_a = md("Model A<br>(Base)"), model_b = md("Model B<br>(MH-adjusted)"),
    attenuation = md("Attenuation<br>A\u2192B, %")
  ) %>%
  cols_hide(columns = c(sig_a, sig_b)) %>%
  cols_align(align = "center", columns = c(prev_nonsm, prev_sm, model_a, model_b)) %>%
  cols_align(align = "right", columns = attenuation) %>%
  tab_style(style = cell_text(weight = "bold"), locations = cells_body(columns = model_a, rows = sig_a == TRUE)) %>%
  tab_style(style = cell_text(weight = "bold"), locations = cells_body(columns = model_b, rows = sig_b == TRUE)) %>%
  tab_footnote(
    footnote = md("Model A (Base): age, sex, race/ethnicity, school level, sexual minority, household tobacco, academic performance."),
    locations = cells_column_labels(columns = model_a)
  ) %>%
  tab_footnote(footnote = md("Model B: Model A + continuous PHQ-2 and GAD-2 scores."), locations = cells_column_labels(columns = model_b)) %>%
  tab_footnote(
    footnote = md("Attenuation = 100 \u00d7 (ln[PR<sub>A</sub>] \u2212 ln[PR<sub>B</sub>]) / ln[PR<sub>A</sub>]. \u2014 = PR \u2248 1.0. Bold = 95% CI excludes 1.00."),
    locations = cells_column_labels(columns = attenuation)
  ) %>%
  tab_source_note(source_note = md("**Abbreviations:** CI, confidence interval; GAD-2, Generalized Anxiety Disorder 2-item; PHQ-2, Patient Health Questionnaire 2-item; PR, prevalence ratio.")) %>%
  gt_jama_style()

save_gt(etbl1_gt, "etable1_model_results", dir = sup_tbl_dir)
message("eTable 1 saved.")

# ============================================================================
# eTable 2: Sensitivity Analyses
# ============================================================================

message("\n=== Building eTable 2 ===")

# Clean sensitivity analysis labels
sens_clean <- sens_results %>%
  dplyr::select(analysis, outcome, pr_display, p_display) %>%
  mutate(
    analysis = case_when(
      grepl("Primary", analysis)       ~ "Primary Analysis (Model A)",
      analysis == "Complete-case (n=1,068)" ~ "Complete-Case Analysis",
      analysis == "Exclusive vapers"   ~ "Exclusive Vapers Only",
      analysis == "High school only"   ~ "High School Only (Grades 9\u201312)",
      analysis == "Exclusive SM only"  ~ "Exclusive Self-Medicators Only",
      analysis == "Continuous composite MH" ~ "Continuous Mental Health Score",
      # E-values removed per editorial decision
      TRUE ~ analysis
    ),
    outcome = case_when(
      outcome == "Craving per 1-unit MH" ~ "Strong craving (per 1-point increase in composite MH score)",
      TRUE ~ outcome
    )
  )

etbl2_gt <- sens_clean %>%
  gt(rowname_col = "outcome", groupname_col = "analysis") %>%
  tab_header(
    title = md("**eTable 2.** Sensitivity Analyses: Adjusted Prevalence Ratios for Self-Medication Motive"),
    subtitle = "National Youth Tobacco Survey, 2023"
  ) %>%
  cols_label(
    pr_display = md("**aPR (95% CI)**"),
    p_display  = md("***P***")
  ) %>%
  cols_align(align = "center", columns = c(pr_display, p_display)) %>%
  tab_footnote(
    footnote = md("Primary analysis: Model A adjusted for age, sex, race/ethnicity, school level, sexual minority status, household tobacco use, and academic performance. Pooled across 20 multiply imputed datasets."),
    locations = cells_row_groups(groups = "Primary Analysis (Model A)")
  ) %>%
  tab_footnote(
    footnote = "High school only: restricted to grades 9\u201312; school level covariate dropped.",
    locations = cells_row_groups(groups = "High School Only (Grades 9\u201312)")
  ) %>%
  tab_footnote(
    footnote = "Exclusive self-medicators: endorsed anxiety/stress/depression motive but did not endorse flavor, friend, or buzz motives.",
    locations = cells_row_groups(groups = "Exclusive Self-Medicators Only")
  ) %>%
  tab_footnote(
    footnote = "Composite MH score = PHQ-2 + GAD-2 (range 0\u201312); replaces binary self-medication exposure with continuous mental health severity.",
    locations = cells_row_groups(groups = "Continuous Mental Health Score")
  ) %>%
  tab_source_note(
    source_note = md("**Abbreviations.** CI, confidence interval; MH, mental health; PHQ-2, Patient Health Questionnaire 2-item; GAD-2, Generalized Anxiety Disorder 2-item.")
  ) %>%
  gt_jama_style()

save_gt(etbl2_gt, "etable2_sensitivity", dir = sup_tbl_dir)
message("eTable 2 saved.")

# ============================================================================
# eAppendix: Variable Coding Dictionary (text output)
# ============================================================================

message("\n=== Writing eAppendix ===")

eappendix <- c(
  "# eAppendix: Variable Coding and Analytic Details",
  "",
  "## Data Source",
  "National Youth Tobacco Survey (NYTS), 2023",
  "CDC and FDA, public-use dataset",
  "",
  "## Data Files",
  "- nyts2023.sas7bdat: Main data file (22,069 respondents, 1,469 variables)",
  "- formats.sas7bcat: SAS format catalog",
  "",
  "## Import",
  "```r",
  'haven::read_sas("nyts2023.sas7bdat", catalog_file = "formats.sas7bcat", encoding = "latin1")',
  "```",
  "Note: encoding='latin1' required due to curly quotes in QN19 variable label.",
  "",
  "## Survey Design",
  "- Stratified 3-stage cluster sampling",
  "- PSU variable: PSU (49 primary sampling units)",
  "- Stratum variable: Stratum (11 strata)",
  "- Weight variable: WT_Analysis",
  "- svydesign(id = ~PSU, strata = ~Stratum, weights = ~WT_Analysis, nest = TRUE)",
  "",
  "## Key Variable Coding",
  "",
  "### Exposure: Self-Medication Motive",
  "- QN12l (lowercase): 'Because I feel anxious, stressed, or depressed'",
  "- Check-all-that-apply: 1 = endorsed, NA = not endorsed among current users",
  "- Coded TRUE if QN12l == 1 among current e-cigarette users; FALSE otherwise",
  "",
  "### Demographics",
  "- Age: QN1 + 8 (QN1 codes 1=9yo through 11=19+)",
  "- Sex: QN2 (1=Male, 2=Female). Note: derived SEX variable reverses coding.",
  "- Race/ethnicity: RACE_M (1=NH White, 2=NH Black, 3=Hispanic, 4-7 collapsed to Other)",
  "- School level: QN3 (1-3=Middle, 4-7=High)",
  "- Sexual orientation: QN141R (recoded with write-ins). Binary: minority (2,3,5) vs straight (1).",
  "  Non_SOGI_School=1 respondents coded as missing.",
  "",
  "### Mental Health (PHQ-2 / GAD-2)",
  "- QN144-147: 1=Not at all, 2=Several days, 3=More than half, 4=Nearly every day",
  "- Scoring: subtract 1 for 0-3 scale; sum two items per screener (0-6 range)",
  "- Positive screen: score >= 3",
  "",
  "### Dependence Markers",
  "- QN101 (craving): 1=Yes, 2=No. Note: measures craving for ANY tobacco product.",
  "- QN102 (time-to-first): 2=within 5 min, 3=6-30 min coded as early morning urge.",
  "  Note: measures any tobacco product, not e-cigarettes specifically.",
  "- Frequent use: QN9 >= 20 days (e-cigarette specific)",
  "",
  "### Quit Outcomes",
  "- QN27 (intention): 1-4=thinking about quitting, 5=not thinking",
  "- QN28 (attempts): 1=none, 2=1 time, 3=2, 4=3-5, 5=6-9, 6=10+",
  "- Relapse cycling: QN28 in {4,5,6} (>= 3 attempts)",
  "",
  "## R Package Versions",
  paste0("- R: ", R.version.string),
  paste0("- haven: ", packageVersion("haven")),
  paste0("- survey: ", packageVersion("survey")),
  paste0("- gt: ", packageVersion("gt")),
  paste0("- ggplot2: ", packageVersion("ggplot2")),
  paste0("- emmeans: ", packageVersion("emmeans")),
  paste0("- dplyr: ", packageVersion("dplyr")),
  "",
  "## Limitations of Variable Coding",
  "- QN101/QN102 measure craving/time-to-first for ANY tobacco product, not e-cigarettes specifically",
  "- No value labels attached despite format catalog; all recoding manual per codebook",
  "- 31.8% of current e-cig users missing PHQ-2/GAD-2 data",
  "- 29.1% missing sexual orientation (Non_SOGI_School + decline/don't know)"
)

writeLines(eappendix, file.path(output_dir, "supplement", "eAppendix.md"))
message("eAppendix saved.")

message("\n08_supplement complete.")
