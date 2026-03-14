# ============================================================================
# utils.R — Package Loading, Theme, Palettes, Helper Functions
# Self-Medication Motive Among US Adolescent E-Cigarette Users
# National Youth Tobacco Survey, 2023
# ============================================================================

# ── Packages ────────────────────────────────────────────────────────────────
suppressPackageStartupMessages({
  library(MASS)        # load before dplyr so dplyr::select takes precedence
  library(haven)
  library(survey)
  library(mice)
  library(mitools)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(forcats)
  library(ggplot2)
  library(gt)
  library(emmeans)
  library(purrr)
  library(tibble)
  library(scales)
})

# ── Centralized Model Formulas ────────────────────────────────────────────
# Model A ("Base"): demographics + social/behavioral — NO mental health
# Model B ("Mediation-adjusted"): Model A + continuous PHQ-2 + GAD-2
covs_model_a <- "self_med + age + sex + race_eth + school_level + sexual_minority + hh_tobacco + acad_perf"
covs_model_b <- paste0(covs_model_a, " + phq2_score + gad2_score")

# ── Project Paths ───────────────────────────────────────────────────────────
proj_dir    <- "/mnt/c/Research/eciganixety"
data_dir    <- proj_dir
output_dir  <- file.path(proj_dir, "output")
table_dir   <- file.path(output_dir, "tables")
fig_dir     <- file.path(output_dir, "figures")
sup_tbl_dir <- file.path(output_dir, "supplement", "tables")
sup_fig_dir <- file.path(output_dir, "supplement", "figures")
data_out    <- file.path(output_dir, "data")

# ── Color Palette ───────────────────────────────────────────────────────────
# Academic Kawaii: Material Design 300-400 pastels, colorblind-safe
pal <- list(
  sm       = "#ED7D31",   # warm orange — self-medicating (protagonist)
  nonsm    = "#5B9BD5",   # calm blue — non-self-medicating
  deep     = "#5B9BD5",   # calm blue — primary accent
  navy     = "#1B2A4A",   # navy — reserved for table headers only
  light_bg = "#FAFAFA",   # off-white panel
  grid     = "#ECECEC",   # whisper-thin gridlines
  muted    = "#6B7280",   # tertiary text
  row_grp  = "#E8EEF4",   # row group fill
  sig      = "#B22222",   # significance highlight
  green    = "#70AD47",   # leaf green
  rose     = "#E07B91",   # soft rose
  lavender = "#A679C7",   # lavender
  teal     = "#4ECDC4",   # teal
  # Light variants for fills/ribbons (no alpha needed)
  sm_light    = "#F8CBAD",  # light orange
  nonsm_light = "#BDD7EE",  # light blue
  rose_light  = "#F4B6C2",  # light rose
  green_light = "#C5E0B4"   # light green
)

# Four-tier text color system (kawaii guide)
txt <- list(
  primary    = "#1A1A1A",  # plot title
  secondary  = "#374151",  # axis titles, strip text, bold annotations
  tertiary   = "#6B7280",  # axis text, subtitles, legend text
  quaternary = "#9CA3AF"   # captions, whisper annotations
)

# 4-level mental health burden palette (kawaii-aligned)
pal_mh <- c(
  "Neither Positive"  = "#5B9BD5",   # calm blue
  "Depression Only"   = "#ED7D31",   # warm orange
  "Anxiety Only"      = "#E07B91",   # soft rose
  "Both Positive"     = "#B22222"    # firebrick (protagonist for "worst")
)

# ── ggplot2 Theme ───────────────────────────────────────────────────────────
# Academic Kawaii: off-white panel, whisper-thin grid, four-tier text hierarchy
theme_jama <- function(base_size = 10, base_family = "Arial") {
  theme_minimal(base_size = base_size, base_family = base_family) %+replace%
    theme(
      # Canvas
      panel.background     = element_rect(fill = "#FAFAFA", color = NA),
      plot.background      = element_rect(fill = "white", color = NA),
      # Grid — whisper-thin
      panel.grid.major     = element_line(color = "#ECECEC", linewidth = 0.3),
      panel.grid.minor     = element_blank(),
      # Axes
      axis.line.x          = element_line(color = txt$secondary, linewidth = 0.4),
      axis.line.y          = element_line(color = txt$secondary, linewidth = 0.4),
      axis.ticks           = element_line(color = txt$secondary, linewidth = 0.3),
      axis.ticks.length    = unit(2, "pt"),
      # Four-tier text hierarchy
      axis.title           = element_text(size = rel(1.0), color = txt$secondary),
      axis.text            = element_text(size = rel(0.9), color = txt$tertiary),
      plot.title           = element_text(size = rel(1.15), face = "bold",
                                           color = txt$primary, hjust = 0,
                                           margin = margin(b = 6)),
      plot.title.position  = "plot",
      plot.subtitle        = element_text(size = rel(0.9), color = txt$tertiary,
                                           hjust = 0, margin = margin(b = 8)),
      plot.caption         = element_text(size = rel(0.75), color = txt$quaternary,
                                           hjust = 0, face = "italic",
                                           margin = margin(t = 8)),
      plot.caption.position = "plot",
      # Legend
      legend.position      = "bottom",
      legend.title         = element_text(size = rel(0.9), face = "bold",
                                           color = txt$secondary),
      legend.text          = element_text(size = rel(0.85), color = txt$tertiary),
      legend.key.size      = unit(8, "pt"),
      legend.background    = element_rect(fill = NA, color = NA),
      # Strips
      strip.text           = element_text(face = "bold", size = rel(0.9),
                                           color = txt$secondary),
      strip.background     = element_rect(fill = "#EEF4FB", color = NA),
      # Margins
      plot.margin          = margin(12, 16, 12, 12)
    )
}

# ── Helper Functions ────────────────────────────────────────────────────────

#' Recode NYTS variables to numeric (handle N/Z/S codes)
recode_to_numeric <- function(x) {
  # haven_labelled → character via labels, then coerce to numeric
  x_char <- as.character(haven::as_factor(x))
  x_char[x_char %in% c("Not Answered", "Not Displayed",
                         "Skipped", "Missing", "")] <- NA
  suppressWarnings(as.numeric(x_char))
}

#' Format percentage with CI: "XX.X (XX.X-XX.X)"
fmt_pct_ci <- function(est, ci_l, ci_u, digits = 1) {
  sprintf("%.*f (%.*f\u2013%.*f)",
          digits, est * 100,
          digits, ci_l * 100,
          digits, ci_u * 100)
}

#' Format mean with CI: "XX.X (XX.X-XX.X)"
fmt_mean_ci <- function(est, ci_l, ci_u, digits = 1) {
  sprintf("%.*f (%.*f\u2013%.*f)", digits, est, digits, ci_l, digits, ci_u)
}

#' Format prevalence ratio with CI: "X.XX (X.XX-X.XX)"
fmt_pr_ci <- function(est, ci_l, ci_u, digits = 2) {
  sprintf("%.*f (%.*f\u2013%.*f)", digits, est, digits, ci_l, digits, ci_u)
}

#' Format p-value JAMA style
fmt_pval <- function(p) {
  case_when(
    is.na(p)   ~ "\u2014",
    p < 0.001  ~ "<.001",
    p < 0.01   ~ sprintf(".%03d", round(p * 1000)),
    p >= 0.995 ~ "> .99",
    TRUE       ~ sprintf(".%02d", round(p * 100))
  )
}

#' Extract PR, CI, and p from svyglm (modified Poisson)
extract_pr <- function(model, term = "self_medTRUE") {
  cc <- summary(model)$coefficients
  if (!term %in% rownames(cc)) {
    warning("Term '", term, "' not found in model. Available: ",
            paste(rownames(cc), collapse = ", "))
    return(tibble(pr = NA_real_, ci_l = NA_real_, ci_u = NA_real_, p = NA_real_))
  }
  beta <- cc[term, "Estimate"]
  se   <- cc[term, "Std. Error"]
  p    <- cc[term, "Pr(>|t|)"]
  ci   <- beta + c(-1, 1) * qnorm(0.975) * se
  tibble(
    pr   = exp(beta),
    ci_l = exp(ci[1]),
    ci_u = exp(ci[2]),
    p    = p
  )
}

#' Compute attenuation M1 -> M2 on log scale
compute_attenuation <- function(pr_m1, pr_m2) {
  log_m1 <- log(pr_m1)
  log_m2 <- log(pr_m2)
  if (abs(log_m1) < 1e-10) return(NA_real_)
  100 * (log_m1 - log_m2) / log_m1
}

#' Save gt table as HTML (and PNG if webshot2 available)
save_gt <- function(gt_obj, filename, dir = table_dir) {
  html_path <- file.path(dir, paste0(filename, ".html"))
  gtsave(gt_obj, html_path)
  message("Saved: ", html_path)
  if (requireNamespace("webshot2", quietly = TRUE)) {
    png_path <- file.path(dir, paste0(filename, ".png"))
    tryCatch({
      gtsave(gt_obj, png_path, vwidth = 1200)
      message("Saved: ", png_path)
    }, error = function(e) message("PNG save skipped: ", e$message))
  }
}

#' Save ggplot figure at JAMA specs
save_figure <- function(p, filename, dir = fig_dir,
                        width = 7.5, height = 5.5, dpi = 600) {
  pdf_path <- file.path(dir, paste0(filename, ".pdf"))
  png_path <- file.path(dir, paste0(filename, ".png"))
  ggsave(pdf_path, p, width = width, height = height, dpi = dpi,
         device = cairo_pdf)
  ggsave(png_path, p, width = width, height = height, dpi = dpi)
  message("Saved: ", pdf_path, " and ", png_path)
}

#' gt table styling — clean three-line journal format (NEJM/JAMA)
#' Three rules only: top (2px), header-separator (1px), bottom (1px)
#' No colored headers, no shading, no zebra striping, serif font
gt_jama_style <- function(gt_obj) {
  gt_obj %>%
    # Column spanner: black text on white, semibold
    tab_style(
      style = list(
        cell_fill(color = "#FFFFFF"),
        cell_text(color = "#1a1a1a", weight = "bold",
                  font = c("Georgia", "Times New Roman", "serif"),
                  size = px(10))
      ),
      locations = cells_column_spanners()
    ) %>%
    # Column labels: black text on white, semibold
    tab_style(
      style = list(
        cell_fill(color = "#FFFFFF"),
        cell_text(color = "#1a1a1a", weight = "bold",
                  font = c("Georgia", "Times New Roman", "serif"),
                  size = px(10))
      ),
      locations = cells_column_labels()
    ) %>%
    # Row group headings: bold text, no background fill
    tab_style(
      style = list(
        cell_fill(color = "#FFFFFF"),
        cell_text(weight = "bold",
                  font = c("Georgia", "Times New Roman", "serif"),
                  size = px(10), color = "#1a1a1a")
      ),
      locations = cells_row_groups()
    ) %>%
    # Stub (row labels): regular weight
    tab_style(
      style = cell_text(
        font = c("Georgia", "Times New Roman", "serif"),
        size = px(10), color = "#1a1a1a"
      ),
      locations = cells_stub()
    ) %>%
    # Body cells
    tab_style(
      style = cell_text(
        font = c("Georgia", "Times New Roman", "serif"),
        size = px(10), color = "#1a1a1a"
      ),
      locations = cells_body()
    ) %>%
    # Global font and three-line formatting
    opt_table_font(font = c("Georgia", "Times New Roman", "serif")) %>%
    tab_options(
      table.font.size                     = px(10),
      table.font.color                    = "#1a1a1a",
      table.background.color              = "#FFFFFF",
      heading.align                       = "left",
      heading.title.font.size             = px(12),
      heading.subtitle.font.size          = px(10),
      heading.background.color            = "#FFFFFF",
      heading.border.bottom.style         = "none",
      # Top rule: 2px solid black
      column_labels.border.top.style      = "solid",
      column_labels.border.top.width      = px(2),
      column_labels.border.top.color      = "#000000",
      # Header separator: 1px solid black
      column_labels.font.weight           = "bold",
      column_labels.background.color      = "#FFFFFF",
      column_labels.border.bottom.style   = "solid",
      column_labels.border.bottom.width   = px(1),
      column_labels.border.bottom.color   = "#000000",
      # Row groups: subtle thin top rule, no bottom border
      row_group.background.color          = "#FFFFFF",
      row_group.border.top.style          = "solid",
      row_group.border.top.width          = px(1),
      row_group.border.top.color          = "#999999",
      row_group.border.bottom.style       = "none",
      row_group.font.weight               = "bold",
      # No inter-row borders
      table_body.hlines.style             = "none",
      table_body.border.top.style         = "solid",
      table_body.border.top.width         = px(2),
      table_body.border.top.color         = "#000000",
      # Bottom rule: 1px solid black
      table_body.border.bottom.style      = "solid",
      table_body.border.bottom.width      = px(1),
      table_body.border.bottom.color      = "#000000",
      table.border.top.style              = "none",
      table.border.bottom.style           = "solid",
      table.border.bottom.width           = px(1),
      table.border.bottom.color           = "#000000",
      # No zebra striping
      row.striping.include_table_body     = FALSE,
      # Generous padding (6-8px)
      data_row.padding                    = px(6),
      # Footnotes
      footnotes.font.size                 = px(9),
      footnotes.background.color          = "#FFFFFF",
      source_notes.font.size              = px(9),
      source_notes.background.color       = "#FFFFFF",
      # Stub border: none (no vertical line between stub and body)
      stub.border.style                   = "none"
    )
}

# ── MICE / MI Helper Functions ─────────────────────────────────────────────

#' Pool svyglm results across multiply imputed datasets using Rubin's rules
#' @param model_list List of svyglm model objects (one per imputed dataset)
#' @return List with pooled coefficients, variances, and summary
pool_svyglm <- function(model_list) {
  m <- length(model_list)
  # Extract coefficient names from first model
  terms <- names(coef(model_list[[1]]))

  # Collect betas and variances
  betas <- matrix(NA, nrow = m, ncol = length(terms))
  vars  <- matrix(NA, nrow = m, ncol = length(terms))
  colnames(betas) <- colnames(vars) <- terms

  for (i in seq_len(m)) {
    betas[i, ] <- coef(model_list[[i]])
    vars[i, ]  <- diag(vcov(model_list[[i]]))
  }

  # Rubin's rules
  qbar <- colMeans(betas)                     # pooled estimate
  ubar <- colMeans(vars)                      # within-imputation variance
  b    <- apply(betas, 2, var)                # between-imputation variance
  total_var <- ubar + (1 + 1/m) * b          # total variance
  se   <- sqrt(total_var)

  # Degrees of freedom (Barnard-Rubin)
  r <- (1 + 1/m) * b / ubar
  df_old <- (m - 1) * (1 + 1/r)^2

  # t-statistics and p-values
  t_stat <- qbar / se
  p_val  <- 2 * pt(-abs(t_stat), df = pmax(df_old, 2))

  list(
    coefficients = qbar,
    se           = se,
    t            = t_stat,
    p            = p_val,
    df           = df_old,
    total_var    = total_var,
    within_var   = ubar,
    between_var  = b,
    m            = m
  )
}

#' Extract PR, CI, p from pooled MI results
extract_pr_mi <- function(pooled, term = "self_medTRUE") {
  if (!term %in% names(pooled$coefficients)) {
    warning("Term '", term, "' not found. Available: ",
            paste(names(pooled$coefficients), collapse = ", "))
    return(tibble(pr = NA_real_, ci_l = NA_real_, ci_u = NA_real_, p = NA_real_))
  }
  beta <- pooled$coefficients[term]
  se   <- pooled$se[term]
  p    <- pooled$p[term]
  ci   <- beta + c(-1, 1) * qnorm(0.975) * se
  tibble(pr = exp(beta), ci_l = exp(ci[1]), ci_u = exp(ci[2]), p = p)
}

#' Fit Model A and Model B across MI datasets, pool, extract PRs
fit_mi_ab <- function(outcome, svy_list, term = "self_medTRUE") {
  fa <- as.formula(paste(outcome, "~", covs_model_a))
  fb <- as.formula(paste(outcome, "~", covs_model_b))

  models_a <- lapply(svy_list, function(d) {
    tryCatch(svyglm(fa, design = d, family = quasipoisson()),
             error = function(e) NULL)
  })
  models_b <- lapply(svy_list, function(d) {
    tryCatch(svyglm(fb, design = d, family = quasipoisson()),
             error = function(e) NULL)
  })

  # Remove any failed imputations
  models_a <- Filter(Negate(is.null), models_a)
  models_b <- Filter(Negate(is.null), models_b)

  pooled_a <- pool_svyglm(models_a)
  pooled_b <- pool_svyglm(models_b)

  pr_a <- extract_pr_mi(pooled_a, term) %>% mutate(model = "Model A")
  pr_b <- extract_pr_mi(pooled_b, term) %>% mutate(model = "Model B")

  atten <- compute_attenuation(pr_a$pr, pr_b$pr)

  list(
    models_a = models_a,
    models_b = models_b,
    pooled_a = pooled_a,
    pooled_b = pooled_b,
    prs      = bind_rows(pr_a, pr_b),
    attenuation = atten
  )
}

#' Fit Model A and Model B on a single (non-MI) survey design
fit_single_ab <- function(outcome, svy_design, term = "self_medTRUE") {
  fa <- as.formula(paste(outcome, "~", covs_model_a))
  fb <- as.formula(paste(outcome, "~", covs_model_b))

  ma <- svyglm(fa, design = svy_design, family = quasipoisson())
  mb <- svyglm(fb, design = svy_design, family = quasipoisson())

  pr_a <- extract_pr(ma, term) %>% mutate(model = "Model A")
  pr_b <- extract_pr(mb, term) %>% mutate(model = "Model B")

  atten <- compute_attenuation(pr_a$pr, pr_b$pr)

  list(
    models = list(model_a = ma, model_b = mb),
    prs    = bind_rows(pr_a, pr_b),
    attenuation = atten
  )
}

message("utils.R loaded successfully.")
