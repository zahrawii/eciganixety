# ============================================================================
# 07_figures.R — Figure 1 (Dot-and-Whisker) and Figure 2 (Cleveland Dot Plot)
# ============================================================================

source(file.path("/mnt/c/Research/eciganixety", "R", "utils.R"))

a1_results <- readRDS(file.path(data_out, "a1_results.rds"))
a2_results <- readRDS(file.path(data_out, "a2_results.rds"))
a3_results <- readRDS(file.path(data_out, "a3_results.rds"))

# ============================================================================
# FIGURE 1: Adjusted Predicted Probability of Self-Med by MH Burden
# Dot-and-whisker, 4 points, JAMA single column (5.0 x 4.0 in)
# ============================================================================

message("=== Building Figure 1 ===")

emm_df <- a1_results$emmeans_df
p_trend <- a1_results$p_trend

# Order factor levels for plotting
emm_df$mh_burden <- factor(emm_df$mh_burden,
  levels = c("Neither Positive", "Depression Only",
             "Anxiety Only", "Both Positive")
)
emm_df$x_pos <- as.numeric(emm_df$mh_burden)

# Compact estimate label: just "25.5" next to each point, in matching color
emm_df$est_label <- sprintf("%.1f", emm_df$prob * 100)

fig1 <- ggplot(emm_df, aes(x = x_pos, y = prob)) +
  # CI whiskers — thin, colored by category
  geom_errorbar(aes(ymin = ci_l, ymax = ci_u, color = mh_burden),
                width = 0.10, linewidth = 0.6) +
  # Data points — double-encoded
  geom_point(aes(color = mh_burden, shape = mh_burden), size = 3.0) +
  # Compact estimate label next to each point (matching color)
  geom_text(aes(label = est_label, color = mh_burden),
            hjust = -0.5, vjust = 0.4, size = 3.0, family = "Arial",
            show.legend = FALSE) +
  # Color + shape double-encoding
  scale_color_manual(values = pal_mh) +
  scale_shape_manual(values = c(
    "Neither Positive" = 16,
    "Depression Only"  = 17,
    "Anxiety Only"     = 15,
    "Both Positive"    = 18
  )) +
  scale_x_continuous(
    breaks = 1:4,
    labels = c("Neither", "Depression\nOnly", "Anxiety\nOnly", "Both")
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, NA),
    expand = expansion(mult = c(0.02, 0.10))
  ) +
  labs(
    y = "Adjusted Predicted Probability\nof Self-Medication Motive"
  ) +
  theme_jama(base_size = 10) +
  theme(
    axis.title.x       = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position    = "none",
    plot.margin        = margin(8, 20, 8, 8)
  )

save_figure(fig1, "figure1", width = 5.0, height = 4.0)
message("Figure 1 saved.")

# ============================================================================
# FIGURE 2: Cleveland Paired Dot Plot — Dependence + Quit Prevalences
# Full JAMA width (7.5 x 5.5 in)
# ============================================================================

message("\n=== Building Figure 2 ===")

outcome_labels <- c(
  "craving"         = "Strong craving",
  "early_morning"   = "Early morning urge",
  "frequent_use"    = "Frequent use (\u226520 d)",
  "quit_intent"     = "Any quit intention",
  "quit_attempt"    = "\u22651 quit attempt",
  "relapse_cycling" = "\u22653 quit attempts"
)

# Extract Model A aPRs for forest plot
get_ma_pr <- function(results_list, key) {
  res <- results_list[[key]]
  pr_a <- res$prs %>% filter(model == "Model A")
  tibble(
    outcome = key,
    pr   = pr_a$pr,
    ci_l = pr_a$ci_l,
    ci_u = pr_a$ci_u,
    sig  = (pr_a$ci_l > 1 | pr_a$ci_u < 1)
  )
}

forest_df <- bind_rows(
  get_ma_pr(a2_results$dep_results, "craving")       %>% mutate(block = "Dependence"),
  get_ma_pr(a2_results$dep_results, "early_morning")  %>% mutate(block = "Dependence"),
  get_ma_pr(a2_results$dep_results, "frequent_use")   %>% mutate(block = "Dependence"),
  get_ma_pr(a3_results$quit_results, "quit_intent")   %>% mutate(block = "Quit"),
  get_ma_pr(a3_results$quit_results, "quit_attempt")  %>% mutate(block = "Quit"),
  get_ma_pr(a3_results$quit_results, "relapse_cycling") %>% mutate(block = "Quit")
)

forest_df$label <- outcome_labels[forest_df$outcome]
forest_df$annot <- sprintf("%.2f (%.2f\u2013%.2f)", forest_df$pr, forest_df$ci_l, forest_df$ci_u)

# Color palette: dependence (orange) vs quit (blue)
block_pal <- c("Dependence" = pal$sm, "Quit" = pal$nonsm)

# Factor order: dependence on top, quit below (reversed for y-axis)
forest_df$label <- factor(forest_df$label,
  levels = rev(c(outcome_labels[1:3], outcome_labels[4:6]))
)

fig2 <- ggplot(forest_df, aes(x = pr, y = label, color = block)) +
  # Null reference line
  geom_vline(xintercept = 1, linetype = "dashed", color = "#B0B0B0",
             linewidth = 0.4) +
  # CI whiskers
  geom_errorbarh(aes(xmin = ci_l, xmax = ci_u),
                 height = 0.25, linewidth = 0.6) +
  # Points
  geom_point(size = 3.5) +
  # Annotation: PR (CI) to the right of upper CI bound
  geom_text(aes(x = ci_u, label = annot),
            hjust = -0.08, size = 3.0, color = txt$secondary,
            family = "Arial", show.legend = FALSE,
            fontface = ifelse(forest_df$sig, "bold", "plain")) +
  # Colors by block
  scale_color_manual(values = block_pal) +
  scale_x_log10(
    limits = c(min(forest_df$ci_l) * 0.85, max(forest_df$ci_u) * 2.2),
    breaks = c(0.75, 1.0, 1.5, 2.0, 3.0),
    labels = c("0.75", "1.0", "1.5", "2.0", "3.0")
  ) +
  labs(x = "Adjusted Prevalence Ratio (log scale)") +
  theme_jama(base_size = 10) +
  theme(
    axis.title.y       = element_blank(),
    panel.grid.major.y = element_blank(),
    legend.position    = "none",
    plot.margin        = margin(8, 16, 8, 8)
  )

save_figure(fig2, "figure2", width = 7, height = 4)
message("Figure 2 saved.")

message("\n07_figures complete.")
