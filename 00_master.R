# ============================================================================
# 00_master.R — Pipeline Orchestrator
# Self-Medication with Nicotine Among US Adolescent E-Cigarette Users:
# Mental Health Symptoms, Dependence, and the Quit Paradox
#
# National Youth Tobacco Survey, 2023
# Target Journal: JAMA (Original Investigation)
# ============================================================================

cat("\n")
cat("================================================================\n")
cat("  Self-Medication Motive Analysis Pipeline\n")
cat("  NYTS 2023 | JAMA Original Investigation\n")
cat("================================================================\n\n")

t0 <- Sys.time()
proj <- "/mnt/c/Research/eciganixety"

# ── Phase 1: Data Processing ───────────────────────────────────────────────
cat(">>> Phase 1: Processing data...\n")
source(file.path(proj, "R", "01_process_data.R"))

# ── Phase 2: Analysis 1 — Who Self-Medicates? ─────────────────────────────
cat("\n>>> Phase 2: Analysis 1 — Who self-medicates?\n")
source(file.path(proj, "R", "02_analysis1_who_selfmedicates.R"))

# ── Phase 3: Analysis 2 — Self-Med → Dependence ───────────────────────────
cat("\n>>> Phase 3: Analysis 2 — Dependence outcomes\n")
source(file.path(proj, "R", "03_analysis2_dependence.R"))

# ── Phase 4: Analysis 3 — The Quit Paradox ────────────────────────────────
cat("\n>>> Phase 4: Analysis 3 — Quit paradox\n")
source(file.path(proj, "R", "04_analysis3_quit_paradox.R"))

# ── Phase 5: Sensitivity Analyses ─────────────────────────────────────────
cat("\n>>> Phase 5: Sensitivity analyses\n")
source(file.path(proj, "R", "05_sensitivity.R"))

# ── Phase 6: Tables ───────────────────────────────────────────────────────
cat("\n>>> Phase 6: Building tables\n")
source(file.path(proj, "R", "06_tables.R"))

# ── Phase 7: Figures ──────────────────────────────────────────────────────
cat("\n>>> Phase 7: Building figures\n")
source(file.path(proj, "R", "07_figures.R"))

# ── Phase 8: Supplement ───────────────────────────────────────────────────
cat("\n>>> Phase 8: Building supplement\n")
source(file.path(proj, "R", "08_supplement.R"))

# ── Summary ───────────────────────────────────────────────────────────────
elapsed <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)

cat("\n")
cat("================================================================\n")
cat("  Pipeline complete.\n")
cat(sprintf("  Elapsed: %.1f minutes\n", elapsed))
cat("================================================================\n")
cat("\nOutputs:\n")
cat("  Main text:  output/tables/table1.html\n")
cat("              output/figures/figure1.pdf, figure2.pdf\n")
cat("  Supplement: output/supplement/tables/etable1, etable2\n")
cat("              output/supplement/figures/efigure1, efigure2\n")
cat("              output/supplement/eAppendix.md\n")
cat("  Data:       output/data/*.rds\n")
