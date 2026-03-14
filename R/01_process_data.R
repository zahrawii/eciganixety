# ============================================================================
# 01_process_data.R — Data Import, Variable Construction, Survey Design
# Self-Medication Motive Among US Adolescent E-Cigarette Users
# National Youth Tobacco Survey, 2023
# ============================================================================

source(file.path("/mnt/c/Research/eciganixety", "R", "utils.R"))

# ── STEP 1: Load Data ──────────────────────────────────────────────────────
rds_path <- file.path(data_dir, "nyts2023_raw.rds")

if (file.exists(rds_path)) {
  message("Loading cached RDS...")
  nyts_raw <- readRDS(rds_path)
} else {
  message("Reading SAS data (this takes a minute)...")
  nyts_raw <- read_sas(
    data_file    = file.path(data_dir, "nyts2023.sas7bdat"),
    catalog_file = file.path(data_dir, "formats.sas7bcat"),
    encoding     = "latin1"
  )
  saveRDS(nyts_raw, rds_path)
}

message("Raw data: ", nrow(nyts_raw), " obs, ", ncol(nyts_raw), " vars")

# ── STEP 2: Build Analytic Variables ───────────────────────────────────────
# CRITICAL CORRECTIONS from EDA:
#   - QN12l is LOWERCASE (not QN12L)
#   - Age = QN1 + 8 (QN1 codes 1=9yo, 2=10yo, ..., 11=19+)
#   - QN2: 1=Male, 2=Female (use QN2 directly, not derived SEX variable)
#   - No value labels attached — all recoding is manual per codebook
#   - CELCIGT: 1=current e-cig user, 2=no
#   - QN12* are check-all-that-apply: 1=endorsed, NA=not endorsed among users

nyts <- nyts_raw %>%
  mutate(

    # ── Demographics ──
    age = as.numeric(QN1) + 8,  # QN1: 1=9yo → age 9; 11=19+yo → age 19

    sex = case_when(
      QN2 == 1 ~ "Male",
      QN2 == 2 ~ "Female",
      TRUE     ~ NA_character_
    ),

    grade_num = as.numeric(QN3),  # 1=6th, ..., 7=12th
    school_level = case_when(
      QN3 %in% c(1, 2, 3) ~ "Middle School",
      QN3 %in% c(4, 5, 6, 7) ~ "High School",
      TRUE ~ NA_character_
    ),

    # Race/ethnicity: use CDC-derived RACE_M
    # 1=NH White, 2=NH Black, 3=Hispanic, 4=NH Asian,
    # 5=NH AIAN, 6=NH NHPI, 7=NH Multiracial
    race_eth = case_when(
      RACE_M == 1 ~ "NH White",
      RACE_M == 2 ~ "NH Black",
      RACE_M == 3 ~ "Hispanic",
      RACE_M %in% c(4, 5, 6, 7) ~ "NH Other/Multiracial",
      TRUE ~ NA_character_
    ),
    race_eth = factor(race_eth,
      levels = c("NH White", "NH Black", "Hispanic", "NH Other/Multiracial")
    ),

    # ── Sexual Orientation & Gender Identity ──
    sogi_missing = (!is.na(Non_SOGI_School) & Non_SOGI_School == 1),

    sexual_minority = case_when(
      sogi_missing          ~ NA,
      QN141R %in% c(2, 3, 5) ~ TRUE,   # Gay/lesbian, Bi/pan/queer, Questioning
      QN141R == 1             ~ FALSE,  # Straight
      TRUE                    ~ NA      # Asexual, Don't know, Something else, Decline
    ),

    # ── E-cigarette Use ──
    days_ecig = recode_to_numeric(QN9),  # 0-30 actual days
    current_ecig = case_when(
      CELCIGT == 1 ~ TRUE,    # CDC-derived current e-cig user variable
      CELCIGT == 2 ~ FALSE,
      TRUE         ~ NA
    ),

    # ── Self-Medication Motive (CENTRAL EXPOSURE) ──
    # QN12l (lowercase!): check-all-that-apply, 1=endorsed
    # Among current e-cig users who didn't check = not endorsed (FALSE)
    self_med = case_when(
      !current_ecig %in% TRUE     ~ NA,
      QN12l == 1                   ~ TRUE,
      is.na(QN12l) & current_ecig  ~ FALSE,
      TRUE                         ~ FALSE
    ),

    # ── Other Motives (descriptive) ──
    motive_flavor  = ifelse(current_ecig, QN12h == 1, NA),
    motive_friend  = ifelse(current_ecig, QN12a == 1, NA),
    motive_buzz    = ifelse(current_ecig, QN12m == 1, NA),
    motive_curious = ifelse(current_ecig, QN12k == 1, NA),

    # ── PHQ-2 / GAD-2 Scoring ──
    # QN144-147: 1=Not at all, 2=Several days, 3=More than half, 4=Nearly every day
    # Standard 0-3 scoring: subtract 1
    phq2_item1 = as.numeric(QN144) - 1,
    phq2_item2 = as.numeric(QN145) - 1,
    gad2_item1 = as.numeric(QN146) - 1,
    gad2_item2 = as.numeric(QN147) - 1,

    phq2_score = phq2_item1 + phq2_item2,   # 0-6
    gad2_score = gad2_item1 + gad2_item2,   # 0-6
    phq2_pos   = (phq2_score >= 3),
    gad2_pos   = (gad2_score >= 3),
    composite_mh = phq2_score + gad2_score,  # 0-12

    mh_burden = case_when(
      phq2_pos & gad2_pos   ~ "Both Positive",
      phq2_pos & !gad2_pos  ~ "Depression Only",
      !phq2_pos & gad2_pos  ~ "Anxiety Only",
      !phq2_pos & !gad2_pos ~ "Neither Positive",
      TRUE                  ~ NA_character_
    ),
    mh_burden = factor(mh_burden,
      levels = c("Neither Positive", "Depression Only",
                 "Anxiety Only", "Both Positive")
    ),

    # ── Dependence Markers ──
    # QN101: 1=Yes (strong craving any tobacco), 2=No
    craving = case_when(
      QN101 == 1 ~ TRUE,
      QN101 == 2 ~ FALSE,
      TRUE       ~ NA
    ),
    # QN102: time-to-first-use
    # 2=within 5 min, 3=6-30 min → early morning
    # 1=don't want, 4=31-60 min, 5=after 60 min, 6=don't use daily → not early
    early_morning = case_when(
      QN102 %in% c(2, 3)       ~ TRUE,
      QN102 %in% c(1, 4, 5, 6) ~ FALSE,
      TRUE                      ~ NA
    ),
    frequent_use = (!is.na(days_ecig) & days_ecig >= 20),

    # ── Quit Outcomes ──
    # QN27: 1-4=thinking about quitting (various timeframes), 5=not thinking
    quit_intent = case_when(
      QN27 %in% c(1, 2, 3, 4) ~ TRUE,
      QN27 == 5                ~ FALSE,
      TRUE                     ~ NA
    ),
    # QN28: 1=did not try, 2=1 time, 3=2 times, 4=3-5, 5=6-9, 6=10+
    quit_attempt = case_when(
      QN28 %in% c(2, 3, 4, 5, 6) ~ TRUE,
      QN28 == 1                    ~ FALSE,
      TRUE                         ~ NA
    ),
    relapse_cycling = case_when(
      QN28 %in% c(4, 5, 6) ~ TRUE,   # >= 3 attempts
      QN28 %in% c(1, 2, 3) ~ FALSE,
      TRUE                  ~ NA
    ),

    # ── Household Tobacco Use ──
    # QN136m=1 means "no one uses"; QN136a-l=1 means someone uses
    hh_tobacco = case_when(
      QN136m == 1 ~ FALSE,
      QN136a == 1 | QN136b == 1 | QN136c == 1 |
      QN136d == 1 | QN136e == 1 | QN136f == 1 |
      QN136g == 1 | QN136h == 1 | QN136i == 1 |
      QN136j == 1 | QN136k == 1 | QN136l == 1 ~ TRUE,
      TRUE ~ NA
    ),

    # ── Academic Performance ──
    # QN148: 1=Mostly A's, 2=Mostly B's, 3=Mostly C's, 4=Mostly D's, 5=Mostly F's
    acad_perf = case_when(
      QN148 %in% c(1, 2) ~ "Mostly A's/B's",
      QN148 == 3          ~ "Mostly C's",
      QN148 %in% c(4, 5)  ~ "Mostly D's/F's",
      TRUE                 ~ NA_character_
    ),
    acad_perf = factor(acad_perf,
      levels = c("Mostly A's/B's", "Mostly C's", "Mostly D's/F's")
    ),

    # ── Age at first e-cig use (QN7) ──
    age_first_ecig = recode_to_numeric(QN7),

    # ── Nicotine awareness (QN16): 1=Yes, 2=No, 3=Don't know ──
    nicotine_aware = case_when(
      QN16 == 1 ~ TRUE,
      QN16 %in% c(2, 3) ~ FALSE,
      TRUE ~ NA
    ),

    # ── Other Tobacco Product Use (for exclusive vaper classification) ──
    # QN39/54/69/87: days of use past 30 days. 0 = no use, NA = not asked
    cig_days    = recode_to_numeric(QN39),
    cigar_days  = recode_to_numeric(QN54),
    slt_days    = recode_to_numeric(QN69),
    hookah_days = recode_to_numeric(QN87),

    # Exclusive vaper: current e-cig user with NO other tobacco product use
    exclusive_vaper = case_when(
      !current_ecig %in% TRUE ~ NA,
      (is.na(cig_days)    | cig_days == 0) &
      (is.na(cigar_days)  | cigar_days == 0) &
      (is.na(slt_days)    | slt_days == 0) &
      (is.na(hookah_days) | hookah_days == 0) ~ TRUE,
      TRUE ~ FALSE
    )
  )

# ── STEP 3: Survey Design ─────────────────────────────────────────────────
# NYTS uses stratified 3-stage cluster sampling
svy_full <- svydesign(
  id      = ~PSU,
  strata  = ~Stratum,
  weights = ~WT_analysis,
  data    = nyts,
  nest    = TRUE
)

# ── STEP 4: Define Analytic Samples ───────────────────────────────────────

# Sample 1: All current e-cig users with self-med data (MI base)
svy_current <- subset(svy_full, current_ecig == TRUE & !is.na(self_med))

# Sample 2: Complete-case (sensitivity analysis; was old primary)
svy_analytic <- subset(svy_full,
  current_ecig == TRUE &
  !is.na(self_med) &
  !is.na(phq2_score) &
  !is.na(gad2_score)
)

# ── STEP 4.5: MICE Imputation for PHQ-2 / GAD-2 ────────────────────────
# 31.8% of current users missing MH data → impute to use full n=1,565
message("\n=== Running MICE imputation (m=20) ===")

# Prepare imputation dataset: all current e-cig users with self_med data
mice_vars <- c("phq2_score", "gad2_score",
               # predictors with good coverage (<3% missing)
               "age", "sex", "race_eth", "school_level", "days_ecig", "self_med",
               # analysis variables to carry through
               "sexual_minority", "hh_tobacco", "acad_perf",
               "craving", "early_morning", "frequent_use",
               "quit_intent", "quit_attempt", "relapse_cycling",
               "exclusive_vaper", "nicotine_aware",
               # motive variables (needed for exclusive SM sensitivity)
               "motive_flavor", "motive_friend", "motive_buzz", "motive_curious",
               # survey design variables
               "PSU", "Stratum", "WT_analysis")

mice_data <- nyts %>%
  filter(current_ecig == TRUE, !is.na(self_med)) %>%
  dplyr::select(all_of(mice_vars))

message("  Imputation sample: n = ", nrow(mice_data))
message("  Missing PHQ-2: ", sum(is.na(mice_data$phq2_score)),
        " (", round(100 * mean(is.na(mice_data$phq2_score)), 1), "%)")
message("  Missing GAD-2: ", sum(is.na(mice_data$gad2_score)),
        " (", round(100 * mean(is.na(mice_data$gad2_score)), 1), "%)")

# Set up predictor matrix: only phq2/gad2 are imputed; strong predictors used
pred_matrix <- make.predictorMatrix(mice_data)
# Only impute phq2_score and gad2_score
method_vec <- rep("", ncol(mice_data))
names(method_vec) <- names(mice_data)
method_vec["phq2_score"] <- "pmm"
method_vec["gad2_score"] <- "pmm"

# Only use strong predictors for imputation (not outcomes or design vars)
pred_matrix[, ] <- 0
impute_targets <- c("phq2_score", "gad2_score")
impute_predictors <- c("age", "sex", "race_eth", "school_level",
                        "days_ecig", "self_med")
pred_matrix[impute_targets, impute_predictors] <- 1
# phq2 and gad2 predict each other
pred_matrix["phq2_score", "gad2_score"] <- 1
pred_matrix["gad2_score", "phq2_score"] <- 1

# Run MICE (predictive mean matching, m=20 imputations, seed for reproducibility)
imp <- mice(mice_data, m = 20, method = method_vec,
            predictorMatrix = pred_matrix,
            seed = 12345, maxit = 10, printFlag = FALSE)

message("  MICE completed: ", imp$m, " imputations, ", imp$iteration, " iterations")

# Post-process: derive PHQ-2/GAD-2 binary and composite from imputed scores
svy_mi_list <- lapply(1:imp$m, function(i) {
  d <- complete(imp, i) %>%
    mutate(
      phq2_pos = (phq2_score >= 3),
      gad2_pos = (gad2_score >= 3),
      composite_mh = phq2_score + gad2_score,
      mh_burden = factor(case_when(
        phq2_pos & gad2_pos   ~ "Both Positive",
        phq2_pos & !gad2_pos  ~ "Depression Only",
        !phq2_pos & gad2_pos  ~ "Anxiety Only",
        !phq2_pos & !gad2_pos ~ "Neither Positive",
        TRUE                  ~ NA_character_
      ), levels = c("Neither Positive", "Depression Only",
                    "Anxiety Only", "Both Positive"))
    )
  svydesign(id = ~PSU, strata = ~Stratum, weights = ~WT_analysis,
            data = d, nest = TRUE)
})

message("  Created ", length(svy_mi_list), " multiply-imputed survey designs")

# ── STEP 5: Document Sample Sizes ─────────────────────────────────────────
n_total      <- nrow(nyts)
n_current    <- sum(nyts$current_ecig == TRUE, na.rm = TRUE)
n_selfmed_ok <- sum(nyts$current_ecig == TRUE & !is.na(nyts$self_med), na.rm = TRUE)
n_mh_ok     <- sum(nyts$current_ecig == TRUE & !is.na(nyts$self_med) &
                     !is.na(nyts$phq2_score) & !is.na(nyts$gad2_score), na.rm = TRUE)
n_mh_imputed <- n_selfmed_ok - n_mh_ok  # imputed via MICE

# SM counts within the MI sample (full 1,565)
mi_base <- nyts %>% filter(current_ecig == TRUE, !is.na(self_med))
n_sm_yes    <- sum(mi_base$self_med == TRUE, na.rm = TRUE)
n_sm_no     <- sum(mi_base$self_med == FALSE, na.rm = TRUE)
n_excl_vape <- sum(mi_base$exclusive_vaper == TRUE, na.rm = TRUE)

flow <- tibble(
  step = c("Total NYTS respondents",
           "Current e-cigarette users (CELCIGT=1)",
           "Analytic sample (with MI for PHQ-2/GAD-2)",
           "  PHQ-2/GAD-2 observed (complete cases)",
           "  PHQ-2/GAD-2 imputed via MICE",
           "  Self-medicating",
           "  Non-self-medicating",
           "  Exclusive vapers (no other tobacco)"),
  n    = c(n_total, n_current, n_selfmed_ok,
           n_mh_ok, n_mh_imputed,
           n_sm_yes, n_sm_no, n_excl_vape)
)

message("\n=== Sample Flow ===")
for (i in seq_len(nrow(flow))) {
  message(sprintf("%-55s  n = %s", flow$step[i], format(flow$n[i], big.mark = ",")))
}

# ── STEP 6: Save Processed Data ──────────────────────────────────────────
saveRDS(nyts, file.path(data_out, "nyts_processed.rds"))
saveRDS(svy_full, file.path(data_out, "svy_full.rds"))
saveRDS(svy_current, file.path(data_out, "svy_current.rds"))
saveRDS(svy_analytic, file.path(data_out, "svy_analytic.rds"))
saveRDS(svy_mi_list, file.path(data_out, "svy_mi_list.rds"))
saveRDS(flow, file.path(data_out, "sample_flow.rds"))

message("\n01_process_data.R complete.")
