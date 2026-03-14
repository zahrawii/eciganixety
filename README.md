# Self-Medication with Nicotine and the Quit Paradox Among US Adolescent E-Cigarette Users

Analysis code for a cross-sectional study of the 2023 National Youth Tobacco Survey (NYTS). We looked at whether adolescents who vape to manage anxiety, stress, or depression end up more dependent on nicotine, and whether that dependence actually stops them from trying to quit. It doesn't. That's the paradox.

## What the paper finds

About 39% of adolescent e-cigarette users say they vape because they feel anxious, stressed, or depressed. These self-medicating youth use e-cigarettes on 20+ days per month at nearly twice the rate of other users (PR 1.90), and that association holds after adjusting for their underlying mental health scores (only 10% attenuation). But they want to quit just as much as everyone else, and they try just as often. They're trapped, not indifferent.

## Data

The NYTS is a public-use dataset from the CDC and FDA. You'll need two files, neither of which belongs in a git repo.

- `nyts2023.sas7bdat` (main data, ~22,000 respondents)
- `formats.sas7bcat` (SAS format catalog)

Download from [CDC NYTS Data](https://www.cdc.gov/tobacco/data-statistics/surveys/nyts/index.html). Put both files in the project root.

## Requirements

R 4.5+ with these packages:

```r
install.packages(c("MASS", "haven", "survey", "mice", "mitools",
                    "dplyr", "tidyr", "stringr", "forcats",
                    "ggplot2", "gt", "emmeans", "purrr", "tibble", "scales"))
```

For the manuscript builder scripts you also need Python 3 with `python-docx`.

## Running the pipeline

The whole thing runs from a single master script:

```r
source("00_master.R")
```

This calls eight scripts in order. Takes about 10-15 minutes, mostly because MICE generates 20 imputed datasets. The first run also converts the SAS file to RDS, which adds another minute.

If you want to run individual pieces:

```r
source("R/01_process_data.R")    # import, variable construction, MICE
source("R/02_analysis1_who_selfmedicates.R")  # prevalence, dose-response
source("R/03_analysis2_dependence.R")         # dependence PRs (MI-pooled)
source("R/04_analysis3_quit_paradox.R")       # quit PRs (MI-pooled)
source("R/05_sensitivity.R")     # complete-case, exclusive vapers, etc.
source("R/06_tables.R")          # Table 1
source("R/07_figures.R")         # Figure 1 and Figure 2
source("R/08_supplement.R")      # eFigures, eTables, eAppendix
```

Scripts 02-08 depend on the RDS files that 01 produces. Scripts 06-08 depend on results from 02-05. The pipeline is linear, no branching.

## What gets produced

After a full run, `output/` looks like this:

```
output/
  tables/
    table1.html              Sample characteristics by self-medication status
  figures/
    figure1.pdf / .png       Adjusted probability of self-med by MH burden
    figure2.pdf / .png       Forest plot (dependence PRs and quit PRs)
  supplement/
    tables/
      etable1_model_results.html   Model A and Model B PRs with attenuation
      etable2_sensitivity.html     Sensitivity analyses
    figures/
      efigure1_flow.pdf / .png     Sample flow with MICE notation
      efigure2_spline.pdf / .png   Dose-response spline
    eAppendix.md                   Variable coding details
  data/
    *.rds                    Intermediate results (10 files)
```

Two Python scripts generate the submission documents:

```bash
python build_manuscript.py       # -> manuscript_draft.docx
python build_supplement.py       # -> supplemental_material.docx
```

These pull in `methods.md` and `results.md` and format everything to JAMA specs (Times New Roman 12pt, double-spaced, 1-inch margins).

## How the analysis works

We restricted the NYTS to current e-cigarette users (n=1,565). About a third were missing PHQ-2 and GAD-2 scores because the survey skipped those items for some respondents. We imputed the missing scores with MICE (predictive mean matching, m=20) rather than dropping them.

All regressions are modified Poisson (quasipoisson family) to get prevalence ratios instead of odds ratios. We fit two models per outcome:

- **Model A** adjusts for demographics and social factors but not mental health
- **Model B** adds continuous PHQ-2 and GAD-2 scores to test whether associations are just a proxy for being more depressed

The logic: mental health severity is what causes self-medication. Adjusting for it tests mediation, not confounding. Model A is the primary estimate. Model B tells you how much of the association goes away when you account for the underlying distress.

Five sensitivity analyses check whether the frequent-use finding (the main result) survives restriction to exclusive vapers, complete cases, high school students, exclusive self-medicators, and a continuous dose-response specification. It does.

## Project structure

```
R/
  utils.R           Packages, paths, palettes, theme, MI pooling helpers
  01_process_data.R Data import, variable construction, MICE, survey design
  02-04_analysis*.R Three analysis aims (prevalence, dependence, quit)
  05_sensitivity.R  Five sensitivity analyses
  06_tables.R       Table 1
  07_figures.R      Figures 1 and 2
  08_supplement.R   eFigures, eTables, eAppendix
```

## Authors

Mahmoud Komy, Hasan Jamil, Stuart Gilmour

## License

The analysis code is available for academic use. The NYTS data is public-use and governed by CDC terms.
