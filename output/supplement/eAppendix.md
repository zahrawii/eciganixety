# eAppendix: Variable Coding and Analytic Details

## Data Source
National Youth Tobacco Survey (NYTS), 2023
CDC and FDA, public-use dataset

## Data Files
- nyts2023.sas7bdat: Main data file (22,069 respondents, 1,469 variables)
- formats.sas7bcat: SAS format catalog

## Import
```r
haven::read_sas("nyts2023.sas7bdat", catalog_file = "formats.sas7bcat", encoding = "latin1")
```
Note: encoding='latin1' required due to curly quotes in QN19 variable label.

## Survey Design
- Stratified 3-stage cluster sampling
- PSU variable: PSU (49 primary sampling units)
- Stratum variable: Stratum (11 strata)
- Weight variable: WT_Analysis
- svydesign(id = ~PSU, strata = ~Stratum, weights = ~WT_Analysis, nest = TRUE)

## Key Variable Coding

### Exposure: Self-Medication Motive
- QN12l (lowercase): 'Because I feel anxious, stressed, or depressed'
- Check-all-that-apply: 1 = endorsed, NA = not endorsed among current users
- Coded TRUE if QN12l == 1 among current e-cigarette users; FALSE otherwise

### Demographics
- Age: QN1 + 8 (QN1 codes 1=9yo through 11=19+)
- Sex: QN2 (1=Male, 2=Female). Note: derived SEX variable reverses coding.
- Race/ethnicity: RACE_M (1=NH White, 2=NH Black, 3=Hispanic, 4-7 collapsed to Other)
- School level: QN3 (1-3=Middle, 4-7=High)
- Sexual orientation: QN141R (recoded with write-ins). Binary: minority (2,3,5) vs straight (1).
  Non_SOGI_School=1 respondents coded as missing.

### Mental Health (PHQ-2 / GAD-2)
- QN144-147: 1=Not at all, 2=Several days, 3=More than half, 4=Nearly every day
- Scoring: subtract 1 for 0-3 scale; sum two items per screener (0-6 range)
- Positive screen: score >= 3

### Dependence Markers
- QN101 (craving): 1=Yes, 2=No. Note: measures craving for ANY tobacco product.
- QN102 (time-to-first): 2=within 5 min, 3=6-30 min coded as early morning urge.
  Note: measures any tobacco product, not e-cigarettes specifically.
- Frequent use: QN9 >= 20 days (e-cigarette specific)

### Quit Outcomes
- QN27 (intention): 1-4=thinking about quitting, 5=not thinking
- QN28 (attempts): 1=none, 2=1 time, 3=2, 4=3-5, 5=6-9, 6=10+
- Relapse cycling: QN28 in {4,5,6} (>= 3 attempts)

## R Package Versions
- R: R version 4.5.2 (2025-10-31)
- haven: 2.5.5
- survey: 4.5
- gt: 1.3.0
- ggplot2: 4.0.2
- emmeans: 2.0.1
- dplyr: 1.2.0

## Limitations of Variable Coding
- QN101/QN102 measure craving/time-to-first for ANY tobacco product, not e-cigarettes specifically
- No value labels attached despite format catalog; all recoding manual per codebook
- 31.8% of current e-cig users missing PHQ-2/GAD-2 data
- 29.1% missing sexual orientation (Non_SOGI_School + decline/don't know)
