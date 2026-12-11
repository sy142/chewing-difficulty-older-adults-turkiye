# Chewing difficulty, diet, informal care and dental visits among older adults in Türkiye

Analysis code and aggregated results for a cross-sectional study of adults aged 65 years and older in the Türkiye Health Survey 2025 (TurkStat; n = 3,295). The study examines whether severe self-reported difficulty biting and chewing hard foods is associated with informal care, unmet need for help, dental and other health service contacts, diet and low body mass index beyond sociodemographic factors, chronic conditions and other functional limitations. It also assesses whether the chewing question adds to other information for identifying care needs and estimates income-related inequality, national counts, the cost of a needs-based dental care scenario and the replacement value of the associated informal care.

Methods: survey-weighted descriptive statistics; targeted maximum likelihood estimation (TMLE) with a Super Learner library under two adjustment sets (Model 1, sociodemographic factors; Model 2, also health status), with household-cluster bootstrap (1,000 replicates) for the primary outcomes; added value of the chewing question for identifying care needs (cross-validated AUC, Brier score and calibration of weighted logistic models; case-finding properties of the single question); Erreygers concentration index and need-standardized horizontal inequity; monetary valuation at 2026 prices with probabilistic and one-way sensitivity analysis.

This is version 1.1.0. Changes from version 1.0.0 are listed in `CHANGELOG.md`.

## Data access

This repository contains **no microdata** and no person-level intermediate files. The Türkiye Health Survey 2025 microdata are distributed by the Turkish Statistical Institute (TurkStat) under its microdata user agreement and cannot be shared because of the confidentiality provisions of Statistical Law No. 5429 (Articles 13 and 14). Researchers may apply for access through TurkStat's official microdata procedures.

To rerun the analysis, place the following files supplied by TurkStat in the repository root:

- `TSA2025_MIKROVERI.csv` (microdata file, semicolon-separated, UTF-8)
- `turkiye-saglik-arastirmasi_en.pdf` and `turkiye-saglik-arastirmasi_Türkçe.pdf` (questionnaire documents; question wording and response codes are read from them)

All person-level intermediate files, caches and fitted model objects are written to `R_Data ve Python Data/`, which is created by the code and must not be shared.

## Contents

```
Codes/                      analysis and figure code
  analiz.R                  single entry point (sources the other R files)
  analiz_r1.R               Model 1, low body mass index outcome, added-value analysis and restricted analysis
  tablolar_r1.R             added-value tables (Table 2, Table S6)
  r_boot.R                  one household bootstrap replicate of TMLE (used for both models)
  boot_model1.R             optional: Model 1 bootstrap as a separate process (see Running)
  r_yardimci.R              helpers: number formatting, weighted ranks, Erreygers index, cache, bootstrap weights, parallel cluster
  r_kilavuz.R               questions and response options from the questionnaire text
  r_degiskenler.R           variable construction and adjustment sets
  r_sl.R                    Super Learner library, cross-fitting, TMLE wrapper
  r_if.R                    influence-function variance with person-level contributions summed within households
  r_tanimlar.R, r_tablolar.R  variable definitions table and table builders (docx, csv, xlsx)
  renv_kilidi.R             writes renv.lock
  kilavuz_metin.py          extracts questionnaire text from the PDFs
  xlsx_simge.py             sub- and superscripts in the xlsx workbook
  python_ortam.py           Python environment report
  figurler.py, figur_stili.py, etiketler.json   figures, figure style and all figure labels
  figur_altyazilari_sablon.md   figure caption template
  ek_numaralari.csv         numbering of supplementary tables and figures (r0_no: version 1.0.0; nihai_no: this version)
  kaynak_kayitlari_en.csv   English descriptions of the valuation sources
  fonts/                    static instances of IBM Plex Sans and Atkinson Hyperlegible Next (SIL Open Font License)
Girdi/                      valuation inputs: unit costs with sources, scenario parameters, source report (Turkish)
Results/                    aggregated results (csv, json, xlsx)
  Supplementary/            data behind Tables S1–S11 and Figures S1–S5
  _arsiv_R0/                causal forest outputs of version 1.0.0, not reported in the article (see below)
Figures/                    Figures 1–3 (PNG, 600 dpi; PDF)
  Supplementary/            Figures S1–S5
renv.lock                   R package versions
CHANGELOG.md                changes between versions
```

File and variable names are in Turkish. Frequent terms: *analiz* analysis, *değişken* variable, *tablo* table, *tanım* definition, *yardımcı* helper, *kılavuz* questionnaire, *sayılar* numbers, *yaygınlık* prevalence, *diyet dağılımı* diet distribution, *eşitlik ölçüleri* inequality measures, *ek ayırt edicilik* / *ek değer* added value, *tarama özellikleri* case-finding properties, *duyarlılık* sensitivity, *parasal değerleme* monetary valuation, *doğrulama kontrolleri* validation checks, *paket atıfları* package citations, *birim maliyet* unit cost, *senaryo parametreleri* scenario parameters, *girdi* input, *etiket* label, *arşiv* archive.

Internal names used in the files:

- Adjustment sets: `M1` = Model 1 (sociodemographic factors); `L1` = Model 2 (Model 1 plus number of conditions and the four other limitations); `L0` = Model 2 without the four other limitations (Table S5, analysis A); `L2` = Model 2 plus body mass index category, appetite and condition of teeth and gums (Table S5, analysis B). Added-value models: `B0` (base), `B1` (B0 plus severe chewing difficulty), `B1b` (B0 plus the four levels of chewing difficulty).
- Exposure: `cig_ciddi` severe chewing difficulty; `cig_herhangi` any difficulty; `cig4` four levels.
- Outcomes: `bakim_aile` weekly informal care and `dis12` dental visit in the past 12 months (primary); `karsilanmamis_adl_b` unmet need for help with personal care, excluding difficulty feeding oneself (definition used in the article); `karsilanmamis_adl` the earlier definition including it; `karsilanmamis_iadl` unmet need for help with household activities; `bb_temas4` general practitioner, family physician or specialist contact in the past 4 weeks; `rehab12` rehabilitation contact in the past 12 months; `meyve_gunluk`, `sebze_gunluk`, `ms_hicbiri_gunluk` and `kirmizi_et_4` diet outcomes; `bki_dusuk` body mass index <22 kg/m²; `who5_dusuk` low well-being. `Results/degisken_tanimlari.csv` defines all variables.

Comments in the code are in Turkish. Labels of the form K98 in comments refer to entries of the authors' internal decision log, which is not part of this repository; comments marked v1.1 describe changes made in this version.

`Results/sayilar.json` holds every number reported from the analysis in machine-readable form. `Results/tablolar_tumu.xlsx` collects all tables. Estimates are not reported for cells with fewer than 20 unweighted observations.

## Supplementary tables and figures

Numbers follow the `nihai_no` column of `Codes/ek_numaralari.csv`. File names carry the same numbers.

| Item | Content | Main file |
|---|---|---|
| Table S1 | Variable definitions, coding and question wording | `Results/Supplementary/TableS1_degiskenler.csv` |
| Table S2 | Missing data and skip rules | `TableS2_eksik_veri.csv` |
| Table S3 | Super Learner library and ensemble weights | `TableS3_superlearner.csv` |
| Fig. S1 | Overlap of the estimated propensity score in Models 1 and 2 | `Figures/Supplementary/FigureS1` |
| Table S4 | Adjusted risk differences and risk ratios by outcome and model | `TableS4_tmle.csv`, with `TableS4_tmle_b.csv` and `TableS4_tmle_c.csv` |
| Table S5 | Sensitivity and additional analyses | `TableS5_duyarlilik.csv` |
| Fig. S2 | Consumption frequencies by four levels of chewing difficulty | `FigureS2` |
| Table S6 | Added value of the chewing question, details | `TableS6_ek_deger.csv` |
| Fig. S3 | Receiver operating characteristic curves of the base and extended models | `FigureS3` |
| Table S7 | Income-related inequality and need-standardized horizontal inequity in dental visits | `TableS7_esitlik.csv` |
| Table S8 | Condition of teeth and gums and timing of the last dental visit in the dental scenario group | `TableS8_dis_grubu.csv` |
| Table S9 | Valuation parameters, scenario values and sources | `TableS9_parametreler.csv`, with `TableS9_parametreler_b.csv` and `TableS9_parametreler_c.csv` |
| Table S10 | National counts and scenario values at different access levels | `TableS10_parasal.csv` |
| Fig. S4 | One-way sensitivity analysis | `FigureS4` |
| Fig. S5 | Probabilistic sensitivity analysis | `FigureS5` |
| Table S11 | Software and packages | `TableS11_yazilim.csv` |

Other files in `Results/Supplementary/` hold supporting estimates: Super Learner weights (`sl_agirliklari.csv`, Model 2; `sl_agirliklari_model1.csv`), TMLE diagnostics (`tmle_tanilari*.csv`), bootstrap bias and bias-corrected limits (`bootstrap_sapma*.csv`), E-values (`evalue*.csv`), odds ratios from survey-weighted logistic regression (`svyglm_or.csv`), all sensitivity estimates (`duyarlilik.csv`), Wald tests of the chewing terms in the added-value models (`ek_deger_wald.csv`), case-finding properties of the single question (`tarama_ozellikleri.csv`), the decomposition of horizontal inequity (`hi_ayristirma.csv`), oral health in the dental scenario group (`dis_grubu_agiz.csv`), the distribution of care hours provided by respondents (`bakim_saat_capasi.csv`), parameter values of the lower and upper scenarios (`senaryo_yonleri.csv`) and the one-way and probabilistic sensitivity analyses (`tornado.csv`, `psa_ozet.csv`, `psa_monte_carlo.csv`).

### Analysis letters in Table S5

`Results/Supplementary/duyarlilik.csv` (column `kod`) and the `duyarlilik` block of `Results/sayilar.json` (key prefixes such as `J1.`, `K2.`) keep the internal analysis codes. Table S5 labels the analyses without gaps, so the letters differ from I onwards:

| Internal code | `sayilar.json` prefix | Table S5 letter | Analysis |
|---|---|---|---|
| 0 | `01` | main analysis | Model 2, TMLE |
| A–H | `A1`–`H2` | A–H | unchanged |
| J | `J1`, `J2` | I | Exposure: body mass index <22 kg/m²; poor appetite or overeating (PHQ-8 item) |
| K | `K1`, `K2` | J | Truncation bound for the propensity score: 0.01 and 0.05 |
| L | `L1` | K | Diet indicators and body mass index <22 kg/m² by level of chewing difficulty |
| M | `M1` | L | Unmet need for help with personal care: current and earlier definition |
| N | `N1` | M | Unmet need for help with personal care among older adults without difficulty feeding oneself (Models 1 and 2) |

The digit after the letter numbers the sub-analysis; `M1` is analysis M, not Model 1. The analysis labels in `duyarlilik.csv` are working labels; the published wording is in `TableS5_duyarlilik.csv`. The same mapping is recorded in the `harf_eslemesi` column of `Codes/ek_numaralari.csv`.

### Causal forest (not reported in the article)

Version 1.0.0 also examined heterogeneity of the adjusted differences with causal forests and the rank-weighted average treatment effect (RATE). These analyses are not reported in the article. Their code remains in `Codes/analiz.R` behind the flag `cf_calistir <- FALSE` (switching it on also requires the R package grf), and their outputs are kept in `Results/_arsiv_R0/` (csv files identical to those of version 1.0.0):

- `Results/_arsiv_R0/Results/heterojenlik.csv`, `rate.csv`
- `Results/_arsiv_R0/Results/Supplementary/TableS9_causal_forest.csv` (Table S9 of version 1.0.0), `cf_ortalama.csv`, `cf_kalibrasyon.csv`, `cf_dogrusal_izdusum.csv`, `toc_L1_oncelik.csv`
- `Results/_arsiv_R0/sayilar_R0_causal_forest.json` (the causal forest numbers of version 1.0.0)
- `Results/_arsiv_R0/Figures/Figure3.png`, `Figure3.pdf` (former Figure 3, as last drawn after version 1.0.0 with an in-figure note and an empty row removed)

## Requirements

- R 4.6.1; packages as recorded in `renv.lock` (`renv::restore()`), full list in `Results/sessionInfo.txt`.
- Python 3.13 with matplotlib, numpy, pandas, openpyxl, fonttools, pillow and pymupdf (versions in `Results/python_ortam.txt`). Set the environment variable `PY_YORUMLAYICI` if Python is not on the path as `python`.

## Running

All commands are run from the repository root.

```
Rscript Codes/analiz.R
python Codes/figurler.py
```

`analiz.R` reads and checks the microdata, builds the analysis variables, runs all analyses for Models 1 and 2 and writes the tables, `Results/sayilar.json`, the figure data and the software reports. It stops if the microdata file differs from the one analyzed (MD5 checksum, numbers of records and columns, sample counts; `Results/dogrulama_kontrolleri.csv`). The number of parallel workers is set with the environment variable `ANALIZ_ISCI` (1–14; default 14); it does not change the results. With an empty cache the full run is expected to take about 3.5 hours on 16 logical cores with 14 workers; the household bootstraps of TMLE account for most of this time (Model 2 about 98 minutes, Model 1 about 84 minutes). With a full cache a rerun takes about 3 minutes. Bootstrap replicates are cached one by one, so an interrupted run resumes where it stopped.

The Model 1 bootstrap can also be run as a separate process once `analiz.R` has built the analysis frame: `Rscript Codes/boot_model1.R` (`--pilot`, on an empty cache folder only, times one replicate on one core and one replicate per worker and then stops). It writes to the same cache with the same function, and the next run of `analiz.R` reads the replicates. A comment in `boot_model1.R` mentions a Windows Task Scheduler launcher, which is not included; the script runs directly with `Rscript`.

`figurler.py` draws all figures from the figure data; `python Codes/figurler.py 2` or `python Codes/figurler.py S1` draws a single figure. Figures are saved as PNG and TIFF (600 dpi) and PDF; this repository includes the PNG and PDF files.

Random seeds: general 20261124; household bootstrap weights 20261125 (TMLE, Models 1 and 2) and 20261208 (added-value analysis); cross-fitting folds 20261126 (replicate b: 20261126 + b); Super Learner learners 20261127 + 1000 × fold + learner order (replicate b: base 20261127 + 100 × b); probabilistic sensitivity analysis 20261130 (10,000 draws; Monte Carlo checks 20261131–20261150); causal forest, run only when `cf_calistir` is switched on, 20261128 and 20261129.

## License

Code: MIT License (see `LICENSE`). Figures and aggregated result tables: Creative Commons Attribution 4.0 International (CC BY 4.0). Fonts in `Codes/fonts/`: SIL Open Font License 1.1 (license texts included).

## Citation

Yılmaz S, Günal AM. Chewing difficulty, diet, informal care and dental visits among older adults in Türkiye (Türkiye Health Survey 2025): analysis code and aggregated results. Version 1.1.0. Zenodo. https://doi.org/10.5281/zenodo.24662640 (all versions).

See also `CITATION.cff`.

## Contact

Salim Yılmaz, Department of Healthcare Management, Faculty of Health Sciences, Acıbadem Mehmet Ali Aydınlar University, Istanbul, Türkiye (salim.yilmaz@acibadem.edu.tr).
