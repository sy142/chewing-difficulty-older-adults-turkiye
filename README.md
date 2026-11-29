# Chewing difficulty, diet, informal care and dental visits among older adults in Türkiye

Analysis code and aggregated results for a cross-sectional study of adults aged 65 years and older in the Türkiye Health Survey 2025 (TurkStat; n = 3295). The study examines severe self-reported difficulty biting and chewing hard foods and its associations with the consumption frequency of fruit, vegetables and red meat, informal care, unmet need for help and dental visits. It also estimates income-related inequality, national counts, the cost of a needs-based dental care scenario and the replacement value of the associated informal care, and the heterogeneity of the adjusted differences.

Methods: survey-weighted descriptive statistics; targeted maximum likelihood estimation (TMLE) with a Super Learner library and household-cluster bootstrap (1000 replicates); Erreygers concentration index and need-standardized horizontal inequity; causal forest with rank-weighted average treatment effect (RATE/AUTOC); monetary valuation at 2026 prices with probabilistic and one-way sensitivity analysis.

## Data access

This repository contains **no microdata** and no person-level intermediate files. The Türkiye Health Survey 2025 microdata are distributed by the Turkish Statistical Institute (TurkStat) under its microdata user agreement and cannot be shared because of the confidentiality provisions of Statistical Law No. 5429 (Articles 13 and 14). Researchers may apply for access through TurkStat's official microdata procedures.

To rerun the analysis, place the following files supplied by TurkStat in the repository root:

- `TSA2025_MIKROVERI.csv` (microdata file, semicolon-separated, UTF-8)
- `turkiye-saglik-arastirmasi_en.pdf` and `turkiye-saglik-arastirmasi_Türkçe.pdf` (questionnaire documents; question wording and response codes are read from them)

All person-level intermediate files, caches and fitted model objects are written to `R_Data ve Python Data/`, which is created by the code and must not be shared.

## Contents

```
Codes/                      analysis and figure code
  analiz.R                  single entry point (sources the r_*.R files)
  r_yardimci.R              helpers: number formatting, weighted ranks, Erreygers index, cache, bootstrap weights, parallel cluster
  r_kilavuz.R               questions and response options from the questionnaire text
  r_degiskenler.R           variable construction and adjustment sets (L0, L1, L2)
  r_sl.R                    Super Learner library, cross-fitting, TMLE wrapper
  r_if.R                    influence-function variance with person-level contributions summed within households
  r_tanimlar.R, r_tablolar.R  variable definitions table and table builders (docx, csv, xlsx)
  renv_kilidi.R             writes renv.lock
  kilavuz_metin.py          extracts questionnaire text from the PDFs
  xlsx_simge.py             sub- and superscripts in the xlsx workbook
  python_ortam.py           Python environment report
  figurler.py, figur_stili.py, etiketler.json   figures, figure style and all figure labels
  figur_altyazilari_sablon.md   figure caption template
  ek_numaralari.csv         numbering of supplementary tables and figures
  kaynak_kayitlari_en.csv   English descriptions of the valuation sources
  fonts/                    static instances of IBM Plex Sans and Atkinson Hyperlegible Next (SIL Open Font License)
Girdi/                      valuation inputs: unit costs with sources, scenario parameters, source report (Turkish)
Results/                    aggregated results (csv, json, xlsx)
  Supplementary/            data behind Tables S1–S10 and Figures S1–S3
Figures/                    Figures 1–3 (PNG, 600 dpi; PDF)
  Supplementary/            Figures S1–S3
renv.lock                   R package versions
```

File and variable names are in Turkish. Frequent terms: *analiz* analysis, *değişken* variable, *tablo* table, *tanım* definition, *yardımcı* helper, *kılavuz* questionnaire, *sayılar* numbers, *yaygınlık* prevalence, *diyet dağılımı* diet distribution, *eşitlik ölçüleri* inequality measures, *heterojenlik* heterogeneity, *parasal değerleme* monetary valuation, *duyarlılık* sensitivity, *doğrulama kontrolleri* validation checks, *paket atıfları* package citations, *birim maliyet* unit cost, *senaryo parametreleri* scenario parameters, *girdi* input, *etiket* label.

`Results/sayilar.json` holds every number reported from the analysis in machine-readable form. `Results/tablolar_tumu.xlsx` collects all tables. Estimates are not reported for cells with fewer than 20 unweighted observations.

## Requirements

- R 4.6.1; packages as recorded in `renv.lock` (`renv::restore()`), full list in `Results/sessionInfo.txt`.
- Python 3.13 with matplotlib, numpy, pandas, openpyxl, fonttools, pillow, pymupdf and lxml (versions in `Results/python_ortam.txt`). Set the environment variable `PY_YORUMLAYICI` if Python is not on the path as `python`.

## Running

All commands are run from the repository root.

```
Rscript Codes/analiz.R
python Codes/figurler.py
```

`analiz.R` reads and checks the microdata, builds the analysis variables, runs all analyses and writes the tables, `Results/sayilar.json`, the figure data and the software reports. It stops if the microdata file differs from the one analyzed (MD5 checksum, numbers of records and columns, sample counts; `Results/dogrulama_kontrolleri.csv`). With an empty cache the run took about 107 minutes on 16 logical cores with 14 parallel workers; the household bootstrap of TMLE accounts for most of this time. Bootstrap replicates are cached one by one, so an interrupted run resumes where it stopped. `figurler.py` draws all figures from the figure data; `python Codes/figurler.py 2` or `python Codes/figurler.py S1` draws a single figure.

Random seeds: general 20261124; household bootstrap weights 20261125; cross-fitting folds 20261126 (replicate b: 20261126 + b); Super Learner learners 20261127 + 1000 × fold + learner order (replicate b: base 20261127 + 100 × b); causal forest 20261128 (half-sample forests 20261128 + h, RATE bootstrap 20261128 + 10 × h) and 20261129 (household split); probabilistic sensitivity analysis 20261130 (10,000 draws); subgroup value intervals 20261131.

## License

Code: MIT License (see `LICENSE`). Figures and aggregated result tables: Creative Commons Attribution 4.0 International (CC BY 4.0). Fonts in `Codes/fonts/`: SIL Open Font License 1.1 (license texts included).

## Citation

Yılmaz S, Günal AM. Chewing difficulty, diet, informal care and dental visits among older adults in Türkiye (Türkiye Health Survey 2025): analysis code and aggregated results. Zenodo. DOI: https://doi.org/10.5281/zenodo.24662640

See also `CITATION.cff`.

## Contact

Salim Yılmaz, Department of Healthcare Management, Faculty of Health Sciences, Acıbadem Mehmet Ali Aydınlar University, Istanbul, Türkiye (salim.yilmaz@acibadem.edu.tr).
