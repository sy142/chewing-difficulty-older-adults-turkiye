# Changelog

## 1.1.0 (2026-12-11)

### Added

- Model 1: TMLE adjusted for sociodemographic factors only, for all outcomes, with 1,000 household bootstrap replicates for the two primary outcomes (`Codes/analiz_r1.R`, `Codes/r_boot.R`, `Codes/boot_model1.R`). Model 2 estimates are unchanged.
- Added-value analysis: cross-validated AUC, Brier score and calibration of weighted logistic models for weekly informal care and unmet need for help with personal care, with and without severe chewing difficulty (household bootstrap, 1,000 replicates), and case-finding properties of the single chewing question (Table 2, Table S6; `Codes/tablolar_r1.R`).
- Low body mass index (<22 kg/m²) as a nutrition outcome.
- Restricted analysis: unmet need for help with personal care among older adults without difficulty feeding oneself, under Models 1 and 2 (Table S5, analysis M).
- Fig. S3: receiver operating characteristic curves of the base and extended added-value models.
- Fig. 1: conceptual model and adjustment strategy. Table 3: summary of national counts and scenario values (details in Table S10).

### Changed

- Unmet need for help with personal care now excludes difficulty feeding oneself; the earlier definition is reported in Tables S4 and S5.
- Fig. 3 shows adjusted risk differences under Models 1 and 2 (Fig. 2 in 1.0.0). The distribution of chewing difficulty and the concentration curve (Fig. 1a, b in 1.0.0) are now Fig. 2; consumption frequencies (Fig. 1c in 1.0.0) are now Fig. S2.
- Number format in tables and figures updated; raster figures saved at 190 mm width and 600 dpi.

### Removed

- Causal forest and RATE results moved to the archive `Results/_arsiv_R0/` and are no longer produced by default (flag `cf_calistir` in `Codes/analiz.R`); they are not reported in the article. This includes Table S9 and Fig. 3 of 1.0.0.

### Renumbered supplementary material

| 1.0.0 | 1.1.0 |
|---|---|
| Tables S1–S3 and S8, Fig. S1 | unchanged |
| Table S7 | Table S4 |
| Table S6 | Table S5 |
| Fig. 1c | Fig. S2 |
| (new) | Table S6 |
| (new) | Fig. S3 |
| Table S5 | Table S7 |
| Table S4 | Table S9 |
| Table 2 | Table S10 |
| Fig. S2 | Fig. S4 |
| Fig. S3 | Fig. S5 |
| Table S10 | Table S11 |
| Table S9 (causal forest) | archived |

Analysis letters in Table S5 now run without gaps (A–M); the internal codes in `duyarlilik.csv` and `sayilar.json` are unchanged (see README).

## 1.0.0 (2026-11-29)

First release.
