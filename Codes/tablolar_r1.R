# v1.1 (K103): ek ayırt edicilik tabloları. Codes/analiz.R'nin tablo bölümünden source() ile çağrılır (global ortam; nesneler Codes/analiz_r1.R'den).
#   Table 2: iki sonuç sütunda; satırlarda talimattaki ölçüler (AUC B0/B1, ΔAUC, Brier, kalibrasyon, OR (B1), tek sorunun vaka bulma özellikleri).
#   Table S (ek_deger): B1b, ölçeklenmiş Brier, B0 kalibrasyonu, en yüksek risk beşte birliğindeki olay payı.
# v1.1 (K113): "screening" yerine "case-finding"; LR+, LR− ve ön test olasılığı; ΔAUC ve ΔBrier dört ondalık; aralığın koşullu olduğu notta;
#   işaretlenen oran ana yaygınlığın değeri ve aralığıyla; Table 2 notunda yeni tanım ve sonuç sonrası işareti; p küçük ve italik.
# v1.1 (K128, K129): ön test olasılığı ve öngörü değerleri betimleyici yaygınlıkların değeri ve aralığıyla (notta tek tip aralık cümlesi); Table 2 notunda kalan örtüşme ve N.

p_metin <- function(p) if (is.na(p)) "–" else if (p < 0.001) "*{p} < 0.001" else paste0("*{p} = ", sb(p, 3))
eo <- function(y, k) ek_ozet[sonuc == y & olcu_tam == k]
ek_hucre_yaz <- function(y, k, d, carp = 1) {
  x <- eo(y, k)
  if (nrow(x) != 1L) stop("v1.1 tablo: ek_ozet satırı yok: ", y, " ", k)
  if (is.na(x$tahmin)) "–" else sb_ga(carp * x$tahmin, carp * x$alt, carp * x$ust, d)
}
ek_wald_yaz <- function(y, trm, ne) {
  x <- ek_wald[sonuc == y & terim == trm]
  if (nrow(x) != 1L) stop("v1.1 tablo: ek_wald satırı yok: ", y, " ", trm)
  if (ne == "or") sb_ga(x$OR, x$alt, x$ust, 2) else p_metin(x$p)
}
ek_tablo_kur <- function(satirlar) {
  disp <- rbindlist(lapply(satirlar, function(s) {
    if (is.null(s$k)) return(data.table(Measure = s$ad, y1 = "", y2 = ""))
    v <- vapply(ek_sonuc, function(y) if (is.function(s$k)) s$k(y) else ek_hucre_yaz(y, s$k, s$d, if (is.null(s$carp)) 1 else s$carp), "")
    data.table(Measure = s$ad, y1 = v[[1]], y2 = v[[2]])
  }))
  gs <- which(vapply(satirlar, function(s) is.null(s$k), NA))
  list(disp = setnames(disp, c("Measure", etk$sonuclar[[ek_sonuc[1]]]$etiket, etk$sonuclar[[ek_sonuc[2]]]$etiket)), gs = gs)
}
t2_satir <- list(
  list(ad = "Discrimination: area under the ROC curve (AUC)"),
  list(ad = "Base model (B0)", k = "auc_B0", d = 3),
  list(ad = "Extended model (B1: B0 + severe chewing difficulty)", k = "auc_B1", d = 3),
  list(ad = "Difference, B1 − B0", k = "dauc_B1", d = 4),
  list(ad = "Overall accuracy: Brier score"),
  list(ad = "Base model (B0)", k = "brier_B0", d = 3),
  list(ad = "Extended model (B1)", k = "brier_B1", d = 3),
  list(ad = "Difference, B1 − B0", k = "dbrier_B1", d = 4),
  list(ad = "Calibration of the extended model (B1)"),
  list(ad = "Calibration intercept", k = "kal_kesisim_B1", d = 2),
  list(ad = "Calibration slope", k = "kal_egim_B1", d = 2),
  list(ad = "Severe chewing difficulty in the extended model (B1)"),
  list(ad = "Odds ratio (95% CI)", k = function(y) ek_wald_yaz(y, "cig_ciddi", "or")),
  list(ad = "Design-based Wald test", k = function(y) ek_wald_yaz(y, "cig_ciddi", "p")),
  list(ad = "Case-finding properties of the single question (95% CI)"),
  list(ad = "Flagged (reporting severe chewing difficulty), weighted %", k = "isaretlenen", d = 1, carp = 100),
  list(ad = "Pre-test probability (weighted prevalence of the outcome), %", k = "onsel", d = 1, carp = 100),
  list(ad = "Sensitivity, %", k = "duyarlilik", d = 1, carp = 100),
  list(ad = "Specificity, %", k = "ozgulluk", d = 1, carp = 100),
  list(ad = "Positive predictive value, %", k = "ppd", d = 1, carp = 100),
  list(ad = "Negative predictive value, %", k = "npd", d = 1, carp = 100),
  list(ad = "Positive likelihood ratio", k = "lr_pozitif", d = 2),
  list(ad = "Negative likelihood ratio", k = "lr_negatif", d = 2))
t2k <- ek_tablo_kur(t2_satir)
# v1.1 (K129): kalan örtüşme ve N sonucu Table 2 notunda (Model 2 ATE ve RR; sayilar.json → kisit_besl, model2_ek)
t2_n_m2 <- say$kisit_besl$tmle$`Model 2`
t2_n_tam <- tmle_m2_ek$karsilanmamis_adl_b
t2_n_not <- paste0("The need-for-help question is not specific to one activity, so part of the overlap with chewing difficulty remains under the current definition: among older adults without difficulty feeding oneself, the Model 2 average adjusted risk difference was ",
                   sb_ga(100 * t2_n_m2$ATE$tahmin, 100 * t2_n_m2$ATE$alt, 100 * t2_n_m2$ATE$ust, 1), " percentage points, against ", sb_ga(100 * t2_n_tam$ATE, 100 * t2_n_tam$ATE_ci[1], 100 * t2_n_tam$ATE_ci[2], 1),
                   " in the full sample; the risk ratio changed less (", sb(t2_n_m2$RR, 2), " against ", sb(say$kisit_besl$tam_orneklem$`Model 2`$RR, 2), "; ", ek("duyarlilik"), ", analyses ", duy_harf("M"), " and ", duy_harf("N"), "). ")
ek_not_model <- paste0("Base model (B0): weighted logistic regression with age (natural spline, 3 df), sex, number of conditions reported for the past 12 months and self-reported locomotor, cognitive, psychological and sensory limitations; difficulties with activities of daily living were not included because they define the need for care. ",
                       "AUC, Brier score and calibration use out-of-fold predictions from 10-fold cross-validation with household-level folds (the folds of the TMLE analysis) and person weights.")
ek_not_ga <- paste0("95% CI from ", sb(B_boot), " household bootstrap replicates, conditional on the fitted models (out-of-fold predictions held fixed; refitting variability not included); both models were evaluated in the same replicates (paired differences). Brier score, weighted mean squared difference between outcome and predicted probability (lower is better); a calibration intercept of 0 and slope of 1 indicate agreement between predicted and observed risks.")
tablo_cikar(t2k$disp, "Table2", "Table 2. Added value of the chewing question beyond age, sex, disease burden and other functional limitations for identifying older adults who receive weekly informal care or report unmet need for help with personal care, and case-finding properties of the single question, adults aged 65 years and older.",
            notlar = c(ek_not_model, ek_not_ga,
                       paste0("Odds ratio and Wald test from a design-based logistic regression of the extended model on the full sample (households as clusters). Case-finding properties use the single question directly: sensitivity, weighted share of older adults with the outcome who report severe chewing difficulty; specificity, weighted share of those without the outcome who do not; predictive values, weighted share with (positive) or without (negative) the outcome among those who do or do not report severe chewing difficulty; likelihood ratios, sensitivity / (1 − specificity) and (1 − sensitivity) / specificity. ",
                              "95% CI for the flagged share, pre-test probability and predictive values: survey-weighted proportions with logit intervals, as for the descriptive prevalence estimates; for sensitivity, specificity and likelihood ratios: the same household bootstrap replicates. ",
                              "Predictive values depend on the prevalence of the outcome in this population (pre-test probability)."),
                       paste0("Unmet need for help with personal care: current definition, excluding difficulty feeding oneself. ", t2_n_not, "The added-value analysis was added after the main results were seen. ",
                              "The four-level model, scaled Brier scores, calibration of the base model, outcome events in the top fifth of predicted risk and ROC curves are in ", ek("ek_deger"), " and ", ek_fig("roc"), ".")),
            grup_satir = t2k$gs, girinti = setdiff(seq_len(nrow(t2k$disp)), t2k$gs), genislik = c(3.1, 1.75, 1.75))

b1b_hucre_tamam <- function(y, k) { x <- table(factor(u$cig4, levels = 1:4), factor(u[[y]], levels = 0:1)); min(x[as.character(k), ]) >= 20L }
b1b_or <- function(k) function(y) if (!b1b_hucre_tamam(y, k)) "–" else ek_wald_yaz(y, paste0("cig4f", k), "or")
s_ek_satir <- list(
  list(ad = "Four-level model (B1b: B0 + four levels of chewing difficulty)"),
  list(ad = "AUC", k = "auc_B1b", d = 3),
  list(ad = "Difference in AUC, B1b − B0", k = "dauc_B1b", d = 4),
  list(ad = "Brier score", k = "brier_B1b", d = 3),
  list(ad = "Difference in Brier score, B1b − B0", k = "dbrier_B1b", d = 4),
  list(ad = "Calibration intercept", k = "kal_kesisim_B1b", d = 2),
  list(ad = "Calibration slope", k = "kal_egim_B1b", d = 2),
  list(ad = "Odds ratio, some difficulty vs no difficulty", k = b1b_or(2L)),
  list(ad = "Odds ratio, a lot of difficulty vs no difficulty", k = b1b_or(3L)),
  list(ad = "Odds ratio, cannot do at all vs no difficulty", k = b1b_or(4L)),
  list(ad = "Design-based Wald test, 3 df", k = function(y) ek_wald_yaz(y, "cig4f2", "p")),
  list(ad = "Scaled Brier score (1 − Brier score / Brier score of the weighted prevalence)"),
  list(ad = "Base model (B0)", k = "brier_olcekli_B0", d = 3),
  list(ad = "Extended model (B1)", k = "brier_olcekli_B1", d = 3),
  list(ad = "Difference, B1 − B0", k = "dbrier_olcekli_B1", d = 3),
  list(ad = "Calibration of the base model (B0)"),
  list(ad = "Calibration intercept", k = "kal_kesisim_B0", d = 2),
  list(ad = "Calibration slope", k = "kal_egim_B0", d = 2),
  list(ad = "Outcome events captured in the top fifth of predicted risk, weighted %"),
  list(ad = "Base model (B0)", k = "ust5_olay_B0", d = 1, carp = 100),
  list(ad = "Extended model (B1)", k = "ust5_olay_B1", d = 1, carp = 100),
  list(ad = "Difference, B1 − B0, percentage points", k = "dust5_olay_B1", d = 1, carp = 100))
sk <- ek_tablo_kur(s_ek_satir)
b1b_eksik <- any(vapply(ek_sonuc, function(y) !all(vapply(2:4, function(k) b1b_hucre_tamam(y, k), NA)), NA))
tablo_cikar(sk$disp, ek_ad("ek_deger"), paste0(ek("ek_deger"), ". Added value of the chewing question: four-level model, scaled Brier scores, calibration of the base model and outcome events in the top fifth of predicted risk."),
            notlar = c(paste0(ek_not_model, " Extended model (B1): B0 + severe chewing difficulty. ", ek_not_ga),
                       paste0("Scaled Brier score: 1 minus the Brier score divided by the Brier score of a model predicting the weighted prevalence for everyone. Top fifth of predicted risk: older adults at or above the weighted 80th percentile of the predicted probability of each model; the share of outcome events captured there is not a reclassification measure, and net reclassification indices were not calculated. Odds ratios and Wald test from a design-based logistic regression on the full sample (households as clusters).",
                              if (b1b_eksik) " –, fewer than 20 older adults with or without the outcome at this level (not shown)." else ""),
                       "Unmet need for help with personal care: current definition, excluding difficulty feeding oneself. The added-value analysis was added after the main results were seen."),
            grup_satir = sk$gs, girinti = setdiff(seq_len(nrow(sk$disp)), sk$gs), genislik = c(3.1, 1.75, 1.75))
