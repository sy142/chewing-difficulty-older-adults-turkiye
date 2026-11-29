# Etki fonksiyonu varyansı: kişi katkılarının hane içinde TOPLAMI (K91; D2 A1).
# tmle 2.1.1, id verildiğinde ağırlıklı etki fonksiyonu katkılarının hane içinde ORTALAMASINI alır ve var(IC_hane)/n_hane kullanır
# (calcParameters: IC.ATE <- by(IC.ATE, id, mean); ATT için tmle(): by(res.ATT$IC, id[ATT.rows], mean)). Hedef kişi düzeyinde
# ağırlıklı nüfus ortalaması olduğundan hane kümesi altında doğru varyans
#   Var(psi) = J / (J - 1) * sum_c (T_c - mean(T))^2 / n^2,  T_c = hane c'deki kişi katkılarının toplamı, n = kişi sayısı, J = hane sayısı.
# J/(J-1) küme sayısı düzeltmesi bilerek seçildi: bütün haneler tek kişilik olsaydı paketin var(IC)/n kuralıyla birebir aynı olurdu.
# Nokta tahminleri değişmez; yalnız standart hata ve aralıklar. Q ve g önbellekteki uyumlardan alınır (yeni SL uyumu yok).

if_karsi <- list()
if_bilesen <- list()

if_hane_duzelt <- function(f, Y, A, W, w, hh, gb, analiz, sonuc, bilesen_sakla = FALSE) {
  z <- qnorm(0.975)
  Qm <- cbind(Q0W = f$Q0, Q1W = f$Q1)
  calis <- function(id) suppressWarnings(tmle::tmle(Y = Y, A = A, W = W, Q = Qm, g1W = f$g$pred, family = "binomial", id = id, obsWeights = w, gbound = gb,
                                                     g.SL.library = "SL.glm", Q.SL.library = "SL.glm", prescreenW.g = FALSE, evalATT = TRUE))
  ra <- calis(hh)
  rb <- calis(seq_along(Y))
  ea <- ra$estimates
  eb <- rb$estimates
  psi_fark <- max(abs(c(ea$ATE$psi - eb$ATE$psi, ea$ATT$psi - eb$ATT$psi, ea$RR$psi - eb$RR$psi)))
  if (psi_fark > 1e-10) stop(sprintf("A1: %s %s: hane kimliğiyle ve kimliksiz koşuda nokta tahmini farklı (%g)", analiz, sonuc, psi_fark))
  if (!is.null(f$ATE)) {
    on_fark <- max(abs(c(f$ATE - ea$ATE$psi, f$ATT - ea$ATT$psi, f$ATE_se - sqrt(ea$ATE$var.psi), f$ATT_se - sqrt(ea$ATT$var.psi))))
    if (on_fark > 1e-6) stop(sprintf("A1: %s %s: önbellekteki uyum yeniden üretilemedi (fark %g)", analiz, sonuc, on_fark))
  }
  ic_ate <- eb$IC$IC.ATE
  ic_rr <- eb$IC$IC.logRR
  ic_att <- eb$IC$IC.ATT
  g_att <- rb$g$g1W
  satir <- which(g_att >= min(g_att[A == 1]))
  if (length(ic_att) != length(satir)) stop(sprintf("A1: %s %s: ATT satırları eşleşmedi", analiz, sonuc))
  paket_se <- function(ic, h) { m <- tapply(ic, h, mean); sqrt(var(m) / length(m)) }
  toplam_se <- function(ic, h, n) { t <- tapply(ic, h, sum); J <- length(t); sqrt(J / (J - 1) * sum((t - mean(t))^2)) / n }
  yeniden <- c(ATE = paket_se(ic_ate, hh) - sqrt(ea$ATE$var.psi), ATT = paket_se(ic_att, hh[satir]) - sqrt(ea$ATT$var.psi), logRR = paket_se(ic_rr, hh) - sqrt(ea$RR$var.log.psi))
  if (max(abs(yeniden)) > 1e-6) stop(sprintf("A1.1: %s %s: paketin SE'si kişi katkılarından yeniden üretilemedi (en büyük fark %g)", analiz, sonuc, max(abs(yeniden))))
  se <- c(ATE = toplam_se(ic_ate, hh, length(Y)), ATT = toplam_se(ic_att, hh[satir], length(satir)), logRR = toplam_se(ic_rr, hh, length(Y)))
  eski <- list(ATE_se = sqrt(ea$ATE$var.psi), ATE_ci = ea$ATE$CI, ATT_se = sqrt(ea$ATT$var.psi), ATT_ci = ea$ATT$CI, RR_se_log = sqrt(ea$RR$var.log.psi), RR_ci = ea$RR$CI)
  yeni <- list(ATE_se = se[["ATE"]], ATE_ci = pmin(pmax(ea$ATE$psi + c(-1, 1) * z * se[["ATE"]], -1), 1), ATT_se = se[["ATT"]], ATT_ci = ea$ATT$psi + c(-1, 1) * z * se[["ATT"]],
               RR_se_log = se[["logRR"]], RR_ci = exp(log(ea$RR$psi) + c(-1, 1) * z * se[["logRR"]]))
  for (b in c("ATE", "ATT", "RR")) {
    t_b <- ea[[b]]$psi
    ci_e <- eski[[paste0(b, "_ci")]]
    ci_y <- yeni[[paste0(b, "_ci")]]
    sifir <- if (b == "RR") 1 else 0
    if_karsi[[length(if_karsi) + 1L]] <<- data.table(analiz = analiz, sonuc = sonuc, buyukluk = b, gbound = gb, tahmin = t_b,
                                                     se_eski = if (b == "RR") eski$RR_se_log else eski[[paste0(b, "_se")]], se_yeni = if (b == "RR") yeni$RR_se_log else yeni[[paste0(b, "_se")]],
                                                     alt_eski = ci_e[1], ust_eski = ci_e[2], alt_yeni = ci_y[1], ust_yeni = ci_y[2],
                                                     sifir_eski = ci_e[1] <= sifir & ci_e[2] >= sifir, sifir_yeni = ci_y[1] <= sifir & ci_y[2] >= sifir,
                                                     paket_yeniden_uretim_farki = max(abs(yeniden)), n = length(Y), hane = length(unique(hh)), n_att = length(satir))
  }
  if (bilesen_sakla) {
    if_bilesen[[sonuc]] <<- data.table(sonuc = sonuc, hh = hh, w = w, A = A, Y = Y, g = f$g$pred, gb = gb,
                                       Q0W = rb$Qstar[, "Q0W"], Q1W = rb$Qstar[, "Q1W"], IC_ATE = ic_ate, IC_logRR = ic_rr)
  }
  f$paket <- eski
  f$ATE <- ea$ATE$psi
  f$ATT <- ea$ATT$psi
  f$RR <- ea$RR$psi
  f$ATE_se <- yeni$ATE_se
  f$ATE_ci <- yeni$ATE_ci
  f$ATT_se <- yeni$ATT_se
  f$ATT_ci <- yeni$ATT_ci
  f$RR_ci <- yeni$RR_ci
  f$RR_se_log <- yeni$RR_se_log
  f$if_kurali <- "hane içinde toplam"
  f
}
