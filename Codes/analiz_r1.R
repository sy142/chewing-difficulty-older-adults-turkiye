# v1.1 ek analizleri. Codes/analiz.R bu dosyayı global ortamda source() ile çağırır
# (Model 2 hane bootstrap'ından ve "sonuç sonrası ek analizler" bölümünden sonra). Hepsi sonuç sonrası (Rapor.md K98–).
#   1. Yeni ikincil sonuçlar Model 2'de: karsilanmamis_adl_b (kendi kendine yemek yeme maddesi hariç; v1.1'de ana tanım) ve bki_dusuk (BKİ < 22).
#   2. Model 1 (sosyodemografik küme, w_tasarim(u, "M1")): aynı TMLE ayarlarıyla 13 sonuç, tanılar, birincil sonuçlarda 1000 hane bootstrap'ı.
#   3. Yeni iki sonuç için lojistik karşılaştırıcı (yalnız Model 2, eski karşılaştırıcıyla aynı fonksiyon).
#   4. Ek ayırt edicilik: B0 (yaş, cinsiyet, hastalık yükü, dört kısıtlılık), B1 = B0 + ciddi çiğneme güçlüğü, B1b = B0 + dört düzey.
# Model 2'nin mevcut nesneleri (tmle_ana, sonuclar_tmle, olay_tablo, glm_boot, boot_tmle ...) burada değiştirilmez; yeni nesneler ayrı adlarla tutulur.

r1_rs <- if (exists(".Random.seed", envir = .GlobalEnv)) get(".Random.seed", envir = .GlobalEnv) else NULL

# ---- 1. Yeni ikincil sonuçlar (Model 2) ----
t0 <- Sys.time()
sonuc_r1_ek <- c("karsilanmamis_adl_b", "bki_dusuk")  # K102 (ana tanım) ve K107 (BKİ < 22 sonuç olarak); ikisi de sonuç sonrası
olay_r1 <- rbindlist(lapply(sonuc_r1_ek, function(y) u[, .(sonuc = y, n = .N, olay = sum(get(y)), maruz_n = sum(cig_ciddi), maruz_olay = sum(cig_ciddi * get(y)),
                                                           maruz_degil_olay = sum((1L - cig_ciddi) * get(y)), maruz_olay_yok = sum(cig_ciddi * (1L - get(y))))]))
olay_r1[, tmle_kuruldu := maruz_olay >= 20L & maruz_olay_yok >= 20L]
if (!all(olay_r1$tmle_kuruldu)) stop("v1.1: yeni sonuçlardan birinde maruz olay ya da maruz olay yok sayısı 20'den az")
# karsilanmamis_adl_b'nin ağırlıksız olay sayıları yazılmaz: eski tanımın sayılarıyla (olay_sayilari.csv, sayilar.json) farkı 20'den az kişiyi verir (K76)
olay_r1_yaz <- copy(olay_r1)
olay_r1_yaz[sonuc == "karsilanmamis_adl_b", c("olay", "maruz_olay", "maruz_degil_olay", "maruz_olay_yok") := NA_integer_]
fwrite(olay_r1_yaz, "Results/denetim/olay_sayilari_r1.csv")
bki_eksik <- c(BOY = if ("BOY" %chin% names(u)) sum(is.na(u$BOY)) else NA_integer_, KILO = if ("KILO" %chin% names(u)) sum(is.na(u$KILO)) else NA_integer_, bki_dusuk = sum(is.na(u$bki_dusuk)))
bki_eksik_yaz <- vapply(bki_eksik, function(x) if (!is.na(x) && x > 0L && x < 20L) NA_integer_ else as.integer(x), 0L)
tmle_bki2 <- onbellek("tmle_L1_bki_dusuk", anahtar(u$bki_dusuk, A, W1, w_norm, u$hh, katlar, gbound, tohum_sl, g_ana$coef, sl_anahtar),
                      tmle_kur(u$bki_dusuk, A, W1, w_norm, u$hh, katlar, gbound, tohum_sl, g_hazir = g_ana))
tmle_m2_ek <- list(karsilanmamis_adl_b = tmle_adl_b, bki_dusuk = if_hane_duzelt(tmle_bki2, u$bki_dusuk, A, W1, w_norm, u$hh, gbound, "R1_M2", "bki_dusuk"))
tmle_m2 <- c(tmle_ana, tmle_m2_ek)
tmle_ozet_kur <- function(fl, model) rbindlist(lapply(names(fl), function(y) {
  f <- fl[[y]]
  rbind(data.table(model = model, sonuc = y, kestirici = "TMLE", buyukluk = "ATE", tahmin = f$ATE, se = f$ATE_se, aralik_turu = "95% CI (influence function)", alt = f$ATE_ci[1], ust = f$ATE_ci[2]),
        data.table(model = model, sonuc = y, kestirici = "TMLE", buyukluk = "ATT", tahmin = f$ATT, se = f$ATT_se, aralik_turu = "95% CI (influence function)", alt = f$ATT_ci[1], ust = f$ATT_ci[2]),
        if (y %chin% sonuc_birincil) data.table(model = model, sonuc = y, kestirici = "TMLE", buyukluk = "RR", tahmin = f$RR, se = NA_real_, aralik_turu = "95% CI (influence function)", alt = f$RR_ci[1], ust = f$RR_ci[2]),
        data.table(model = model, sonuc = y, kestirici = "TMLE", buyukluk = "EY1", tahmin = f$EY1, se = NA_real_, aralik_turu = "", alt = NA_real_, ust = NA_real_),
        data.table(model = model, sonuc = y, kestirici = "TMLE", buyukluk = "EY0", tahmin = f$EY0, se = NA_real_, aralik_turu = "", alt = NA_real_, ust = NA_real_))
}))
tmle_sonuclari_m2ek <- tmle_ozet_kur(tmle_m2_ek, "Model 2")
sure_ekle("v1.1: yeni ikincil sonuçlar (Model 2)", t0)

# ---- 2. Model 1 ----
t0 <- Sys.time()
W_m1 <- w_tasarim(u, "M1")
g_m1 <- onbellek("g_M1", anahtar(A, W_m1, w_norm, katlar, tohum_sl, sl_anahtar), sl_capraz(A, W_m1, w_norm, katlar, tohum = tohum_sl))
sonuclar_m1 <- c(sonuclar_tmle, sonuc_r1_ek)
gorev_m1 <- lapply(sonuclar_m1, function(y) list(etiket = y, ad = paste0("tmle_M1_", y), fonk = "tmle_kur",
                                                 anahtar = anahtar(u[[y]], A, W_m1, w_norm, u$hh, katlar, gbound, tohum_sl, g_m1$coef, sl_anahtar),
                                                 arg = list(Y = u[[y]], A = A, W = W_m1, w = w_norm, hh = u$hh, katlar = katlar, gbound = gbound, tohum = tohum_sl, g_hazir = g_m1)))
gorev_m1_eksik <- !vapply(gorev_m1, function(g) file.exists(file.path(onb_dir, sprintf("%s_%s.rds", g$ad, g$anahtar))), NA)
if (any(gorev_m1_eksik)) {
  cl <- kume_basla(min(iplik, sum(gorev_m1_eksik)))
  invisible(gorev_calistir(cl, gorev_m1[gorev_m1_eksik]))
  parallel::stopCluster(cl)
}
tmle_m1 <- setNames(lapply(gorev_m1, function(g) readRDS(file.path(onb_dir, sprintf("%s_%s.rds", g$ad, g$anahtar)))), sonuclar_m1)
tmle_m1 <- setNames(lapply(sonuclar_m1, function(y) if_hane_duzelt(tmle_m1[[y]], u[[y]], A, W_m1, w_norm, u$hh, gbound, "M1", y)), sonuclar_m1)
tmle_sonuclari_m1 <- tmle_ozet_kur(tmle_m1, "Model 1")
# Bağımsız denetim (Python) için birincil sonuçların başlangıç Q'ları ve g (kişi düzeyi; yalnız R_Data ve Python Data)
arrow::write_parquet(rbindlist(lapply(sonuc_birincil, function(y) data.table(sonuc = y, hh = u$hh, w = w_norm, A = A, Y = u[[y]], g = g_m1$pred, Q0 = tmle_m1[[y]]$Q0, Q1 = tmle_m1[[y]]$Q1))),
                     file.path(veri_dir, "model1_tmle_bilesenleri.parquet"))
poz_tablo <- function(g) {
  poz <- data.table(g = g, A = A, w = u$w)
  p <- rbind(
    poz[, .(grup = "tümü", n = .N, en_kucuk = min(g), y1 = wq(g, w, 0.01), y5 = wq(g, w, 0.05), medyan = wq(g, w, 0.5), y95 = wq(g, w, 0.95), y99 = wq(g, w, 0.99), en_buyuk = max(g),
            alt_sinir_alti = sum(g < gbound), ust_sinir_ustu = sum(g > 1 - gbound), alt_sinir_alti_agirlikli_pay = sum(w[g < gbound]) / sum(w))],
    poz[, .(n = .N, en_kucuk = min(g), y1 = wq(g, w, 0.01), y5 = wq(g, w, 0.05), medyan = wq(g, w, 0.5), y95 = wq(g, w, 0.95), y99 = wq(g, w, 0.99), en_buyuk = max(g),
            alt_sinir_alti = sum(g < gbound), ust_sinir_ustu = sum(g > 1 - gbound), alt_sinir_alti_agirlikli_pay = sum(w[g < gbound]) / sum(w)), keyby = .(grup = fifelse(A == 1L, "maruz", "maruz değil"))])
  p[, gbound := gbound]
  gz <- copy(p)
  for (k in c("alt_sinir_alti", "ust_sinir_ustu")) if (gz[grup != "tümü", any(get(k) > 0 & get(k) < 20)]) {
    set(gz, i = which(gz$grup == "tümü" | (gz[[k]] > 0 & gz[[k]] < 20)), j = k, value = NA)
  }
  list(tam = p, gizli = gz, poz = poz)
}
pz_m1 <- poz_tablo(g_m1$pred)
pozitiflik_m1 <- pz_m1$tam
poz_gizli_m1 <- pz_m1$gizli
fwrite(data.table(model = "Model 1", poz_gizli_m1), "Results/denetim/pozitiflik_model1.csv")
kutular_m1 <- kutu_birlestir(pz_m1$poz$g, pz_m1$poz$A, round(seq(0, ceiling(max(pz_m1$poz$g) * 50) / 50, by = 0.02), 2))
poz_hist_m1 <- pz_m1$poz[, .(n = .N, w = sum(w)), keyby = .(A, kutu = cut(g, kutular_m1, include.lowest = TRUE, labels = FALSE))]
poz_hist_m1[, `:=`(alt = kutular_m1[kutu], ust = kutular_m1[kutu + 1L])]
poz_hist_m1[, yogunluk := w / sum(w) / (ust - alt), by = A]
poz_hist_m1[n < 20L, `:=`(yogunluk = NA_real_)]
fwrite(poz_hist_m1[, .(A, alt, ust, n, yogunluk)], file.path(fv_dir, "figS_pozitiflik_model1.csv"))
ess_hesap <- function(g) {
  gs <- pmin(pmax(g, gbound), 1 - gbound)
  a1 <- (w_norm / gs)[A == 1L]
  a0 <- (w_norm / (1 - gs))[A == 0L]
  # v1.1 (K112): ATT ağırlıkları; maruzlar kişi ağırlığıyla, maruz olmayanlar g/(1 − g) oran ağırlığıyla (önbellekteki g; yeni uyum yok)
  t1 <- w_norm[A == 1L]
  t0 <- (w_norm * gs / (1 - gs))[A == 0L]
  c(ess_maruz = sum(a1)^2 / sum(a1^2), ess_maruz_degil = sum(a0)^2 / sum(a0^2), en_buyuk_agirlik_maruz_ortalamaya_gore = max(a1) / mean(a1),
    ess_att_maruz = sum(t1)^2 / sum(t1^2), ess_att_maruz_degil = sum(t0)^2 / sum(t0^2), en_buyuk_agirlik_att_maruz_degil_ortalamaya_gore = max(t0) / mean(t0))
}
ess_m1 <- ess_hesap(g_m1$pred)
ess_m2 <- ess_hesap(g_ana$pred)
if (abs(ess_m2[["ess_maruz"]] - tmle_tani$ess_maruz[1]) > 1e-8) stop("v1.1: Model 2 etkin örneklemi tmle_tanilari.csv ile tutmuyor")
tmle_tani_m1 <- rbindlist(lapply(sonuclar_m1, function(y) {
  f <- tmle_m1[[y]]
  data.table(model = "Model 1", sonuc = y, ATE_baslangic = sum(w_norm * (f$Q1 - f$Q0)) / sum(w_norm), ATE_tmle = f$ATE,
             ATT_baslangic = sum((w_norm * (f$Q1 - f$Q0))[A == 1L]) / sum(w_norm[A == 1L]), ATT_tmle = f$ATT,
             ess_maruz = ess_m1[["ess_maruz"]], ess_maruz_degil = ess_m1[["ess_maruz_degil"]], en_buyuk_agirlik_maruz_ortalamaya_gore = ess_m1[["en_buyuk_agirlik_maruz_ortalamaya_gore"]],
             ess_att_maruz = ess_m1[["ess_att_maruz"]], ess_att_maruz_degil = ess_m1[["ess_att_maruz_degil"]],
             en_buyuk_agirlik_att_maruz_degil_ortalamaya_gore = ess_m1[["en_buyuk_agirlik_att_maruz_degil_ortalamaya_gore"]],
             n_maruz = sum(A), n_maruz_degil = sum(A == 0L))
}))
fwrite(tmle_tani_m1, "Results/Supplementary/tmle_tanilari_model1.csv")
# v1.1 (K114): başlangıç (Q) ve hedeflenmiş (TMLE) kestirim farkı, iki model, bütün sonuçlar; fark / IF standart hatası
hedef_fark <- rbindlist(lapply(c("Model 1", "Model 2"), function(md) rbindlist(lapply(sonuclar_m1, function(y) {
  f <- if (md == "Model 1") tmle_m1[[y]] else tmle_m2[[y]]
  rbindlist(lapply(c("ATE", "ATT"), function(bk) {
    bas <- if (bk == "ATE") sum(w_norm * (f$Q1 - f$Q0)) / sum(w_norm) else sum((w_norm * (f$Q1 - f$Q0))[A == 1L]) / sum(w_norm[A == 1L])
    se <- f[[paste0(bk, "_se")]]
    data.table(model = md, sonuc = y, buyukluk = bk, baslangic = bas, hedeflenmis = f[[bk]], fark = f[[bk]] - bas, if_se = se, fark_se_orani = (f[[bk]] - bas) / se)
  }))
}))))
fwrite(hedef_fark, "Results/denetim/tmle_hedefleme_farki.csv")
sl_agirliklari_m1 <- rbind(data.table(model = "g (severe chewing difficulty)", ogrenici = names(g_m1$coef), agirlik = g_m1$coef, cv_risk = g_m1$cvRisk, hatali_kat = g_m1$hata),
                           rbindlist(lapply(sonuclar_m1, function(y) data.table(model = paste0("Q (", y, ")"), ogrenici = names(tmle_m1[[y]]$q$coef), agirlik = tmle_m1[[y]]$q$coef,
                                                                               cv_risk = tmle_m1[[y]]$q$cvRisk, hatali_kat = tmle_m1[[y]]$q$hata))))
sl_agirliklari_m1[, `:=`(kume = "Model 1", katlama = V_kat, gbound = gbound)]
fwrite(sl_agirliklari_m1, "Results/Supplementary/sl_agirliklari_model1.csv")
sl_agirliklari_m2ek <- rbindlist(lapply(sonuc_r1_ek, function(y) data.table(model = paste0("Q (", y, ")"), ogrenici = names(tmle_m2_ek[[y]]$q$coef), agirlik = tmle_m2_ek[[y]]$q$coef,
                                                                             cv_risk = tmle_m2_ek[[y]]$q$cvRisk, hatali_kat = tmle_m2_ek[[y]]$q$hata)))
g_auc_m1 <- WeightedROC::WeightedAUC(WeightedROC::WeightedROC(g_m1$pred, A, u$w))
gbound_duyarlilik_gerekli_m1 <- (pz_m1$poz[A == 1L, mean(g < gbound)] > 0.01) || (pz_m1$poz[A == 0L, mean(g > 1 - gbound)] > 0.01)
ilerleme(sprintf("Model 1 TMLE: bakim_aile ATE %.4f ATT %.4f; dis12 ATE %.4f ATT %.4f; g AUC %.3f; ESS (maruz) %.0f; kırpma alt sınırı altında maruz %s",
                 tmle_m1$bakim_aile$ATE, tmle_m1$bakim_aile$ATT, tmle_m1$dis12$ATE, tmle_m1$dis12$ATT, g_auc_m1, ess_m1[["ess_maruz"]], pozitiflik_m1[grup == "maruz", alt_sinir_alti]))
sure_ekle("v1.1: Model 1 TMLE ve tanılar", t0)

t0 <- Sys.time()
boot_klasor_m1 <- file.path(onb_dir, paste0("boot_tmle_M1_", anahtar(boot_x, W_m1, carpan, gbound, V_kat, tohum_kat, tohum_sl, sl_anahtar, deparse(boot_tekrar))))
dir.create(boot_klasor_m1, showWarnings = FALSE)
b_mevcut <- function(k) as.integer(substr(list.files(k, "^b[0-9]+[.]rds$"), 2L, 5L))
eksik_m1 <- setdiff(seq_len(B_tmle), b_mevcut(boot_klasor_m1))
if (length(eksik_m1) && boot_kilit_canli(boot_klasor_m1)) {
  ilerleme(sprintf("Model 1 bootstrap'ı arka planda sürüyor (%d tekrar eksik); bu koşuda Model 1 birincil aralıkları GEÇİCİ olarak etki fonksiyonundan", length(eksik_m1)))
} else if (length(eksik_m1)) {
  ilerleme(sprintf("Model 1 bootstrap: %d tekrar eksik; %d işçiyle başlıyor", length(eksik_m1), iplik))
  kilit_m1 <- file.path(boot_klasor_m1, "KILIT.txt")
  writeLines(c(paste("pid", Sys.getpid()), paste("baslangic", format(Sys.time(), "%Y-%m-%d %H:%M:%S")), paste("isci", iplik)), kilit_m1)
  cl <- kume_basla(iplik)
  # v1.1 (K109): boot_tekrar işçiye nesne olarak geçer (Codes/r_boot.R, boot_kos); hatalar günlüğe yazılır, iki denemeden sonra hata kalırsa koşu durur
  boot_hata_m1 <- character(0)
  for (deneme in 1:2) {
    boot_hata_m1 <- character(0)
    parcalar <- split(eksik_m1, ceiling(seq_along(eksik_m1) / (iplik * 5L)))
    for (p in seq_along(parcalar)) {
      h <- boot_kos(cl, parcalar[[p]], veri = boot_x, W = W_m1, carpan = carpan, hh_idx = hh_idx, sonuc_ad = sonuc_birincil, gbound = gbound,
                    V = V_kat, tohum_kat = tohum_kat, tohum_sl = tohum_sl, klasor = boot_klasor_m1)
      if (length(h)) {
        boot_hata_m1 <- c(boot_hata_m1, h)
        cat(paste(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "deneme", deneme, h), sep = "\n", file = file.path("Results", "log", "boot_model1_hatalar.txt"), append = TRUE)
      }
      ilerleme(sprintf("Model 1 bootstrap (deneme %d): %d/%d tamam; bu denemede hata %d", deneme, length(b_mevcut(boot_klasor_m1)), B_tmle, length(boot_hata_m1)))
    }
    eksik_m1 <- setdiff(seq_len(B_tmle), b_mevcut(boot_klasor_m1))
    if (!length(eksik_m1)) break
  }
  parallel::stopCluster(cl)
  unlink(kilit_m1)
  if (length(boot_hata_m1) || length(eksik_m1)) {
    ilerleme(sprintf("HATA: Model 1 bootstrap iki denemeden sonra %d hata, %d eksik tekrar (ilk: %s); koşu durduruldu", length(boot_hata_m1), length(eksik_m1), if (length(boot_hata_m1)) boot_hata_m1[1] else "-"))
    stop(sprintf("Model 1 bootstrap: iki denemeden sonra %d hata, %d eksik tekrar; ayrıntı Results/log/boot_model1_hatalar.txt", length(boot_hata_m1), length(eksik_m1)))
  }
}
m1_boot_tamam <- !length(eksik_m1)
if (m1_boot_tamam) {
  boot_tmle_m1 <- rbindlist(lapply(seq_len(B_tmle), function(b) {
    r <- readRDS(file.path(boot_klasor_m1, sprintf("b%04d.rds", b)))
    data.table(b = r$b, N_toplam = r$N_toplam, N_maruz = r$N_maruz, N_acik = r$N_acik, saniye = r$saniye,
               as.data.table(as.list(setNames(unlist(lapply(sonuc_birincil, function(y) r[[y]])), paste0(rep(sonuc_birincil, each = 7), "_", names(r[[sonuc_birincil[1]]]))))))
  }))
  if (max(abs(boot_tmle_m1$N_maruz - boot_tmle$N_maruz)) > 1e-6) stop("v1.1: Model 1 ve Model 2 bootstrap tekrarları aynı hane çekilişlerini kullanmıyor")
  saveRDS(boot_tmle_m1, file.path(onb_dir, "boot_tmle_cekilisler_model1.rds"))
  boot_tani_m1 <- rbindlist(lapply(sonuc_birincil, function(y) rbindlist(lapply(c("ATE", "ATT", "RR"), function(v) {
    b <- boot_tmle_m1[[paste0(y, "_", v)]]
    est <- tmle_m1[[y]][[v]]
    bc <- bc_aralik(b, est)
    data.table(model = "Model 1", sonuc = y, buyukluk = v, tahmin = est, boot_ortalama = mean(b), sapma = mean(b) - est, z0 = qnorm(mean(b < est)),
               yuzdelik_alt = quantile(b, 0.025, names = FALSE), yuzdelik_ust = quantile(b, 0.975, names = FALSE), bc_alt = bc[1], bc_ust = bc[2], se = sd(b))
  }))))
  fwrite(boot_tani_m1, "Results/Supplementary/bootstrap_sapma_model1.csv")
} else {
  boot_tmle_m1 <- NULL
  boot_tani_m1 <- rbindlist(lapply(sonuc_birincil, function(y) rbindlist(lapply(c("ATE", "ATT", "RR"), function(v) {
    ci <- tmle_m1[[y]][[paste0(v, "_ci")]]
    data.table(model = "Model 1", sonuc = y, buyukluk = v, tahmin = tmle_m1[[y]][[v]], boot_ortalama = NA_real_, sapma = NA_real_, z0 = NA_real_,
               yuzdelik_alt = ci[1], yuzdelik_ust = ci[2], bc_alt = NA_real_, bc_ust = NA_real_, se = NA_real_)
  }))))
}
evalue_m1 <- rbindlist(lapply(sonuc_birincil, function(y) {
  rr <- tmle_m1[[y]]$RR
  bt <- boot_tani_m1[sonuc == y & buyukluk == "RR"]
  ev <- EValue::evalues.RR(rr, bt$yuzdelik_alt, bt$yuzdelik_ust)
  data.table(model = "Model 1", sonuc = y, RR = rr, RR_alt = bt$yuzdelik_alt, RR_ust = bt$yuzdelik_ust, E_nokta = ev["E-values", "point"], E_sinir = e_sinir(rr, bt$yuzdelik_alt, bt$yuzdelik_ust),
             RR_alt_if = tmle_m1[[y]]$RR_ci[1], RR_ust_if = tmle_m1[[y]]$RR_ci[2], E_sinir_if = e_sinir(rr, tmle_m1[[y]]$RR_ci[1], tmle_m1[[y]]$RR_ci[2]),
             RR_alt_bc = bt$bc_alt, RR_ust_bc = bt$bc_ust, E_sinir_bc = if (m1_boot_tamam) e_sinir(rr, bt$bc_alt, bt$bc_ust) else NA_real_,
             aralik_turu = if (m1_boot_tamam) "95% CI (bootstrap)" else "95% CI (influence function; bootstrap pending)")
}))
fwrite(evalue_m1, "Results/Supplementary/evalue_model1.csv")
m1_aralik <- function(y, v) {
  if (y %chin% sonuc_birincil && v %chin% c("ATE", "ATT", "RR")) {
    bt <- boot_tani_m1[sonuc == y & buyukluk == v]
    return(c(alt = bt$yuzdelik_alt, ust = bt$yuzdelik_ust))
  }
  ci <- tmle_m1[[y]][[paste0(v, "_ci")]]
  c(alt = ci[1], ust = ci[2])
}
sure_ekle(sprintf("v1.1: Model 1 hane bootstrap'ı (%s)", if (m1_boot_tamam) "tamam" else "eksik"), t0)

# ---- 2b. Yemek yemede güçlüğü olmayanlarla sınırlı duyarlılık (v1.1, K111) ----
# Sonuç sonrası; maruziyetten sonra gelebilecek bir değişkene (kendi kendine yemek yemede güçlük) koşullanıyor.
# Yalnız karsilanmamis_adl_b; Model 1 ve Model 2. Alt örneklemde g ve Q yeniden uyumlanır; ayarlar ana analizle aynı (SL kütüphanesi, 10 hane katı,
# kat ve SL tohumları, kırpma 0,025); katlar ve ağırlık normalizasyonu D (≥60 yaş) duyarlılığındaki gibi alt örneklemde kurulur;
# aralık etki fonksiyonuyla, kişi katkıları hane içinde toplanarak (K91). Yeni önbellek adları; mevcut anahtarlar değişmez.
t0 <- Sys.time()
besl_guc <- suppressWarnings(as.integer(u$ZORLUKCEKME_BESLENME)) >= 2L
if (anyNA(besl_guc)) stop("v1.1: ZORLUKCEKME_BESLENME eksik değer içeriyor")
y_adlb <- u$karsilanmamis_adl_b
# Toplulaştırılmış paylar (ağırlıklı); dayandıkları ağırlıksız hücreler 20'den azsa pay verilmez (K76). Ağırlıksız hücre sayıları yazılmaz.
kb_hucre <- c(maruz_besl = sum(A == 1L & besl_guc), maruz_besl_yok = sum(A == 1L & !besl_guc), degil_besl = sum(A == 0L & besl_guc), degil_besl_yok = sum(A == 0L & !besl_guc),
              maruz_olay_besl = sum(A == 1L & y_adlb == 1L & besl_guc), maruz_olay_besl_yok = sum(A == 1L & y_adlb == 1L & !besl_guc),
              degil_olay_besl = sum(A == 0L & y_adlb == 1L & besl_guc), degil_olay_besl_yok = sum(A == 0L & y_adlb == 1L & !besl_guc))
kb_pay <- function(pay, hucreler) if (all(kb_hucre[hucreler] >= 20L)) pay else NA_real_
# n ve maruz n yayımlanıyor (Table S5); farkla çıkan dört maruziyet × yemek yemede güçlük hücresi 20'den az olmamalı (K76)
if (min(kb_hucre[c("maruz_besl", "maruz_besl_yok", "degil_besl", "degil_besl_yok")]) < 20L) stop("v1.1: maruziyet × yemek yemede güçlük hücresi 20'den az")
kb_paylar <- list(
  besl_guc_maruz = kb_pay(sum(u$w * besl_guc * A) / sum(u$w * A), c("maruz_besl", "maruz_besl_yok")),
  besl_guc_maruz_degil = kb_pay(sum(u$w * besl_guc * (1L - A)) / sum(u$w * (1L - A)), c("degil_besl", "degil_besl_yok")),
  olaylarda_besl_guc_maruz = kb_pay(sum(u$w * y_adlb * besl_guc * A) / sum(u$w * y_adlb * A), c("maruz_olay_besl", "maruz_olay_besl_yok")),
  olaylarda_besl_guc_maruz_degil = kb_pay(sum(u$w * y_adlb * besl_guc * (1L - A)) / sum(u$w * y_adlb * (1L - A)), c("degil_olay_besl", "degil_olay_besl_yok")))
ks <- which(!besl_guc)
ks_A <- A[ks]
ks_y <- y_adlb[ks]
ks_w <- length(ks) * u$w[ks] / sum(u$w[ks])
ks_hh <- u$hh[ks]
ks_kat <- hane_kat(ks_hh, V_kat, tohum_kat)
if (min(sum(ks_A * ks_y), sum(ks_A * (1L - ks_y)), sum((1L - ks_A) * ks_y)) < 20L) stop("v1.1: sınırlı örneklemde maruz olay, maruz olay yok ya da maruz olmayan olay hücresi 20'den az")
ks_W <- list(M1 = W_m1[ks, , drop = FALSE], M2 = W1[ks, , drop = FALSE])
ks_g_gorev <- lapply(names(ks_W), function(m) list(etiket = m, ad = paste0("g_besl_yok_", m), fonk = "sl_capraz", anahtar = anahtar(ks_A, ks_W[[m]], ks_w, ks_kat, tohum_sl, sl_anahtar),
                                                   arg = list(Y = ks_A, X = ks_W[[m]], w = ks_w, katlar = ks_kat, tohum = tohum_sl)))
gorev_onbellekte <- function(gl) vapply(gl, function(g) file.exists(file.path(onb_dir, sprintf("%s_%s.rds", g$ad, g$anahtar))), NA)
gorev_oku <- function(gl) setNames(lapply(gl, function(g) readRDS(file.path(onb_dir, sprintf("%s_%s.rds", g$ad, g$anahtar)))), vapply(gl, `[[`, "", "etiket"))
if (!all(gorev_onbellekte(ks_g_gorev))) {
  cl <- kume_basla(length(ks_g_gorev))
  invisible(gorev_calistir(cl, ks_g_gorev))
  parallel::stopCluster(cl)
}
ks_g <- gorev_oku(ks_g_gorev)
ks_q_gorev <- lapply(names(ks_W), function(m) list(etiket = m, ad = paste0("tmle_besl_yok_", m, "_karsilanmamis_adl_b"), fonk = "tmle_kur",
                                                   anahtar = anahtar(ks_y, ks_A, ks_W[[m]], ks_w, ks_hh, ks_kat, gbound, tohum_sl, ks_g[[m]]$coef, sl_anahtar),
                                                   arg = list(Y = ks_y, A = ks_A, W = ks_W[[m]], w = ks_w, hh = ks_hh, katlar = ks_kat, gbound = gbound, tohum = tohum_sl, g_hazir = ks_g[[m]])))
if (!all(gorev_onbellekte(ks_q_gorev))) {
  cl <- kume_basla(length(ks_q_gorev))
  invisible(gorev_calistir(cl, ks_q_gorev))
  parallel::stopCluster(cl)
}
ks_tmle <- gorev_oku(ks_q_gorev)
ks_tmle <- setNames(lapply(names(ks_W), function(m) if_hane_duzelt(ks_tmle[[m]], ks_y, ks_A, ks_W[[m]], ks_w, ks_hh, gbound, paste0("N_", m), "karsilanmamis_adl_b")), names(ks_W))
ks_ad <- c(M1 = "Model 1", M2 = "Model 2")
n_ad <- "N. Unmet need for help with personal care (current definition), older adults without difficulty feeding oneself (Model 1 and Model 2; added after the main results were seen)"
duy_N <- rbindlist(lapply(names(ks_W), function(m) {
  f <- ks_tmle[[m]]
  rbindlist(lapply(c("ATE", "ATT"), function(b) data.table(kod = "N", analiz = n_ad, sonuc = "karsilanmamis_adl_b", buyukluk = paste0(b, " (percentage points), ", ks_ad[[m]]),
                                                           tahmin = 100 * f[[b]], alt = 100 * f[[paste0(b, "_ci")]][1], ust = 100 * f[[paste0(b, "_ci")]][2],
                                                           aralik_turu = "95% CI (influence function)", n = length(ks), n_maruz = sum(ks_A))))
}))
# Mevcut satırlar ve json anahtarları aynen kalır (sıra ve anahtar kuralı analiz.R ile aynı); N satırları sona eklenir
duyarlilik <- rbind(duyarlilik, duy_N, fill = TRUE)
fwrite(duyarlilik, "Results/Supplementary/duyarlilik.csv")
duy_json <- copy(duyarlilik)[, sira_no := seq_len(.N), by = .(kod, sonuc, buyukluk)][, anahtar := paste0(kod, sira_no)]
say$duyarlilik <- lapply(split(duy_json, by = c("anahtar", "sonuc", "buyukluk")), function(x) as.list(x[, .(analiz, tahmin, alt, ust, n, n_maruz)]))
ks_g_auc <- vapply(names(ks_W), function(m) WeightedROC::WeightedAUC(WeightedROC::WeightedROC(ks_g[[m]]$pred, ks_A, u$w[ks])), 0)
ks_poz <- vapply(names(ks_W), function(m) sum(ks_g[[m]]$pred < gbound | ks_g[[m]]$pred > 1 - gbound), 0L)
say$kisit_besl <- list(
  not = "Added after the main results were seen (K111); restricted to older adults without difficulty feeding oneself; conditions on a variable that may follow the exposure",
  n = length(ks), n_maruz = sum(ks_A), paylar = kb_paylar,
  tmle = setNames(lapply(names(ks_W), function(m) {
    f <- ks_tmle[[m]]
    list(ATE = list(tahmin = f$ATE, se = f$ATE_se, alt = f$ATE_ci[1], ust = f$ATE_ci[2]), ATT = list(tahmin = f$ATT, se = f$ATT_se, alt = f$ATT_ci[1], ust = f$ATT_ci[2]),
         EY1 = f$EY1, EY0 = f$EY0, aralik_turu = "95% CI (influence function)", g_auc = ks_g_auc[[m]], kirpilan_kisi = if (ks_poz[[m]] > 0L && ks_poz[[m]] < 20L) "<20" else ks_poz[[m]],
         RR = f$EY1 / f$EY0)  # v1.1 (K126): göreli ölçek (standart riskler oranı, nokta)
  }), ks_ad[names(ks_W)]),
  # v1.1 (K126): bütün örneklemde aynı sonucun standart riskleri ve oranı (mevcut uyumlardan; yeni uyum yok)
  tam_orneklem = list(`Model 1` = list(EY1 = tmle_m1$karsilanmamis_adl_b$EY1, EY0 = tmle_m1$karsilanmamis_adl_b$EY0, RR = tmle_m1$karsilanmamis_adl_b$EY1 / tmle_m1$karsilanmamis_adl_b$EY0),
                      `Model 2` = list(EY1 = tmle_m2_ek$karsilanmamis_adl_b$EY1, EY0 = tmle_m2_ek$karsilanmamis_adl_b$EY0, RR = tmle_m2_ek$karsilanmamis_adl_b$EY1 / tmle_m2_ek$karsilanmamis_adl_b$EY0)))
ilerleme(sprintf("v1.1 sınırlı duyarlılık (yemek yemede güçlük yok, n = %d, maruz %d): Model 1 ATE %.1f (%.1f–%.1f), Model 2 ATE %.1f (%.1f–%.1f); paylar maruz %.1f%%, olaylarda %.1f%% / %.1f%%",
                 length(ks), sum(ks_A), 100 * ks_tmle$M1$ATE, 100 * ks_tmle$M1$ATE_ci[1], 100 * ks_tmle$M1$ATE_ci[2], 100 * ks_tmle$M2$ATE, 100 * ks_tmle$M2$ATE_ci[1], 100 * ks_tmle$M2$ATE_ci[2],
                 100 * kb_paylar$besl_guc_maruz, 100 * kb_paylar$olaylarda_besl_guc_maruz, 100 * kb_paylar$olaylarda_besl_guc_maruz_degil))
sure_ekle("v1.1: yemek yemede güçlüğü olmayanlarla sınırlı duyarlılık", t0)

# ---- 3. Yeni sonuçlar için lojistik karşılaştırıcı (Model 2) ----
t0 <- Sys.time()
glm_boot_r1 <- onbellek("boot_glm_r1", anahtar(u[, c("hh", "w", "cig_ciddi", sonuc_r1_ek, "yas", "kadin", "egitim4", "gelir5", "evli", "yalniz", "kronik4", "sgk", "ibbs1", "kis_hareket", "kis_bilis", "kis_psiko", "kis_duyusal"), with = FALSE],
                                                carpan, deparse(glm_std), deparse(glm_formul)), {
  cl <- kume_basla(iplik)
  parallel::clusterExport(cl, c("u", "carpan", "hh_idx", "glm_std", "sonuc_r1_ek"), envir = environment())
  r <- parallel::parLapplyLB(cl, seq_len(B_boot), function(b) {
    m <- carpan[hh_idx, b]
    s <- m > 0L
    x <- u[s]
    ww <- x$w * m[s]
    rbindlist(lapply(sonuc_r1_ek, function(y) as.data.table(as.list(c(glm_std(y, x, ww))))[, `:=`(b = b, sonuc = y)]))
  })
  parallel::stopCluster(cl)
  rbindlist(r)
})
glm_nokta_r1 <- lapply(setNames(sonuc_r1_ek, sonuc_r1_ek), function(y) glm_std(y, u, u$w))
glm_nokta_m2 <- c(glm_nokta, glm_nokta_r1)
glm_boot_m2 <- rbind(glm_boot, glm_boot_r1)
sure_ekle("v1.1: lojistik karşılaştırıcı, yeni sonuçlar", t0)

# ---- 4. Ek ayırt edicilik ----
t0 <- Sys.time()
ek_sonuc <- c("bakim_aile", "karsilanmamis_adl_b")
ek_tohum <- 20261208L
ek_sag <- c(B0 = "splines::ns(yas, df = 3) + kadin + kronik4 + kis_hareket + kis_bilis + kis_psiko + kis_duyusal")
ek_sag[["B1"]] <- paste(ek_sag[["B0"]], "+ cig_ciddi")
ek_sag[["B1b"]] <- paste(ek_sag[["B0"]], "+ cig4f")
ek_x <- u[, c("hh", "w", "yas", "kadin", "kronik4", "kis_hareket", "kis_bilis", "kis_psiko", "kis_duyusal", "cig_ciddi", "cig4", ek_sonuc), with = FALSE]
ek_x[, `:=`(cig4f = factor(cig4, levels = 1:4), agirlik_ = w_norm)]
ek_oof <- function(y, sag) {
  p <- rep(NA_real_, nrow(ek_x))
  f <- stats::as.formula(paste(y, "~", sag))
  for (k in sort(unique(katlar))) {
    eg <- katlar != k
    fit <- suppressWarnings(glm(f, data = ek_x[eg], weights = agirlik_, family = quasibinomial(), control = glm.control(maxit = 100)))
    if (!fit$converged) stop("Ek ayırt edicilik: model yakınsamadı (", y, ", kat ", k, ")")
    p[!eg] <- predict(fit, newdata = ek_x[!eg], type = "response")
  }
  if (anyNA(p)) stop("Ek ayırt edicilik: katman dışı tahmin eksik (", y, ")")
  p
}
ek_P <- lapply(setNames(ek_sonuc, ek_sonuc), function(y) lapply(ek_sag, function(s) ek_oof(y, s)))
ek_auc <- function(p, y, w) WeightedROC::WeightedAUC(WeightedROC::WeightedROC(p, y, w))
ek_olcu <- function(P, y, a, w) {
  pb <- sum(w * y) / sum(w)
  r <- numeric(0)
  for (m in names(P)) {
    p <- P[[m]]
    br <- sum(w * (y - p)^2) / sum(w)
    lp <- qlogis(p)
    ww <- w / mean(w)
    kk <- suppressWarnings(glm.fit(matrix(1, length(y), 1), y, weights = ww, offset = lp, family = quasibinomial()))$coefficients[[1]]
    ke <- suppressWarnings(glm.fit(cbind(1, lp), y, weights = ww, family = quasibinomial()))$coefficients[[2]]
    ust <- p >= wq(p, w, 0.8)
    r[paste0(c("auc_", "brier_", "brier_olcekli_", "kal_kesisim_", "kal_egim_", "ust5_olay_", "ust5_isaret_"), m)] <-
      c(ek_auc(p, y, w), br, 1 - br / (pb * (1 - pb)), kk, ke, sum(w * y * ust) / sum(w * y), sum(w * ust) / sum(w))
  }
  for (m in setdiff(names(P), "B0")) r[paste0(c("dauc_", "dbrier_", "dbrier_olcekli_", "dust5_olay_"), m)] <- r[paste0(c("auc_", "brier_", "brier_olcekli_", "ust5_olay_"), m)] - r[c("auc_B0", "brier_B0", "brier_olcekli_B0", "ust5_olay_B0")]
  c(r, isaretlenen = sum(w * a) / sum(w), duyarlilik = sum(w * a * y) / sum(w * y), ozgulluk = sum(w * (1 - a) * (1 - y)) / sum(w * (1 - y)),
    ppd = sum(w * a * y) / sum(w * a), npd = sum(w * (1 - a) * (1 - y)) / sum(w * (1 - a)))
}
carpan_ek <- onbellek("boot_carpan_ek", anahtar(hh_tekil, B_boot, ek_tohum, deparse(hane_carpan)), hane_carpan(hh_tekil, B_boot, ek_tohum))
ek_nokta <- lapply(setNames(ek_sonuc, ek_sonuc), function(y) ek_olcu(ek_P[[y]], u[[y]], A, u$w))
ek_boot <- onbellek("ek_deger_boot", anahtar(u$hh, u$w, A, u[, ek_sonuc, with = FALSE], ek_P, carpan_ek, deparse(ek_olcu), deparse(ek_auc), deparse(wq)), {
  rbindlist(lapply(seq_len(B_boot), function(b) {
    m <- carpan_ek[hh_idx, b]
    s <- m > 0L
    ww <- u$w[s] * m[s]
    rbindlist(lapply(ek_sonuc, function(y) as.data.table(as.list(c(b = b, ek_olcu(lapply(ek_P[[y]], `[`, s), u[[y]][s], A[s], ww))))[, sonuc := y]))
  }))
})
# Hücre kuralı: ağırlıksız hücre < 20 ise tahmin verilmez (tarama dört hücresi; en yüksek risk beşte birliğinde olan/olmayan sonuçlular)
ek_hucre <- rbindlist(lapply(ek_sonuc, function(y) {
  yy <- u[[y]]
  ust <- lapply(ek_P[[y]], function(p) p >= wq(p, u$w, 0.8))
  data.table(sonuc = y, tarama_en_kucuk = min(table(factor(A, 0:1), factor(yy, 0:1))),
             ust5_en_kucuk = min(vapply(ust, function(s) min(sum(yy == 1L & s), sum(yy == 1L & !s)), 0L)))
}))
ek_ozet <- rbindlist(lapply(ek_sonuc, function(y) {
  nk <- ek_nokta[[y]]
  bt <- ek_boot[sonuc == y]
  data.table(sonuc = y, olcu_tam = names(nk), tahmin = unname(nk), se = vapply(names(nk), function(k) sd(bt[[k]]), 0),
             alt = vapply(names(nk), function(k) quantile(bt[[k]], 0.025, names = FALSE), 0), ust = vapply(names(nk), function(k) quantile(bt[[k]], 0.975, names = FALSE), 0))
}))
# v1.1 (K113): tek sorunun olabilirlik oranları (LR+ = duyarlılık / (1 − özgüllük), LR− = (1 − duyarlılık) / özgüllük) ve ön test olasılığı
# (sonucun ağırlıklı yaygınlığı); aralıklar aynı hane bootstrap tekrarlarından (ek_boot satırları ve carpan_ek sütunları). ek_olcu ve önbellek anahtarı değişmez.
ek_M <- carpan_ek[hh_idx, , drop = FALSE]
ek_lr <- rbindlist(lapply(ek_sonuc, function(y) {
  nk <- ek_nokta[[y]]
  bt <- ek_boot[sonuc == y][order(b)]
  if (!identical(as.integer(bt$b), seq_len(B_boot))) stop("v1.1: ek_boot tekrar sırası beklenen gibi değil (", y, ")")
  yy <- u[[y]]
  v <- list(onsel = list(nokta = sum(u$w * yy) / sum(u$w), bt = colSums(u$w * yy * ek_M) / colSums(u$w * ek_M)),
            lr_pozitif = list(nokta = nk[["duyarlilik"]] / (1 - nk[["ozgulluk"]]), bt = bt$duyarlilik / (1 - bt$ozgulluk)),
            lr_negatif = list(nokta = (1 - nk[["duyarlilik"]]) / nk[["ozgulluk"]], bt = (1 - bt$duyarlilik) / bt$ozgulluk))
  rbindlist(lapply(names(v), function(k) data.table(sonuc = y, olcu_tam = k, tahmin = v[[k]]$nokta, se = sd(v[[k]]$bt),
                                                    alt = quantile(v[[k]]$bt, 0.025, names = FALSE), ust = quantile(v[[k]]$bt, 0.975, names = FALSE))))
}))
ek_ozet <- rbind(ek_ozet, ek_lr)
ek_ozet[, model := fifelse(grepl("_(B0|B1|B1b)$", olcu_tam), sub("^.*_(B0|B1|B1b)$", "\\1", olcu_tam), "tek_soru")]
ek_ozet[, olcu := sub("_(B0|B1|B1b)$", "", olcu_tam)]
tek_soru_olcu <- c("isaretlenen", "onsel", "duyarlilik", "ozgulluk", "ppd", "npd", "lr_pozitif", "lr_negatif")
# v1.1 (K113): aralığın anlamı etikette; model ölçüleri uyumlanmış modellere koşullu, tek soru ölçüleri doğrudan soruyla
ek_ozet[, aralik_turu := fifelse(olcu %chin% tek_soru_olcu, sprintf("95%% CI (household bootstrap, %d replicates; single question)", B_boot),
                                 sprintf("95%% CI (household bootstrap, %d replicates; conditional on the fitted models, out-of-fold predictions held fixed)", B_boot))]
# v1.1 (K113): işaretlenen oran = şiddetli çiğneme güçlüğünün ana yaygınlığı; değer ve aralık ana yaygınlıkla aynı (survey, logit aralığı)
betim_aralik <- "95% CI (survey-weighted proportion, logit; as for the descriptive prevalence estimates)"
ek_ozet[olcu == "isaretlenen", `:=`(tahmin = say$yayginlik$cig_ciddi$yuzde / 100, se = NA_real_, alt = say$yayginlik$cig_ciddi$alt / 100, ust = say$yayginlik$cig_ciddi$ust / 100,
                                    aralik_turu = betim_aralik)]
# v1.1 (K128): ön test olasılığı (sonucun ağırlıklı yaygınlığı) ve öngörü değerleri (maruz grupta sonucun, maruz olmayanlarda sonucun yokluğunun
# ağırlıklı yaygınlığı) betimleyici yaygınlıklardır: değer ve aralık ana yaygınlıklarla aynı yöntemle (oran_ga: svyciprop, logit; aynı tasarım).
# Aile bakımında yayginliklar.csv'deki değerlerle aynı. Duyarlılık, özgüllük ve LR'ler hane bootstrap'ında kalır.
betim_tasarim <- svydesign(ids = ~hh, weights = ~w, data = u)
betim_olcu <- c("isaretlenen", "onsel", "ppd", "npd")
for (y in ek_sonuc) {
  bt_ <- list(onsel = oran_ga(as.formula(paste0("~", y)), betim_tasarim),
              ppd = oran_ga(as.formula(paste0("~", y)), subset(betim_tasarim, cig_ciddi == 1L)),
              npd = oran_ga(as.formula(paste0("~I(1L - ", y, ")")), subset(betim_tasarim, cig_ciddi == 0L)))
  for (k in names(bt_)) ek_ozet[sonuc == y & olcu == k, `:=`(tahmin = bt_[[k]]$tahmin / 100, se = bt_[[k]]$se / 100, alt = bt_[[k]]$alt / 100, ust = bt_[[k]]$ust / 100, aralik_turu = betim_aralik)]
}
ek_ozet <- merge(ek_ozet, ek_hucre, by = "sonuc", sort = FALSE)
ek_ozet[olcu %chin% setdiff(tek_soru_olcu, "isaretlenen") & tarama_en_kucuk < 20L, c("tahmin", "se", "alt", "ust") := NA_real_]
ek_ozet[(startsWith(olcu, "ust5_") | olcu == "dust5_olay") & ust5_en_kucuk < 20L, c("tahmin", "se", "alt", "ust") := NA_real_]
ek_ozet[, c("tarama_en_kucuk", "ust5_en_kucuk") := NULL]
fwrite(ek_ozet[!olcu %chin% tek_soru_olcu, .(sonuc, model, olcu, tahmin, se, alt, ust, aralik_turu)], "Results/ek_ayirt_edicilik.csv")
tarama_yaz <- ek_ozet[olcu %chin% tek_soru_olcu, .(sonuc, olcu, tahmin, se, alt, ust, aralik_turu)]
tarama_yaz <- merge(tarama_yaz, ek_hucre[, .(sonuc, en_kucuk_hucre_20_ve_uzeri = tarama_en_kucuk >= 20L)], by = "sonuc", sort = FALSE)
fwrite(tarama_yaz, "Results/Supplementary/tarama_ozellikleri.csv")
des_ek <- update(des, cig4f = factor(cig4, levels = 1:4))
ek_wald <- rbindlist(lapply(ek_sonuc, function(y) {
  f1 <- svyglm(stats::as.formula(paste(y, "~", ek_sag[["B1"]])), design = des_ek, family = quasibinomial())
  b1 <- coef(f1)[["cig_ciddi"]]
  s1 <- SE(f1)[["cig_ciddi"]]
  t1 <- regTermTest(f1, ~cig_ciddi, method = "Wald")
  f2 <- svyglm(stats::as.formula(paste(y, "~", ek_sag[["B1b"]])), design = des_ek, family = quasibinomial())
  k2 <- paste0("cig4f", 2:4)
  b2 <- coef(f2)[k2]
  s2 <- SE(f2)[k2]
  t2 <- regTermTest(f2, ~cig4f, method = "Wald")
  rbind(data.table(sonuc = y, model = "B1", terim = "cig_ciddi", OR = exp(b1), alt = exp(b1 - 1.959964 * s1), ust = exp(b1 + 1.959964 * s1),
                   F = as.numeric(t1$Ftest), sd_pay = as.numeric(t1$df), sd_payda = as.numeric(t1$ddf), p = as.numeric(t1$p)),
        data.table(sonuc = y, model = "B1b", terim = k2, OR = unname(exp(b2)), alt = unname(exp(b2 - 1.959964 * s2)), ust = unname(exp(b2 + 1.959964 * s2)),
                   F = as.numeric(t2$Ftest), sd_pay = as.numeric(t2$df), sd_payda = as.numeric(t2$ddf), p = as.numeric(t2$p)))
}))
fwrite(ek_wald, "Results/Supplementary/ek_deger_wald.csv")
roc_izgara <- seq(0, 1, by = 0.01)
roc_veri <- rbindlist(lapply(ek_sonuc, function(y) rbindlist(lapply(c("B0", "B1"), function(m) {
  r <- WeightedROC::WeightedROC(ek_P[[y]][[m]], u[[y]], u$w)
  o <- order(r$FPR, r$TPR)
  data.table(sonuc = y, model = m, fpr = roc_izgara, tpr = stats::approx(r$FPR[o], r$TPR[o], xout = roc_izgara, ties = max)$y)
}))))
fwrite(roc_veri, file.path(fv_dir, "figS_roc.csv"))
ek_kisi <- data.table(hh = u$hh, w = u$w, w_norm = w_norm, kat = katlar, cig_ciddi = A)
for (y in ek_sonuc) {
  ek_kisi[[y]] <- u[[y]]
  for (m in names(ek_sag)) ek_kisi[[paste0("p_", m, "_", y)]] <- ek_P[[y]][[m]]
}
arrow::write_parquet(ek_kisi, file.path(veri_dir, "ek_deger_tahminleri.parquet"))
arrow::write_parquet(data.table(hh = hh_tekil, setnames(as.data.table(carpan_ek), sprintf("b%04d", seq_len(B_boot)))), file.path(veri_dir, "ek_deger_carpan.parquet"))
ek_l <- function(x) as.list(x[, .(tahmin, se, alt, ust)])
say$ek_deger <- list(
  tohum = ek_tohum, B = B_boot, kat = V_kat, aralik_turu = ek_ozet[model != "tek_soru", aralik_turu[1]],
  aralik_turu_tek_soru = ek_ozet[model == "tek_soru" & !olcu %chin% betim_olcu, aralik_turu[1]],
  aralik_turu_isaretlenen = ek_ozet[olcu == "isaretlenen", aralik_turu[1]],
  betimleyici_olculer = betim_olcu,
  modeller = list(B0 = "age (natural spline, 3 df), sex, number of conditions, locomotor, cognitive, psychological and sensory limitations",
                  B1 = "B0 + severe chewing difficulty", B1b = "B0 + four levels of chewing difficulty"),
  sonuclar = setNames(lapply(ek_sonuc, function(y) {
    x <- ek_ozet[sonuc == y]
    list(olcu = setNames(lapply(seq_len(nrow(x)), function(i) ek_l(x[i])), x$olcu_tam),
         wald = setNames(lapply(seq_len(nrow(ek_wald[sonuc == y])), function(i) as.list(ek_wald[sonuc == y][i, .(model, OR, alt, ust, F, sd_pay, sd_payda, p)])), ek_wald[sonuc == y, paste(model, terim, sep = "_")]),
         hucre_20_ve_uzeri = list(tarama = ek_hucre[sonuc == y, tarama_en_kucuk >= 20L], ust5 = ek_hucre[sonuc == y, ust5_en_kucuk >= 20L]))
  }), ek_sonuc))
ilerleme(sprintf("Ek ayırt edicilik: bakim_aile AUC B0 %.3f B1 %.3f (ΔAUC %.4f, %.4f–%.4f); karsilanmamis_adl_b AUC B0 %.3f B1 %.3f (ΔAUC %.4f, %.4f–%.4f)",
                 ek_nokta$bakim_aile[["auc_B0"]], ek_nokta$bakim_aile[["auc_B1"]], ek_nokta$bakim_aile[["dauc_B1"]], ek_ozet[sonuc == "bakim_aile" & olcu_tam == "dauc_B1", alt], ek_ozet[sonuc == "bakim_aile" & olcu_tam == "dauc_B1", ust],
                 ek_nokta$karsilanmamis_adl_b[["auc_B0"]], ek_nokta$karsilanmamis_adl_b[["auc_B1"]], ek_nokta$karsilanmamis_adl_b[["dauc_B1"]],
                 ek_ozet[sonuc == "karsilanmamis_adl_b" & olcu_tam == "dauc_B1", alt], ek_ozet[sonuc == "karsilanmamis_adl_b" & olcu_tam == "dauc_B1", ust]))
sure_ekle("v1.1: ek ayırt edicilik", t0)

# ---- Çıktılar: sonuç dosyaları ve JSON (Model 2'nin mevcut anahtarlarına dokunulmaz) ----
if_karsi_tab <- rbindlist(if_karsi)
if_karsi_tab[, `:=`(se_orani = se_yeni / se_eski, sifir_durumu_degisti = sifir_eski != sifir_yeni)]
fwrite(if_karsi_tab, "Results/denetim/if_varyans_karsilastirma.csv")
fig3_sonuc <- list(care = c("bakim_aile", "karsilanmamis_adl_b", "karsilanmamis_iadl"), services = c("dis12", "bb_temas4", "rehab12"),
                   diet = c("meyve_gunluk", "sebze_gunluk", "ms_hicbiri_gunluk", "kirmizi_et_4", "bki_dusuk"), wellbeing = "who5_dusuk")
fig3_veri <- rbindlist(lapply(names(fig3_sonuc), function(bl) rbindlist(lapply(seq_along(fig3_sonuc[[bl]]), function(i) {
  y <- fig3_sonuc[[bl]][i]
  f2 <- tmle_m2[[y]]
  a2 <- if (y %chin% sonuc_birincil) c(boot_tani[sonuc == y & buyukluk == "ATE", yuzdelik_alt], boot_tani[sonuc == y & buyukluk == "ATE", yuzdelik_ust]) else f2$ATE_ci
  a1 <- m1_aralik(y, "ATE")
  tur <- function(m) if (y %chin% sonuc_birincil && (m == "Model 2" || m1_boot_tamam)) "95% CI (bootstrap)" else "95% CI (influence function)"
  rbind(data.table(sonuc = y, blok = bl, sira = i, model = "Model 1", tahmin = 100 * tmle_m1[[y]]$ATE, alt = 100 * a1[["alt"]], ust = 100 * a1[["ust"]], aralik_turu = tur("Model 1"), birincil = y %chin% sonuc_birincil),
        data.table(sonuc = y, blok = bl, sira = i, model = "Model 2", tahmin = 100 * f2$ATE, alt = 100 * a2[1], ust = 100 * a2[2], aralik_turu = tur("Model 2"), birincil = y %chin% sonuc_birincil))
}))))
fwrite(fig3_veri, file.path(fv_dir, "fig3_model_risk_farki.csv"))
tuketim <- diyet_dagilim[as.character(cig4) %chin% as.character(1:4), .(gosterge, cig4 = as.integer(as.character(cig4)), n, olay, tahmin, alt, ust)]
tuketim[, gizli := olay < 20L | (n - olay) < 20L]
tuketim[gizli == TRUE, c("tahmin", "alt", "ust") := NA_real_]
fwrite(tuketim[, .(gosterge, cig4, tahmin, alt, ust, gizli)], file.path(fv_dir, "figS_tuketim.csv"))
tmle_sonuclari_r1 <- rbind(tmle_sonuclari_m1, tmle_sonuclari_m2ek)
boot_satir_m1 <- if (m1_boot_tamam) rbindlist(lapply(sonuc_birincil, function(y) rbindlist(lapply(c("ATE", "ATT", "RR"), function(bk) {
  v <- boot_tmle_m1[[paste0(y, "_", bk)]]
  data.table(model = "Model 1", sonuc = y, kestirici = "TMLE (household bootstrap)", buyukluk = bk, tahmin = tmle_m1[[y]][[bk]], se = sd(v), aralik_turu = "95% CI (bootstrap)",
             alt = unname(quantile(v, 0.025)), ust = unname(quantile(v, 0.975)))
})))) else NULL
glm_satir_r1 <- rbindlist(lapply(sonuc_r1_ek, function(y) {
  gb <- glm_boot_r1[sonuc == y]
  rbindlist(lapply(c("ATE", "ATT"), function(b) data.table(model = "Model 2", sonuc = y, kestirici = "GLM (marginal standardization)", buyukluk = b, tahmin = glm_nokta_r1[[y]][[b]], se = sd(gb[[b]]),
                                                           aralik_turu = "95% CI (bootstrap)", alt = unname(quantile(gb[[b]], 0.025)), ust = unname(quantile(gb[[b]], 0.975)))))
}))
r1_tmle_yaz <- rbind(tmle_sonuclari_r1, boot_satir_m1, glm_satir_r1)
r1_tmle_yaz <- merge(r1_tmle_yaz, rbind(olay_tablo[, .(sonuc, n, olay)], olay_r1_yaz[, .(sonuc, n, olay)]), by = "sonuc", sort = FALSE)
say_tmle_l <- function(dt) lapply(split(dt, by = c("sonuc", "buyukluk")), function(x) as.list(x[, .(tahmin, se, alt, ust, aralik_turu)]))
say$sonuc_ek <- list(olay = lapply(split(olay_r1_yaz, by = "sonuc"), function(x) as.list(x[, !"sonuc"])), bki_eksik = as.list(bki_eksik_yaz),
                     not = "karsilanmamis_adl_b: unweighted event counts not reported (difference from the earlier definition would reveal fewer than 20 persons)")
say$model1 <- list(
  kume = "age (single years; natural spline in regression learners), sex, education, income quintile, marital status, living alone, SGK coverage, region",
  tmle = say_tmle_l(tmle_sonuclari_m1),
  bootstrap_durum = if (m1_boot_tamam) "tamam" else sprintf("eksik (%d/%d)", B_tmle - length(eksik_m1), B_tmle),
  tmle_bootstrap = lapply(setNames(sonuc_birincil, sonuc_birincil), function(y) {
    ozet <- function(v) {
      bt <- boot_tani_m1[sonuc == y & buyukluk == v]
      list(tahmin = tmle_m1[[y]][[v]], alt = bt$yuzdelik_alt, ust = bt$yuzdelik_ust, se = bt$se, aralik_turu = if (m1_boot_tamam) "95% CI (bootstrap)" else "95% CI (influence function; bootstrap pending)",
           sapma = bt$sapma, bc_alt = bt$bc_alt, bc_ust = bt$bc_ust)
    }
    list(ATE = ozet("ATE"), ATT = ozet("ATT"), RR = ozet("RR"), B = if (m1_boot_tamam) B_tmle else 0L,
         if_bootstrap_se_orani_ATE = if (m1_boot_tamam) tmle_m1[[y]]$ATE_se / sd(boot_tmle_m1[[paste0(y, "_ATE")]]) else NA_real_,
         if_bootstrap_se_orani_ATT = if (m1_boot_tamam) tmle_m1[[y]]$ATT_se / sd(boot_tmle_m1[[paste0(y, "_ATT")]]) else NA_real_)
  }),
  evalue = lapply(split(evalue_m1[, !"model"], by = "sonuc"), as.list),
  kurulum = list(V = V_kat, gbound = gbound, g_auc = g_auc_m1, pozitiflik = lapply(split(poz_gizli_m1, by = "grup"), as.list), gbound_duyarlilik_gerekli = gbound_duyarlilik_gerekli_m1,
                 ess = as.list(ess_m1), g_sl_agirlik = as.list(setNames(g_m1$coef, names(g_m1$coef)))),
  tmle_tani = lapply(split(tmle_tani_m1[, .(sonuc, ATE_baslangic, ATE_tmle, ATT_baslangic, ATT_tmle)], by = "sonuc"), function(x) as.list(x[, !"sonuc"])))
say$model2_ek <- list(tmle = say_tmle_l(tmle_sonuclari_m2ek), ess = as.list(ess_m2),
                      glm = lapply(setNames(sonuc_r1_ek, sonuc_r1_ek), function(y) list(ATE = glm_nokta_r1[[y]][["ATE"]], ATE_alt = quantile(glm_boot_r1[sonuc == y, ATE], 0.025, names = FALSE),
                                                                                       ATE_ust = quantile(glm_boot_r1[sonuc == y, ATE], 0.975, names = FALSE), ATT = glm_nokta_r1[[y]][["ATT"]],
                                                                                       ATT_alt = quantile(glm_boot_r1[sonuc == y, ATT], 0.025, names = FALSE), ATT_ust = quantile(glm_boot_r1[sonuc == y, ATT], 0.975, names = FALSE))),
                      tmle_tani = lapply(setNames(sonuc_r1_ek, sonuc_r1_ek), function(y) { f <- tmle_m2_ek[[y]]; list(ATE_baslangic = sum(w_norm * (f$Q1 - f$Q0)) / sum(w_norm), ATE_tmle = f$ATE) }))
ilerleme(sprintf("v1.1: Model 1 ve Model 2 ATE (yp): %s", paste(vapply(c(sonuc_birincil, sonuc_r1_ek), function(y) sprintf("%s %.1f / %.1f", y, 100 * tmle_m1[[y]]$ATE, 100 * tmle_m2[[y]]$ATE), ""), collapse = "; ")))
if (!is.null(r1_rs)) assign(".Random.seed", r1_rs, envir = .GlobalEnv)
