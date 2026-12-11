t_bas <- Sys.time()
options(stringsAsFactors = FALSE, warn = 1, width = 160)
if (!file.exists("Codes/analiz.R")) stop("analiz.R proje kökünden çalıştırılmalı: Rscript Codes/analiz.R")
suppressPackageStartupMessages({
  library(data.table)
  library(survey)
  library(splines)
  library(jsonlite)
  library(digest)
  library(SuperLearner)
  library(tmle)
  library(glmnet)
  library(gam)
  library(earth)
  library(ranger)
  library(xgboost)
  library(EValue)
})
veri_dir <- "R_Data ve Python Data"
onb_dir <- file.path(veri_dir, "onbellek")
fv_dir <- file.path(veri_dir, "figur_verileri")
for (k in c(onb_dir, fv_dir, file.path(veri_dir, "kilavuz"), "Results/Supplementary", "Results/denetim", "Results/log", "Figures/Supplementary", "Figures/tasarim_adaylari")) dir.create(k, recursive = TRUE, showWarnings = FALSE)
source("Codes/r_yardimci.R", encoding = "UTF-8")
source("Codes/r_kilavuz.R", encoding = "UTF-8")
source("Codes/r_degiskenler.R", encoding = "UTF-8")
source("Codes/r_sl.R", encoding = "UTF-8")
source("Codes/r_if.R", encoding = "UTF-8")
source("Codes/r_boot.R", encoding = "UTF-8")
kosu_kimlik <- format(t_bas, "%Y-%m-%d %H:%M")
log_baglanti <- file(file.path("Results", "log", "analiz_log.txt"), open = "wt", encoding = "UTF-8")
sink(log_baglanti, split = TRUE)
sink(log_baglanti, type = "message")
on.exit({ sink(type = "message"); sink() }, add = TRUE)
ilerleme(paste("Koşu başladı:", kosu_kimlik))
py <- Sys.getenv("PY_YORUMLAYICI", "python")
iplik <- as.integer(Sys.getenv("ANALIZ_ISCI", "14"))  # paralel işçi ve grf iş parçacığı; önbellekli koşuda sonuçları değiştirmez (önbellek anahtarlarında yok)
if (is.na(iplik) || iplik < 1L || iplik > 14L) stop("ANALIZ_ISCI 1 ile 14 arasında olmalı")
ilerleme(sprintf("İşçi sayısı: %d", iplik))
cf_calistir <- FALSE  # v1.1 (K100): causal forest ve RATE çıktı setinden çıkarıldı; kod korunur, v1.0 çıktıları Results/_arsiv_R0/ altında
if (cf_calistir) suppressPackageStartupMessages(library(grf))  # v1.1 (K110): grf yalnız bayrak açıkken yüklenir
tohum_genel <- 20261124L
set.seed(tohum_genel)
say <- list(kosu = list(baslangic = kosu_kimlik))
etk <- fromJSON("Codes/etiketler.json", simplifyVector = FALSE)

t0 <- Sys.time()
ham <- "TSA2025_MIKROVERI.csv"
md5_beklenen <- "391612c0926769ad0f7380be0baf409c"
md5_ham <- if (file.exists(ham)) unname(tools::md5sum(ham)) else NA_character_
rds_yol <- file.path(veri_dir, "tsa2025.rds")
bilgi_yol <- file.path(veri_dir, "okuma_bilgisi.txt")
if (file.exists(rds_yol) && file.exists(bilgi_yol) && identical(readLines(bilgi_yol, warn = FALSE)[1], paste("md5", md5_ham))) {
  d <- readRDS(rds_yol)
} else {
  t_oku <- Sys.time()
  d <- fread(ham, sep = ";", colClasses = "character", encoding = "UTF-8", na.strings = c("", "NA"))
  sn_oku <- as.numeric(difftime(Sys.time(), t_oku, units = "secs"))
  saveRDS(d, rds_yol)
  arrow::write_parquet(d, file.path(veri_dir, "tsa2025.parquet"))
  writeLines(c(paste("md5", md5_ham), paste("okuma_saniye", round(sn_oku, 2)), paste("okuma_zamani", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
               "çağrı: data.table::fread(sep = \";\", colClasses = \"character\", encoding = \"UTF-8\", na.strings = c(\"\", \"NA\"))"), bilgi_yol)
}
kilavuz_tr <- file.path(veri_dir, "kilavuz", "kilavuz_tr.txt")
kilavuz_en <- file.path(veri_dir, "kilavuz", "kilavuz_en.txt")
if (!file.exists(kilavuz_tr) || !file.exists(kilavuz_en)) system2(py, c("-I", shQuote(normalizePath("Codes/kilavuz_metin.py"))))
sure_ekle("okuma", t0)

t0 <- Sys.time()
dogrulama <- list()
kontrol <- function(ad, beklenen, bulunan, kaynak = "talimat Bölüm 0", kapi = TRUE) {
  dogrulama[[length(dogrulama) + 1L]] <<- data.table(buyukluk = ad, beklenen = as.character(beklenen), bulunan = as.character(bulunan),
                                                     fark = if (is.numeric(beklenen) && is.numeric(bulunan)) as.character(bulunan - beklenen) else ifelse(identical(as.character(beklenen), as.character(bulunan)), "0", "farklı"),
                                                     tuttu = isTRUE(all.equal(beklenen, bulunan)) || identical(as.character(beklenen), as.character(bulunan)),
                                                     kaynak = kaynak, kapi = kapi)
}
d[, `:=`(w_ = as.numeric(FERTFAKTOR), yas_ = as.integer(YAS))]
e65 <- d[yas_ >= 65L]
kontrol("CSV md5", md5_beklenen, md5_ham)
kontrol("Veri satırı", 27551L, nrow(d))
kontrol("Sütun", 285L, ncol(d) - 2L)
kontrol("15+", 21384L, d[yas_ >= 15L, .N])
kontrol("65+ (analiz evreni)", 3295L, nrow(e65))
kontrol("65+ hane sayısı (HANE)", 2467L, uniqueN(e65$HANE))
kontrol("65+ FERTFAKTOR toplamı (yuvarlanmış)", 9432119, round(sum(e65$w_)))
for (k in 1:4) kontrol(paste0("CIGNEME = ", k, " (65+)"), c(1838L, 893L, 433L, 131L)[k], e65[CIGNEME == as.character(k), .N])
kontrol("Ciddi çiğneme güçlüğü (CIGNEME 3 veya 4)", 564L, e65[CIGNEME %chin% c("3", "4"), .N])
kontrol("Ciddi çiğneme güçlüğü, ağırlıklı % (1 ondalık)", 16.6, round(100 * e65[CIGNEME %chin% c("3", "4"), sum(w_)] / sum(e65$w_), 1))
for (k in c("1.134", "1.135", "12")) kontrol(paste0("UCRETSIZ_BAKIM_ALMA = \"", k, "\""), c("1.134" = 428L, "1.135" = 34L, "12" = 2833L)[[k]], e65[UCRETSIZ_BAKIM_ALMA == k, .N])
kontrol("Aile bakımı alan (1.134 + 1.135)", 462L, e65[UCRETSIZ_BAKIM_ALMA %chin% c("1.134", "1.135"), .N])
kontrol("Ciddi çiğneme güçlüğü ve aile bakımı alan", 168L, e65[CIGNEME %chin% c("3", "4") & UCRETSIZ_BAKIM_ALMA %chin% c("1.134", "1.135"), .N])
for (k in c("1", "2", "5", "15")) kontrol(paste0("DIS_HEK_HIZALMAZAMAN = ", k), c("1" = 506L, "2" = 517L, "5" = 2104L, "15" = 168L)[[k]], e65[DIS_HEK_HIZALMAZAMAN == k, .N])
kontrol("Son 12 ayda diş hekimi (1 veya 2)", 1023L, e65[DIS_HEK_HIZALMAZAMAN %chin% c("1", "2"), .N])
kontrol("Ciddi çiğneme güçlüğü ve son 12 ayda diş hekimi", 130L, e65[CIGNEME %chin% c("3", "4") & DIS_HEK_HIZALMAZAMAN %chin% c("1", "2"), .N])
kontrol("Ciddi çiğneme güçlüğü ve son 12 ayda diş hekimi yok", 434L, e65[CIGNEME %chin% c("3", "4") & DIS_HEK_HIZALMAZAMAN %chin% c("5", "15"), .N])
kontrol("Ciddi çiğneme güçlüğü ve son 12 ayda diş hekimi yok, ağırlıklı kişi", 1201992, round(e65[CIGNEME %chin% c("3", "4") & DIS_HEK_HIZALMAZAMAN %chin% c("5", "15"), sum(w_)]))
kontrol("FAZLAYARDIMALMA_KISSLBAKM_R boş", 2593L, e65[is.na(FAZLAYARDIMALMA_KISSLBAKM_R), .N])
kontrol("FAZLAYARDIMALMA_KISSLBAKM_R = 1", 352L, e65[FAZLAYARDIMALMA_KISSLBAKM_R == "1", .N])
kontrol("FAZLAYARDIMALMA_KISSLBAKM_R = 2", 350L, e65[FAZLAYARDIMALMA_KISSLBAKM_R == "2", .N])
kontrol("PROFESYONEL_BAKIM_ALMA = 1", 94L, e65[PROFESYONEL_BAKIM_ALMA == "1", .N])
for (k in 1:5) kontrol(paste0("DIS_DURUM = ", k), c(35L, 987L, 1435L, 721L, 117L)[k], e65[DIS_DURUM == as.character(k), .N])
kontrol("HHB = 1 (tek kişilik hane)", 670L, e65[HHB == "1", .N])
kontrol("65+'da BOY eksik", 0L, e65[is.na(BOY), .N])
kontrol("65+'da KILO eksik", 0L, e65[is.na(KILO), .N])
kontrol("65+'da HANE_GELIR_GRUP eksik", 0L, e65[is.na(HANE_GELIR_GRUP), .N])
kontrol("FERTFAKTOR eksik (bütün dosya)", 0L, sum(is.na(d$w_)), kaynak = "analist", kapi = FALSE)
kontrol("FERTFAKTOR ≤ 0 (bütün dosya)", 0L, sum(d$w_ <= 0, na.rm = TRUE), kaynak = "analist", kapi = FALSE)
kontrol("FERTFAKTOR hane içinde sabit olmayan hane", 0L, d[, uniqueN(w_), by = HANE][V1 > 1L, .N], kaynak = "analist", kapi = FALSE)
kontrol("FERTFAKTOR'da virgül karakteri", 0L, sum(grepl(",", d$FERTFAKTOR)), kaynak = "analist", kapi = FALSE)
yg_beklenen <- ifelse(e65$yas_ <= 74L, "'65-74", "'75+")
kontrol("YAS_GRUBU ile YAS'tan kurulan yaş grubu uyuşmayan (65+)", 0L, sum(e65$YAS_GRUBU != yg_beklenen), kaynak = "analist", kapi = FALSE)
kontrol("65+'da ADL güçlüğü yokken FAZLAYARDIMALMA dolu", 0L, e65[rowSums(sapply(adl_maddeleri, function(v) as.integer(get(v)) >= 2L)) == 0L & !is.na(FAZLAYARDIMALMA_KISSLBAKM_R), .N], kaynak = "analist", kapi = FALSE)
kontrol("65+'da ADL güçlüğü varken FAZLAYARDIMALMA boş", 0L, e65[rowSums(sapply(adl_maddeleri, function(v) as.integer(get(v)) >= 2L)) > 0L & is.na(FAZLAYARDIMALMA_KISSLBAKM_R), .N], kaynak = "analist", kapi = FALSE)
kontrol("65+'da IADL güçlüğü yokken FAZLAYARD_HNEHALKIFALIYET dolu", 0L, e65[rowSums(sapply(iadl_maddeleri, function(v) as.integer(get(v)) >= 2L)) == 0L & !is.na(FAZLAYARD_HNEHALKIFALIYET_R), .N], kaynak = "analist", kapi = FALSE)
kontrol("65+'da IADL güçlüğü varken FAZLAYARD_HNEHALKIFALIYET boş", 0L, e65[rowSums(sapply(iadl_maddeleri, function(v) as.integer(get(v)) >= 2L)) > 0L & is.na(FAZLAYARD_HNEHALKIFALIYET_R), .N], kaynak = "analist", kapi = FALSE)
dogrulama <- rbindlist(dogrulama)
fwrite(dogrulama, "Results/dogrulama_kontrolleri.csv")
say$dogrulama <- list(kapi_sayisi = dogrulama[kapi == TRUE, .N], kapi_tutan = dogrulama[kapi == TRUE & tuttu == TRUE, .N],
                      analist_sayisi = dogrulama[kapi == FALSE, .N], analist_tutan = dogrulama[kapi == FALSE & tuttu == TRUE, .N])
if (dogrulama[kapi == TRUE & tuttu == FALSE, .N] > 0L) {
  print(dogrulama[kapi == TRUE & tuttu == FALSE])
  stop("Doğrulama kapısı: talimat Bölüm 0'daki sayılardan en az biri tutmadı. Analiz durduruldu (Results/dogrulama_kontrolleri.csv).")
}
agirlik_ozeti <- data.table(kapsam = c("bütün dosya", "65+"), n = c(nrow(d), nrow(e65)),
                            en_kucuk = c(min(d$w_), min(e65$w_)), ceyrek1 = c(quantile(d$w_, 0.25), quantile(e65$w_, 0.25)), medyan = c(median(d$w_), median(e65$w_)),
                            ortalama = c(mean(d$w_), mean(e65$w_)), ceyrek3 = c(quantile(d$w_, 0.75), quantile(e65$w_, 0.75)), en_buyuk = c(max(d$w_), max(e65$w_)),
                            toplam = c(sum(d$w_), sum(e65$w_)), kish_deff = c(1 + var(d$w_) / mean(d$w_)^2, 1 + var(e65$w_) / mean(e65$w_)^2))
fwrite(agirlik_ozeti, "Results/denetim/agirlik_ozeti.csv")
say$agirlik <- as.list(agirlik_ozeti[kapsam == "65+", .(en_kucuk, medyan, en_buyuk, toplam, kish_deff)])
ilerleme(sprintf("Doğrulama kapısı: %d/%d tuttu; analist kontrolleri %d/%d", say$dogrulama$kapi_tutan, say$dogrulama$kapi_sayisi, say$dogrulama$analist_tutan, say$dogrulama$analist_sayisi))
sure_ekle("doğrulama kapısı", t0)

t0 <- Sys.time()
atlama <- list(
  FAZLAYARDIMALMA_KISSLBAKM_R = list(kural = "beş ADL maddesinin hepsi 1 (zorluk çekmiyor) ise sorulmaz", kural_en = "Not asked if all five personal care items were coded 1 (no difficulty)", kosul = function(x) rowSums(sapply(adl_maddeleri, function(v) as.integer(x[[v]]) >= 2L)) == 0L),
  FAZLAYARD_HNEHALKIFALIYET_R = list(kural = "yedi IADL maddesinin hepsi 1 ise sorulmaz", kural_en = "Not asked if all seven household activity items were coded 1 (no difficulty)", kosul = function(x) rowSums(sapply(iadl_maddeleri, function(v) as.integer(x[[v]]) >= 2L)) == 0L),
  GORMEDE_ZORLUK = list(kural = "GOZLUK_KULLANMA = 3 (hiç göremiyor) ise sorulmaz", kural_en = "Not asked if GOZLUK_KULLANMA = 3 (cannot see at all)", kosul = function(x) x$GOZLUK_KULLANMA == "3"),
  DUYMA_SESSIZLIK = list(kural = "ISITME_CIHAZI_KULLANMA = 4 (hiç duyamıyor; kılavuzdaki kuralda 3 yazar) ise sorulmaz", kural_en = "Not asked if ISITME_CIHAZI_KULLANMA = 4 (cannot hear at all; the manual states code 3)", kosul = function(x) x$ISITME_CIHAZI_KULLANMA == "4"),
  AILE_PRTS_HEK_HIZALMKERE = list(kural = "AILE_PRTS_HEK_HIZALMDRM 5 veya 15 ise sorulmaz", kural_en = "Not asked if AILE_PRTS_HEK_HIZALMDRM = 5 or 15 (no visit in the past 12 months or never)", kosul = function(x) x$AILE_PRTS_HEK_HIZALMDRM %chin% c("5", "15")),
  UZMAN_HEK_HIZALMA_KERE = list(kural = "UZMAN_HEK_HIZALMADRM 5 veya 15 ise sorulmaz", kural_en = "Not asked if UZMAN_HEK_HIZALMADRM = 5 or 15 (no visit in the past 12 months or never)", kosul = function(x) x$UZMAN_HEK_HIZALMADRM %chin% c("5", "15")),
  PROFESYONEL_BAKIM_ALMA_SAAT = list(kural = "PROFESYONEL_BAKIM_ALMA = 2 ise sorulmaz", kural_en = "Not asked if PROFESYONEL_BAKIM_ALMA = 2 (no professional care)", kosul = function(x) x$PROFESYONEL_BAKIM_ALMA == "2"),
  RESMIOLMYYRD_SAAT = list(kural = "RESMIOLMYYRD_DURUM = 2 ise sorulmaz", kural_en = "Not asked if RESMIOLMYYRD_DURUM = 2 (provides no informal care)", kosul = function(x) x$RESMIOLMYYRD_DURUM == "2"),
  RESMIOLMYYRD_YAKINLIK = list(kural = "RESMIOLMYYRD_DURUM = 2 ise sorulmaz", kural_en = "Not asked if RESMIOLMYYRD_DURUM = 2 (provides no informal care)", kosul = function(x) x$RESMIOLMYYRD_DURUM == "2"))
analiz_ham <- c("HANE", "FERTNO", "FERTFAKTOR", "HHB", "HANE_GELIR_GRUP", "IBBS1_SOZDE", "YAS", "YAS_GRUBU", "CINSIYET", "MEDENI_DURUM", "EGITIM", "TEDAVI_MASRAF_SGK",
                "CIGNEME", "UCRETSIZ_BAKIM_ALMA", "DIS_HEK_HIZALMAZAMAN", "MEYVE_YEMESIKLIK", "SEBZE_SALATA_YEMESIKLIK", "KIRMIZI_ET", "ISLENMIS_ET", "LIMONATA_KOLA",
                "BOY", "KILO", adl_maddeleri, "FAZLAYARDIMALMA_KISSLBAKM_R", iadl_maddeleri, "FAZLAYARD_HNEHALKIFALIYET_R", who5_maddeleri,
                "AILE_PRTS_HEK_HIZALMDRM", "AILE_PRTS_HEK_HIZALMKERE", "UZMAN_HEK_HIZALMADRM", "UZMAN_HEK_HIZALMA_KERE",
                "SON12AY_FIZYOTERAPIST", "SON12AY_FIZIKTEDVUZMAN", "SON12AY_KINEZITERAPIST", "PROFESYONEL_BAKIM_ALMA", "PROFESYONEL_BAKIM_ALMA_SAAT",
                kronik_say_maddeleri, kronik_disi, "DESTEKSIZ_500M_YURUME", "DESTEKSIZ_12_BASAMAK", "HATIRLAMA", "ZEVK_DUYMA", "BUNALIM",
                "GOZLUK_KULLANMA", "GORMEDE_ZORLUK", "ISITME_CIHAZI_KULLANMA", "DUYMA_SESSIZLIK", "ISTAHSIZLIK", "DIS_DURUM",
                "RESMIOLMYYRD_DURUM", "RESMIOLMYYRD_YAKINLIK", "RESMIOLMYYRD_SAAT")
eksik_veri <- rbindlist(lapply(analiz_ham, function(v) {
  bos <- is.na(e65[[v]]) | (v == "EGITIM" & e65[[v]] %chin% "99")
  atl <- if (!is.null(atlama[[v]])) atlama[[v]]$kosul(e65) else rep(FALSE, nrow(e65))
  atl[is.na(atl)] <- FALSE
  data.table(degisken = v, n_65 = nrow(e65), bos_toplam = sum(bos), atlama_ile_bos = sum(bos & atl), gercek_eksik = sum(bos & !atl),
             atlamaya_ragmen_dolu = sum(!bos & atl), gercek_eksik_yuzde = round(100 * sum(bos & !atl) / nrow(e65), 2),
             atlama_kurali = if (!is.null(atlama[[v]])) atlama[[v]]$kural else "", atlama_kurali_en = if (!is.null(atlama[[v]])) atlama[[v]]$kural_en else "")
}))
kucuk_mi <- function(x) !is.na(x) & x > 0 & x < 20
eksik_gizli <- copy(eksik_veri)
eksik_gizli[, tamamlayici := kucuk_mi(atlama_ile_bos) | kucuk_mi(gercek_eksik)]
eksik_gizli[, `:=`(gercek_eksik_yuzde = fifelse(kucuk_mi(gercek_eksik), NA_real_, gercek_eksik_yuzde), bos_toplam = fifelse(tamamlayici | kucuk_mi(bos_toplam), NA_integer_, bos_toplam),
                   atlama_ile_bos = fifelse(kucuk_mi(atlama_ile_bos), NA_integer_, atlama_ile_bos), gercek_eksik = fifelse(kucuk_mi(gercek_eksik), NA_integer_, gercek_eksik),
                   atlamaya_ragmen_dolu = fifelse(kucuk_mi(atlamaya_ragmen_dolu), NA_integer_, atlamaya_ragmen_dolu))]
eksik_gizli[, tamamlayici := NULL]
fwrite(eksik_gizli, "Results/denetim/eksik_veri.csv")
say$eksik <- list(gercek_eksik_degisken = eksik_veri[gercek_eksik > 0L, degisken],
                  en_buyuk_gercek_eksik_yuzde = if (eksik_veri[which.max(gercek_eksik_yuzde), gercek_eksik] >= 20L) max(eksik_veri$gercek_eksik_yuzde) else NA_real_,
                  en_buyuk_gercek_eksik_n_20den_az = eksik_veri[which.max(gercek_eksik_yuzde), gercek_eksik] < 20L)
if (any(eksik_veri$gercek_eksik_yuzde > 5)) stop("Bir analiz değişkeninde gerçek eksik %5'i aşıyor (talimat Bölüm 10): Results/denetim/eksik_veri.csv")
sure_ekle("eksik veri dökümü", t0)

t0 <- Sys.time()
kilavuz_adlari <- c(setdiff(names(d), c("w_", "yas_")), "YAS_GRUP", "HANEHALKI_TIP", "SAGKURUM_TERCIH", "NACE_REV2", "GOZLUKKULLANMA", "ISITMECIHAZIKULLANMA", "TSA_2025_Degisken_Ad", "TSA_2025_Variable_Name", "hane", "id_mikroveri")
kilavuz <- kilavuz_ayristir(kilavuz_tr, analiz_ham, "^TSA_2025_Degisken_Ad", kilavuz_adlari)
kilavuz_e <- kilavuz_ayristir(kilavuz_en, analiz_ham, "^TSA_2025_(Degisken_Ad|Variable)", kilavuz_adlari)
sozluk <- rbindlist(lapply(analiz_ham, function(v) data.table(degisken = v, soru_tr = if (!is.null(kilavuz[[v]])) kilavuz[[v]]$soru else "",
                                                           soru_en = if (!is.null(kilavuz_e[[v]])) kilavuz_e[[v]]$soru else "",
                                                           atlama_kurali_kilavuz = if (!is.null(kilavuz[[v]])) kilavuz[[v]]$kural else "")))
fwrite(sozluk, file.path(veri_dir, "sozluk.csv"))
veri_kodu_esle <- list(DIS_HEK_HIZALMAZAMAN = c("3" = "5"), UZMAN_HEK_HIZALMADRM = c("1" = "3", "2" = "5"), UCRETSIZ_BAKIM_ALMA = c("1134" = "1.134", "1135" = "1.135"))
kodlar <- rbindlist(lapply(analiz_ham, function(v) {
  s <- kilavuz[[v]]$secenek
  se <- kilavuz_e[[v]]$secenek
  if (is.null(s)) return(NULL)
  s <- copy(s)
  s[, etiket_en := if (!is.null(se)) se$etiket[match(kod, se$kod)] else NA_character_]
  s[, veri_kodu := kod]
  if (!is.null(veri_kodu_esle[[v]])) s[kod %chin% names(veri_kodu_esle[[v]]), veri_kodu := unname(veri_kodu_esle[[v]][kod])]
  tab <- table(e65[[v]])
  s[, n_65 := as.integer(ifelse(veri_kodu %chin% names(tab), tab[veri_kodu], 0L))]
  s[, degisken := v]
  ek <- setdiff(names(tab), s$veri_kodu)
  if (length(ek) && length(ek) <= 12L) s <- rbind(s, data.table(kod = NA_character_, etiket = "(kılavuzda yok)", etiket_en = NA_character_, veri_kodu = ek, n_65 = as.integer(tab[ek]), degisken = v))
  s[, .(degisken, kod_kilavuz = kod, veri_kodu, etiket_tr = etiket, etiket_en, n_65)]
}))
fwrite(kodlar, file.path(veri_dir, "kodlar.csv"))
kod_uyumsuz <- kodlar[is.na(kod_kilavuz) | kod_kilavuz != veri_kodu | (n_65 == 0L & !degisken %chin% c(kronik_say_maddeleri, kronik_disi))]
fwrite(kod_uyumsuz, "Results/denetim/kod_uyumsuzluklari.csv")
bant <- kilavuz$HANE_GELIR_GRUP$secenek
bant_tablosu <- bant[, .(bant = as.integer(kod), metin = trimws(substr(etiket, 1, regexpr("TL", etiket, fixed = TRUE) + 1L)))]
bant_tablosu[, alt := as.numeric(sub("^\\s*([0-9]+).*$", "\\1", gsub("\\s", "", sub("TL", "", metin))))]
bant_tablosu[, ust := suppressWarnings(as.numeric(sub("^[0-9]+-([0-9]+).*$", "\\1", gsub("\\s", "", sub("TL", "", metin)))))]
bant_tablosu[grepl("\\+", metin), ust := NA_real_]
if (nrow(bant_tablosu) != 20L || any(is.na(bant_tablosu$alt))) stop("HANE_GELIR_GRUP bantları kılavuzdan okunamadı")
ust_bant_carpan <- 1.25
bant_tablosu[, orta_nokta := ifelse(is.na(ust), alt * ust_bant_carpan, (alt + ust) / 2)]
fwrite(bant_tablosu, "Results/denetim/gelir_bantlari.csv")
hane_gelir <- esdeger_gelir_kur(d, bant_tablosu, ust_bant_carpan)
kontrol_hane <- hane_gelir[HANE %chin% unique(e65$HANE), .(hane = .N, kayit_hhb_farkli = sum(kayit != HHB), gelir_hane_ici_farkli = sum(gelir_tekil > 1L))]
fwrite(kontrol_hane, "Results/denetim/hane_bilesimi_kontrol.csv")
say$hane_bilesimi <- as.list(kontrol_hane)
u <- degisken_kur(d, hane_gelir, 65L)
gelir_kesim <- attr(u, "gelir_kesim")
if (nrow(u) != 3295L) stop("Analiz evreni 3295 değil")
gelir5_ozet <- u[, .(n = .N, agirlikli_pay = sum(w) / sum(u$w), alt = min(esdeger_gelir), ust = max(esdeger_gelir)), keyby = gelir5]
fwrite(gelir5_ozet, "Results/denetim/gelir_besdebirlikleri.csv")
olcek_hhb <- hane_gelir[, .(HANE, kayit, HHB, eksik_fert = pmax(HHB - kayit, 0L), oecd_hhb = oecd + 0.5 * pmax(HHB - kayit, 0L), orta)]
olcek_hhb[, esdeger_hhb := orta / oecd_hhb]
u_hhb <- merge(u[, .(HANE, w, gelir5)], olcek_hhb[, .(HANE, kayit, HHB, eksik_fert, esdeger_hhb)], by = "HANE", sort = FALSE)
kesim_hhb <- wq(u_hhb$esdeger_hhb, u_hhb$w, c(0.2, 0.4, 0.6, 0.8))
u_hhb[, gelir5_hhb := findInterval(esdeger_hhb, kesim_hhb, left.open = TRUE) + 1L]
u_hhb[, fark := gelir5_hhb - as.integer(as.character(gelir5))]
olcek_ozet <- data.table(hane_kayit_hhb_farkli = uniqueN(u_hhb[kayit != HHB, HANE]), hane_kayit_hhb_eksik = uniqueN(u_hhb[kayit < HHB, HANE]), hane_kayit_hhb_fazla = uniqueN(u_hhb[kayit > HHB, HANE]),
                         kisi_65_bu_hanelerde = u_hhb[kayit != HHB, .N], kisi_65_besdebirligi_degisen = u_hhb[fark != 0L, .N],
                         kisi_65_degisen_bu_hanelerde = u_hhb[fark != 0L & kayit != HHB, .N], kisi_65_bir_alt = u_hhb[fark == -1L, .N], kisi_65_bir_ust = u_hhb[fark == 1L, .N],
                         kisi_65_iki_ve_fazla = u_hhb[abs(fark) >= 2L, .N], agirlikli_pay_degisen = u_hhb[fark != 0L, sum(w)] / sum(u_hhb$w),
                         kesimler_kayit = paste(round(gelir_kesim), collapse = " / "), kesimler_hhb = paste(round(kesim_hhb), collapse = " / "))
saveRDS(olcek_ozet, file.path(veri_dir, "olcek_hhb_karsilastirma_tam.rds"))
olcek_kisi <- grep("^kisi_", names(olcek_ozet), value = TRUE)
olcek_ozet[, (olcek_kisi) := lapply(.SD, function(x) ifelse(x < 20L, NA_integer_, x)), .SDcols = olcek_kisi]
if (olcek_ozet[, anyNA(c(kisi_65_bir_alt, kisi_65_bir_ust, kisi_65_iki_ve_fazla))]) olcek_ozet[, `:=`(kisi_65_bir_alt = NA_integer_, kisi_65_bir_ust = NA_integer_, kisi_65_iki_ve_fazla = NA_integer_)]
fwrite(olcek_ozet, "Results/denetim/olcek_hhb_karsilastirma.csv")
say$olcek_hhb <- as.list(olcek_ozet)
ilerleme(sprintf("HHB ölçeği karşılaştırması: beşte birliği değişen 65+ kişi %s (bu hanelerdeki 65+ kişi %s)", olcek_ozet$kisi_65_besdebirligi_degisen, olcek_ozet$kisi_65_bu_hanelerde))
kronik_log <- data.table(madde = c(kronik_say_maddeleri, kronik_disi), sayildi = c(rep(TRUE, length(kronik_say_maddeleri)), rep(FALSE, length(kronik_disi))),
                         evet_65 = vapply(c(kronik_say_maddeleri, kronik_disi), function(v) sum(e65[[v]] == "1", na.rm = TRUE), 0L))
kucuk_sayi_gizle <- function(dt, sutunlar) { dt <- copy(dt); for (k in sutunlar) set(dt, j = k, value = ifelse(dt[[k]] > 0 & dt[[k]] < 20, NA, dt[[k]])); dt }
kucuk_grup_gizle <- function(dt, sutun, grup) {
  dt <- copy(dt)
  dt[, gizle_ := any(!is.na(get(sutun)) & get(sutun) > 0 & get(sutun) < 20), by = grup]
  set(dt, i = which(dt$gizle_), j = sutun, value = NA)
  dt[, gizle_ := NULL]
  dt
}
fwrite(kucuk_sayi_gizle(kronik_log, "evet_65"), "Results/denetim/kronik_maddeleri.csv")
eksik_tanim <- u[, lapply(.SD, function(x) sum(is.na(x))), .SDcols = c("cig4", "bakim_aile", "dis12", "meyve_gunluk", "sebze_gunluk", "kirmizi_et_4", "islenmis_et_1", "seker_icecek_4",
                                                                        "bki3", "karsilanmamis_adl", "karsilanmamis_iadl", "who5", "bb_temas4", "rehab12", "egitim4", "gelir5", "kronik4",
                                                                        "kis_hareket", "kis_bilis", "kis_psiko", "kis_duyusal", "sgk", "ibbs1", "istahsiz", "dis_durum", "yas", "kadin", "evli", "yalniz")]
eksik_tanim <- melt(eksik_tanim, measure.vars = names(eksik_tanim), variable.name = "degisken", value.name = "eksik")
fwrite(eksik_tanim, "Results/denetim/turetilmis_eksik.csv")
say$turetilmis_eksik <- setNames(as.list(eksik_tanim$eksik), eksik_tanim$degisken)
# v1.1 (K102; sonuç sonrası): kendi kendine yemek yeme maddesi hariç tanım ana tanım oldu; sütun TMLE'den önce kurulur
adl_guc_b <- as.integer(rowSums(as.matrix(u[, lapply(.SD, function(v) suppressWarnings(as.integer(v))), .SDcols = setdiff(adl_maddeleri, "ZORLUKCEKME_BESLENME")]) >= 2L) > 0L)
u[, karsilanmamis_adl_b := fifelse(adl_guc_b == 0L, 0L, fifelse(FAZLAYARDIMALMA_KISSLBAKM_R == "1", 1L, fifelse(FAZLAYARDIMALMA_KISSLBAKM_R == "2", 0L, NA_integer_)))]
if (anyNA(u$karsilanmamis_adl_b)) stop("karsilanmamis_adl_b eksik değer içeriyor")
saveRDS(u, file.path(veri_dir, "analiz_cercevesi.rds"))
arrow::write_parquet(u[, !c("w_", "yas_"), with = FALSE], file.path(veri_dir, "analiz_cercevesi.parquet"))
ilerleme(sprintf("Değişken kurulumu: %d kişi, %d hane; eşdeğer gelir kesimleri %s", nrow(u), uniqueN(u$hh), paste(round(gelir_kesim), collapse = " / ")))
sure_ekle("değişken kurulumu", t0)

t0 <- Sys.time()
t1_tanim <- list(
  list(grup = "Age group, years", v = "yas_grup", duzey = c("1", "2"), etiket = c("65–74", "≥75")),
  list(grup = "Sex", v = "kadin", duzey = c("0", "1"), etiket = c("Men", "Women")),
  list(grup = "Education", v = "egitim4", duzey = c("1", "2", "3", "4"), etiket = c("No completed schooling", "Primary school", "Lower secondary school", "Upper secondary or higher")),
  list(grup = "Equivalized household income quintile", v = "gelir5", duzey = as.character(1:5), etiket = c("Q1 (lowest)", "Q2", "Q3", "Q4", "Q5 (highest)")),
  list(grup = "Marital status", v = "evli", duzey = c("1", "0"), etiket = c("Married", "Not married")),
  list(grup = "Living alone", v = "yalniz", duzey = c("1", "0"), etiket = c("Yes", "No")),
  list(grup = "Number of conditions reported for the past 12 months", v = "kronik4", duzey = c("0", "1", "2", "3"), etiket = c("0", "1", "2", "≥3")),
  list(grup = "Other self-reported limitations", v = c("kis_hareket", "kis_bilis", "kis_psiko", "kis_duyusal"), duzey = "1", etiket = c("Locomotor", "Cognitive", "Psychological (PHQ-2 ≥3)", "Sensory")),
  list(grup = "Body mass index, kg/m^{2}", v = "bki3", duzey = c("1", "2", "3"), etiket = c("<22", "22–29.9", "≥30")),
  list(grup = "Self-rated condition of teeth and gums", v = "dis_durum", duzey = c("1|2", "3", "4|5"), etiket = c("Very good or good", "Fair", "Bad or very bad")),
  list(grup = "Health insurance", v = "sgk", duzey = "1", etiket = "Covered by the Social Security Institution (SGK)"))
t1_hucre <- function(x, v, l) {
  h <- as.character(x[[v]]) %chin% strsplit(l, "|", fixed = TRUE)[[1]]
  list(n = sum(h), pay = 100 * sum(x$w[h]) / sum(x$w))
}
t1_sutun <- list(Total = u, `No difficulty` = u[cig3 == "1"], `Some difficulty` = u[cig3 == "2"], `Severe difficulty` = u[cig3 == "3"])
table1_veri <- rbindlist(lapply(t1_tanim, function(tt) {
  satir <- if (length(tt$v) > 1L) lapply(seq_along(tt$v), function(k) list(v = tt$v[k], l = tt$duzey, e = tt$etiket[k])) else lapply(seq_along(tt$duzey), function(k) list(v = tt$v, l = tt$duzey[k], e = tt$etiket[k]))
  rbindlist(lapply(satir, function(s) rbindlist(lapply(names(t1_sutun), function(sut) {
    h <- t1_hucre(t1_sutun[[sut]], s$v, s$l)
    data.table(grup = tt$grup, degisken = s$v, duzey = s$l, etiket = s$e, sutun = sut, n = h$n, agirlikli_yuzde = h$pay, sutun_n = nrow(t1_sutun[[sut]]), sutun_agirlik = sum(t1_sutun[[sut]]$w))
  }))))
}))
fwrite(table1_veri, "Results/table1_veri.csv")
say$evren <- list(n = nrow(u), hane = uniqueN(u$hh), agirlikli_n = sum(u$w), n_65_74 = u[yas_grup == "1", .N], n_75 = u[yas_grup == "2", .N],
                  cig3_n = as.list(setNames(u[, .N, keyby = cig3]$N, c("yok", "biraz", "ciddi"))),
                  cig4_n = as.list(setNames(u[, .N, keyby = cig4]$N, paste0("duzey", 1:4))),
                  ortalama_yas = wmean(u$yas, u$w), kadin_yuzde = 100 * wmean(u$kadin, u$w))
sure_ekle("Table 1 verisi", t0)

t0 <- Sys.time()
des <- svydesign(ids = ~hh, weights = ~w, data = u)
oran_ga <- function(formul, tasarim) {
  r <- svyciprop(formul, tasarim, method = "logit", level = 0.95)
  ci <- attr(r, "ci")
  data.table(tahmin = 100 * as.numeric(r), alt = 100 * ci[1], ust = 100 * ci[2], se = 100 * as.numeric(SE(r)))
}
yayg <- rbindlist(lapply(1:4, function(k) cbind(gosterge = "cig4", grup_deg = "toplam", grup = "Total", duzey = as.character(k), n = u[, .N], olay = u[cig4 == k, .N],
                                              oran_ga(as.formula(sprintf("~I(cig4 == %d)", k)), des))))
yayg <- rbind(yayg, cbind(gosterge = "cig_ciddi", grup_deg = "toplam", grup = "Total", duzey = "1", n = u[, .N], olay = sum(u$cig_ciddi), oran_ga(~cig_ciddi, des)))
for (gv in c("yas_grup", "kadin", "egitim4", "gelir5")) {
  for (g in sort(unique(as.character(u[[gv]])))) {
    alt <- subset(des, as.character(get(gv)) == g)
    yayg <- rbind(yayg, cbind(gosterge = "cig_ciddi", grup_deg = gv, grup = g, duzey = "1", n = u[as.character(get(gv)) == g, .N], olay = u[as.character(get(gv)) == g, sum(cig_ciddi)], oran_ga(~cig_ciddi, alt)))
  }
}
for (sv in c("bakim_aile", "dis12", "dis_acik", "bakim_profesyonel", "dis_hic")) yayg <- rbind(yayg, cbind(gosterge = sv, grup_deg = "toplam", grup = "Total", duzey = "1", n = u[, .N], olay = sum(u[[sv]]), oran_ga(as.formula(paste0("~", sv)), des)))
for (sv in c("bakim_aile", "dis12")) for (g in c("0", "1")) {
  alt <- subset(des, cig_ciddi == as.integer(g))
  yayg <- rbind(yayg, cbind(gosterge = sv, grup_deg = "cig_ciddi", grup = g, duzey = "1", n = u[cig_ciddi == as.integer(g), .N], olay = u[cig_ciddi == as.integer(g), sum(get(sv))], oran_ga(as.formula(paste0("~", sv)), alt)))
}
# D1 madde 3 (yazım aşaması; sonuç sonrası betimleyici): herhangi çiğneme güçlüğü (CIGNEME 2–4) yaş grubuna göre
for (g in c("1", "2")) {
  alt <- subset(des, as.character(yas_grup) == g)
  yayg <- rbind(yayg, cbind(gosterge = "cig_herhangi", grup_deg = "yas_grup", grup = g, duzey = "1", n = u[as.character(yas_grup) == g, .N], olay = u[as.character(yas_grup) == g, sum(cig_herhangi)], oran_ga(~cig_herhangi, alt)))
}
# D2 A3 (yazım aşaması; betimleyici): haftalık profesyonel evde bakım ciddi güçlüğe göre; ciddi güçlüğü olup ücretsiz bakım alanlarda "çoğunlukla aile üyesi"
for (g in c("0", "1")) {
  alt <- subset(des, cig_ciddi == as.integer(g))
  yayg <- rbind(yayg, cbind(gosterge = "bakim_profesyonel", grup_deg = "cig_ciddi", grup = g, duzey = "1", n = u[cig_ciddi == as.integer(g), .N], olay = u[cig_ciddi == as.integer(g), sum(bakim_profesyonel)], oran_ga(~bakim_profesyonel, alt)))
}
alt <- subset(des, cig_ciddi == 1L & bakim_aile == 1L)
yayg <- rbind(yayg, cbind(gosterge = "bakim_aile_aile_uyesi", grup_deg = "cig_ciddi", grup = "1", duzey = "1", n = u[cig_ciddi == 1L & bakim_aile == 1L, .N],
                          olay = u[cig_ciddi == 1L & bakim_aile == 1L, sum(bakim_aile_aile)], oran_ga(~bakim_aile_aile, alt)))
yayg[, kucuk_hucre := fifelse(n < 20L, "n<20", fifelse(n <= 50L, "20–50", ""))]
yayg_yaz <- kucuk_sayi_gizle(yayg, "olay")
pk_ <- yayg_yaz[, gosterge == "bakim_profesyonel" & grup_deg == "cig_ciddi"]
if (yayg[pk_, any(olay > 0 & olay < 20)]) yayg_yaz[pk_, olay := NA]
yayg_yaz[gosterge == "bakim_aile_aile_uyesi", olay := NA]  # aile üyesi dışı alıcı sayısı (< 20) toplam bakım alan sayısından çıkarılabilirdi (K76)
fwrite(yayg_yaz, "Results/yayginliklar.csv")
diyet_gosterge <- c("meyve_gunluk", "sebze_gunluk", "ms_hicbiri_gunluk", "kirmizi_et_4", "islenmis_et_1", "seker_icecek_4")
diyet_dagilim <- rbindlist(lapply(diyet_gosterge, function(dv) rbindlist(lapply(1:4, function(k) {
  alt <- subset(des, cig4 == k)
  cbind(gosterge = dv, cig4 = k, n = u[cig4 == k, .N], olay = u[cig4 == k, sum(get(dv))], oran_ga(as.formula(paste0("~", dv)), alt))
}))))
diyet_dagilim <- rbind(diyet_dagilim, rbindlist(lapply(diyet_gosterge, function(dv) rbindlist(lapply(0:1, function(k) {
  alt <- subset(des, cig_ciddi == k)
  cbind(gosterge = dv, cig4 = if (k == 1L) "ciddi" else "ciddi_degil", n = u[cig_ciddi == k, .N], olay = u[cig_ciddi == k, sum(get(dv))], oran_ga(as.formula(paste0("~", dv)), alt))
})))), fill = TRUE)
diyet_dagilim[, cift_ := fifelse(as.character(cig4) %chin% c("1", "2"), "12", fifelse(as.character(cig4) %chin% c("3", "4"), "34", as.character(cig4)))]
fwrite(kucuk_grup_gizle(diyet_dagilim, "olay", c("gosterge", "cift_"))[, !"cift_"], "Results/diyet_dagilimi.csv")
diyet_dagilim[, cift_ := NULL]
fig1a <- rbind(
  u[, .(grup_deg = "gelir5", n = .N, w = sum(w)), keyby = .(grup = as.character(gelir5), cig3 = as.character(cig3))],
  u[, .(grup_deg = "yas_cins", n = .N, w = sum(w)), keyby = .(grup = paste0(yas_grup, "_", kadin), cig3 = as.character(cig3))])
fig1a[, `:=`(yuzde = 100 * w / sum(w), grup_n = sum(n)), by = .(grup_deg, grup)]
if (fig1a[, any(n < 20L)]) stop("Figure 2(a): 20'den az kişili dilim var")
fwrite(fig1a[, .(grup_deg, grup, cig3, n, grup_n, yuzde)], file.path(fv_dir, "fig1a_cigneme_dagilimi.csv"))
fig1c <- diyet_dagilim[cig4 %in% c("1", "2", "ciddi")][, cig3 := fifelse(cig4 == "ciddi", "3", cig4)]
fwrite(fig1c, file.path(fv_dir, "fig1c_diyet.csv"))
say$yayginlik <- list(
  cig4 = lapply(split(yayg[gosterge == "cig4"], by = "duzey"), function(x) as.list(x[, .(n = olay, yuzde = tahmin, alt, ust)])),
  cig_ciddi = as.list(yayg[gosterge == "cig_ciddi" & grup_deg == "toplam", .(n = olay, yuzde = tahmin, alt, ust)]),
  cig_ciddi_grup = lapply(split(yayg[gosterge == "cig_ciddi" & grup_deg != "toplam"], by = c("grup_deg", "grup")), function(x) as.list(x[, .(n, olay, yuzde = tahmin, alt, ust)])),
  cig_herhangi = list(yas_grup = lapply(split(yayg[gosterge == "cig_herhangi" & grup_deg == "yas_grup"], by = "grup"), function(x) c(as.list(x[, .(n, olay, yuzde = tahmin, alt, ust)]), list(etiket = c("1" = "65–74", "2" = "≥75")[[x$grup]])))),
  bakim_profesyonel = list(cig_ciddi = lapply(split(yayg_yaz[gosterge == "bakim_profesyonel" & grup_deg == "cig_ciddi"], by = "grup"), function(x) as.list(x[, .(n, olay, yuzde = tahmin, alt, ust)]))),
  bakim_aile_aile_uyesi = list(cig_ciddi = lapply(split(yayg_yaz[gosterge == "bakim_aile_aile_uyesi" & grup_deg == "cig_ciddi"], by = "grup"), function(x) as.list(x[, .(n, olay, yuzde = tahmin, alt, ust)]))),
  diger = lapply(split(yayg[!gosterge %chin% c("cig4", "cig_ciddi", "cig_herhangi") & !(gosterge %chin% c("bakim_profesyonel", "bakim_aile_aile_uyesi") & grup_deg == "cig_ciddi")], by = c("gosterge", "grup_deg", "grup")), function(x) as.list(x[, .(n, olay, yuzde = tahmin, alt, ust)])))
porsiyon_v <- c(meyve = "MEYVE_PORSIYON", sebze = "SEBZE_SALATA_PORSIYON")
pors_k <- function(x) if (x > 0 && x < 20) "<20" else format(x, big.mark = ",", scientific = FALSE)
pors_dolu <- vapply(porsiyon_v, function(v) sum(!is.na(e65[[v]]) & nzchar(e65[[v]])), 0L)
pors_yedi <- vapply(porsiyon_v, function(v) sum(e65[[v]] %chin% "7"), 0L)
yedi_her <- e65[MEYVE_PORSIYON %chin% "7" | SEBZE_SALATA_PORSIYON %chin% "7"]
yedi_bolge <- if (nrow(yedi_her)) max(table(yedi_her$IBBS1_SOZDE)) else 0L
gunluk <- c(meyve = sum(u$meyve_gunluk), sebze = sum(u$sebze_gunluk))
if (any(pors_dolu != gunluk)) ilerleme(sprintf("UYARI: porsiyon dolu sayıları (%s) günlük tüketen sayılarıyla (%s) aynı değil", paste(pors_dolu, collapse = "/"), paste(gunluk, collapse = "/")))
porsiyon_ozet <- data.table(madde = c(porsiyon_v, "herhangi biri 7"), dolu = c(pors_dolu, NA), gunluk_tuketen = c(gunluk, NA), yedi_porsiyon = c(pors_yedi, nrow(yedi_her)),
                            tek_bolgede_en_cok = c(NA, NA, yedi_bolge))
porsiyon_ozet[, (c("dolu", "yedi_porsiyon", "tek_bolgede_en_cok")) := lapply(.SD, function(x) ifelse(!is.na(x) & x > 0 & x < 20, NA, x)), .SDcols = c("dolu", "yedi_porsiyon", "tek_bolgede_en_cok")]
fwrite(porsiyon_ozet, "Results/denetim/porsiyon_ozet.csv")
say$porsiyon <- lapply(split(porsiyon_ozet, by = "madde"), function(x) as.list(x[, !"madde"]))
sure_ekle("yaygınlıklar ve diyet dağılımı", t0)

t0 <- Sys.time()
u[, yas_cins := factor(paste0(cut(yas, c(64, 69, 74, 79, Inf), labels = c("65_69", "70_74", "75_79", "80p")), "_", kadin))]
u[, log_gelir := log(esdeger_gelir)]
hi_ihtiyac <- c("yas_cins", "factor(cig4)", "dis_durum", "kronik4")
hi_kontrol <- c("log_gelir", "egitim4", "yalniz", "sgk", "ibbs1")
hi_formul <- as.formula(paste("dis12 ~", paste(c(hi_ihtiyac, hi_kontrol), collapse = " + ")))
hi_grup <- function(sutun) {
  g <- rep(NA_character_, length(sutun))
  for (v in c(hi_ihtiyac, hi_kontrol)) g[startsWith(sutun, v)] <- v
  g[sutun == "(Intercept)"] <- "(Intercept)"
  g
}
esitlik_hesap <- function(x, ww, sira_ad = "gelir") {
  sira <- if (sira_ad == "gelir") kesirli_sira(x$esdeger_gelir, ww) else kesirli_sira(x$gelir_bant, ww)
  out <- c(E_cig_ciddi = erreygers(x$cig_ciddi, sira, ww), E_dis12 = erreygers(x$dis12, sira, ww), E_dis_acik = erreygers(x$dis_acik, sira, ww),
           C_cig_ciddi = yogunlasma(x$cig_ciddi, sira, ww), C_dis12 = yogunlasma(x$dis12, sira, ww), C_dis_acik = yogunlasma(x$dis_acik, sira, ww),
           ort_cig_ciddi = wmean(x$cig_ciddi, ww), ort_dis12 = wmean(x$dis12, ww), ort_dis_acik = wmean(x$dis_acik, ww))
  X <- model.matrix(hi_formul, data = x)
  fit <- lm.wfit(X, x$dis12, ww)
  b <- fit$coefficients
  b[is.na(b)] <- 0
  grp <- hi_grup(colnames(X))
  ihtiyac <- grp %in% hi_ihtiyac
  kontrol <- grp %in% hi_kontrol
  xbar <- colSums(X * ww) / sum(ww)
  yX <- as.numeric(X[, ihtiyac, drop = FALSE] %*% b[ihtiyac]) + b[1] + sum(b[kontrol] * xbar[kontrol])
  out["HI_E_lpm"] <- out[["E_dis12"]] - erreygers(yX, sira, ww)
  out["HI_C_lpm"] <- out[["C_dis12"]] - yogunlasma(yX, sira, ww)
  Ek <- vapply(seq_len(ncol(X)), function(k) erreygers(X[, k], sira, ww), 0)
  katki <- b * Ek
  for (gname in c(hi_ihtiyac, hi_kontrol)) out[paste0("katki_", gname)] <- sum(katki[grp == gname])
  out["katki_artik"] <- erreygers(fit$residuals, sira, ww)
  gl <- suppressWarnings(glm.fit(X, x$dis12, weights = ww / mean(ww), family = quasibinomial(), control = glm.control(maxit = 100)))
  if (!gl$converged) stop("HI lojistik uyumu yakınsamadı")
  bl <- gl$coefficients
  bl[is.na(bl)] <- 0
  yXl <- plogis(as.numeric(X[, ihtiyac, drop = FALSE] %*% bl[ihtiyac]) + bl[1] + sum(bl[kontrol] * xbar[kontrol]))
  out["HI_E_logit"] <- out[["E_dis12"]] - erreygers(yXl, sira, ww)
  out
}
esitlik_nokta <- esitlik_hesap(u, u$w, "gelir")
esitlik_nokta_bant <- esitlik_hesap(u, u$w, "bant")
B_boot <- 1000L
tohum_boot <- 20261125L
hh_tekil <- unique(u$hh)
hh_idx <- match(u$hh, hh_tekil)
carpan <- onbellek("boot_carpan", anahtar(hh_tekil, B_boot, tohum_boot, deparse(hane_carpan)), hane_carpan(hh_tekil, B_boot, tohum_boot))
esitlik_boot <- onbellek("esitlik_boot", anahtar(u[, .(hh, w, esdeger_gelir, gelir_bant, cig_ciddi, dis12, dis_acik, yas_cins, cig4, dis_durum, kronik4, log_gelir, egitim4, yalniz, sgk, ibbs1)], carpan, deparse(esitlik_hesap), deparse(kesirli_sira), deparse(erreygers), deparse(yogunlasma), deparse(wmean), deparse(hi_grup), deparse(hi_formul), hi_ihtiyac, hi_kontrol), {
  rbindlist(lapply(seq_len(B_boot), function(b) {
    m <- carpan[hh_idx, b]
    s <- m > 0L
    x <- u[s]
    ww <- x$w * m[s]
    as.list(c(b = b, esitlik_hesap(x, ww, "gelir"), setNames(esitlik_hesap(x, ww, "bant"), paste0("bant_", names(esitlik_nokta_bant)))))
  }))
})
esitlik_ozet <- rbindlist(lapply(names(esitlik_nokta), function(k) data.table(olcu = k, siralama = "esdeger_gelir", tahmin = esitlik_nokta[[k]], se = sd(esitlik_boot[[k]]),
                                                                       alt = quantile(esitlik_boot[[k]], 0.025, names = FALSE), ust = quantile(esitlik_boot[[k]], 0.975, names = FALSE))))
esitlik_ozet <- rbind(esitlik_ozet, rbindlist(lapply(names(esitlik_nokta_bant), function(k) data.table(olcu = k, siralama = "ham_bant", tahmin = esitlik_nokta_bant[[k]], se = sd(esitlik_boot[[paste0("bant_", k)]]),
                                                                                                 alt = quantile(esitlik_boot[[paste0("bant_", k)]], 0.025, names = FALSE), ust = quantile(esitlik_boot[[paste0("bant_", k)]], 0.975, names = FALSE)))))
esitlik_ozet[, aralik_turu := "95% CI (bootstrap)"]
fwrite(esitlik_ozet, "Results/esitlik_olculeri.csv")
fwrite(esitlik_ozet[startsWith(olcu, "katki_") | olcu %chin% c("HI_E_lpm", "E_dis12", "katki_artik")], "Results/Supplementary/hi_ayristirma.csv")
egri <- rbindlist(lapply(c("cig_ciddi", "dis12", "dis_acik"), function(v) cbind(sonuc = v, yogunlasma_egrisi(u[[v]], u$esdeger_gelir, u$w))))
fwrite(egri, file.path(fv_dir, "fig1b_yogunlasma_egrileri.csv"))
say$esitlik <- lapply(split(esitlik_ozet, by = c("siralama", "olcu")), function(x) as.list(x[, .(tahmin, se, alt, ust)]))
ilerleme(sprintf("E(ciddi) = %.4f; E(dis12) = %.4f; E(açık) = %.4f; HI_E = %.4f", esitlik_nokta[["E_cig_ciddi"]], esitlik_nokta[["E_dis12"]], esitlik_nokta[["E_dis_acik"]], esitlik_nokta[["HI_E_lpm"]]))
sure_ekle("eşitlik ölçüleri ve bootstrap", t0)

t0 <- Sys.time()
sonuc_birincil <- c("bakim_aile", "dis12")
sonuc_diyet <- c("meyve_gunluk", "sebze_gunluk", "ms_hicbiri_gunluk", "kirmizi_et_4")
sonuc_ikincil <- c("karsilanmamis_adl", "karsilanmamis_iadl", "who5_dusuk", "bb_temas4", "rehab12")
sonuclar <- c(sonuc_birincil, sonuc_diyet, sonuc_ikincil)
olay_tablo <- rbindlist(lapply(sonuclar, function(y) u[, .(sonuc = y, n = .N, olay = sum(get(y)), maruz_n = sum(cig_ciddi), maruz_olay = sum(cig_ciddi * get(y)),
                                                         maruz_degil_olay = sum((1L - cig_ciddi) * get(y)), maruz_olay_yok = sum(cig_ciddi * (1L - get(y))))]))
olay_tablo[, tmle_kuruldu := maruz_olay >= 20L & maruz_olay_yok >= 20L]
fwrite(olay_tablo, "Results/denetim/olay_sayilari.csv")
sonuclar_tmle <- olay_tablo[tmle_kuruldu == TRUE, sonuc]
W1 <- w_tasarim(u, "L1")
w_norm <- nrow(u) * u$w / sum(u$w)
A <- u$cig_ciddi
V_kat <- 10L
tohum_kat <- 20261126L
tohum_sl <- 20261127L
katlar <- hane_kat(u$hh, V_kat, tohum_kat)
gbound <- 0.025
sl_anahtar <- anahtar(sl_kutuphane, lapply(sl_kutuphane, function(f) deparse(get(f))), deparse(sl_capraz), deparse(ogrenici_uydur), deparse(kor_tara), deparse(tmle_kur), deparse(hane_kat),
                      vapply(c("tmle", "SuperLearner", "glmnet", "gam", "earth", "ranger", "xgboost", "nnls"), function(k) as.character(packageVersion(k)), ""))
g_ana <- onbellek("g_L1", anahtar(A, W1, w_norm, katlar, tohum_sl, sl_anahtar), sl_capraz(A, W1, w_norm, katlar, tohum = tohum_sl))
tmle_gorevleri <- lapply(sonuclar_tmle, function(y) list(etiket = y, ad = paste0("tmle_L1_", y), fonk = "tmle_kur",
                                                         anahtar = anahtar(u[[y]], A, W1, w_norm, u$hh, katlar, gbound, tohum_sl, g_ana$coef, sl_anahtar),
                                                         arg = list(Y = u[[y]], A = A, W = W1, w = w_norm, hh = u$hh, katlar = katlar, gbound = gbound, tohum = tohum_sl, g_hazir = g_ana)))
cl <- kume_basla(min(iplik, length(tmle_gorevleri)))
tmle_ana <- gorev_calistir(cl, tmle_gorevleri)
parallel::stopCluster(cl)
tmle_ana <- setNames(lapply(names(tmle_ana), function(y) if_hane_duzelt(tmle_ana[[y]], u[[y]], A, W1, w_norm, u$hh, gbound, "0", y, bilesen_sakla = TRUE)), names(tmle_ana))
sure_ekle("TMLE ana uyumlar", t0)

t0 <- Sys.time()
tmle_sonuclari <- rbindlist(lapply(names(tmle_ana), function(y) {
  f <- tmle_ana[[y]]
  rbind(data.table(sonuc = y, kestirici = "TMLE", buyukluk = "ATE", tahmin = f$ATE, se = f$ATE_se, aralik_turu = "95% CI (influence function)", alt = f$ATE_ci[1], ust = f$ATE_ci[2]),
        data.table(sonuc = y, kestirici = "TMLE", buyukluk = "ATT", tahmin = f$ATT, se = f$ATT_se, aralik_turu = "95% CI (influence function)", alt = f$ATT_ci[1], ust = f$ATT_ci[2]),
        if (y %chin% sonuc_birincil) data.table(sonuc = y, kestirici = "TMLE", buyukluk = "RR", tahmin = f$RR, se = NA_real_, aralik_turu = "95% CI (influence function)", alt = f$RR_ci[1], ust = f$RR_ci[2]),
        data.table(sonuc = y, kestirici = "TMLE", buyukluk = "EY1", tahmin = f$EY1, se = NA_real_, aralik_turu = "", alt = NA_real_, ust = NA_real_),
        data.table(sonuc = y, kestirici = "TMLE", buyukluk = "EY0", tahmin = f$EY0, se = NA_real_, aralik_turu = "", alt = NA_real_, ust = NA_real_))
}))
glm_std <- function(y, x, ww, a_ad = "cig_ciddi", kume = "L1") {
  f <- glm_formul(y, a_ad, kume)
  x <- copy(x)
  x[, agirlik_ := ww / mean(ww)]
  fit <- suppressWarnings(glm(f, data = x, weights = agirlik_, family = quasibinomial(), control = glm.control(maxit = 100)))
  if (!fit$converged) stop("glm_std yakınsamadı: ", y)
  x1 <- copy(x)
  x1[[a_ad]] <- 1L
  x0 <- copy(x)
  x0[[a_ad]] <- 0L
  p1 <- predict(fit, newdata = x1, type = "response")
  p0 <- predict(fit, newdata = x0, type = "response")
  m <- x[[a_ad]] == 1L
  c(ATE = sum(ww * (p1 - p0)) / sum(ww), ATT = sum(ww[m] * (p1[m] - p0[m])) / sum(ww[m]), EY1 = sum(ww * p1) / sum(ww), EY0 = sum(ww * p0) / sum(ww))
}
glm_nokta <- lapply(setNames(sonuclar_tmle, sonuclar_tmle), function(y) glm_std(y, u, u$w))
svyglm_or <- rbindlist(lapply(sonuclar_tmle, function(y) {
  fit <- svyglm(glm_formul(y, "cig_ciddi", "L1"), design = des, family = quasibinomial())
  b <- coef(fit)[["cig_ciddi"]]
  s <- SE(fit)[["cig_ciddi"]]
  data.table(sonuc = y, OR = exp(b), alt = exp(b - 1.959964 * s), ust = exp(b + 1.959964 * s))
}))
fwrite(svyglm_or, "Results/Supplementary/svyglm_or.csv")
poz <- data.table(g = g_ana$pred, A = A, w = u$w)
pozitiflik <- rbind(
  poz[, .(grup = "tümü", n = .N, en_kucuk = min(g), y1 = wq(g, w, 0.01), y5 = wq(g, w, 0.05), medyan = wq(g, w, 0.5), y95 = wq(g, w, 0.95), y99 = wq(g, w, 0.99), en_buyuk = max(g),
          alt_sinir_alti = sum(g < gbound), ust_sinir_ustu = sum(g > 1 - gbound), alt_sinir_alti_agirlikli_pay = sum(w[g < gbound]) / sum(w))],
  poz[, .(n = .N, en_kucuk = min(g), y1 = wq(g, w, 0.01), y5 = wq(g, w, 0.05), medyan = wq(g, w, 0.5), y95 = wq(g, w, 0.95), y99 = wq(g, w, 0.99), en_buyuk = max(g),
          alt_sinir_alti = sum(g < gbound), ust_sinir_ustu = sum(g > 1 - gbound), alt_sinir_alti_agirlikli_pay = sum(w[g < gbound]) / sum(w)), keyby = .(grup = fifelse(A == 1L, "maruz", "maruz değil"))])
pozitiflik[, gbound := gbound]
poz_gizli <- copy(pozitiflik)
for (k in c("alt_sinir_alti", "ust_sinir_ustu")) if (poz_gizli[grup != "tümü", any(get(k) > 0 & get(k) < 20)]) {
  set(poz_gizli, i = which(poz_gizli$grup == "tümü" | (poz_gizli[[k]] > 0 & poz_gizli[[k]] < 20)), j = k, value = NA)
}
fwrite(poz_gizli, "Results/denetim/pozitiflik.csv")
g_sinirli <- pmin(pmax(g_ana$pred, gbound), 1 - gbound)
agr1 <- (w_norm / g_sinirli)[A == 1L]
agr0 <- (w_norm / (1 - g_sinirli))[A == 0L]
tmle_tani <- rbindlist(lapply(names(tmle_ana), function(y) {
  f <- tmle_ana[[y]]
  data.table(sonuc = y, ATE_baslangic = sum(w_norm * (f$Q1 - f$Q0)) / sum(w_norm), ATE_tmle = f$ATE,
             ATT_baslangic = sum((w_norm * (f$Q1 - f$Q0))[A == 1L]) / sum(w_norm[A == 1L]), ATT_tmle = f$ATT,
             ess_maruz = sum(agr1)^2 / sum(agr1^2), ess_maruz_degil = sum(agr0)^2 / sum(agr0^2), en_buyuk_agirlik_maruz_ortalamaya_gore = max(agr1) / mean(agr1),
             n_maruz = sum(A), n_maruz_degil = sum(A == 0L))
}))
fwrite(tmle_tani, "Results/Supplementary/tmle_tanilari.csv")
kutu_birlestir <- function(g, A, kutular, esik = 20L) {
  k <- cut(g, kutular, include.lowest = TRUE, labels = FALSE)
  n1 <- tabulate(k[A == 1L], length(kutular) - 1L)
  n0 <- tabulate(k[A == 0L], length(kutular) - 1L)
  sinir <- kutular[1]
  a1 <- 0L
  a0 <- 0L
  for (j in seq_along(n1)) {
    a1 <- a1 + n1[j]
    a0 <- a0 + n0[j]
    if ((a1 == 0L || a1 >= esik) && (a0 == 0L || a0 >= esik)) {
      sinir <- c(sinir, kutular[j + 1L])
      a1 <- 0L
      a0 <- 0L
    }
  }
  if (a1 > 0L || a0 > 0L) sinir[length(sinir)] <- kutular[length(kutular)]
  sinir
}
kutular <- kutu_birlestir(poz$g, poz$A, round(seq(0, ceiling(max(poz$g) * 50) / 50, by = 0.02), 2))
poz_hist <- poz[, .(n = .N, w = sum(w)), keyby = .(A, kutu = cut(g, kutular, include.lowest = TRUE, labels = FALSE))]
poz_hist[, `:=`(alt = kutular[kutu], ust = kutular[kutu + 1L])]
poz_hist[, yogunluk := w / sum(w) / (ust - alt), by = A]
poz_hist[n < 20L, `:=`(yogunluk = NA_real_)]
if (poz_hist[, any(n < 20L)]) ilerleme(sprintf("Eğilim skoru figürü: %d kutu-grup hücresi 20'den az kişiyle gizlendi", poz_hist[n < 20L, .N]))
fwrite(poz_hist[, .(A, alt, ust, n, yogunluk)], file.path(fv_dir, "figS_pozitiflik.csv"))
gbound_duyarlilik_gerekli <- (poz[A == 1L, mean(g < gbound)] > 0.01) || (poz[A == 0L, mean(g > 1 - gbound)] > 0.01)
sl_agirliklari <- rbind(data.table(model = "g (severe chewing difficulty)", ogrenici = names(g_ana$coef), agirlik = g_ana$coef, cv_risk = g_ana$cvRisk, hatali_kat = g_ana$hata),
                        rbindlist(lapply(names(tmle_ana), function(y) data.table(model = paste0("Q (", y, ")"), ogrenici = names(tmle_ana[[y]]$q$coef), agirlik = tmle_ana[[y]]$q$coef,
                                                                                cv_risk = tmle_ana[[y]]$q$cvRisk, hatali_kat = tmle_ana[[y]]$q$hata))))
sl_agirliklari[, `:=`(katlama = V_kat, gbound = gbound)]
fwrite(sl_agirliklari, "Results/Supplementary/sl_agirliklari.csv")
g_auc <- WeightedROC::WeightedAUC(WeightedROC::WeightedROC(g_ana$pred, A, u$w))
say$tmle_kurulum <- list(V = V_kat, gbound = gbound, kutuphane = sl_kutuphane, g_auc = g_auc, olay = lapply(split(olay_tablo, by = "sonuc"), function(x) as.list(x[, !"sonuc"])),
                         pozitiflik = lapply(split(poz_gizli, by = "grup"), as.list), gbound_duyarlilik_gerekli = gbound_duyarlilik_gerekli)
ilerleme(sprintf("TMLE ana: bakim_aile ATE %.4f ATT %.4f; dis12 ATE %.4f ATT %.4f; g AUC %.3f", tmle_ana$bakim_aile$ATE, tmle_ana$bakim_aile$ATT, tmle_ana$dis12$ATE, tmle_ana$dis12$ATT, g_auc))
sure_ekle("TMLE özet, GLM, pozitiflik", t0)

t0 <- Sys.time()
glm_boot <- onbellek("boot_glm", anahtar(u[, c("hh", "w", "cig_ciddi", sonuclar_tmle, "yas", "kadin", "egitim4", "gelir5", "evli", "yalniz", "kronik4", "sgk", "ibbs1", "kis_hareket", "kis_bilis", "kis_psiko", "kis_duyusal"), with = FALSE], carpan, deparse(glm_std), deparse(glm_formul)), {
  cl <- kume_basla(iplik)
  parallel::clusterExport(cl, c("u", "carpan", "hh_idx", "glm_std", "sonuclar_tmle"), envir = environment())
  r <- parallel::parLapplyLB(cl, seq_len(B_boot), function(b) {
    m <- carpan[hh_idx, b]
    s <- m > 0L
    x <- u[s]
    ww <- x$w * m[s]
    rbindlist(lapply(sonuclar_tmle, function(y) as.data.table(as.list(c(glm_std(y, x, ww))))[, `:=`(b = b, sonuc = y)]))
  })
  parallel::stopCluster(cl)
  rbindlist(r)
})
sure_ekle("GLM standardizasyon bootstrap", t0)

if (cf_calistir) {  # v1.1 (K100): varsayılan koşuda çalışmaz
t0 <- Sys.time()
X_cf <- as.matrix(W1)
X_mod <- data.table(yas75 = as.integer(u$yas_grup == "2"), kadin = u$kadin, egitim_dusuk = as.integer(u$egitim4 == "1"), gelir_dusuk = as.integer(u$gelir5 %in% c("1", "2")),
                    yalniz = u$yalniz, kronik2 = as.integer(u$kronik_n >= 2L), ic_kisit2 = as.integer(u$ic_kisit_say >= 2L), sgk = u$sgk)
cf_agac <- 4000L
tohum_cf <- 20261128L
tohum_yari <- 20261129L
set.seed(tohum_yari)
yari_hane <- sample(rep_len(1:2, length(hh_tekil)))
yari <- yari_hane[hh_idx]
q_izgara <- seq(0.05, 1, by = 0.05)
yuk_yonu <- c(bakim_aile = 1, dis12 = -1)
cf_kur <- function(y, satir = seq_len(nrow(X_cf)), tohum = tohum_cf) {
  grf::causal_forest(X_cf[satir, , drop = FALSE], u[[y]][satir], A[satir], sample.weights = w_norm[satir], clusters = hh_idx[satir], num.trees = cf_agac,
                     honesty = TRUE, seed = tohum, num.threads = iplik)
}
cf_ozetle <- function(y) {
  cf <- cf_kur(y)
  ate <- grf::average_treatment_effect(cf, target.sample = "all")
  att <- grf::average_treatment_effect(cf, target.sample = "treated")
  ort <- data.table(sonuc = y, buyukluk = c("ATE", "ATT"), tahmin = c(ate[["estimate"]], att[["estimate"]]), se = c(ate[["std.err"]], att[["std.err"]]))
  kal <- grf::test_calibration(cf)
  kal <- data.table(sonuc = y, terim = rownames(kal), tahmin = kal[, 1], se = kal[, 2], t = kal[, 3], p = kal[, 4])
  blp <- grf::best_linear_projection(cf, A = as.matrix(X_mod))
  blp <- data.table(sonuc = y, terim = rownames(blp), tahmin = blp[, 1], se = blp[, 2], t = blp[, 3], p = blp[, 4])
  poz <- data.table(sonuc = y, grup = c("maruz", "maruz değil"), en_kucuk = c(min(cf$W.hat[A == 1L]), min(cf$W.hat[A == 0L])),
                    en_buyuk = c(max(cf$W.hat[A == 1L]), max(cf$W.hat[A == 0L])), alt_0.025 = c(sum(cf$W.hat[A == 1L] < 0.025), sum(cf$W.hat[A == 0L] < 0.025)),
                    ust_0.975 = c(sum(cf$W.hat[A == 1L] > 0.975), sum(cf$W.hat[A == 0L] > 0.975)))
  het <- list()
  for (mv in names(X_mod)) for (lv in 0:1) {
    idx <- which(X_mod[[mv]] == lv)
    n_m <- sum(A[idx])
    r <- data.table(sonuc = y, degistirici = mv, duzey = lv, n = length(idx), n_maruz = n_m, n_maruz_olay = sum(A[idx] * u[[y]][idx]),
                    maruz_payi = sum(u$w[idx] * A[idx]) / sum(u$w[idx]), N_agirlikli = sum(u$w[idx]), N_maruz_agirlikli = sum(u$w[idx] * A[idx]))
    if (n_m >= 20L) {
      a1 <- grf::average_treatment_effect(cf, target.sample = "all", subset = idx)
      a2 <- grf::average_treatment_effect(cf, target.sample = "treated", subset = idx)
      r[, `:=`(ATE = a1[["estimate"]], ATE_se = a1[["std.err"]], ATT = a2[["estimate"]], ATT_se = a2[["std.err"]])]
    } else {
      r[, `:=`(ATE = NA_real_, ATE_se = NA_real_, ATT = NA_real_, ATT_se = NA_real_)]
    }
    r[, isaret := fifelse(n_m < 20L, "n<20 (tahmin verilmedi)", fifelse(n_m <= 50L, "20–50", ""))]
    het[[length(het) + 1L]] <- r
  }
  rm(cf)
  yon <- yuk_yonu[[y]]
  cf_yari <- lapply(1:2, function(h) cf_kur(y, which(yari == h), tohum_cf + h))
  rr <- lapply(1:2, function(h) {
    oncelik <- yon * predict(cf_yari[[3L - h]], X_cf[yari == h, , drop = FALSE])$predictions
    set.seed(tohum_cf + 10L * h)
    list(autoc = grf::rank_average_treatment_effect(cf_yari[[h]], oncelik, target = "AUTOC", q = q_izgara, R = 500),
         qini = grf::rank_average_treatment_effect(cf_yari[[h]], oncelik, target = "QINI", q = q_izgara, R = 500))
  })
  rate <- rbindlist(lapply(c("autoc", "qini"), function(hedef) {
    e <- yon * vapply(rr, function(z) z[[hedef]]$estimate, 0)
    s <- vapply(rr, function(z) z[[hedef]]$std.err, 0)
    data.table(sonuc = y, hedef = paste0(toupper(hedef), "_L1"), yari = c("1", "2", "ortalama"), tahmin = c(e, mean(e)), se = c(s, sqrt(sum(s^2)) / 2))
  }))
  X8 <- as.matrix(X_mod)
  cf8 <- lapply(1:2, function(h) grf::causal_forest(X8[yari == h, , drop = FALSE], u[[y]][yari == h], A[yari == h], sample.weights = w_norm[yari == h], clusters = hh_idx[yari == h],
                                                     num.trees = cf_agac, honesty = TRUE, seed = tohum_cf + 20L + h, num.threads = iplik))
  rr8 <- lapply(1:2, function(h) {
    oncelik <- yon * predict(cf8[[3L - h]], X8[yari == h, , drop = FALSE])$predictions
    set.seed(tohum_cf + 30L * h)
    list(autoc = grf::rank_average_treatment_effect(cf_yari[[h]], oncelik, target = "AUTOC", q = q_izgara, R = 500),
         qini = grf::rank_average_treatment_effect(cf_yari[[h]], oncelik, target = "QINI", q = q_izgara, R = 500))
  })
  rate <- rbind(rate, rbindlist(lapply(c("autoc", "qini"), function(hedef) {
    e <- yon * vapply(rr8, function(z) z[[hedef]]$estimate, 0)
    s <- vapply(rr8, function(z) z[[hedef]]$std.err, 0)
    data.table(sonuc = y, hedef = toupper(hedef), yari = c("1", "2", "ortalama"), tahmin = c(e, mean(e)), se = c(s, sqrt(sum(s^2)) / 2))
  })))
  rate[, se_tutucu := NA_real_]
  for (hd in unique(rate$hedef)) rate[hedef == hd & yari == "ortalama", se_tutucu := mean(rate[hedef == hd & yari %chin% c("1", "2"), se])]
  toc_kur <- function(r_h) {
    tc <- rbindlist(lapply(1:2, function(h) data.table(yari = h, as.data.table(r_h[[h]]$autoc$TOC))))
    tc[, estimate := yon * estimate]
    tc[, .(sonuc = y, tahmin = mean(estimate), se = sqrt(sum(std.err^2)) / 2), keyby = q]
  }
  list(ort = ort, kal = kal, blp = blp, poz = poz, het = rbindlist(het), rate = rate, toc = toc_kur(rr8), toc_L1 = toc_kur(rr))
}
cf_sonuc <- lapply(setNames(sonuc_birincil, sonuc_birincil), function(y) onbellek(paste0("cf_ozet_", y), anahtar(X_cf, A, w_norm, hh_idx, u[[y]], cf_agac, tohum_cf, yari, q_izgara, X_mod, yuk_yonu[[y]],
                                                                                                         as.character(packageVersion("grf")), deparse(cf_ozetle), deparse(cf_kur)), cf_ozetle(y)))
cf_ozet <- rbindlist(lapply(cf_sonuc, `[[`, "ort"))
cf_ozet[, `:=`(alt = tahmin - 1.959964 * se, ust = tahmin + 1.959964 * se)]
heterojenlik <- rbindlist(lapply(cf_sonuc, `[[`, "het"))
heterojenlik[, `:=`(ATE_alt = ATE - 1.959964 * ATE_se, ATE_ust = ATE + 1.959964 * ATE_se, ATT_alt = ATT - 1.959964 * ATT_se, ATT_ust = ATT + 1.959964 * ATT_se)]
# D2 A5: fazla bakım alan (1000 yaşlı başına) aralığı p_g ve ATT_g belirsizliğini delta yöntemiyle birleştirir; Cov(p_g, ATT_g) = 0 varsayılır (K92)
p_se <- rbindlist(lapply(names(X_mod), function(mv) rbindlist(lapply(0:1, function(lv) {
  a <- svymean(~cig_ciddi, subset(des, X_mod[[mv]] == lv))
  data.table(degistirici = mv, duzey = lv, maruz_payi_svy = as.numeric(coef(a)), maruz_payi_se = as.numeric(SE(a)))
}))))
heterojenlik <- merge(heterojenlik, p_se, by = c("degistirici", "duzey"), all.x = TRUE, sort = FALSE)
if (heterojenlik[, max(abs(maruz_payi - maruz_payi_svy))] > 1e-10) stop("A5: alt grup maruz payı survey tahminiyle aynı değil")
heterojenlik[, maruz_payi_svy := NULL]
heterojenlik[, `:=`(fazla_1000 = 1000 * ATT * maruz_payi, fazla_1000_se_p_sabit = 1000 * ATT_se * maruz_payi,
                    fazla_1000_se = 1000 * sqrt(maruz_payi^2 * ATT_se^2 + ATT^2 * maruz_payi_se^2))]
rate_tab <- rbindlist(lapply(cf_sonuc, `[[`, "rate"))
rate_tab[, `:=`(alt = tahmin - 1.959964 * se, ust = tahmin + 1.959964 * se, alt_tutucu = tahmin - 1.959964 * se_tutucu, ust_tutucu = tahmin + 1.959964 * se_tutucu,
                oncelik = fifelse(endsWith(hedef, "_L1"), "all L1 covariates (sensitivity)", "eight characteristics (main)"),
                aralik_turu = fifelse(yari == "ortalama", "95% CI (grf half-sample bootstrap; average of two cross-fitted halves)", "95% CI (grf half-sample bootstrap; one half)"))]
toc_tab <- rbindlist(lapply(cf_sonuc, `[[`, "toc"))
toc_tab[, `:=`(alt = tahmin - 1.959964 * se, ust = tahmin + 1.959964 * se)]
blp_tab <- rbindlist(lapply(cf_sonuc, `[[`, "blp"))
kal_tab <- rbindlist(lapply(cf_sonuc, `[[`, "kal"))
cf_poz <- rbindlist(lapply(cf_sonuc, `[[`, "poz"))
heterojenlik[sonuc == "dis12", `:=`(fazla_1000 = NA_real_, fazla_1000_se = NA_real_, fazla_1000_se_p_sabit = NA_real_)]
fwrite(kucuk_grup_gizle(heterojenlik, "n_maruz_olay", c("sonuc", "degistirici")), "Results/heterojenlik.csv")
fwrite(rate_tab, "Results/rate.csv")
fwrite(cf_ozet, "Results/Supplementary/cf_ortalama.csv")
fwrite(blp_tab, "Results/Supplementary/cf_dogrusal_izdusum.csv")
fwrite(kal_tab, "Results/Supplementary/cf_kalibrasyon.csv")
fwrite(cf_poz, "Results/denetim/cf_egilim_skoru.csv")
for (y in sonuc_birincil) fwrite(toc_tab[sonuc == y], file.path(fv_dir, paste0("toc_", y, ".csv")))
toc_L1_tab <- rbindlist(lapply(cf_sonuc, `[[`, "toc_L1"))
toc_L1_tab[, `:=`(alt = tahmin - 1.959964 * se, ust = tahmin + 1.959964 * se, oncelik = "all L1 covariates (sensitivity)")]
fwrite(toc_L1_tab, "Results/Supplementary/toc_L1_oncelik.csv")
say$causal_forest <- list(agac = cf_agac, ortalama = lapply(split(cf_ozet, by = c("sonuc", "buyukluk")), function(x) as.list(x[, .(tahmin, se, alt, ust)])),
                          rate = lapply(split(rate_tab, by = c("sonuc", "hedef", "yari")), function(x) as.list(x[, .(tahmin, se, alt, ust)])),
                          kalibrasyon = lapply(split(kal_tab, by = c("sonuc", "terim")), function(x) as.list(x[, .(tahmin, se, p)])),
                          blp = lapply(split(blp_tab, by = c("sonuc", "terim")), function(x) as.list(x[, .(tahmin, se, p)])))
ilerleme(sprintf("Causal forest: AUTOC bakim_aile %.4f (SE %.4f); dis12 %.4f (SE %.4f)", rate_tab[sonuc == "bakim_aile" & hedef == "AUTOC" & yari == "ortalama", tahmin],
                 rate_tab[sonuc == "bakim_aile" & hedef == "AUTOC" & yari == "ortalama", se], rate_tab[sonuc == "dis12" & hedef == "AUTOC" & yari == "ortalama", tahmin],
                 rate_tab[sonuc == "dis12" & hedef == "AUTOC" & yari == "ortalama", se]))
sure_ekle("causal forest ve RATE", t0)
}

t0 <- Sys.time()
u60 <- degisken_kur(d, hane_gelir, 60L)
saveRDS(u60, file.path(veri_dir, "analiz_cercevesi_60.rds"))
W0 <- w_tasarim(u, "L0")
W2 <- w_tasarim(u, "L2")
W60 <- w_tasarim(u60, "L1")
w_norm60 <- nrow(u60) * u60$w / sum(u60$w)
katlar60 <- hane_kat(u60$hh, V_kat, tohum_kat)
duy_tanim <- list(
  A = list(analiz = "A. Adjustment set L0", A = A, W = W0, w = w_norm, hh = u$hh, katlar = katlar, veri = u, sonuc = sonuc_birincil),
  B = list(analiz = "B. Adjustment set L2", A = A, W = W2, w = w_norm, hh = u$hh, katlar = katlar, veri = u, sonuc = sonuc_birincil),
  C = list(analiz = "C. Exposure definition: any chewing difficulty", A = u$cig_herhangi, W = W1, w = w_norm, hh = u$hh, katlar = katlar, veri = u, sonuc = sonuc_birincil),
  D = list(analiz = "D. Population aged ≥60 years", A = u60$cig_ciddi, W = W60, w = w_norm60, hh = u60$hh, katlar = katlar60, veri = u60, sonuc = sonuc_birincil),
  F = list(analiz = "F. Unweighted TMLE", A = A, W = W1, w = rep(1, nrow(u)), hh = u$hh, katlar = katlar, veri = u, sonuc = sonuc_birincil),
  J1 = list(analiz = "J. Exposure: body mass index <22 kg/m^{2}", A = u$bki_dusuk, W = W1, w = w_norm, hh = u$hh, katlar = katlar, veri = u, sonuc = "bakim_aile"),
  J2 = list(analiz = "J. Exposure: poor appetite or overeating on more than half the days (PHQ-8 item)", A = u$istahsiz, W = W1, w = w_norm, hh = u$hh, katlar = katlar, veri = u, sonuc = "bakim_aile"))
g_gorev <- lapply(names(duy_tanim), function(k) {
  z <- duy_tanim[[k]]
  list(etiket = k, ad = paste0("g_duy_", k), fonk = "sl_capraz", anahtar = anahtar(z$A, z$W, z$w, z$katlar, tohum_sl, sl_anahtar),
       arg = list(Y = z$A, X = z$W, w = z$w, katlar = z$katlar, tohum = tohum_sl))
})
cl <- kume_basla(iplik)
g_duy <- gorev_calistir(cl, g_gorev)
q_gorev <- unlist(lapply(names(duy_tanim), function(k) {
  z <- duy_tanim[[k]]
  lapply(z$sonuc, function(y) list(etiket = paste(k, y), ad = paste0("tmle_duy_", k, "_", y), fonk = "tmle_kur",
                                   anahtar = anahtar(z$veri[[y]], z$A, z$W, z$w, z$hh, z$katlar, gbound, tohum_sl, g_duy[[k]]$coef, sl_anahtar),
                                   arg = list(Y = z$veri[[y]], A = z$A, W = z$W, w = z$w, hh = z$hh, katlar = z$katlar, gbound = gbound, tohum = tohum_sl, g_hazir = g_duy[[k]])))
}), recursive = FALSE)
tmle_duy <- gorev_calistir(cl, q_gorev)
tmle_duy <- setNames(lapply(q_gorev, function(gv) {
  k <- strsplit(gv$etiket, " ")[[1]]
  z <- duy_tanim[[k[1]]]
  if_hane_duzelt(tmle_duy[[gv$etiket]], z$veri[[k[2]]], z$A, z$W, z$w, z$hh, gbound, k[1], k[2])
}), vapply(q_gorev, `[[`, "", "etiket"))
doz_f <- function(x, ww) {
  x <- copy(x)
  x[, `:=`(cig4f = factor(cig4, levels = 1:4), agirlik_ = ww / mean(ww))]
  rbindlist(lapply(sonuc_birincil, function(y) {
    fit <- suppressWarnings(glm(glm_formul(y, "cig4f", "L1"), data = x, weights = agirlik_, family = quasibinomial(), control = glm.control(maxit = 100)))
    if (!fit$converged) stop("doz_f yakınsamadı: ", y)
    data.table(sonuc = y, duzey = 1:4, risk = vapply(1:4, function(k) {
      xk <- copy(x)
      xk[, cig4f := factor(k, levels = 1:4)]
      sum(ww * predict(fit, newdata = xk, type = "response")) / sum(ww)
    }, 0))
  }))
}
doz_boot <- onbellek("boot_doz", anahtar(u[, c("hh", "w", "cig4", sonuc_birincil, "yas", "kadin", "egitim4", "gelir5", "evli", "yalniz", "kronik4", "sgk", "ibbs1", "kis_hareket", "kis_bilis", "kis_psiko", "kis_duyusal"), with = FALSE], carpan, deparse(glm_formul), deparse(doz_f)), {
  parallel::clusterExport(cl, c("u", "carpan", "hh_idx", "sonuc_birincil", "doz_f"), envir = environment())
  nokta <- doz_f(u, u$w)
  bt <- parallel::parLapplyLB(cl, seq_len(B_boot), function(b) {
    m <- carpan[hh_idx, b]
    s <- m > 0L
    r <- doz_f(u[s], u$w[s] * m[s])
    r$b <- b
    r
  })
  list(nokta = nokta, boot = rbindlist(bt))
})
parallel::stopCluster(cl)
sure_ekle("duyarlılık analizleri: uyumlar", t0)

t0 <- Sys.time()
# boot_tekrar() Codes/r_boot.R'de (v1.1'de taşındı, gövde aynı)
boot_x <- u[, c("hh", "w", "cig_ciddi", "dis_acik", sonuc_birincil), with = FALSE]
boot_anahtar <- anahtar(boot_x, W1, carpan, gbound, V_kat, tohum_kat, tohum_sl, sl_anahtar, deparse(boot_tekrar))
boot_klasor <- file.path(onb_dir, paste0("boot_tmle_", boot_anahtar))
dir.create(boot_klasor, showWarnings = FALSE)
pilot_yol <- file.path("Results", "log", "pilot_sureleri.csv")
if (!file.exists(pilot_yol)) {
  pilot <- list()
  tp <- Sys.time()
  invisible(sl_capraz(A, W1, w_norm, katlar, tohum = tohum_sl + 99L))
  pilot$g_sl_capraz <- as.numeric(difftime(Sys.time(), tp, units = "secs"))
  tp <- Sys.time()
  invisible(tmle_kur(u$bakim_aile, A, W1, w_norm, u$hh, katlar, gbound, tohum_sl + 99L, g_hazir = g_ana))
  pilot$tmle_bir_sonuc_Q_ve_hedefleme <- as.numeric(difftime(Sys.time(), tp, units = "secs"))
  pilot_klasor <- file.path(onb_dir, "pilot_boot")
  dir.create(pilot_klasor, showWarnings = FALSE)
  unlink(file.path(pilot_klasor, "*"))
  tp <- Sys.time()
  invisible(boot_tekrar(1L, boot_x, W1, carpan, hh_idx, sonuc_birincil, gbound, V_kat, tohum_kat, tohum_sl, pilot_klasor))
  pilot$bootstrap_bir_tekrar_tek_cekirdek <- as.numeric(difftime(Sys.time(), tp, units = "secs"))
  cl <- kume_basla(iplik)
  tp <- Sys.time()
  invisible(parallel::parLapply(cl, 2:(iplik + 1L), boot_tekrar, veri = boot_x, W = W1, carpan = carpan, hh_idx = hh_idx, sonuc_ad = sonuc_birincil, gbound = gbound,
                                V = V_kat, tohum_kat = tohum_kat, tohum_sl = tohum_sl, klasor = pilot_klasor))
  pilot$bootstrap_14_tekrar_14_isci <- as.numeric(difftime(Sys.time(), tp, units = "secs"))
  parallel::stopCluster(cl)
  unlink(pilot_klasor, recursive = TRUE)
  if (cf_calistir) {  # v1.1 (K110): pilotun causal forest adımı da bayrağın arkasında
    tp <- Sys.time()
    invisible(grf::causal_forest(as.matrix(W1), u$bakim_aile, A, sample.weights = w_norm, clusters = hh_idx, num.trees = 4000, honesty = TRUE, seed = 1L, num.threads = iplik))
    pilot$causal_forest_4000_agac_14_iplik <- as.numeric(difftime(Sys.time(), tp, units = "secs"))
  }
  pilot_tab <- data.table(adim = names(pilot), saniye = round(unlist(pilot), 1))
  pilot_tab <- rbind(pilot_tab, data.table(adim = "tahmin: 1000 bootstrap tekrarı (14 işçi), dakika", saniye = round(1000 * pilot$bootstrap_14_tekrar_14_isci / 14 / 60, 1)),
                     if (cf_calistir) data.table(adim = "tahmin: 10 causal forest (ana + RATE yarıları), dakika", saniye = round(10 * pilot$causal_forest_4000_agac_14_iplik / 60, 1)))
  fwrite(pilot_tab, pilot_yol)
  ilerleme(paste("Pilot:", paste(pilot_tab$adim, pilot_tab$saniye, collapse = "; ")))
}
pilot_tab <- fread(pilot_yol)
B_tmle <- B_boot
if (pilot_tab[adim == "tahmin: 1000 bootstrap tekrarı (14 işçi), dakika", saniye] > 240) ilerleme("Uyarı: pilot tahmini 240 dakikayı aşıyor; B = 1000 korunuyor (K13, K47)")
eksik_b <- setdiff(seq_len(B_tmle), as.integer(substr(list.files(boot_klasor, "^b[0-9]+[.]rds$"), 2L, 5L)))
if (length(eksik_b)) {
  ilerleme(sprintf("TMLE bootstrap: %d tekrar eksik; %d işçiyle başlıyor", length(eksik_b), iplik))
  cl <- kume_basla(iplik)
  parcalar <- split(eksik_b, ceiling(seq_along(eksik_b) / (iplik * 5L)))
  for (p in seq_along(parcalar)) {
    invisible(parallel::parLapplyLB(cl, parcalar[[p]], boot_tekrar, veri = boot_x, W = W1, carpan = carpan, hh_idx = hh_idx, sonuc_ad = sonuc_birincil, gbound = gbound,
                                    V = V_kat, tohum_kat = tohum_kat, tohum_sl = tohum_sl, klasor = boot_klasor))
    ilerleme(sprintf("TMLE bootstrap: %d/%d tamam", B_tmle - length(eksik_b) + sum(lengths(parcalar[seq_len(p)])), B_tmle))
  }
  parallel::stopCluster(cl)
}
boot_liste <- lapply(seq_len(B_tmle), function(b) readRDS(file.path(boot_klasor, sprintf("b%04d.rds", b))))
boot_tmle <- rbindlist(lapply(boot_liste, function(r) {
  data.table(b = r$b, N_toplam = r$N_toplam, N_maruz = r$N_maruz, N_acik = r$N_acik, saniye = r$saniye,
             as.data.table(as.list(setNames(unlist(lapply(sonuc_birincil, function(y) r[[y]])), paste0(rep(sonuc_birincil, each = 7), "_", names(r[[sonuc_birincil[1]]]))))))
}))
saveRDS(boot_tmle, file.path(onb_dir, "boot_tmle_cekilisler.rds"))
sure_ekle("TMLE bootstrap", t0)

t0 <- Sys.time()
duyarlilik <- rbindlist(lapply(q_gorev, function(gv) {
  f <- tmle_duy[[gv$etiket]]
  k <- strsplit(gv$etiket, " ")[[1]]
  r <- data.table(kod = k[1], analiz = duy_tanim[[k[1]]]$analiz, sonuc = k[2], buyukluk = "ATE (percentage points)", tahmin = 100 * f$ATE, alt = 100 * f$ATE_ci[1], ust = 100 * f$ATE_ci[2],
                  aralik_turu = "95% CI (influence function)", n = length(duy_tanim[[k[1]]]$A), n_maruz = sum(duy_tanim[[k[1]]]$A))
  if (k[2] == "bakim_aile" && k[1] %chin% c("A", "B", "C", "D", "F")) r <- rbind(r, copy(r)[, `:=`(buyukluk = "ATT (percentage points)", tahmin = 100 * f$ATT, alt = 100 * f$ATT_ci[1], ust = 100 * f$ATT_ci[2])])
  r
}))
ana_satir <- rbindlist(lapply(sonuc_birincil, function(y) data.table(kod = "0", analiz = "Main analysis (L1, TMLE)", sonuc = y, buyukluk = "ATE (percentage points)", tahmin = 100 * tmle_ana[[y]]$ATE,
                                                                     alt = 100 * tmle_ana[[y]]$ATE_ci[1], ust = 100 * tmle_ana[[y]]$ATE_ci[2], aralik_turu = "95% CI (influence function)", n = nrow(u), n_maruz = sum(A))))
ana_satir <- rbind(ana_satir, data.table(kod = "0", analiz = "Main analysis (L1, TMLE)", sonuc = "bakim_aile", buyukluk = "ATT (percentage points)", tahmin = 100 * tmle_ana$bakim_aile$ATT,
                                         alt = 100 * tmle_ana$bakim_aile$ATT_ci[1], ust = 100 * tmle_ana$bakim_aile$ATT_ci[2], aralik_turu = "95% CI (influence function)", n = nrow(u), n_maruz = sum(A)))
doz_ozet <- doz_boot$boot[, .(alt = quantile(risk, 0.025), ust = quantile(risk, 0.975)), by = .(sonuc, duzey)]
doz_ozet <- merge(doz_boot$nokta, doz_ozet, by = c("sonuc", "duzey"))
doz_fark <- merge(doz_boot$boot, doz_boot$boot[duzey == 1L, .(sonuc, b, r1 = risk)], by = c("sonuc", "b"))[, .(alt = quantile(risk - r1, 0.025), ust = quantile(risk - r1, 0.975)), by = .(sonuc, duzey)]
doz_fark <- merge(merge(doz_boot$nokta, doz_boot$nokta[duzey == 1L, .(sonuc, r1 = risk)], by = "sonuc")[, .(sonuc, duzey, tahmin = risk - r1)], doz_fark, by = c("sonuc", "duzey"))
doz_ad <- "C. Exposure definition: four levels of chewing difficulty, standardized risks (logistic model)"
duy_C2 <- rbind(doz_ozet[, .(kod = "C", analiz = doz_ad, sonuc, buyukluk = paste0("Standardized risk, %, level ", duzey),
                             tahmin = 100 * risk, alt = 100 * alt, ust = 100 * ust, aralik_turu = "95% CI (bootstrap)", n = nrow(u), n_maruz = NA_integer_)],
                doz_fark[duzey > 1L, .(kod = "C", analiz = doz_ad, sonuc, buyukluk = paste0("Risk difference vs level 1, percentage points, level ", duzey),
                                       tahmin = 100 * tahmin, alt = 100 * alt, ust = 100 * ust, aralik_turu = "95% CI (bootstrap)", n = nrow(u), n_maruz = NA_integer_)])
glm_ozet <- glm_boot[, .(alt = quantile(ATE, 0.025), ust = quantile(ATE, 0.975), att_alt = quantile(ATT, 0.025), att_ust = quantile(ATT, 0.975)), by = sonuc]
fark_E <- merge(boot_tmle[, .(b, bakim_aile = bakim_aile_ATE, dis12 = dis12_ATE)], glm_boot[sonuc %chin% sonuc_birincil, .(b, sonuc, glm = ATE)], by = "b")
fark_E[, tmle := fifelse(sonuc == "bakim_aile", bakim_aile, dis12)]
e_ad <- "E. Estimator: logistic regression with marginal standardization"
duy_E <- rbindlist(lapply(sonuc_birincil, function(y) {
  fb <- fark_E[sonuc == y, tmle - glm]
  rbind(data.table(kod = "E", analiz = e_ad, sonuc = y, buyukluk = "ATE (percentage points)", tahmin = 100 * glm_nokta[[y]][["ATE"]],
                   alt = 100 * glm_ozet[sonuc == y, alt], ust = 100 * glm_ozet[sonuc == y, ust], aralik_turu = "95% CI (bootstrap)", n = nrow(u), n_maruz = sum(A)),
        data.table(kod = "E", analiz = e_ad, sonuc = y, buyukluk = "TMLE minus logistic ATE (percentage points)", tahmin = 100 * (tmle_ana[[y]]$ATE - glm_nokta[[y]][["ATE"]]),
                   alt = 100 * quantile(fb, 0.025, names = FALSE), ust = 100 * quantile(fb, 0.975, names = FALSE), aralik_turu = "95% CI (bootstrap)", n = nrow(u), n_maruz = sum(A)))
}))
rr_boot <- rbindlist(lapply(sonuc_birincil, function(y) data.table(sonuc = y, rr = boot_tmle[[paste0(y, "_RR")]])))
bc_aralik <- function(b, est) {
  z0 <- qnorm(mean(b < est))
  unname(quantile(b, pnorm(2 * z0 + qnorm(c(0.025, 0.975)))))
}
boot_tani <- rbindlist(lapply(sonuc_birincil, function(y) rbindlist(lapply(c("ATE", "ATT", "RR"), function(v) {
  b <- boot_tmle[[paste0(y, "_", v)]]
  est <- tmle_ana[[y]][[v]]
  bc <- bc_aralik(b, est)
  data.table(sonuc = y, buyukluk = v, tahmin = est, boot_ortalama = mean(b), sapma = mean(b) - est, z0 = qnorm(mean(b < est)),
             yuzdelik_alt = quantile(b, 0.025, names = FALSE), yuzdelik_ust = quantile(b, 0.975, names = FALSE), bc_alt = bc[1], bc_ust = bc[2])
}))))
fwrite(boot_tani, "Results/Supplementary/bootstrap_sapma.csv")
e_sinir <- function(rr, lo, hi) {
  ev <- EValue::evalues.RR(rr, lo, hi)
  if (lo <= 1 && hi >= 1) 1 else if (rr > 1) ev["E-values", "lower"] else ev["E-values", "upper"]
}
evalue <- rbindlist(lapply(sonuc_birincil, function(y) {
  rr <- tmle_ana[[y]]$RR
  lo <- quantile(rr_boot[sonuc == y, rr], 0.025, names = FALSE)
  hi <- quantile(rr_boot[sonuc == y, rr], 0.975, names = FALSE)
  ev <- EValue::evalues.RR(rr, lo, hi)
  bc <- boot_tani[sonuc == y & buyukluk == "RR"]
  data.table(sonuc = y, RR = rr, RR_alt = lo, RR_ust = hi, E_nokta = ev["E-values", "point"], E_sinir = e_sinir(rr, lo, hi), RR_alt_if = tmle_ana[[y]]$RR_ci[1], RR_ust_if = tmle_ana[[y]]$RR_ci[2],
             E_sinir_if = e_sinir(rr, tmle_ana[[y]]$RR_ci[1], tmle_ana[[y]]$RR_ci[2]), RR_alt_bc = bc$bc_alt, RR_ust_bc = bc$bc_ust, E_sinir_bc = e_sinir(rr, bc$bc_alt, bc$bc_ust))
}))
fwrite(evalue, "Results/Supplementary/evalue.csv")
g_ad <- "G. Unmeasured confounding: E-value for the risk ratio"
duy_G <- rbind(evalue[, .(kod = "G", analiz = g_ad, sonuc, buyukluk = "Risk ratio (TMLE)", tahmin = RR, alt = RR_alt, ust = RR_ust, aralik_turu = "95% CI (bootstrap)", n = nrow(u), n_maruz = sum(A))],
               evalue[, .(kod = "G", analiz = g_ad, sonuc, buyukluk = "E-value, point estimate", tahmin = E_nokta, alt = NA_real_, ust = NA_real_, aralik_turu = "", n = nrow(u), n_maruz = sum(A))],
               evalue[, .(kod = "G", analiz = g_ad, sonuc, buyukluk = "E-value, confidence limit closest to 1 (percentile bootstrap interval)", tahmin = E_sinir, alt = NA_real_, ust = NA_real_, aralik_turu = "", n = nrow(u), n_maruz = sum(A))],
               evalue[, .(kod = "G", analiz = g_ad, sonuc, buyukluk = "E-value, confidence limit closest to 1 (bias-corrected bootstrap interval)", tahmin = E_sinir_bc, alt = NA_real_, ust = NA_real_, aralik_turu = "", n = nrow(u), n_maruz = sum(A))],
               evalue[, .(kod = "G", analiz = g_ad, sonuc, buyukluk = "E-value, confidence limit closest to 1 (influence-function interval)", tahmin = E_sinir_if, alt = NA_real_, ust = NA_real_, aralik_turu = "", n = nrow(u), n_maruz = sum(A))])
h_sec <- c(E_cig_ciddi = "cig_ciddi", E_dis12 = "dis12", E_dis_acik = "dis_acik", HI_E_lpm = "dis12")
duy_H <- rbindlist(lapply(names(h_sec), function(k) rbind(
  esitlik_ozet[olcu == k & siralama == "esdeger_gelir", .(kod = "H", analiz = "H. Ranking variable: equivalized income (main)", sonuc = h_sec[[k]], buyukluk = sub("_lpm", "", k), tahmin, alt, ust, aralik_turu, n = nrow(u), n_maruz = NA_integer_)],
  esitlik_ozet[olcu == k & siralama == "ham_bant", .(kod = "H", analiz = "H. Ranking variable: unadjusted household income band", sonuc = h_sec[[k]], buyukluk = sub("_lpm", "", k), tahmin, alt, ust, aralik_turu, n = nrow(u), n_maruz = NA_integer_)])))
duy_K <- rbindlist(lapply(c(0.01, 0.05), function(gb) rbindlist(lapply(sonuc_birincil, function(y) {
  f <- tmle_ana[[y]]
  r <- if_hane_duzelt(list(Q0 = f$Q0, Q1 = f$Q1, g = g_ana), u[[y]], A, W1, w_norm, u$hh, gb, "K", y)
  k_ad <- paste0("K. Truncation bound for the propensity score: ", gb, " (main analysis: ", gbound, ")")
  rk <- data.table(kod = "K", analiz = k_ad, sonuc = y, buyukluk = "ATE (percentage points)",
                   tahmin = 100 * r$ATE, alt = 100 * r$ATE_ci[1], ust = 100 * r$ATE_ci[2], aralik_turu = "95% CI (influence function)", n = nrow(u), n_maruz = sum(A),
                   kirpilan = sum(g_ana$pred < gb | g_ana$pred > 1 - gb))
  if (y == "bakim_aile") rk <- rbind(rk, copy(rk)[, `:=`(buyukluk = "ATT (percentage points)", tahmin = 100 * r$ATT, alt = 100 * r$ATT_ci[1], ust = 100 * r$ATT_ci[2])])
  rk
}))))
duyarlilik <- rbind(ana_satir, duyarlilik[kod %chin% c("A", "B", "C")], duy_C2, duyarlilik[kod == "D"], duy_E, duyarlilik[kod == "F"], duy_G, duy_H, duyarlilik[startsWith(kod, "J")][, kod := "J"], duy_K, fill = TRUE)
fwrite(duyarlilik, "Results/Supplementary/duyarlilik.csv")
duy_json <- copy(duyarlilik)[, sira_no := seq_len(.N), by = .(kod, sonuc, buyukluk)][, anahtar := paste0(kod, sira_no)]
say$duyarlilik <- lapply(split(duy_json, by = c("anahtar", "sonuc", "buyukluk")), function(x) as.list(x[, .(analiz, tahmin, alt, ust, n, n_maruz)]))
say$evalue <- lapply(split(evalue, by = "sonuc"), as.list)
sure_ekle("duyarlılık analizleri", t0)

t0 <- Sys.time()
diyet_doz_sonuc <- c("meyve_gunluk", "sebze_gunluk", "ms_hicbiri_gunluk", "kirmizi_et_4", "bki_dusuk")
doz2_f <- function(x, ww) {
  x <- copy(x)
  x[, `:=`(cig4f = factor(cig4, levels = 1:4), agirlik_ = ww / mean(ww))]
  rbindlist(lapply(diyet_doz_sonuc, function(y) {
    fit <- suppressWarnings(glm(glm_formul(y, "cig4f", "L1"), data = x, weights = agirlik_, family = quasibinomial(), control = glm.control(maxit = 100)))
    if (!fit$converged) stop("doz2_f yakınsamadı: ", y)
    data.table(sonuc = y, duzey = 1:4, risk = vapply(1:4, function(k) {
      xk <- copy(x)
      xk[, cig4f := factor(k, levels = 1:4)]
      sum(ww * predict(fit, newdata = xk, type = "response")) / sum(ww)
    }, 0))
  }))
}
doz2_boot <- onbellek("boot_doz_diyet", anahtar(u[, c("hh", "w", "cig4", diyet_doz_sonuc, "yas", "kadin", "egitim4", "gelir5", "evli", "yalniz", "kronik4", "sgk", "ibbs1", "kis_hareket", "kis_bilis", "kis_psiko", "kis_duyusal"), with = FALSE],
                                                  carpan, deparse(glm_formul), deparse(doz2_f)), {
  cl <- kume_basla(iplik)
  parallel::clusterExport(cl, c("u", "carpan", "hh_idx", "diyet_doz_sonuc", "doz2_f"), envir = environment())
  nokta <- doz2_f(u, u$w)
  bt <- parallel::parLapplyLB(cl, seq_len(B_boot), function(b) {
    m <- carpan[hh_idx, b]
    s <- m > 0L
    r <- doz2_f(u[s], u$w[s] * m[s])
    r$b <- b
    r
  })
  parallel::stopCluster(cl)
  list(nokta = nokta, boot = rbindlist(bt))
})
doz2 <- merge(doz2_boot$nokta, doz2_boot$boot[, .(alt = quantile(risk, 0.025), ust = quantile(risk, 0.975)), by = .(sonuc, duzey)], by = c("sonuc", "duzey"))
doz2 <- merge(doz2, u[, .(n = .N, olay_ham = NA_integer_), keyby = .(duzey = cig4)], by = "duzey")
doz2[, olay := mapply(function(y, k) sum(u[[y]][u$cig4 == k]), sonuc, duzey)]
duy_L <- doz2[, .(kod = "L", analiz = "L. Diet indicators and BMI <22 kg/m^{2} by level of chewing difficulty: standardized prevalence (logistic model, L1; added after the main results were seen)",
                  sonuc, buyukluk = paste0("Standardized prevalence, %, level ", duzey, " (unweighted n = ", n, ")"), tahmin = 100 * risk, alt = 100 * alt, ust = 100 * ust,
                  aralik_turu = "95% CI (bootstrap)", n, n_maruz = NA_integer_)]
setorder(duy_L, sonuc, buyukluk)
adl_besl <- suppressWarnings(as.integer(u$ZORLUKCEKME_BESLENME))
adl_diger <- as.matrix(u[, lapply(.SD, function(v) suppressWarnings(as.integer(v))), .SDcols = setdiff(adl_maddeleri, "ZORLUKCEKME_BESLENME")])
adl_guc_b <- as.integer(rowSums(adl_diger >= 2L) > 0L)
yalniz_besl <- adl_besl >= 2L & adl_guc_b == 0L
besl_ozet <- data.table(beslenmede_guclugu_olan = sum(adl_besl >= 2L), yalniz_beslenmede_guclugu_olan = sum(yalniz_besl),
                        yalniz_beslenme_ek_yardim_isteyen = sum(yalniz_besl & u$FAZLAYARDIMALMA_KISSLBAKM_R %chin% "1"),
                        yalniz_beslenme_ciddi_cigneme = sum(yalniz_besl & A == 1L), olay_ana = sum(u$karsilanmamis_adl), olay_alternatif = sum(u$karsilanmamis_adl_b),
                        maruz_olay_ana = sum(u$karsilanmamis_adl * A), maruz_olay_alternatif = sum(u$karsilanmamis_adl_b * A))
saveRDS(besl_ozet, file.path(veri_dir, "karsilanmamis_adl_beslenme_tam.rds"))
kucuk_gizle <- function(x) ifelse(!is.na(x) & x < 20, NA, x)
besl_yaz <- besl_ozet[, lapply(.SD, kucuk_gizle), .SDcols = setdiff(names(besl_ozet), c("olay_alternatif", "maruz_olay_alternatif"))]
fwrite(besl_yaz, "Results/denetim/karsilanmamis_adl_beslenme.csv")
tmle_adl_b <- onbellek("tmle_L1_karsilanmamis_adl_b", anahtar(u$karsilanmamis_adl_b, A, W1, w_norm, u$hh, katlar, gbound, tohum_sl, g_ana$coef, sl_anahtar),
                       tmle_kur(u$karsilanmamis_adl_b, A, W1, w_norm, u$hh, katlar, gbound, tohum_sl, g_hazir = g_ana))
tmle_adl_b <- if_hane_duzelt(tmle_adl_b, u$karsilanmamis_adl_b, A, W1, w_norm, u$hh, gbound, "M", "karsilanmamis_adl_b")
if_karsi_tab <- rbindlist(if_karsi)
if_karsi_tab[, `:=`(se_orani = se_yeni / se_eski, sifir_durumu_degisti = sifir_eski != sifir_yeni)]
fwrite(if_karsi_tab, "Results/denetim/if_varyans_karsilastirma.csv")
arrow::write_parquet(rbindlist(if_bilesen), file.path(veri_dir, "if_bilesenleri.parquet"))
ilerleme(sprintf("A1 etki fonksiyonu varyansı (hane içinde toplam): %d satır; SE oranı %.3f–%.3f; sıfırı içerme durumu değişen %d", nrow(if_karsi_tab),
                 min(if_karsi_tab$se_orani), max(if_karsi_tab$se_orani), sum(if_karsi_tab$sifir_durumu_degisti)))
m_ad <- "M. Unmet need for help with personal care, alternative definition excluding difficulty feeding oneself (added after the main results were seen)"
duy_M <- rbind(
  data.table(kod = "M", analiz = m_ad, sonuc = "karsilanmamis_adl", buyukluk = "ATE (percentage points), main definition", tahmin = 100 * tmle_ana$karsilanmamis_adl$ATE,
             alt = 100 * tmle_ana$karsilanmamis_adl$ATE_ci[1], ust = 100 * tmle_ana$karsilanmamis_adl$ATE_ci[2], aralik_turu = "95% CI (influence function)", n = nrow(u), n_maruz = sum(A)),
  data.table(kod = "M", analiz = m_ad, sonuc = "karsilanmamis_adl", buyukluk = "ATE (percentage points), definition excluding feeding", tahmin = 100 * tmle_adl_b$ATE,
             alt = 100 * tmle_adl_b$ATE_ci[1], ust = 100 * tmle_adl_b$ATE_ci[2], aralik_turu = "95% CI (influence function)", n = nrow(u), n_maruz = sum(A)),
  data.table(kod = "M", analiz = m_ad, sonuc = "karsilanmamis_adl", buyukluk = "Older adults reporting difficulty only with feeding oneself, n", tahmin = besl_ozet$yalniz_beslenmede_guclugu_olan,
             alt = NA_real_, ust = NA_real_, aralik_turu = "", n = nrow(u), n_maruz = kucuk_gizle(besl_ozet$yalniz_beslenme_ciddi_cigneme)),
  data.table(kod = "M", analiz = m_ad, sonuc = "karsilanmamis_adl", buyukluk = "Of these, needing (more) help, n", tahmin = kucuk_gizle(besl_ozet$yalniz_beslenme_ek_yardim_isteyen),
             alt = NA_real_, ust = NA_real_, aralik_turu = "", n = nrow(u), n_maruz = NA_integer_))
duyarlilik <- rbind(duyarlilik, duy_L, duy_M, fill = TRUE)
fwrite(duyarlilik, "Results/Supplementary/duyarlilik.csv")
duy_json <- copy(duyarlilik)[, sira_no := seq_len(.N), by = .(kod, sonuc, buyukluk)][, anahtar := paste0(kod, sira_no)]
say$duyarlilik <- lapply(split(duy_json, by = c("anahtar", "sonuc", "buyukluk")), function(x) as.list(x[, .(analiz, tahmin, alt, ust, n, n_maruz)]))
say$karsilanmamis_adl_beslenme <- as.list(besl_yaz)
sure_ekle("sonuç sonrası ek analizler (Ek B 4a, 4b)", t0)
source("Codes/analiz_r1.R", encoding = "UTF-8")  # v1.1: Model 1, yeni ikincil sonuçlar, ek ayırt edicilik (K98–)

t0 <- Sys.time()
senaryo_yol <- file.path("Girdi", "senaryo_parametreleri.csv")
maliyet_yol <- file.path("Girdi", "birim_maliyetler.csv")
parasal_hazir <- file.exists(senaryo_yol) && file.exists(maliyet_yol)
if (!parasal_hazir) {
  ilerleme("Aşama 4 senaryo dosyasını bekliyor: Girdi/senaryo_parametreleri.csv yok; parasal değerleme atlandı")
  say$parasal <- list(durum = "Girdi/senaryo_parametreleri.csv bekleniyor")
} else {
  par_tab <- fread(senaryo_yol, encoding = "UTF-8")
  maliyet_tab <- fread(maliyet_yol, encoding = "UTF-8")
  gerekli <- c("dis_muayene_tl", "dis_muayene_katilim_tl", "panoramik_tl", "panoramik_pay", "protez_cene_tl", "protez_pay", "protez_cene_sayisi", "protez_katilim_orani",
               "erisim_orani", "bakim_haftalik_saat", "bakim_saatlik_ucret_tl", "hafta_yil", "tufe_2026_2025", "ppp_2025_gdp")
  if (!all(gerekli %chin% par_tab$kod)) stop("senaryo_parametreleri.csv içinde eksik parametre: ", paste(setdiff(gerekli, par_tab$kod), collapse = ", "))
  if (any(par_tab$psa_dagilim == "ucgen" & !(par_tab$psa_min <= par_tab$psa_mod & par_tab$psa_mod <= par_tab$psa_max), na.rm = TRUE)) stop("Üçgen dağılım parametreleri sıralı değil")
  ucg <- par_tab[psa_dagilim == "ucgen"]
  if (nrow(ucg) && any(abs(as.numeric(ucg$psa_min) - as.numeric(ucg$alt)) > 1e-9 | abs(as.numeric(ucg$psa_mod) - as.numeric(ucg$temel)) > 1e-9 | abs(as.numeric(ucg$psa_max) - as.numeric(ucg$ust)) > 1e-9))
    stop("Üçgen dağılımlı parametrelerde psa_min/psa_mod/psa_max alt/temel/üst ile aynı değil: ", paste(ucg$kod, collapse = ", "))
  if (any(par_tab$psa_dagilim == "senaryo" & par_tab$kod != "erisim_orani")) stop("'senaryo' dağılımı yalnız erisim_orani için tanımlı")
  bakim_parametreleri <- c("bakim_haftalik_saat", "bakim_saatlik_ucret_tl")
  b16 <- suppressWarnings(as.numeric(maliyet_tab[parametre_kodu == "B16", deger]))
  ucret_ust_bek <- round(b16 * as.numeric(par_tab[kod == "tufe_2026_2025", temel]), 2)
  if (length(ucret_ust_bek) == 1L && !is.na(ucret_ust_bek) && abs(ucret_ust_bek - as.numeric(par_tab[kod == "bakim_saatlik_ucret_tl", ust])) > 0.005)
    ilerleme(sprintf("UYARI: bakim_saatlik_ucret_tl üst değeri (%s) B16 × tufe_2026_2025 (%.2f) ile tutmuyor; Girdi dosyasında birlikte güncellenmeli", par_tab[kod == "bakim_saatlik_ucret_tl", ust], ucret_ust_bek))
  deger <- function(kolon) setNames(as.numeric(par_tab[[kolon]]), par_tab$kod)
  P_alt <- deger("alt")
  P_tem <- deger("temel")
  P_ust <- deger("ust")
  ppp_bol <- function(try2026, p = P_tem) try2026 / p[["tufe_2026_2025"]] / p[["ppp_2025_gdp"]]
  N65 <- sum(u$w)
  N_maruz <- sum(u$w * A)
  N_acik <- sum(u$w * u$dis_acik)
  if (anyNA(u$sgk)) stop("sgk değişkeninde eksik değer var")
  N_acik_sgk <- sum(u$w * u$dis_acik * u$sgk)
  N_acik_kontrol <- colSums((u$w * u$dis_acik) * carpan[hh_idx, boot_tmle$b, drop = FALSE])
  if (max(abs(N_acik_kontrol - boot_tmle$N_acik)) > 1e-6 * N_acik) stop("bootstrap çarpanlarıyla N_acik yeniden kurulamadı")
  boot_tmle[, N_acik_sgk := colSums((u$w * u$dis_acik * u$sgk) * carpan[hh_idx, boot_tmle$b, drop = FALSE])]
  att_bakim <- tmle_ana$bakim_aile$ATT
  A_fazla <- att_bakim * N_maruz
  dis_kisi <- function(p) list(toplam = p[["dis_muayene_tl"]] + p[["panoramik_pay"]] * p[["panoramik_tl"]] + p[["protez_pay"]] * p[["protez_cene_sayisi"]] * p[["protez_cene_tl"]],
                               sgk = (p[["dis_muayene_tl"]] - p[["dis_muayene_katilim_tl"]]) + p[["panoramik_pay"]] * p[["panoramik_tl"]] +
                                 p[["protez_pay"]] * p[["protez_cene_sayisi"]] * p[["protez_cene_tl"]] * (1 - p[["protez_katilim_orani"]]))
  dis_butce <- function(p, n_acik = N_acik, erisim = p[["erisim_orani"]], n_sgk = N_acik_sgk) { k <- dis_kisi(p); list(toplam = n_acik * erisim * k$toplam, sgk = n_sgk * erisim * k$sgk) }
  bakim_deger <- function(p, a_fazla = A_fazla) a_fazla * p[["bakim_haftalik_saat"]] * p[["hafta_yil"]] * p[["bakim_saatlik_ucret_tl"]]
  tohum_psa <- 20261130L
  K_psa <- 10000L
  set.seed(tohum_psa)
  ucgen <- function(n, a, m, b) {
    v <- runif(n)
    fc <- (m - a) / (b - a)
    ifelse(v < fc, a + sqrt(v * (b - a) * (m - a)), b - sqrt((1 - v) * (b - a) * (b - m)))
  }
  psa_b <- sample.int(nrow(boot_tmle), K_psa, replace = TRUE)
  psa_par <- as.data.table(lapply(setNames(par_tab$kod, par_tab$kod), function(k) {
    r <- par_tab[kod == k]
    if (r$psa_dagilim == "ucgen") {
      if (r$psa_min == r$psa_max) rep(r$psa_mod, K_psa) else ucgen(K_psa, r$psa_min, r$psa_mod, r$psa_max)
    } else if (r$psa_dagilim == "senaryo") {
      rep(1, K_psa)
    } else {
      rep(r$temel, K_psa)
    }
  }))
  psa_par[, erisim_orani := 1]
  psa <- data.table(cekilis = seq_len(K_psa), b = boot_tmle$b[psa_b], N_acik = boot_tmle$N_acik[psa_b], N_acik_sgk = boot_tmle$N_acik_sgk[psa_b], N_maruz = boot_tmle$N_maruz[psa_b], ATT = boot_tmle$bakim_aile_ATT[psa_b])
  psa[, A_fazla := ATT * N_maruz]
  kisi <- dis_kisi(psa_par)
  psa[, `:=`(dis_toplam = N_acik * kisi$toplam, dis_sgk = N_acik_sgk * kisi$sgk,
             bakim = A_fazla * psa_par$bakim_haftalik_saat * psa_par$hafta_yil * psa_par$bakim_saatlik_ucret_tl)]
  saveRDS(list(psa = psa, par = psa_par), file.path(onb_dir, paste0("psa_cekilisler_", anahtar(par_tab, boot_tmle$b, tohum_psa, K_psa), ".rds")))
  psa_ozet <- rbindlist(lapply(c("dis_toplam", "dis_sgk", "bakim"), function(k) data.table(kalem = k, cekilis = K_psa, ortalama = mean(psa[[k]]), medyan = median(psa[[k]]),
                                                                                       alt = quantile(psa[[k]], 0.025, names = FALSE), ust = quantile(psa[[k]], 0.975, names = FALSE))))
  psa_ozet[, `:=`(ortalama_ppp = ppp_bol(ortalama), alt_ppp = ppp_bol(alt), ust_ppp = ppp_bol(ust), aralik_turu = "95% uncertainty interval (PSA)")]
  fwrite(psa_ozet, "Results/Supplementary/psa_ozet.csv")
  psa_tohumla <- function(tohum) {
    set.seed(tohum)
    pb <- sample.int(nrow(boot_tmle), K_psa, replace = TRUE)
    pp <- as.data.table(lapply(setNames(par_tab$kod, par_tab$kod), function(k) {
      r <- par_tab[kod == k]
      if (r$psa_dagilim == "ucgen") { if (r$psa_min == r$psa_max) rep(r$psa_mod, K_psa) else ucgen(K_psa, r$psa_min, r$psa_mod, r$psa_max) } else if (r$psa_dagilim == "senaryo") rep(1, K_psa) else rep(r$temel, K_psa)
    }))
    pp[, erisim_orani := 1]
    kk <- dis_kisi(pp)
    v <- list(dis_toplam = boot_tmle$N_acik[pb] * kk$toplam, dis_sgk = boot_tmle$N_acik_sgk[pb] * kk$sgk,
              bakim = boot_tmle$bakim_aile_ATT[pb] * boot_tmle$N_maruz[pb] * pp$bakim_haftalik_saat * pp$hafta_yil * pp$bakim_saatlik_ucret_tl)
    rbindlist(lapply(names(v), function(k) data.table(tohum = tohum, kalem = k, ortalama = mean(v[[k]]), alt = quantile(v[[k]], 0.025, names = FALSE), ust = quantile(v[[k]], 0.975, names = FALSE))))
  }
  eski_rs <- get(".Random.seed", envir = .GlobalEnv)
  psa_mc <- rbindlist(lapply(tohum_psa + 1:20, psa_tohumla))
  psa_mc <- merge(psa_mc, psa_ozet[, .(kalem, o0 = ortalama, a0 = alt, u0 = ust)], by = "kalem")
  psa_mc_ozet <- psa_mc[, .(ortalama_en_buyuk_goreli_fark = max(abs(ortalama / o0 - 1)), alt_en_buyuk_goreli_fark = max(abs(alt / a0 - 1)), ust_en_buyuk_goreli_fark = max(abs(ust / u0 - 1))), by = kalem]
  fwrite(psa_mc_ozet, "Results/Supplementary/psa_monte_carlo.csv")
  assign(".Random.seed", eski_rs, envir = .GlobalEnv)
  kutu_kur <- function(x, k) {
    kirp <- range(x)
    br <- pretty(kirp, 40)
    h <- hist(x, breaks = br, plot = FALSE)
    data.table(kalem = k, alt = head(h$breaks, -1), ust = tail(h$breaks, -1), pay = h$counts / length(x))
  }
  fwrite(rbindlist(lapply(c("dis_toplam", "dis_sgk", "bakim"), function(k) kutu_kur(psa[[k]], k))), file.path(fv_dir, "psa_histogram.csv"))
  tem_b <- dis_butce(replace(P_tem, "erisim_orani", 1))
  fwrite(psa_ozet[, .(kalem, ortalama, alt, ust, temel = c(dis_toplam = tem_b[["toplam"]], dis_sgk = tem_b[["sgk"]], bakim = bakim_deger(P_tem))[kalem])], file.path(fv_dir, "psa_ozet_fig.csv"))
  satir <- list()
  ekle <- function(kalem, senaryo, buyukluk, try, alt = NA_real_, ust = NA_real_, aralik = "", p = P_tem) {
    satir[[length(satir) + 1L]] <<- data.table(kalem = kalem, senaryo = senaryo, buyukluk = buyukluk, TRY = try, PPP = ppp_bol(try, p), alt = alt, ust = ust,
                                               alt_PPP = ppp_bol(alt, p), ust_PPP = ppp_bol(ust, p), aralik_turu = aralik, bin_yasli_basina = 1000 * try / N65, maruz_kisi_basina = try / N_maruz)
  }
  boot_q <- function(x) quantile(x, c(0.025, 0.975), names = FALSE)
  satir[[length(satir) + 1L]] <- data.table(kalem = "dis", senaryo = "veri", buyukluk = "N_acik (kişi)", TRY = N_acik, PPP = NA_real_, alt = boot_q(boot_tmle$N_acik)[1], ust = boot_q(boot_tmle$N_acik)[2],
                                            alt_PPP = NA_real_, ust_PPP = NA_real_, aralik_turu = "95% CI (bootstrap)", bin_yasli_basina = 1000 * N_acik / N65, maruz_kisi_basina = N_acik / N_maruz)
  satir[[length(satir) + 1L]] <- data.table(kalem = "dis", senaryo = "veri", buyukluk = "N_acik_sgk (kişi)", TRY = N_acik_sgk, PPP = NA_real_, alt = boot_q(boot_tmle$N_acik_sgk)[1], ust = boot_q(boot_tmle$N_acik_sgk)[2],
                                            alt_PPP = NA_real_, ust_PPP = NA_real_, aralik_turu = "95% CI (bootstrap)", bin_yasli_basina = 1000 * N_acik_sgk / N65, maruz_kisi_basina = N_acik_sgk / N_maruz)
  satir[[length(satir) + 1L]] <- data.table(kalem = "bakim", senaryo = "veri", buyukluk = "N_maruz (kişi)", TRY = N_maruz, PPP = NA_real_, alt = boot_q(boot_tmle$N_maruz)[1], ust = boot_q(boot_tmle$N_maruz)[2],
                                            alt_PPP = NA_real_, ust_PPP = NA_real_, aralik_turu = "95% CI (bootstrap)", bin_yasli_basina = 1000 * N_maruz / N65, maruz_kisi_basina = 1)
  satir[[length(satir) + 1L]] <- data.table(kalem = "bakim", senaryo = "veri", buyukluk = "ATT (oran)", TRY = att_bakim, PPP = NA_real_, alt = boot_q(boot_tmle$bakim_aile_ATT)[1], ust = boot_q(boot_tmle$bakim_aile_ATT)[2],
                                            alt_PPP = NA_real_, ust_PPP = NA_real_, aralik_turu = "95% CI (bootstrap)", bin_yasli_basina = NA_real_, maruz_kisi_basina = NA_real_)
  satir[[length(satir) + 1L]] <- data.table(kalem = "bakim", senaryo = "veri", buyukluk = "A_fazla (kişi)", TRY = A_fazla, PPP = NA_real_, alt = boot_q(boot_tmle$bakim_aile_ATT * boot_tmle$N_maruz)[1],
                                            ust = boot_q(boot_tmle$bakim_aile_ATT * boot_tmle$N_maruz)[2], alt_PPP = NA_real_, ust_PPP = NA_real_, aralik_turu = "95% CI (bootstrap)",
                                            bin_yasli_basina = 1000 * A_fazla / N65, maruz_kisi_basina = att_bakim)
  for (er in sort(unique(c(P_alt[["erisim_orani"]], P_tem[["erisim_orani"]], P_ust[["erisim_orani"]])))) {
    pp <- P_tem
    pp[["erisim_orani"]] <- er
    b <- dis_butce(pp)
    olcek <- er / 1
    ekle("dis", paste0("temel; erişim ", er), "Toplam bedel (SUT)", b[["toplam"]], olcek * psa_ozet[kalem == "dis_toplam", alt], olcek * psa_ozet[kalem == "dis_toplam", ust], "95% uncertainty interval (PSA)")
    ekle("dis", paste0("temel; erişim ", er), "SGK net", b[["sgk"]], olcek * psa_ozet[kalem == "dis_sgk", alt], olcek * psa_ozet[kalem == "dis_sgk", ust], "95% uncertainty interval (PSA)")
  }
  cikti_f <- list(toplam = function(p) dis_butce(p)[["toplam"]], sgk = function(p) dis_butce(p)[["sgk"]], bakim = function(p) bakim_deger(p))
  yon_senaryo <- function(f, yon) {
    p0 <- replace(P_tem, "erisim_orani", 1)
    p <- p0
    secim <- list()
    for (k in setdiff(names(P_tem), "erisim_orani")) {
      if (P_alt[[k]] == P_ust[[k]]) next
      d_alt <- f(replace(p0, k, P_alt[[k]]))
      d_ust <- f(replace(p0, k, P_ust[[k]]))
      if (d_alt == d_ust) next
      uc <- if ((yon == "alt") == (d_alt < d_ust)) "alt" else "ust"
      p[[k]] <- if (uc == "alt") P_alt[[k]] else P_ust[[k]]
      secim[[k]] <- uc
    }
    list(p = p, deger = f(p), secim = secim)
  }
  senaryo_yon <- list()
  for (ck in names(cikti_f)) for (sn in c("alt", "ust")) {
    r <- yon_senaryo(cikti_f[[ck]], sn)
    senaryo_yon[[length(senaryo_yon) + 1L]] <- data.table(cikti = ck, senaryo = sn, parametre = names(r$secim), secilen_uc = unlist(r$secim), deger = vapply(names(r$secim), function(k) r$p[[k]], 0))
    if (ck == "bakim") ekle("bakim", paste0(sn, " parametreler"), "Yıllık yerine koyma değeri", r$deger)
    else ekle("dis", paste0(sn, " parametreler; erişim 1"), if (ck == "sgk") "SGK net" else "Toplam bedel (SUT)", r$deger)
  }
  senaryo_yon <- rbindlist(senaryo_yon)
  fwrite(senaryo_yon, "Results/Supplementary/senaryo_yonleri.csv")
  ekle("bakim", "temel", "Yıllık yerine koyma değeri", bakim_deger(P_tem), psa_ozet[kalem == "bakim", alt], psa_ozet[kalem == "bakim", ust], "95% uncertainty interval (PSA)")
  parasal <- rbindlist(satir)
  fwrite(parasal, "Results/parasal_degerleme.csv")
  tornado <- list()
  tem_dis <- dis_butce(replace(P_tem, "erisim_orani", 1))
  tem_bak <- bakim_deger(P_tem)
  for (k in setdiff(par_tab$kod, c("erisim_orani", "hafta_yil", "tufe_2026_2025", "ppp_2025_gdp"))) {
    if (P_alt[[k]] == P_ust[[k]]) next
    pa <- replace(P_tem, k, P_alt[[k]])
    pu <- replace(P_tem, k, P_ust[[k]])
    pa[["erisim_orani"]] <- 1
    pu[["erisim_orani"]] <- 1
    if (k %chin% bakim_parametreleri) {
      tornado[[length(tornado) + 1L]] <- data.table(kalem = "bakim", parametre = k, alt_param = P_alt[[k]], ust_param = P_ust[[k]], temel_deger = tem_bak, alt_deger = bakim_deger(pa), ust_deger = bakim_deger(pu))
    } else {
      tornado[[length(tornado) + 1L]] <- data.table(kalem = "dis", parametre = k, alt_param = P_alt[[k]], ust_param = P_ust[[k]], temel_deger = tem_dis[["toplam"]], alt_deger = dis_butce(pa)[["toplam"]], ust_deger = dis_butce(pu)[["toplam"]])
      tornado[[length(tornado) + 1L]] <- data.table(kalem = "dis_sgk", parametre = k, alt_param = P_alt[[k]], ust_param = P_ust[[k]], temel_deger = tem_dis[["sgk"]], alt_deger = dis_butce(pa)[["sgk"]], ust_deger = dis_butce(pu)[["sgk"]])
    }
  }
  nq <- boot_q(boot_tmle$N_acik)
  tornado[[length(tornado) + 1L]] <- data.table(kalem = "dis", parametre = "N_acik", alt_param = nq[1], ust_param = nq[2], temel_deger = tem_dis[["toplam"]],
                                                alt_deger = dis_butce(replace(P_tem, "erisim_orani", 1), nq[1])[["toplam"]], ust_deger = dis_butce(replace(P_tem, "erisim_orani", 1), nq[2])[["toplam"]])
  nqs <- boot_q(boot_tmle$N_acik_sgk)
  tornado[[length(tornado) + 1L]] <- data.table(kalem = "dis_sgk", parametre = "N_acik_sgk", alt_param = nqs[1], ust_param = nqs[2], temel_deger = tem_dis[["sgk"]],
                                                alt_deger = dis_butce(replace(P_tem, "erisim_orani", 1), n_sgk = nqs[1])[["sgk"]], ust_deger = dis_butce(replace(P_tem, "erisim_orani", 1), n_sgk = nqs[2])[["sgk"]])
  aq <- boot_q(boot_tmle$bakim_aile_ATT * boot_tmle$N_maruz)
  tornado[[length(tornado) + 1L]] <- data.table(kalem = "bakim", parametre = "A_fazla", alt_param = aq[1], ust_param = aq[2], temel_deger = tem_bak, alt_deger = bakim_deger(P_tem, aq[1]), ust_deger = bakim_deger(P_tem, aq[2]))
  tornado <- rbindlist(tornado)
  par_en <- c(dis_muayene_katilim_tl = "Examination co-payment, TRY", panoramik_pay = "Share with panoramic radiograph", protez_pay = "Share needing new removable dentures",
              protez_cene_sayisi = "Jaws per denture recipient", protez_katilim_orani = "Denture co-payment rate", bakim_haftalik_saat = "Weekly care hours",
              bakim_saatlik_ucret_tl = "Hourly replacement wage, TRY", N_acik = "Older adults with severe chewing difficulty without a dental visit in the past 12 months", N_acik_sgk = "SGK-covered older adults in the group", A_fazla = "Excess informal care recipients")
  par_bicim <- function(a, b) {
    gerekli <- function(x) { k <- which(abs(x * 10^(0:2) - round(x * 10^(0:2))) < 1e-6); if (length(k)) k[1] - 1L else 2L }
    d <- if (max(a, b) >= 1000) 0L else if (max(a, b) <= 1) 2L else max(gerekli(a), gerekli(b))
    paste0(sb(a, d), endash, sb(b, d))
  }
  c_sinif <- par_tab[grepl("C", sinif), kod]
  tornado[, parametre_etiket := paste0(par_en[parametre], fifelse(parametre %chin% c_sinif, "†", ""), " (", mapply(par_bicim, alt_param, ust_param), fifelse(parametre %chin% c("N_acik", "N_acik_sgk", "A_fazla"), "; 95% CI, bootstrap", ""), ")")]
  tornado <- tornado[abs(ust_deger - alt_deger) > 0]
  fwrite(tornado, file.path(fv_dir, "tornado.csv"))
  fwrite(tornado, "Results/Supplementary/tornado.csv")
  bakim_carpan_tem <- P_tem[["bakim_haftalik_saat"]] * P_tem[["hafta_yil"]] * P_tem[["bakim_saatlik_ucret_tl"]]
  if (cf_calistir) {  # alt grup değeri causal forest'a dayanır (v1.1, K100)
  set.seed(tohum_psa + 1L)
  ag_psa <- rbindlist(lapply(seq_len(nrow(heterojenlik[sonuc == "bakim_aile"])), function(i) {
    h <- heterojenlik[sonuc == "bakim_aile"][i]
    if (is.na(h$fazla_1000)) return(data.table(degistirici = h$degistirici, duzey = h$duzey, deger_1000 = NA_real_, deger_1000_alt = NA_real_, deger_1000_ust = NA_real_))
    f <- rnorm(K_psa, h$fazla_1000, h$fazla_1000_se) * psa_par$bakim_haftalik_saat * psa_par$hafta_yil * psa_par$bakim_saatlik_ucret_tl
    data.table(degistirici = h$degistirici, duzey = h$duzey, deger_1000 = h$fazla_1000 * bakim_carpan_tem, deger_1000_alt = quantile(f, 0.025, names = FALSE), deger_1000_ust = quantile(f, 0.975, names = FALSE))
  }))
  heterojenlik <- merge(heterojenlik, ag_psa[, .(sonuc = "bakim_aile", degistirici, duzey, deger_1000, deger_1000_alt, deger_1000_ust)], by = c("sonuc", "degistirici", "duzey"), all.x = TRUE, sort = FALSE)
  fwrite(kucuk_grup_gizle(heterojenlik, "n_maruz_olay", c("sonuc", "degistirici")), "Results/heterojenlik.csv")
  }
  saat_capa <- d[yas_ >= 15L & RESMIOLMYYRD_DURUM == "1", .(n = .N, w = sum(w_)), keyby = .(bant = RESMIOLMYYRD_SAAT)]
  saat_capa[, pay := w / sum(w)]
  saat_capa[, etiket := c("1" = "<5 h/week", "2" = "5–10 h/week", "3" = "10–20 h/week", "4" = "20–30 h/week", "5" = "30–40 h/week", "6" = "≥40 h/week")[bant]]
  fwrite(saat_capa, "Results/Supplementary/bakim_saat_capasi.csv")
  say$parasal <- list(durum = "tamam", fiyat_yili = 2026, N_65 = N65, N_maruz = N_maruz, N_acik = N_acik, N_acik_sgk = N_acik_sgk, sgk_disi_pay = 1 - N_acik_sgk / N_acik, A_fazla = A_fazla, ATT_bakim = att_bakim, psa_cekilis = K_psa, tohum_psa = tohum_psa,
                      parametreler = lapply(split(par_tab[, .(kod, alt, temel, ust, psa_dagilim, psa_min, psa_mod, psa_max)], by = "kod", keep.by = FALSE), as.list),
                      kisi_basi_dis_temel = as.list(dis_kisi(replace(P_tem, "erisim_orani", 1))),
                      degerleme = lapply(split(parasal, by = c("kalem", "senaryo", "buyukluk")), function(x) as.list(x[, .(TRY, PPP, alt, ust, alt_PPP, ust_PPP, bin_yasli_basina, maruz_kisi_basina, aralik_turu)])),
                      psa = lapply(split(psa_ozet, by = "kalem"), function(x) as.list(x[, .(ortalama, medyan, alt, ust, ortalama_ppp, alt_ppp, ust_ppp)])),
                      bakim_saat_capasi = lapply(split(saat_capa, by = "bant"), function(x) as.list(x[, .(n, pay)])))
  ilerleme(sprintf("Parasal: diş bütçesi (temel, tam erişim) TRY %.1f milyon; SGK net %.1f milyon; aile bakımı değeri TRY %.1f milyon", dis_butce(replace(P_tem, "erisim_orani", 1))[["toplam"]] / 1e6,
                   dis_butce(replace(P_tem, "erisim_orani", 1))[["sgk"]] / 1e6, bakim_deger(P_tem) / 1e6))
}
sure_ekle("parasal değerleme ve PSA", t0)

t0 <- Sys.time()
if (!file.exists(file.path(veri_dir, "word_bos.docx"))) print(officer::read_docx(), target = file.path(veri_dir, "word_bos.docx"))
source("Codes/r_tablolar.R", encoding = "UTF-8")
source("Codes/r_tanimlar.R", encoding = "UTF-8")
etk_sonuc <- function(y) etk$sonuclar[[y]]$etiket
etk_kisa <- function(y) etk$sonuclar[[y]]$kisa
blok_sira <- c("care", "services", "diet", "wellbeing")  # v1.1: Care, Services, Nutrition, Well-being
sonuc_sirali <- unlist(lapply(blok_sira, function(b) sonuclar_tmle[vapply(sonuclar_tmle, function(y) etk$sonuclar[[y]]$blok == b, NA)]))
degisken_tanimlari <- degisken_tanimlari_kur()
degisken_tanimlari[, soru_en := vapply(strsplit(kaynak_maddeler, ",\\s*|;\\s*"), function(v) {
  v <- trimws(v)
  v <- v[v %chin% sozluk$degisken]
  if (!length(v)) return("")
  gsub("(^|[|] )([0-9]+(?:[.][0-9]+)*)[.](?=[A-Za-z])", "\\1\\2. ", paste(unique(sozluk[match(v, degisken), soru_en]), collapse = " | "), perl = TRUE)
}, "")]
ek_cumle_bakim <- "Please include any help or assistance with personal care and household activities, as well as companionship and emotional support."
degisken_tanimlari[, soru_en := trimws(gsub(ek_cumle_bakim, "", soru_en, fixed = TRUE))]
if (any(grepl("companionship", degisken_tanimlari$soru_en, fixed = TRUE))) stop("Aile bakımı sorusundaki ek cümle çıkarılamadı")
fwrite(degisken_tanimlari, "Results/degisken_tanimlari.csv")

t1 <- copy(table1_veri)
t1[, sira := rowid(sutun)]
sut_ad <- c(Total = "Total", `No difficulty` = "No difficulty", `Some difficulty` = "Some difficulty", `Severe difficulty` = "Severe difficulty")
sut_n <- t1[, .(n = sutun_n[1]), keyby = sutun]
t1_genis <- dcast(t1[, .(sira, grup, etiket, sutun, deger = fifelse(n < 20L, "<20", paste0(sb_n_yuzde(n, agirlikli_yuzde, 1), fifelse(n <= 50L, "^{a}", ""))))], sira + grup + etiket ~ sutun, value.var = "deger")
setorder(t1_genis, sira)
disp <- list()
grup_satir <- integer(0)
girinti <- integer(0)
for (g in unique(t1_genis$grup)) {
  disp[[length(disp) + 1L]] <- data.table(etiket = g, Total = "", `No difficulty` = "", `Some difficulty` = "", `Severe difficulty` = "")
  grup_satir <- c(grup_satir, length(disp))
  x <- t1_genis[grup == g]
  for (i in seq_len(nrow(x))) {
    disp[[length(disp) + 1L]] <- x[i, .(etiket, Total, `No difficulty`, `Some difficulty`, `Severe difficulty`)]
    girinti <- c(girinti, length(disp))
  }
}
disp <- rbindlist(disp)
setnames(disp, c("Characteristic", paste0(names(sut_ad), " (n = ", sb(sut_n[match(names(sut_ad), sutun), n]), ")")))
tablo_cikar(disp, "Table1", "Table 1. Characteristics of adults aged 65 years and older, by self-reported difficulty biting and chewing hard foods.",
            notlar = c("Values are unweighted n (weighted %); percentages are weighted with the person weight. Severe difficulty: a lot of difficulty or cannot do at all in response to \"Do you have difficulty biting and chewing on hard foods such as a firm apple?\"",
                       paste0("Other self-reported limitations: at least some difficulty walking 500 m or climbing 12 steps (locomotor), remembering or concentrating (cognitive), seeing or hearing in a quiet room (sensory); PHQ-2, two-item Patient Health Questionnaire. SGK, Social Security Institution. Consumption frequencies by level of chewing difficulty are shown in ", ek_fig("tuketim"), "."),
                       paste0(if (any(table1_veri$n < 20L)) "<20, fewer than 20 unweighted observations (not shown); " else "", "^{a}20–50 unweighted observations. Categories of self-rated condition of teeth and gums were combined so that no cell has fewer than 20 observations.")),
            grup_satir = grup_satir, girinti = girinti)

prev_maruz <- function(y) c(p1 = 100 * wmean(u[[y]][A == 1L], u$w[A == 1L]), p0 = 100 * wmean(u[[y]][A == 0L], u$w[A == 0L]))
# v1.1: Model 1 ve Model 2 yan yana; bloklar Care, Services, Nutrition, Well-being; eski kişisel bakım tanımı Care bloğunun son satırı (duyarlılık)
tablo_sonuc <- list(care = c("bakim_aile", "karsilanmamis_adl_b", "karsilanmamis_iadl", "karsilanmamis_adl"), services = c("dis12", "bb_temas4", "rehab12"),
                    diet = c("meyve_gunluk", "sebze_gunluk", "ms_hicbiri_gunluk", "kirmizi_et_4", "bki_dusuk"), wellbeing = "who5_dusuk")
if (!setequal(unlist(tablo_sonuc), sonuclar_m1)) stop("v1.1: Table S (tmle) sonuç listesi Model 1 sonuçlarıyla aynı değil")
sonradan_sonuc <- c("karsilanmamis_adl_b", "bki_dusuk")
tablo_etiket <- function(y) paste0(etk_kisa(y), if (y %chin% sonradan_sonuc) "^{a}" else if (y == "karsilanmamis_adl") "^{b}" else "")  # v1.1: dipnot harfleri a'dan
s4 <- rbindlist(lapply(names(tablo_sonuc), function(b) rbindlist(lapply(tablo_sonuc[[b]], function(y) {
  f1 <- tmle_m1[[y]]
  f2 <- tmle_m2[[y]]
  pr <- prev_maruz(y)
  data.table(blok = b, Outcome = tablo_etiket(y), Severe = sb(pr[["p1"]], 1), Other = sb(pr[["p0"]], 1),
             M1ATE = sb_ga(100 * f1$ATE, 100 * f1$ATE_ci[1], 100 * f1$ATE_ci[2], 1), M1ATT = sb_ga(100 * f1$ATT, 100 * f1$ATT_ci[1], 100 * f1$ATT_ci[2], 1),
             M2ATE = sb_ga(100 * f2$ATE, 100 * f2$ATE_ci[1], 100 * f2$ATE_ci[2], 1), M2ATT = sb_ga(100 * f2$ATT, 100 * f2$ATT_ci[1], 100 * f2$ATT_ci[2], 1))
}))))
bos_satir <- function(etiket) data.table(Outcome = etiket, Severe = "", Other = "", M1ATE = "", M1ATT = "", M2ATE = "", M2ATT = "")
disp <- list()
grup_satir <- integer(0)
for (b in names(tablo_sonuc)) {
  disp[[length(disp) + 1L]] <- bos_satir(etk$bloklar[[b]])
  grup_satir <- c(grup_satir, sum(vapply(disp, nrow, 0L)))
  disp[[length(disp) + 1L]] <- s4[blok == b, !"blok"]
}
bt_hucre <- function(f, bt, v) sb_ga(100 * f[[v]], 100 * bt[buyukluk == v, yuzdelik_alt], 100 * bt[buyukluk == v, yuzdelik_ust], 1)
bt_satir <- rbindlist(lapply(sonuc_birincil, function(y) {
  b1 <- boot_tani_m1[sonuc == y]
  b2 <- boot_tani[sonuc == y]
  data.table(Outcome = etk_kisa(y), Severe = "", Other = "",
             M1ATE = if (m1_boot_tamam) bt_hucre(tmle_m1[[y]], b1, "ATE") else "bootstrap pending", M1ATT = if (m1_boot_tamam) bt_hucre(tmle_m1[[y]], b1, "ATT") else "bootstrap pending",
             M2ATE = bt_hucre(tmle_ana[[y]], b2, "ATE"), M2ATT = bt_hucre(tmle_ana[[y]], b2, "ATT"))
}))
disp[[length(disp) + 1L]] <- bos_satir(paste0("Primary outcomes, 95% CI (bootstrap, ", sb(B_tmle), " household replicates)"))
grup_satir <- c(grup_satir, sum(vapply(disp, nrow, 0L)))
disp[[length(disp) + 1L]] <- bt_satir
disp <- rbindlist(disp)
girinti <- setdiff(seq_len(nrow(disp)), grup_satir)
setnames(disp, c("Outcome", "Severe difficulty", "No or some difficulty", "ATE, pp", "ATT, pp", "ATE, pp ", "ATT, pp "))
ev_satir <- rbindlist(lapply(sonuc_birincil, function(y) rbindlist(lapply(c("Model 1", "Model 2"), function(m) {
  ev <- if (m == "Model 1") evalue_m1[sonuc == y] else evalue[sonuc == y]
  bt <- if (m == "Model 1") boot_tani_m1[sonuc == y & buyukluk == "ATE"] else boot_tani[sonuc == y & buyukluk == "ATE"]
  f <- if (m == "Model 1") tmle_m1[[y]] else tmle_ana[[y]]
  data.table(Outcome = etk_kisa(y), Model = m, RR = sb_ga(ev$RR, ev$RR_alt, ev$RR_ust, 2), En = sb(ev$E_nokta, 2), Es = sb(ev$E_sinir, 2),
             Sapma = if (is.na(bt$sapma)) "–" else sb(100 * bt$sapma, 1), BC = if (is.na(bt$bc_alt)) "–" else sb_ga(100 * f$ATE, 100 * bt$bc_alt, 100 * bt$bc_ust, 1))
}))))
setnames(ev_satir, c("Outcome", "Adjustment", "Risk ratio (95% CI, bootstrap)", "E-value, point estimate", "E-value, confidence limit", "Bootstrap bias of ATE, pp", "ATE, pp (bias-corrected 95% CI)"))
glm_disp <- list()
glm_gs <- integer(0)
for (b in names(tablo_sonuc)) {
  glm_disp[[length(glm_disp) + 1L]] <- data.table(Outcome = etk$bloklar[[b]], ATE = "", ATT = "")
  glm_gs <- c(glm_gs, sum(vapply(glm_disp, nrow, 0L)))
  glm_disp[[length(glm_disp) + 1L]] <- rbindlist(lapply(tablo_sonuc[[b]], function(y) {
    gb <- glm_boot_m2[sonuc == y]
    data.table(Outcome = tablo_etiket(y), ATE = sb_ga(100 * glm_nokta_m2[[y]][["ATE"]], 100 * quantile(gb$ATE, 0.025), 100 * quantile(gb$ATE, 0.975), 1),
               ATT = sb_ga(100 * glm_nokta_m2[[y]][["ATT"]], 100 * quantile(gb$ATT, 0.025), 100 * quantile(gb$ATT, 0.975), 1))
  }))
}
glm_disp <- rbindlist(glm_disp)
setnames(glm_disp, c("Outcome", "ATE, pp (95% CI)", "ATT, pp (95% CI)"))
ess_metin <- function(e) paste0(sb(e[["ess_maruz"]]), " (largest weight ", sb(e[["en_buyuk_agirlik_maruz_ortalamaya_gore"]]), " times the mean)")
ess_att_metin <- function(e) paste0(sb(e[["ess_att_maruz_degil"]]), " (largest weight ", sb(e[["en_buyuk_agirlik_att_maruz_degil_ortalamaya_gore"]]), " times the mean)")  # v1.1 (K112)
tablo_cikar(disp, ek_ad("tmle"), paste0(ek("tmle"), ". Adjusted risk differences associated with severe chewing difficulty, by outcome: Model 1 (sociodemographic factors) and Model 2 (Model 1 + health status), TMLE."),
            ust = list(degerler = c("", "Weighted prevalence, %", "Model 1, 95% CI (influence function)", "Model 2, 95% CI (influence function)"), genislik = c(1, 2, 2, 2)),
            notlar = c(paste0("ATE, average adjusted risk difference standardized to the covariate distribution of adults aged ≥65 years; ATT, adjusted risk difference among adults with severe chewing difficulty; pp, percentage points. Model 1 adjusts for age, sex, education, income quintile, marital status, living alone, coverage by the Social Security Institution (SGK) and region; Model 2 also adjusts for the number of conditions reported for the past 12 months and self-reported locomotor, cognitive, psychological and sensory limitations. Influence-function intervals sum person-level contributions within households."),
                       "Model 1 adjusts for sociodemographic factors only; its estimate includes confounding by health status and any part of the association shared with or operating through health status. Model 2 answers the central question but over-adjusts if part of health status follows from, or occurs together with, chewing difficulty.",  # v1.1 (K125)
                       paste0("Effective sample size of the inverse-probability weights among the ", sb(sum(A)), " adults with severe chewing difficulty: Model 1, ", ess_metin(ess_m1), "; Model 2, ", ess_metin(ess_m2),
                              ". For the ATT, effective sample size of the odds weights among the ", sb(sum(A == 0L)), " adults without severe chewing difficulty: Model 1, ", ess_att_metin(ess_m1), "; Model 2, ", ess_att_metin(ess_m2), "."),
                       "^{a}Outcome redefined or added after the results of an earlier version of the analysis were seen: unmet need for help with personal care now excludes difficulty feeding oneself, and low body mass index (<22 kg/m^{2}), one phenotypic criterion of malnutrition in GLIM, not a diagnosis (self-reported height and weight), was added as a nutrition-pathway outcome. ^{b}Earlier definition, including difficulty feeding oneself (sensitivity analysis).",
                       paste0("TMLE, targeted maximum likelihood estimation with Super Learner (", ek("superlearner"), "). Associations are cross-sectional and adjusted; they are not causal effects.")),
            grup_satir = grup_satir, girinti = girinti, yatay = TRUE, genislik = c(2.3, 0.75, 0.75, 1.3, 1.3, 1.3, 1.3),
            ekler = list(list(disp = ev_satir, baslik = paste0(ek("tmle"), " (continued). Risk ratios, E-values and bootstrap diagnostics for the primary outcomes."),
                              notlar = c(paste0("Percentile intervals from ", sb(B_tmle), " household bootstrap replicates of the full TMLE procedure; bias, mean of the replicates minus the estimate. E-value: minimum strength of association, on the risk ratio scale, that an unmeasured confounder would need with both severe chewing difficulty and the outcome to fully explain away the observed risk ratio; the confidence limit uses the bound closest to 1 of the percentile bootstrap interval.")),
                              genislik = c(2.0, 0.85, 1.45, 0.9, 0.95, 0.95, 1.5)),
                         list(disp = glm_disp, baslik = paste0(ek("tmle"), " (continued). Logistic regression with marginal standardization, Model 2 (comparator)."),
                              notlar = c(paste0("95% CI (bootstrap), ", sb(B_boot), " household replicates. ^{a,b}See above.")),
                              grup_satir = glm_gs, girinti = setdiff(seq_len(nrow(glm_disp)), glm_gs), genislik = c(2.6, 1.6, 1.6))))
glm_satir <- rbindlist(lapply(sonuclar_tmle, function(y) {
  gb <- glm_boot[sonuc == y]
  rbindlist(lapply(c("ATE", "ATT"), function(b) data.table(sonuc = y, kestirici = "GLM (marginal standardization)", buyukluk = b, tahmin = glm_nokta[[y]][[b]], se = sd(gb[[b]]),
                                                           aralik_turu = "95% CI (bootstrap)", alt = unname(quantile(gb[[b]], 0.025)), ust = unname(quantile(gb[[b]], 0.975)))))
}))
boot_satir <- rbindlist(lapply(sonuc_birincil, function(y) rbindlist(lapply(c("ATE", "ATT", "RR"), function(bk) {
  v <- boot_tmle[[paste0(y, "_", bk)]]
  data.table(sonuc = y, kestirici = "TMLE (household bootstrap)", buyukluk = bk, tahmin = tmle_ana[[y]][[bk]], se = sd(v), aralik_turu = "95% CI (bootstrap)",
             alt = unname(quantile(v, 0.025)), ust = unname(quantile(v, 0.975)))
}))))
tmle_yaz <- merge(rbind(tmle_sonuclari, boot_satir, glm_satir), olay_tablo[, .(sonuc, n, olay)], by = "sonuc", sort = FALSE)
tmle_yaz <- rbind(data.table(model = "Model 2", tmle_yaz), r1_tmle_yaz, use.names = TRUE)
fwrite(tmle_yaz[order(match(model, c("Model 1", "Model 2")), match(sonuc, sonuclar_m1), match(kestirici, c("TMLE", "TMLE (household bootstrap)", "GLM (marginal standardization)")))], "Results/tmle_sonuclari.csv")
if (cf_calistir) {
  fwrite(rate_tab[hedef == "AUTOC" & yari == "ortalama", .(sonuc, tahmin, se, alt, ust)], file.path(fv_dir, "fig3a_autoc.csv"))
  altgrup <- heterojenlik[sonuc == "bakim_aile", .(degistirici, duzey, n, n_maruz, isaret, az_olay = n_maruz_olay < 20L, maruz_payi, ATT, ATT_se, fazla_1000, fazla_1000_alt = fazla_1000 - 1.959964 * fazla_1000_se, fazla_1000_ust = fazla_1000 + 1.959964 * fazla_1000_se)]
  fwrite(altgrup, file.path(fv_dir, "altgrup_fazla_yuk.csv"))
}

ogr_ad <- c(SL.mean = "Mean", SL.glm.ns = "GLM", SL.glm.int.scr = "GLM, interactions", SL.glmnet.5 = "Lasso", SL.gam = "GAM", SL.earth.u = "MARS", SL.ranger.t = "Random forest", SL.xgb = "XGBoost")
sl_tum <- rbind(sl_agirliklari_m1[, .(kume = "Model 1", model, ogrenici, agirlik)], sl_agirliklari[, .(kume = "Model 2", model, ogrenici, agirlik)], sl_agirliklari_m2ek[, .(kume = "Model 2", model, ogrenici, agirlik)])
sl_genis <- dcast(sl_tum, kume + model ~ ogrenici, value.var = "agirlik")
sl_sira <- c("g (severe chewing difficulty)", paste0("Q (", unlist(tablo_sonuc), ")"))
disp <- list()
gs <- integer(0)
for (m in c("Model 1", "Model 2")) {
  x <- sl_genis[kume == m][match(sl_sira, model)]
  if (anyNA(x$model)) stop("v1.1: Super Learner ağırlıkları eksik (", m, ")")
  disp[[length(disp) + 1L]] <- data.table(Model = paste0(m, if (m == "Model 1") ": sociodemographic factors" else ": Model 1 + health status"))
  gs <- c(gs, sum(vapply(disp, nrow, 0L)))
  dd <- data.table(Model = c("Propensity score (severe chewing difficulty)", vapply(unlist(tablo_sonuc), function(y) paste0("Outcome: ", tablo_etiket(y)), "")))
  for (o in names(ogr_ad)) dd[[ogr_ad[[o]]]] <- sb(x[[o]], 2)
  disp[[length(disp) + 1L]] <- dd
}
disp <- rbindlist(disp, fill = TRUE)
for (o in ogr_ad) disp[is.na(get(o)), (o) := ""]
alt_n <- function(p, g) { x <- p[grup == g, alt_sinir_alti]; if (is.na(x) || (x > 0 && x < 20L)) "fewer than 20" else sb(x) }
tablo_cikar(disp, ek_ad("superlearner"), paste0(ek("superlearner"), ". Super Learner library and ensemble weights for the propensity score and outcome regressions, Model 1 and Model 2."),
            notlar = c(paste0("Weights from non-negative least squares on 10-fold cross-validated (household-level folds) predictions, weighted with normalized person weights. Propensity scores were truncated at ", gbound, " and ", 1 - gbound,
                              "; estimated scores below ", gbound, ": Model 1, ", alt_n(pozitiflik_m1, "maruz"), " of ", sb(sum(A)), " exposed and ", alt_n(pozitiflik_m1, "maruz değil"), " of ", sb(sum(A == 0L)), " unexposed older adults; Model 2, ",
                              alt_n(pozitiflik, "maruz"), " and ", alt_n(pozitiflik, "maruz değil"), " (", ek_fig("pozitiflik"), ")."),
                       paste0("GLM, logistic regression with a natural spline for age; GLM, interactions, all pairwise interactions among the 10 covariates most correlated with the outcome; Lasso, L1-penalized logistic regression; GAM, generalized additive model; MARS, multivariate adaptive regression splines (unweighted); XGBoost, gradient-boosted trees. ^{a,b}See the notes to ", ek("tmle"), ".")),
            grup_satir = gs, girinti = setdiff(seq_len(nrow(disp)), gs), yatay = TRUE)
source("Codes/tablolar_r1.R", encoding = "UTF-8")  # v1.1: Table 2 (ek ayırt edicilik) ve ek tablosu

esi_sat <- function(k, sira = "esdeger_gelir", d = 3, carp = 1) { x <- esitlik_ozet[olcu == k & siralama == sira]; sb_ga(carp * x$tahmin, carp * x$alt, carp * x$ust, d) }
s5 <- rbindlist(lapply(c("cig_ciddi", "dis12", "dis_acik"), function(v) data.table(Outcome = etk$esitlik[[v]], Mean = sb(100 * esitlik_nokta[[paste0("ort_", v)]], 1),
                                                                               C = esi_sat(paste0("C_", v)), E = esi_sat(paste0("E_", v)), Eb = esi_sat(paste0("E_", v), "ham_bant"))))
s5 <- rbind(s5, data.table(Outcome = "Horizontal inequity index, HI (linear probability model)", Mean = "", C = "", E = esi_sat("HI_E_lpm"), Eb = esi_sat("HI_E_lpm", "ham_bant")),
            data.table(Outcome = "Horizontal inequity index, HI (logistic model)", Mean = "", C = "", E = esi_sat("HI_E_logit"), Eb = esi_sat("HI_E_logit", "ham_bant")))
katki_ad <- c(yas_cins = "Need: age group × sex", `factor(cig4)` = "Need: level of chewing difficulty", dis_durum = "Need: condition of teeth and gums", kronik4 = "Need: number of conditions",
              log_gelir = "Non-need: equivalized income", egitim4 = "Non-need: education", yalniz = "Non-need: living alone", sgk = "Non-need: SGK coverage", ibbs1 = "Non-need: region", artik = "Residual")
s5k <- rbindlist(lapply(names(katki_ad), function(k) data.table(Outcome = katki_ad[[k]], Mean = "", C = "", E = esi_sat(paste0("katki_", k)), Eb = esi_sat(paste0("katki_", k), "ham_bant"))))
disp <- rbind(data.table(Outcome = "Concentration indices", Mean = "", C = "", E = "", Eb = ""), s5,
              data.table(Outcome = "Decomposition of E for dental visit in the past 12 months (contributions)", Mean = "", C = "", E = "", Eb = ""), s5k)
gs <- c(1L, nrow(s5) + 2L)
setnames(disp, c("Outcome or component", "Weighted mean, %", "C (95% CI)", "E (95% CI)", "E (95% CI) "))
tablo_cikar(disp, ek_ad("esitlik"), paste0(ek("esitlik"), ". Income-related inequality in severe chewing difficulty and dental visits, need-standardized horizontal inequity and its decomposition."),
            ust = list(degerler = c("", "", "Ranked by equivalized income", "Ranked by income band"), genislik = c(1, 1, 2, 1)),
            notlar = c("C, concentration index; E, Erreygers-corrected concentration index (positive values: concentration among higher-income older adults); HI, E of observed minus E of need-predicted dental visits (indirect standardization).",
                       paste0("Need variables: age group × sex, level of chewing difficulty, condition of teeth and gums and number of conditions; non-need variables held at their means: equivalized income (log), education, living alone, SGK coverage and region. Contributions sum to E. 95% CI (bootstrap), ", sb(B_boot), " household replicates.")),
            grup_satir = gs, girinti = setdiff(seq_len(nrow(disp)), gs), yatay = TRUE)

dg_gruplar <- list(acik = u$dis_acik == 1L, ciddi_dis = u$cig_ciddi == 1L & u$dis12 == 1L, ciddi_degil = u$cig_ciddi == 0L, toplam = rep(TRUE, nrow(u)))
dg_ad <- c(acik = "No dental visit in the past 12 months (severe difficulty)", ciddi_dis = "Dental visit in the past 12 months (severe difficulty)", ciddi_degil = "No or some difficulty", toplam = "Total")
dg_satir <- list(
  list(grup = "Self-rated condition of teeth and gums", v = "DIS_DURUM", kod = c("1|2|3", "4|5"), etiket = c("Very good, good or fair", "Bad or very bad")),
  list(grup = "Last dental visit", v = "DIS_HEK_HIZALMAZAMAN", kod = c("1", "2", "5", "15"), etiket = c("Less than 6 months ago", "6 to less than 12 months ago", "12 months or longer ago", "Never")))
dis_grubu <- rbindlist(lapply(dg_satir, function(tt) rbindlist(lapply(seq_along(tt$kod), function(k) rbindlist(lapply(names(dg_gruplar), function(gk) {
  s <- dg_gruplar[[gk]]
  h <- u[[tt$v]][s] %chin% strsplit(tt$kod[k], "|", fixed = TRUE)[[1]]
  data.table(grup = tt$grup, degisken = tt$v, kod = tt$kod[k], etiket = tt$etiket[k], sutun = gk, n = sum(h), sutun_n = sum(s), agirlikli_yuzde = 100 * sum(u$w[s][h]) / sum(u$w[s]))
}))))))
fwrite(dis_grubu, "Results/Supplementary/dis_grubu_agiz.csv")
say$dis_grubu <- lapply(split(dis_grubu, by = c("sutun", "degisken", "kod")), function(x) as.list(x[, .(n, sutun_n, agirlikli_yuzde)]))
dis_grubu[, yapisal_sifir := (sutun == "acik" & degisken == "DIS_HEK_HIZALMAZAMAN" & kod %chin% c("1", "2")) | (sutun == "ciddi_dis" & degisken == "DIS_HEK_HIZALMAZAMAN" & kod %chin% c("5", "15"))]
if (dis_grubu[yapisal_sifir == TRUE, any(n != 0L)]) stop("Diş grubu tablosu: tanım gereği sıfır olması gereken hücre sıfır değil")
dg_hucre <- function(n, p, ys) fifelse(ys, "–", fifelse(n < 20L, "<20", paste0(sb_n_yuzde(n, p, 1), fifelse(n <= 50L, "^{a}", ""))))
dg_genis <- dcast(dis_grubu[, .(grup, sira = paste(degisken, kod), etiket, sutun, deger = dg_hucre(n, agirlikli_yuzde, yapisal_sifir))], grup + sira + etiket ~ sutun, value.var = "deger")
dg_genis <- dg_genis[order(match(grup, vapply(dg_satir, `[[`, "", "grup")), match(sira, unlist(lapply(dg_satir, function(tt) paste(tt$v, tt$kod)))))]
disp <- list()
gs <- integer(0)
for (g in unique(dg_genis$grup)) {
  disp[[length(disp) + 1L]] <- data.table(etiket = g, acik = "", ciddi_dis = "", ciddi_degil = "", toplam = "")
  gs <- c(gs, sum(vapply(disp, nrow, 0L)))
  disp[[length(disp) + 1L]] <- dg_genis[grup == g, .(etiket, acik, ciddi_dis, ciddi_degil, toplam)]
}
disp <- rbindlist(disp)
setnames(disp, c("Characteristic", vapply(names(dg_ad), function(gk) { e <- dg_ad[[gk]]; nn <- sb(sum(dg_gruplar[[gk]])); if (endsWith(e, ")")) paste0(substr(e, 1L, nchar(e) - 1L), "; n = ", nn, ")") else paste0(e, " (n = ", nn, ")") }, "")))
tablo_cikar(disp, ek_ad("dis_grubu"), paste0(ek("dis_grubu"), ". Self-rated condition of teeth and gums and timing of the last dental visit among older adults with severe chewing difficulty without a dental visit in the past 12 months, compared with other older adults."),
            notlar = c("Values are unweighted n (weighted %). ^{a}20–50 unweighted observations; –, not applicable by definition of the group. Categories of self-rated condition of teeth and gums were combined so that no cell has fewer than 20 observations. Last dental visit: data codes 1, 2, 5 and 15 (manual code 3 appears as 5 in the data)."),
            grup_satir = gs, girinti = setdiff(seq_len(nrow(disp)), gs), yatay = TRUE, ilk_gen = 2.1)
pp <- function(e, s) sb_ga(100 * e, 100 * (e - 1.959964 * s), 100 * (e + 1.959964 * s), 1)
p_yaz <- function(p) if (p < 0.001) "*{p} < 0.001" else paste0("*{p} = ", sb(p, 3))  # v1.1
if (cf_calistir) {  # Table S (causal forest) v1.1'de çıktı setinden çıktı (K100)
s8 <- list()
s8[[1]] <- data.table(Row = "Average adjusted risk difference, pp", c1 = "", c2 = "")
for (bk in c("ATE", "ATT")) s8[[length(s8) + 1L]] <- data.table(Row = paste0(bk, " (causal forest)"), c1 = pp(cf_ozet[sonuc == "bakim_aile" & buyukluk == bk, tahmin], cf_ozet[sonuc == "bakim_aile" & buyukluk == bk, se]),
                                                                 c2 = pp(cf_ozet[sonuc == "dis12" & buyukluk == bk, tahmin], cf_ozet[sonuc == "dis12" & buyukluk == bk, se]))
s8[[length(s8) + 1L]] <- data.table(Row = "Calibration test, coefficient", c1 = "", c2 = "")
for (tr in c("mean.forest.prediction", "differential.forest.prediction")) {
  k1 <- kal_tab[sonuc == "bakim_aile" & terim == tr]
  k2 <- kal_tab[sonuc == "dis12" & terim == tr]
  kal_hucre <- function(k) paste0(sb_ga(k$tahmin, k$tahmin - 1.959964 * k$se, k$tahmin + 1.959964 * k$se, 2), if (tr == "differential.forest.prediction") paste0("; ", p_yaz(k$p)) else "")
  s8[[length(s8) + 1L]] <- data.table(Row = c(mean.forest.prediction = "Mean forest prediction", differential.forest.prediction = "Differential forest prediction")[[tr]], c1 = kal_hucre(k1), c2 = kal_hucre(k2))
}
s8[[length(s8) + 1L]] <- data.table(Row = "Best linear projection of the conditional risk difference, pp", c1 = "", c2 = "")
blp_ad <- c(`(Intercept)` = "Intercept", yas75 = "Age ≥75 years", kadin = "Women", egitim_dusuk = "No completed schooling", gelir_dusuk = "Income quintiles 1–2", yalniz = "Living alone", kronik2 = "≥2 conditions", ic_kisit2 = "≥2 other limitations", sgk = "SGK coverage")
for (tr in names(blp_ad)) s8[[length(s8) + 1L]] <- data.table(Row = blp_ad[[tr]], c1 = pp(blp_tab[sonuc == "bakim_aile" & terim == tr, tahmin], blp_tab[sonuc == "bakim_aile" & terim == tr, se]),
                                                            c2 = pp(blp_tab[sonuc == "dis12" & terim == tr, tahmin], blp_tab[sonuc == "dis12" & terim == tr, se]))
alt_isaret <- function(h) paste0(if (h$isaret == "20–50") "^{a}" else "", if (!is.na(h$n_maruz_olay) && h$n_maruz_olay < 20L) "^{c}" else "")
s8[[length(s8) + 1L]] <- data.table(Row = "Subgroup average adjusted risk difference (ATE), pp", c1 = "", c2 = "")
for (mv in names(X_mod)) for (lv in 0:1) {
  h1 <- heterojenlik[sonuc == "bakim_aile" & degistirici == mv & duzey == lv]
  h2 <- heterojenlik[sonuc == "dis12" & degistirici == mv & duzey == lv]
  fl <- function(h) if (is.na(h$ATE)) "n < 20" else paste0(pp(h$ATE, h$ATE_se), alt_isaret(h))
  s8[[length(s8) + 1L]] <- data.table(Row = paste0(etk$degistiriciler[[mv]]$ad, ": ", etk$degistiriciler[[mv]][[as.character(lv)]], " (n = ", sb(h1$n), "; ", sb(h1$n_maruz), " with severe difficulty)"), c1 = fl(h1), c2 = fl(h2))
}
s8[[length(s8) + 1L]] <- data.table(Row = "Subgroup adjusted risk difference among older adults with severe chewing difficulty (ATT), pp", c1 = "", c2 = "")
for (mv in names(X_mod)) for (lv in 0:1) {
  h1 <- heterojenlik[sonuc == "bakim_aile" & degistirici == mv & duzey == lv]
  h2 <- heterojenlik[sonuc == "dis12" & degistirici == mv & duzey == lv]
  ft <- function(h) if (is.na(h$ATT)) "n < 20" else paste0(pp(h$ATT, h$ATT_se), alt_isaret(h))
  s8[[length(s8) + 1L]] <- data.table(Row = paste0(etk$degistiriciler[[mv]]$ad, ": ", etk$degistiriciler[[mv]][[as.character(lv)]], " (", sb(100 * h1$maruz_payi, 1), "% with severe difficulty, weighted)"), c1 = ft(h1), c2 = ft(h2))
}
for (on in c("", "_L1")) {
  s8[[length(s8) + 1L]] <- data.table(Row = if (on == "") "Prioritization by forest predictions from the eight characteristics (RATE), pp" else "Sensitivity analysis: prioritization by forest predictions from all adjustment covariates (RATE), pp", c1 = "", c2 = "")
  for (hd in c("AUTOC", "QINI")) {
    r1 <- rate_tab[sonuc == "bakim_aile" & hedef == paste0(hd, on) & yari == "ortalama"]
    r2 <- rate_tab[sonuc == "dis12" & hedef == paste0(hd, on) & yari == "ortalama"]
    dd <- if (hd == "QINI") 2 else 1
    s8[[length(s8) + 1L]] <- data.table(Row = paste0(hd, "^{b}"), c1 = sb_ga(100 * r1$tahmin, 100 * r1$alt, 100 * r1$ust, dd), c2 = sb_ga(100 * r2$tahmin, 100 * r2$alt, 100 * r2$ust, dd))
  }
}
disp <- rbindlist(s8)
gs <- which(disp$c1 == "" & disp$c2 == "")
setnames(disp, c("Quantity", "Weekly informal care", "Dental visit, past 12 months"))
r_t <- rate_tab[hedef == "AUTOC" & yari == "ortalama"]
tablo_cikar(disp, ek_ad("causal_forest"), paste0(ek("causal_forest"), ". Causal forest diagnostics: average estimates, calibration test, best linear projection, subgroup estimates and prioritization."),
            notlar = c(paste0("Causal forest with ", cf_agac, " honest trees on all adjustment covariates (single-year age and pseudonymized region included), normalized person weights and household clusters; the forest estimated its own propensity score. Intervals are 95% CI from forest standard errors (household-clustered). pp, percentage points. The forest averages (ATE ", sb(100 * cf_ozet[sonuc == "bakim_aile" & buyukluk == "ATE", tahmin], 1), ", ATT ", sb(100 * cf_ozet[sonuc == "bakim_aile" & buyukluk == "ATT", tahmin], 1), " pp for informal care) differ from TMLE (", sb(100 * tmle_ana$bakim_aile$ATE, 1), " and ", sb(100 * tmle_ana$bakim_aile$ATT, 1), "; ", ek("tmle"), "); subgroup estimates are causal forest estimates and, weighted by the subgroup shares, do not average exactly to the national TMLE estimate of the adjusted excess risk in Table 2."),
                       "Calibration: a coefficient of 1 for the mean forest prediction indicates a well-calibrated average; a differential forest prediction coefficient above 0 indicates detectable heterogeneity (one-sided P value for a coefficient greater than 0, as reported by grf). ^{a}20–50 older adults with severe chewing difficulty in the subgroup; ^{c}fewer than 20 older adults with severe chewing difficulty in the subgroup had the outcome (informal care at least weekly or a dental visit in the past 12 months; descriptive only). Secondary outcomes and subgroups were not corrected for multiple comparisons.",
                       paste0("Prioritization (RATE, the rank-weighted average treatment effect method of grf; method name, estimates are adjusted associations): households were split at random into two halves; priorities in one half came from forests fitted in the other half, and the halves were swapped; the two estimates were averaged. Priorities came from forests fitted on the eight characteristics listed above; in a sensitivity analysis, from forests on all adjustment covariates (single-year age and pseudonymized region included); the evaluation forests were the same and used all adjustment covariates. The eight-characteristic priorities were made the main analysis after the main results were seen. Intervals are 95% CI from the grf half-sample bootstrap (500 replicates), assuming independent halves; with a conservative standard error (mean of the two half-sample standard errors) the main AUTOC intervals are ",
                              sb_ga(100 * r_t[sonuc == "bakim_aile", tahmin], 100 * r_t[sonuc == "bakim_aile", alt_tutucu], 100 * r_t[sonuc == "bakim_aile", ust_tutucu], 1), " and ",
                              sb_ga(100 * r_t[sonuc == "dis12", tahmin], 100 * r_t[sonuc == "dis12", alt_tutucu], 100 * r_t[sonuc == "dis12", ust_tutucu], 1),
                              ". ^{b}For dental visits, priorities, AUTOC and QINI are on a reversed scale (no dental visit in the past 12 months, all older adults; defined after the main results were seen), so positive values indicate larger adjusted differences in no dental visit among higher-priority older adults. AUTOC, area under the targeting operator characteristic curve; QINI, Qini coefficient.")),
            grup_satir = gs, girinti = setdiff(seq_len(nrow(disp)), gs))
}

duy_disp <- copy(duyarlilik)
duy_disp[, d := fifelse(grepl("^E[_ ]|^HI|^C_", buyukluk), 3L, fifelse(grepl("ratio|E-value", buyukluk), 2L, fifelse(grepl(", n$", buyukluk), 0L, 1L)))]
duy_disp[, Estimate := mapply(function(e, l, h, dd) if (is.na(l)) sb(e, dd) else sb_ga(e, l, h, dd), tahmin, alt, ust, d)]
duy_disp[grepl(", n$", buyukluk) & (is.na(tahmin) | tahmin < 20), Estimate := "<20"]
duy_disp[, Outcome := vapply(sonuc, function(y) if (!is.null(etk$sonuclar[[y]])) etk_kisa(y) else etk$esitlik[[y]], "")]
duy_disp[, buyukluk := fifelse(buyukluk == "E", "Erreygers index, E", fifelse(buyukluk == "HI_E", "Horizontal inequity, HI", buyukluk))]
duy_disp[buyukluk %chin% c("E_cig_ciddi", "E_dis12", "E_dis_acik"), buyukluk := "Erreygers index, E"]
# v1.1 (K101): yalnız görüntü etiketleri değişir; duyarlilik.csv ve sayilar.json'daki Model 2 metinleri aynen kalır
r1_analiz_ad <- c("Main analysis (L1, TMLE)" = "Main analysis (Model 2, TMLE)", "A. Adjustment set L0" = "A. Model 2 without other limitations",
                  "B. Adjustment set L2" = "B. Model 2 plus body mass index category, appetite and condition of teeth and gums")
duy_disp[analiz %chin% names(r1_analiz_ad), analiz := r1_analiz_ad[analiz]]
duy_disp[, analiz := sub("(logistic model, L1;", "(logistic model, Model 2;", analiz, fixed = TRUE)]
duy_disp[kod == "M", `:=`(analiz = "M. Unmet need for help with personal care: current definition, excluding difficulty feeding oneself, and earlier definition including it (Model 2; added after the main results were seen)",
                          Outcome = etk_kisa("karsilanmamis_adl_b"))]
m_ad <- c("ATE (percentage points), main definition" = "ATE (percentage points), earlier definition including feeding",
          "ATE (percentage points), definition excluding feeding" = "ATE (percentage points), current definition excluding feeding")
duy_disp[kod == "M" & buyukluk %chin% names(m_ad), buyukluk := m_ad[buyukluk]]
# v1.1 (K135): görüntü harfleri boşluksuz (J→I, K→J, L→K, M→L, N→M; ek_numaralari.csv harf_eslemesi); kod sütunu aynı kalır
duy_disp[, harf_eski := fifelse(grepl("^[A-Z][.] ", analiz), substr(analiz, 1L, 1L), NA_character_)]
duy_disp[!is.na(harf_eski), analiz := paste0(duy_harf(harf_eski), substring(analiz, 2L))]
duy_disp[, harf_eski := NULL]
duy_disp[, buyukluk := gsub("n = ([0-9])([0-9]{3})[)]", "n = \\1,\\2)", buyukluk)]
disp <- list()
gs <- integer(0)
sonradan_kod <- c("K", "L", "M", "N")  # N: v1.1 (K111), yemek yemede güçlüğü olmayanlarla sınırlı
duy_baslik <- function(a, kod) {
  a <- sub("; added after the main results were seen)", ")", sub(" (added after the main results were seen)", "", a, fixed = TRUE), fixed = TRUE)
  if (kod %chin% sonradan_kod) paste0(a, "^{a}") else a
}
for (a in unique(duy_disp$analiz)) {
  disp[[length(disp) + 1L]] <- data.table(Outcome = duy_baslik(a, duy_disp[analiz == a, kod][1]), Quantity = "", Estimate = "", Interval = "")
  gs <- c(gs, sum(vapply(disp, nrow, 0L)))
  disp[[length(disp) + 1L]] <- duy_disp[analiz == a, .(Outcome, Quantity = buyukluk, Estimate, Interval = aralik_turu)]
}
disp <- rbindlist(disp)
setnames(disp, c("Analysis and outcome", "Quantity", "Estimate (95% CI)", "Interval"))
# v1.1 (K111): M bloğu notu (soru 28, toplulaştırılmış paylar) ve N bloğu notu
kb_yuzde <- function(x) if (is.na(x)) "fewer than 20 unweighted observations (not shown)" else paste0(sb(100 * x, 1), "%")
duy_mn_not <- paste0("In analysis ", duy_harf("M"), ", the follow-up question on need for (more) help refers to all activities the respondent reported difficulty with and is not specific to one activity; excluding difficulty feeding oneself therefore removes the overlap with chewing difficulty only in part. Difficulty feeding oneself was reported by ",
                     kb_yuzde(kb_paylar$besl_guc_maruz), " of older adults with severe chewing difficulty and ", kb_yuzde(kb_paylar$besl_guc_maruz_degil), " of those without; among those with unmet need under the current definition, by ",
                     kb_yuzde(kb_paylar$olaylarda_besl_guc_maruz), " and ", kb_yuzde(kb_paylar$olaylarda_besl_guc_maruz_degil), ", respectively (weighted). Analysis ", duy_harf("N"), " is restricted to the ", sb(length(ks)), " older adults without difficulty feeding oneself (",
                     sb(sum(ks_A)), " with severe chewing difficulty); propensity score and outcome regressions were refitted in this subsample with the same settings, with household folds and normalized weights formed within it. It was added after the main results were seen and conditions on a variable that may follow the exposure.",
                     # v1.1 (K126): mutlak ve göreli ölçek birlikte; standart riskler sayilar.json → kisit_besl'den
                     " In analysis ", duy_harf("N"), ", standardized risks with and without severe chewing difficulty were ", sb(100 * say$kisit_besl$tmle$`Model 2`$EY1, 1), "% and ", sb(100 * say$kisit_besl$tmle$`Model 2`$EY0, 1),
                     "% in Model 2 (risk ratio ", sb(say$kisit_besl$tmle$`Model 2`$RR, 2), "; full sample, ", sb(100 * say$kisit_besl$tam_orneklem$`Model 2`$EY1, 1), "% and ", sb(100 * say$kisit_besl$tam_orneklem$`Model 2`$EY0, 1),
                     "%, risk ratio ", sb(say$kisit_besl$tam_orneklem$`Model 2`$RR, 2), ") and ", sb(100 * say$kisit_besl$tmle$`Model 1`$EY1, 1), "% and ", sb(100 * say$kisit_besl$tmle$`Model 1`$EY0, 1),
                     "% in Model 1 (", sb(say$kisit_besl$tmle$`Model 1`$RR, 2), "; full sample, ", sb(100 * say$kisit_besl$tam_orneklem$`Model 1`$EY1, 1), "% and ", sb(100 * say$kisit_besl$tam_orneklem$`Model 1`$EY0, 1),
                     "%, ", sb(say$kisit_besl$tam_orneklem$`Model 1`$RR, 2), "). The smaller risk difference largely reflects the lower risk among older adults without severe chewing difficulty in this subsample; on the relative scale the association changed less.")
# v1.1 (K127): J bloğu v1.1 çerçevesinde; aynı gösterge J'de maruziyet, B'de kovaryat (BKİ kategorisi), v1.1'de sonuç
duy_j_not <- paste0("In analysis ", duy_harf("J"), ", body mass index <22 kg/m^{2} replaces severe chewing difficulty as the exposure, as in an earlier version of the analysis (another indicator of the vitality domain of intrinsic capacity); analysis B includes body mass index category as a covariate. In the analyses reported here, the same indicator is a nutrition-pathway outcome (", ek("tmle"), ").")
tablo_cikar(disp, ek_ad("duyarlilik"), paste0(ek("duyarlilik"), ". Sensitivity and additional analyses (Model 2 unless stated otherwise)."),
            notlar = c(paste0("ATE, average adjusted risk difference (percentage points); ATT, adjusted risk difference among older adults with the exposure (percentage points); influence-function intervals sum person-level contributions within households. Sensitivity analyses were run for Model 2 (Model 1 + number of conditions and self-reported locomotor, cognitive, psychological and sensory limitations), except analysis ", duy_harf("N"), ", which is shown for Model 1 and Model 2; analysis A removes the four limitations, analysis B adds body mass index category, the PHQ-8 appetite item and condition of teeth and gums. Levels of chewing difficulty: 1, no difficulty; 2, some difficulty; 3, a lot of difficulty; 4, cannot do at all. The Interval column gives the interval type for each row; the primary-outcome TMLE bootstrap intervals are in ", ek("tmle"), "."),
                       duy_mn_not, duy_j_not,
                       "E-value: minimum strength of association, on the risk ratio scale, that an unmeasured confounder would need with both severe chewing difficulty and the outcome to fully explain away the observed risk ratio; the confidence limit is shown for three interval types (the use of the percentile bootstrap interval as the main one was decided after the main results were seen). ^{a}Added after the main results were seen. <20, fewer than 20 unweighted observations (not shown)."),
            grup_satir = gs, girinti = setdiff(seq_len(nrow(disp)), gs), yatay = TRUE)

s1 <- degisken_tanimlari[, .(Variable = tanim_en, Role = rol, `Survey item(s)` = kaynak_maddeler, Coding = kodlama_en, `Question wording (English questionnaire)` = soru_en)]
tablo_cikar(s1, ek_ad("degiskenler"), paste0(ek("degiskenler"), ". Variable definitions, coding and question wording."), notlar = c("Codes as in the TurkStat Türkiye Health Survey 2025 microdata; where manual and data codes differed, the data codes were used. Question wording is quoted verbatim from the English questionnaire of TurkStat, including its spelling. For informal care, the wording follows the Turkish question used in the interviews; the English questionnaire adds the sentence \"Please include any help or assistance with personal care and household activities, as well as companionship and emotional support.\", which is not part of the Turkish question.",
                       paste0("Portion items for fruit and for vegetables or salad were asked only of daily consumers (n = ", sb(pors_dolu[["meyve"]]), " and ", sb(pors_dolu[["sebze"]]), ") and were not analyzed because of heaping at 7 portions (reported by ", pors_k(pors_yedi[["meyve"]]), " and ", pors_k(pors_yedi[["sebze"]]), " older adults; ", pors_k(yedi_bolge), " of the ", pors_k(nrow(yedi_her)), " reporting 7 for either item lived in one pseudonymized region)."),
                       "Body mass index <22 kg/m^{2} follows the GLIM cut-off for low body mass index at age ≥70 years; GLIM suggests <20 kg/m^{2} below age 70, but a single cut-off was used for all adults aged ≥65 years. The chewing item is a functional-limitation item of the European Health Interview Survey; the severe-difficulty cut-off is consistent with the Washington Group recommendation that a lot of difficulty or worse defines a limitation."), yatay = TRUE, genislik = c(1.6, 1.05, 1.8, 2.25, 2.7), sol = c(4L, 5L))
sayi_kucuk <- function(x) ifelse(x > 0L & x < 20L, "<20", sb(x))
s2 <- eksik_veri[, .(Item = degisken, `Blank, n` = fifelse((atlama_ile_bos > 0L & atlama_ile_bos < 20L) | (gercek_eksik > 0L & gercek_eksik < 20L), "–", sayi_kucuk(bos_toplam)), `Blank by skip rule, n` = sayi_kucuk(atlama_ile_bos), `Item missing, n` = sayi_kucuk(gercek_eksik), `Skip rule` = atlama_kurali_en)]
s2 <- s2[`Blank, n` != "0" | `Skip rule` != ""]
tablo_cikar(s2, ek_ad("eksik_veri"), paste0(ek("eksik_veri"), ". Missing data and skip rules among adults aged 65 years and older (n = ", sb(nrow(u)), ")."),
            notlar = c("Items not listed had no blank values among adults aged ≥65 years. <20, fewer than 20 older adults (not shown); –, total not shown so that a count below 20 cannot be derived by subtraction. Derived variables had no missing values after the skip rules were applied, so no observations were excluded."), yatay = TRUE, sol = 5L)
if (parasal_hazir) {
  if (cf_calistir) {
  altgrup <- heterojenlik[sonuc == "bakim_aile", .(degistirici, duzey, n, n_maruz, isaret, az_olay = n_maruz_olay < 20L, maruz_payi, ATT, ATT_se, fazla_1000, fazla_1000_alt = fazla_1000 - 1.959964 * fazla_1000_se,
                                                   fazla_1000_ust = fazla_1000 + 1.959964 * fazla_1000_se, deger_1000_milyon = deger_1000 / 1e6, deger_1000_milyon_alt = deger_1000_alt / 1e6,
                                                   deger_1000_milyon_ust = deger_1000_ust / 1e6)]
  fwrite(altgrup, file.path(fv_dir, "altgrup_fazla_yuk.csv"))
  }
  pz <- function(kalem_, senaryo_, buyukluk_) parasal[kalem == kalem_ & senaryo == senaryo_ & buyukluk == buyukluk_]
  mil <- function(x) sb(x / 1e6, 1)
  t2 <- list()
  t2_ekle <- function(q, e = "", ci = "", sen = "", ui = "", b1000 = "", ppp = "") t2[[length(t2) + 1L]] <<- data.table(q = q, e = e, ci = ci, sen = sen, ui = ui, b1000 = b1000, ppp = ppp)
  ond <- function(x) max(0L, 2L - floor(log10(abs(x))))
  t2_ekle("A. National counts")
  x <- pz("dis", "veri", "N_acik (kişi)")
  t2_ekle("Older adults with severe chewing difficulty without a dental visit in the past 12 months, n", sb(x$TRY), sb_aralik(x$alt, x$ust, 0), "", "", sb(x$bin_yasli_basina, 1))
  x <- pz("bakim", "veri", "N_maruz (kişi)")
  t2_ekle("Older adults with severe chewing difficulty, n", sb(x$TRY), sb_aralik(x$alt, x$ust, 0), "", "", sb(x$bin_yasli_basina, 1))
  x <- pz("bakim", "veri", "ATT (oran)")
  t2_ekle("Adjusted excess risk of informal care among older adults with severe chewing difficulty, percentage points", sb(100 * x$TRY, 1), sb_aralik(100 * x$alt, 100 * x$ust, 1))
  x <- pz("bakim", "veri", "A_fazla (kişi)")
  t2_ekle("Excess informal care recipients associated with severe chewing difficulty, n", sb(x$TRY), sb_aralik(x$alt, x$ust, 0), "", "", sb(x$bin_yasli_basina, 1))
  t2_sayi_son <- length(t2)
  t2_ekle("B. Dental care for older adults with severe chewing difficulty without a dental visit in the past 12 months: needs-based full-coverage scenario, one round of care, TRY billion")
  psa_ui <- function(km, olcek, x, d) paste0(sb(olcek * psa_ozet[kalem == km, ortalama] / 1e9, d), " (", sb_aralik(x$alt / 1e9, x$ust / 1e9, d), ")")
  erisimler <- sort(unique(c(P_alt[["erisim_orani"]], P_tem[["erisim_orani"]], P_ust[["erisim_orani"]])), decreasing = TRUE)
  for (tur in c("Toplam bedel (SUT)", "SGK net")) {
    t2_ekle(if (tur == "SGK net") "Amount paid by SGK for SGK-covered older adults, net of co-payments" else "Total amount at SUT prices, all older adults in the group")
    s_alt <- pz("dis", "alt parametreler; erişim 1", tur)$TRY
    s_ust <- pz("dis", "ust parametreler; erişim 1", tur)$TRY
    for (er in erisimler) {
      x <- pz("dis", paste0("temel; erişim ", er), tur)
      d <- ond(x$TRY / 1e9)
      t2_ekle(paste0(sb(100 * er), "% access"), sb(x$TRY / 1e9, d), "", sb_aralik(er * s_alt / 1e9, er * s_ust / 1e9, d), psa_ui(if (tur == "SGK net") "dis_sgk" else "dis_toplam", er, x, d),
              sb(signif(x$bin_yasli_basina / 1e3, 3), ond(x$bin_yasli_basina / 1e3)), sb(signif(x$PPP / 1e6, 3), ond(x$PPP / 1e6)))
    }
  }
  t2_ekle("C. Informal care: annual replacement value of the care received by excess recipients, TRY billion")
  x <- pz("bakim", "temel", "Yıllık yerine koyma değeri")
  d <- ond(x$TRY / 1e9)
  t2_ekle("All excess recipients", sb(x$TRY / 1e9, d), "", sb_aralik(pz("bakim", "alt parametreler", "Yıllık yerine koyma değeri")$TRY / 1e9, pz("bakim", "ust parametreler", "Yıllık yerine koyma değeri")$TRY / 1e9, d),
          psa_ui("bakim", 1, x, d), sb(signif(x$bin_yasli_basina / 1e3, 3), ond(x$bin_yasli_basina / 1e3)), sb(signif(x$PPP / 1e6, 3), ond(x$PPP / 1e6)))
  t2_sutun <- c("Quantity", "Estimate", "95% CI (bootstrap)", "Lower–upper scenarios", "PSA mean (95% uncertainty interval)", "Per 1,000 older adults (counts); per older adult, TRY (amounts)", "International dollars (PPP), million")
  mc_en_buyuk <- 100 * max(psa_mc_ozet[, c(ortalama_en_buyuk_goreli_fark, alt_en_buyuk_goreli_fark, ust_en_buyuk_goreli_fark)])
  t2_not_sayi <- paste0("Counts are weighted to the population aged ≥65 years (", sb(N65), "); 95% CI from ", sb(B_tmle), " household bootstrap replicates of the full targeted maximum likelihood estimation procedure.")
  t2_not_para <- c(paste0("Lower–upper scenarios: each parameter at the end of its range that lowers or raises the amount (defined after the main results were seen). PSA, probabilistic sensitivity analysis (", sb(K_psa), " draws; Monte Carlo variation ≤", sb(mc_en_buyuk, 1), "%). The ranges are driven mainly by the denture share, the number of jaws and weekly care hours, scenario assumptions without external measurement (class C; ", ek("parametreler"), ")."),
                   paste0("Dental: one round of care (examination, panoramic radiograph, acrylic dentures for a share of persons) at prices of the Health Implementation Communiqué (SUT) of the Social Security Institution (SGK), not a recurring annual budget (dentures are renewed every 4 years). Full coverage: everyone in the group, full access; other treatments and private-sector fees are excluded. The SGK amount, net of co-payments, applies only to older adults covered by SGK; the ", sb(100 * (1 - N_acik_sgk / N_acik), 1), "% (weighted) not covered are excluded. The replacement value is not the income forgone by caregivers or a health-system cost. International dollars (PPP, purchasing power parity): deflated to 2025 prices with a provisional consumer price index ratio and converted with the 2025 GDP PPP factor."))
  t2_yaz <- function(dd, ad, baslik, notlar) {
    dd <- copy(dd)
    gs <- which(substr(dd$q, 2, 3) == ". " & substr(dd$q, 1, 1) %chin% c("A", "B", "C"))
    ara <- setdiff(which(dd$e == ""), gs)
    tablo_cikar(setnames(dd, t2_sutun), ad, baslik, notlar = notlar, grup_satir = gs, girinti = setdiff(seq_len(nrow(dd)), gs), yatay = TRUE, italik = ara, genislik = c(2.55, 0.85, 1.25, 1.1, 1.5, 1.15, 1.0))
  }
  t2_tum <- rbindlist(t2)
  # v1.1 (K104): Table 3 = ulusal sayılar ve temel senaryo (tam erişim; PSA ortalamaları dipnotta, senaryo aralığı sütunda). Erişim düzeyleri ve PSA aralıklarıyla
  # tam tablo Supplementary'de (ek("parasal")); tornado ve PSA figürleri Supplementary'de. Yeni hesap yok.
  t2_yaz(t2_tum, ek_ad("parasal"), paste0(ek("parasal"), ". Severe chewing difficulty without a dental visit in the past 12 months and excess informal care: national counts and scenario valuation by level of access, with probabilistic sensitivity analysis, adults aged 65 years and older, 2026 prices."),
         c(t2_not_sayi, t2_not_para))
  t3 <- list()
  alt_baslik <- NA_character_
  for (i in seq_len(nrow(t2_tum))) {
    r <- t2_tum[i]
    if (i <= t2_sayi_son) {
      t3[[length(t3) + 1L]] <- r[, .(q, e, ci, sen, b1000, ppp)]
    } else if (substr(r$q, 2, 3) == ". " && substr(r$q, 1, 1) %chin% c("B", "C")) {
      t3[[length(t3) + 1L]] <- r[, .(q = sub("one round of care, TRY billion", "one round of care at full access, TRY billion", q, fixed = TRUE), e, ci, sen, b1000, ppp)]
    } else if (r$e == "") {
      alt_baslik <- r$q
    } else if (grepl("% access$", r$q)) {
      if (r$q == "100% access") t3[[length(t3) + 1L]] <- r[, .(q = alt_baslik, e, ci, sen, b1000, ppp)]
    } else {
      t3[[length(t3) + 1L]] <- r[, .(q, e, ci, sen, b1000, ppp)]
    }
  }
  t3 <- rbindlist(t3)
  if (t3[grepl("^Total amount|^Amount paid", q), .N] != 2L) stop("v1.1: Table 3'te tam erişim satırları bulunamadı")
  psa_metin <- function(km) paste0(sb(psa_ozet[kalem == km, ortalama] / 1e9, ond(psa_ozet[kalem == km, ortalama] / 1e9)), " (",
                                   sb_aralik(psa_ozet[kalem == km, alt] / 1e9, psa_ozet[kalem == km, ust] / 1e9, ond(psa_ozet[kalem == km, ortalama] / 1e9)), ")")
  t3_not <- c(paste0(t2_not_sayi, " Excess informal care and its valuation are based on the Model 2 ATT (adjusted risk difference among older adults with severe chewing difficulty; ", ek("tmle"), ")."),  # v1.1
              paste0("Lower–upper scenarios: each parameter at the end of its range that lowers or raises the amount (defined after the main results were seen); the ranges are driven mainly by the denture share, the number of jaws and weekly care hours, scenario assumptions without external measurement (class C; ", ek("parametreler"), "). ",
                     "Probabilistic sensitivity analysis (PSA; ", sb(K_psa), " draws), mean (95% uncertainty interval), TRY billion: dental total ", psa_metin("dis_toplam"), "; amount paid by SGK ", psa_metin("dis_sgk"),
                     "; informal care ", psa_metin("bakim"), " (", ek("parasal"), ", ", ek_fig("tornado", "psa"), ")."),
              paste0(t2_not_para[2], " Amounts scale linearly with access; 25% and 50% access are shown in ", ek("parasal"), "."))
  t3_sutun <- c("Quantity", "Estimate", "95% CI (bootstrap)", "Lower–upper scenarios", "Per 1,000 older adults (counts); per older adult, TRY (amounts)", "International dollars (PPP), million")
  gs3 <- which(substr(t3$q, 2, 3) == ". " & substr(t3$q, 1, 1) %chin% c("A", "B", "C"))
  tablo_cikar(setnames(copy(t3), t3_sutun), "Table3", "Table 3. Severe chewing difficulty without a dental visit in the past 12 months and excess informal care: national counts and base-case scenario valuation, adults aged 65 years and older, 2026 prices.",
              notlar = t3_not, grup_satir = gs3, girinti = setdiff(seq_len(nrow(t3)), gs3), yatay = TRUE, genislik = c(3.0, 0.95, 1.35, 1.25, 1.45, 1.2))
  par_en <- c(dis_muayene_tl = "Dental examination (SUT 401010)", dis_muayene_katilim_tl = "Examination co-payment paid by the patient", panoramik_tl = "Panoramic radiograph (SUT 401080)",
              panoramik_pay = "Share of persons with a panoramic radiograph", protez_cene_tl = "Acrylic complete or partial removable denture, one jaw (SUT 404010, 404020)",
              protez_pay = "Share of persons needing new removable dentures", protez_cene_sayisi = "Mean number of jaws per denture recipient", protez_katilim_orani = "Denture co-payment rate",
              erisim_orani = "Share of persons who use the service (access)", bakim_haftalik_saat = "Weekly care hours per excess recipient", bakim_saatlik_ucret_tl = "Hourly replacement wage",
              hafta_yil = "Weeks per year", tufe_2026_2025 = "Consumer price index ratio, 2026/2025 (provisional)", ppp_2025_gdp = "Purchasing power parity factor, GDP, 2025")
  birim_en <- c(TRY = "TRY", oran = "proportion", "çene" = "jaws", "saat/hafta" = "hours/week", "TRY/saat" = "TRY/hour", hafta = "weeks", "TRY per international $" = "TRY per international $")
  dag_en <- function(r) if (r$psa_dagilim == "ucgen") paste0("Triangular (", r$psa_min, ", ", r$psa_mod, ", ", r$psa_max, ")") else if (r$psa_dagilim == "senaryo") "Scenario rows (PSA at 1.00)" else "Fixed at base value"
  par_ham <- fread(senaryo_yol, encoding = "UTF-8", colClasses = "character")
  bas_d <- function(x) {  # APA 7 (v1.1, K98): sayısal girdiler binlik virgülle, ondalık basamak sayısı korunarak
    if (is.na(x) || !nzchar(x)) return("")
    if (grepl("^-?[0-9]+([.][0-9]+)?$", x)) return(sb(as.numeric(x), if (grepl(".", x, fixed = TRUE)) nchar(sub("^[^.]*[.]", "", x)) else 0L))
    sub("^-", eksi, x)
  }
  s6 <- rbindlist(lapply(seq_len(nrow(par_ham)), function(i) {
    r <- par_ham[i]
    data.table(Parameter = par_en[[r$kod]], Unit = if (r$kod == "tufe_2026_2025") "ratio" else unname(birim_en[r$birim]), Low = bas_d(r$alt), Base = bas_d(r$temel), High = bas_d(r$ust), PSA = dag_en(r), Class = r$sinif,
               Sources = gsub(";", ", ", r$kaynak_kodu))
  }))
  kaynaklar <- unique(unlist(strsplit(par_tab$kaynak_kodu[nzchar(par_tab$kaynak_kodu)], ";")))
  ky <- maliyet_tab[parametre_kodu %chin% kaynaklar][order(match(parametre_kodu, kaynaklar))]
  ky_en <- fread("Codes/kaynak_kayitlari_en.csv", encoding = "UTF-8", colClasses = "character")
  if (!"url_goster" %chin% names(ky_en)) ky_en[, url_goster := ""]
  ky_en[is.na(url_goster), url_goster := ""]
  if (any(!ky_en$url_goster %chin% c("", "hayir"))) stop("kaynak_kayitlari_en.csv url_goster yalnız boş ya da 'hayir' olabilir")
  if (length(setdiff(ky$parametre_kodu, ky_en$kod))) stop("Codes/kaynak_kayitlari_en.csv içinde İngilizce karşılığı olmayan kaynak kodu: ", paste(setdiff(ky$parametre_kodu, ky_en$kod), collapse = ", "))
  ky <- merge(ky, ky_en, by.x = "parametre_kodu", by.y = "kod", sort = FALSE)[order(match(parametre_kodu, kaynaklar))]
  kaynak_deger <- function(x) {
    x <- as.character(x)
    sayisal <- suppressWarnings(as.numeric(x))
    if (!is.na(sayisal) && grepl("^-?[0-9]+([.][0-9]+)?$", x)) {
      d <- if (grepl(".", x, fixed = TRUE)) nchar(sub("^[^.]*[.]", "", x)) else 0L
      return(sb(sayisal, d))
    }
    gsub("(?<=[0-9])-(?=[0-9])", endash, gsub(">=", "≥", x), perl = TRUE)
  }
  ay_en <- function(x) { aylar <- c(Ocak = "January", Şubat = "February", Mart = "March", Nisan = "April", Mayıs = "May", Haziran = "June", Temmuz = "July", Ağustos = "August", Eylül = "September", Ekim = "October", Kasım = "November", Aralık = "December"); for (k in names(aylar)) x <- gsub(k, aylar[[k]], x, fixed = TRUE); x }
  tire_aralik <- function(x) gsub("(?<=[0-9])-(?=[0-9])", endash, x, perl = TRUE)
  s4b <- ky[, .(ID = parametre_kodu, Item = item, `Recorded value` = vapply(deger, kaynak_deger, ""), Unit = unit, Year = ay_en(tire_aralik(yil)),
                Source = paste0(source, ifelse(nzchar(location), paste0("; ", location), ""), ifelse(!is.na(url) & nzchar(url) & url_goster != "hayir", paste0(". ", url), "")))]
  s4c <- saat_capa[, .(`Hours of care per week` = etiket, `Caregivers, n (unweighted)` = sb(n), `Weighted %` = sb(100 * pay, 1))]
  setnames(s6, c("Parameter", "Unit", "Low", "Base", "High", "PSA distribution", "Class", "Source IDs"))
  s4_temel <- c(
    "Basis of values. Examination co-payment: low, primary care (0 TRY); base and high, secondary care including oral and dental health centers (50 TRY from 1 July 2026). Panoramic radiograph share: study scenario (a panoramic radiograph is usual in denture planning).",
    "Denture share: national oral health survey 2018, aged 65–74 years (complete edentulism 27.4%, not using a removable denture 37.6%, in need of immediate treatment 33.3%); need among older adults with severe chewing difficulty was assumed to exceed that of the general population aged 65–74 years, without an external measurement. Jaws per recipient: study scenario, base midway between one and two jaws.",
    "Denture co-payment rate: base, SGK pension or income recipients (10%, most of the population aged ≥65 years); high, other persons (20%); the cap of 75% of the gross minimum wage is not binding at these amounts. Access: the PSA uses full access (1.00); 0.25 and 0.50 are shown as linear scaling.",
    paste0("Weekly care hours: low, 7.5 hours; base, mean of informal caregivers in the European Union (16 hours); high, Turkish clinical sample (4.8 hours per day × 7). The question on care provided excludes care that respondents give to their own spouse or children; adult children caring for a parent are included, spouses caring for an older partner are not. Hours are reported per caregiver, whereas the valuation needs hours per care recipient, who may have several caregivers. Of caregivers, ", sb(100 * saat_capa[bant == "1", pay], 1), "% reported fewer than 5 hours per week. The lower value of 7.5 hours, the midpoint of the 5–10 h band, is a chosen scenario rather than a bound derived from these data. Hourly wage: low, 2026 gross minimum wage / 225 hours; base, 2026 employer cost of the minimum wage without reductions / 225 hours; high, 2025 mean hourly earnings of service and sales workers (161.92 TRY) × consumer price index ratio, calculated in the input file."),
    "Consumer price index ratio: provisional, 12-month average change of the consumer price index in October 2026 (31.23%; E09), to be replaced by the 2026 annual average change; the annual change in October 2026 (29.77%; E10) is given for context. Purchasing power parity: 2026 TRY amounts are deflated to 2025 prices with the consumer price index ratio and divided by this factor; a GDP deflator would match the GDP-based factor more closely. No co-payment is defined for the panoramic radiograph; its full price is assigned to SGK in the SGK amount.")
  tablo_cikar(s6, ek_ad("parametreler"), paste0(ek("parametreler"), ". Parameters, scenario values and sources of the valuation, 2026 prices."),
              notlar = c("Class: A, statutory price or published value; C, scenario without an external measurement (reported over its full range); A+C, statutory inputs for the lower and base levels, while the choice of replacement wage and the upper level are scenario assumptions. SUT, Health Implementation Communiqué of the Social Security Institution (SGK); PSA, probabilistic sensitivity analysis. Source IDs refer to the source records below.",
                         s4_temel,
                         "Denture renewal is limited to once every 4 years; older adults who received dentures in the past 4 years could not be identified, so the denture share may overstate eligibility. The dental scenario is a needs-based full-coverage scenario for older adults with severe chewing difficulty without a dental visit in the past 12 months; the SGK amount applies only to those covered by SGK."),
              yatay = TRUE, genislik = c(2.5, 1.4, 0.75, 0.75, 0.75, 1.6, 0.45, 1.2),
              ekler = list(list(disp = s4b, baslik = paste0(ek("parametreler"), " (continued). Source records for the parameters: value, unit and year as recorded in the source."),
                                notlar = "Item names and source descriptions were translated by the authors; official titles are given in English translation. SUT Annex 2/Ç, dental treatment price list.", genislik = c(0.45, 2.3, 0.85, 1.05, 0.65, 4.1), sol = c(2L, 6L)),
                           list(disp = s4c, baslik = paste0(ek("parametreler"), " (continued). Weekly hours of care reported by caregivers aged ≥15 years in the Türkiye Health Survey 2025 (context for the care-hours range; the lower value of 7.5 hours is the midpoint of the 5–10 hour band)."),
                                notlar = "Question: hours of care or assistance provided per week to one or more persons with an age-related problem, chronic condition or infirmity, at least once a week (care for the respondent's own spouse or children excluded). Percentages are weighted.",
                                genislik = c(2.2, 1.6, 1.2))))
}
yazilim <- data.table(Software = c("R", "survey", "tmle", "SuperLearner", "glmnet", "gam", "earth", "ranger", "xgboost", "nnls", "grf", "EValue", "WeightedROC", "data.table", "flextable", "officer", "openxlsx", "arrow"),
                      Role = c("Statistical computing", "Weighted prevalence, logistic comparator and design-based Wald tests (svyciprop, svyglm, regTermTest)", "Targeted maximum likelihood estimation", "Super Learner wrappers and NNLS ensemble weights",
                               "Lasso learner", "Generalized additive model learner", "Multivariate adaptive regression splines learner", "Random forest learner", "Gradient-boosted trees learner",
                               "Non-negative least squares", "Causal forest, calibration test, best linear projection, RATE", "E-values", "Weighted AUC (propensity score; added-value models)",
                               "Data management", "Tables", "Word documents", "Spreadsheets", "Parquet files"))
if (!cf_calistir) yazilim <- yazilim[Software != "grf"]  # v1.1 (K100)
yazilim[, Version := vapply(Software, function(p) if (p == "R") paste(R.version$major, R.version$minor, sep = ".") else packageDescription(p)$Version, "")]
py_s <- system2(py, c("-I", shQuote(normalizePath("Codes/python_ortam.py"))), stdout = TRUE)
py_s <- py_s[grepl("^(Python|matplotlib|numpy|pandas|fonttools|pymupdf|colorspacious) ", py_s)]
yazilim <- rbind(yazilim[, .(Software, Version, Role)],
                 data.table(Software = sub(" .*$", "", py_s), Version = vapply(strsplit(py_s, " "), `[`, "", 2),
                            Role = c(Python = "Figures", matplotlib = "Figures", numpy = "Figures", pandas = "Figures", fonttools = "Font instances", pymupdf = "Questionnaire text extraction; font checks", colorspacious = "Color-vision-deficiency simulation")[sub(" .*$", "", py_s)]))
tablo_cikar(yazilim, ek_ad("yazilim"), paste0(ek("yazilim"), ". Software and packages."),
            notlar = c("Package citations were compiled from the package metadata for the reference list."))
sayfa_ad <- names(tablo_wb)
sayfa_sira <- suppressWarnings(ifelse(grepl("^TableS", sayfa_ad), 100 + as.numeric(sub("^TableS([0-9]+).*$", "\\1", sayfa_ad)), as.numeric(sub("^Table([0-9]+).*$", "\\1", sayfa_ad))))
worksheetOrder(tablo_wb) <- order(sayfa_sira)
saveWorkbook(tablo_wb, "Results/tablolar_tumu.xlsx", overwrite = TRUE)
system2(py, c("-I", shQuote(normalizePath("Codes/xlsx_simge.py")), shQuote(normalizePath("Results/tablolar_tumu.xlsx"))))
sure_ekle("tablolar", t0)

t0 <- Sys.time()
say$tmle <- lapply(split(tmle_sonuclari, by = c("sonuc", "buyukluk")), function(x) as.list(x[, .(tahmin, se, alt, ust, aralik_turu)]))
say$tmle_bootstrap <- lapply(setNames(sonuc_birincil, sonuc_birincil), function(y) {
  ozet <- function(v) list(tahmin = tmle_ana[[y]][[v]], alt = quantile(boot_tmle[[paste0(y, "_", v)]], 0.025, names = FALSE), ust = quantile(boot_tmle[[paste0(y, "_", v)]], 0.975, names = FALSE),
                           se = sd(boot_tmle[[paste0(y, "_", v)]]), aralik_turu = "95% CI (bootstrap)", sapma = boot_tani[sonuc == y & buyukluk == v, sapma],
                           bc_alt = boot_tani[sonuc == y & buyukluk == v, bc_alt], bc_ust = boot_tani[sonuc == y & buyukluk == v, bc_ust])
  list(ATE = ozet("ATE"), ATT = ozet("ATT"), RR = ozet("RR"), B = B_tmle, if_bootstrap_se_orani_ATE = tmle_ana[[y]]$ATE_se / sd(boot_tmle[[paste0(y, "_ATE")]]),
       if_bootstrap_se_orani_ATT = tmle_ana[[y]]$ATT_se / sd(boot_tmle[[paste0(y, "_ATT")]]))
})
say$glm <- lapply(setNames(sonuclar_tmle, sonuclar_tmle), function(y) list(ATE = glm_nokta[[y]][["ATE"]], ATE_alt = quantile(glm_boot[sonuc == y, ATE], 0.025, names = FALSE), ATE_ust = quantile(glm_boot[sonuc == y, ATE], 0.975, names = FALSE),
                                                                            ATT = glm_nokta[[y]][["ATT"]], ATT_alt = quantile(glm_boot[sonuc == y, ATT], 0.025, names = FALSE), ATT_ust = quantile(glm_boot[sonuc == y, ATT], 0.975, names = FALSE)))
say$ulke <- list(N_65 = sum(u$w), N_maruz = sum(u$w * A), N_acik = sum(u$w * u$dis_acik),
                 N_maruz_alt = quantile(boot_tmle$N_maruz, 0.025, names = FALSE), N_maruz_ust = quantile(boot_tmle$N_maruz, 0.975, names = FALSE),
                 N_acik_alt = quantile(boot_tmle$N_acik, 0.025, names = FALSE), N_acik_ust = quantile(boot_tmle$N_acik, 0.975, names = FALSE),
                 N_acik_sgk = sum(u$w * u$dis_acik * u$sgk),
                 A_fazla = tmle_ana$bakim_aile$ATT * sum(u$w * A), A_fazla_alt = quantile(boot_tmle$bakim_aile_ATT * boot_tmle$N_maruz, 0.025, names = FALSE),
                 A_fazla_ust = quantile(boot_tmle$bakim_aile_ATT * boot_tmle$N_maruz, 0.975, names = FALSE),
                 A_fazla_1000 = 1000 * tmle_ana$bakim_aile$ATT * sum(u$w * A) / sum(u$w))
if (cf_calistir) {
het_json <- kucuk_grup_gizle(heterojenlik, "n_maruz_olay", c("sonuc", "degistirici"))
if (!"deger_1000" %chin% names(het_json)) het_json[, `:=`(deger_1000 = NA_real_, deger_1000_alt = NA_real_, deger_1000_ust = NA_real_)]
say$heterojenlik <- lapply(split(het_json, by = c("sonuc", "degistirici", "duzey")), function(x) as.list(x[, .(n, n_maruz, n_maruz_olay, isaret, maruz_payi, ATE, ATE_se, ATT, ATT_se, fazla_1000, fazla_1000_se, deger_1000, deger_1000_alt, deger_1000_ust)]))
}
say$figur1 <- list(a_ciddi_yuzde = lapply(split(fig1a[cig3 == "3"], by = c("grup_deg", "grup")), function(x) as.list(x[, .(n, grup_n, yuzde)])),
                   c_diyet = lapply(split(fig1c, by = c("gosterge", "cig3")), function(x) as.list(x[, .(n, tahmin, alt, ust)])))
say$sureler <- setNames(as.list(sure_kayit$saniye), sure_kayit$adim)
say$kosu$bitis <- format(Sys.time(), "%Y-%m-%d %H:%M")
writeLines(toJSON(say, auto_unbox = TRUE, digits = NA, pretty = TRUE, na = "null"), "Results/sayilar.json", useBytes = TRUE)

paketler <- c(survey = "ağırlıklı yaygınlıklar, lojistik karşılaştırıcı ve tasarım tabanlı Wald testleri (svyciprop, svyglm, regTermTest)", tmle = "TMLE hedefleme ve etki fonksiyonu", SuperLearner = "öğrenici sarmalayıcıları ve NNLS ağırlıkları",
              glmnet = "Lasso öğrenicisi", gam = "GAM öğrenicisi", earth = "MARS öğrenicisi", ranger = "rastgele orman öğrenicisi", xgboost = "gradyan artırma öğrenicisi", grf = "causal forest, RATE, kalibrasyon, doğrusal izdüşüm",
              EValue = "E-değeri", WeightedROC = "ağırlıklı AUC (eğilim skoru tanısı; ek ayırt edicilik)", nnls = "NNLS (SuperLearner üzerinden)",
              data.table = "veri işleme (yardımcı)", arrow = "parquet (yardımcı)", flextable = "tablolar (yardımcı)", officer = "docx (yardımcı)", openxlsx = "xlsx (yardımcı)", jsonlite = "sayilar.json (yardımcı)", digest = "önbellek anahtarları (yardımcı)")
if (!cf_calistir) paketler <- paketler[names(paketler) != "grf"]  # v1.1 (K100)
atif <- c("R paket atıfları (citation() çıktıları). Rol: analizde doğrudan rol oynayan paketler önce, yardımcı paketler sonra.", "",
          paste0("R: ", paste(format(citation(), style = "text"), collapse = " ")), "")
for (p in names(paketler)) atif <- c(atif, paste0("[", p, " ", as.character(packageVersion(p)), "] Rol: ", paketler[[p]]), paste(format(citation(p), style = "text"), collapse = "\n"), "")
atif <- c(atif, "Eşitlik ölçüleri (Erreygers E, yoğunlaşma indeksi, dolaylı standardizasyonla HI ve ayrıştırma) kendi fonksiyonlarımızla hesaplandı (Codes/analiz.R, Codes/r_yardimci.R): Erreygers G. Correcting the concentration index. J Health Econ 2009;28:504–515; Wagstaff A, van Doorslaer E, Watanabe N. On decomposing the causes of health sector inequalities with an application to malnutrition inequalities in Vietnam. J Econometrics 2003;112:207–223.",
          "", "Python kütüphaneleri (figürler):",
          "matplotlib: Hunter JD. Matplotlib: A 2D graphics environment. Computing in Science & Engineering 2007;9(3):90–95.",
          "NumPy: Harris CR, Millman KJ, van der Walt SJ, et al. Array programming with NumPy. Nature 2020;585:357–362.",
          "pandas: The pandas development team. pandas-dev/pandas: Pandas. Zenodo. https://doi.org/10.5281/zenodo.3509134; McKinney W. Data structures for statistical computing in Python. Proc 9th Python in Science Conf 2010:56–61.",
          "colorspacious (renk körlüğü simülasyonu): Smith NJ, van der Walt S. colorspacious. https://github.com/njsmith/colorspacious; Machado GM, Oliveira MM, Fernandes LAF. A physiologically-based model for simulation of color vision deficiency. IEEE TVCG 2009;15:1291–1298.",
          "fontTools (font örnekleri): fontTools project. https://github.com/fonttools/fonttools.",
          "Yazı tipi: IBM Plex Sans (SIL OFL 1.1; Codes/fonts/OFL_ibm_plex_sans.txt). Renk düzenleri: Tol P. Colour Schemes. SRON/EPS/TN/09-002, 2021.")
writeLines(atif, "Results/paket_atiflari.txt", useBytes = TRUE)
writeLines(capture.output(sessionInfo()), "Results/sessionInfo.txt", useBytes = TRUE)
writeLines(system2(py, c("-I", shQuote(normalizePath("Codes/python_ortam.py"))), stdout = TRUE), "Results/python_ortam.txt", useBytes = TRUE)
sure_ekle("sayilar.json ve ortam", t0)
gecmis <- file.path("Results", "log", "analiz_sureleri_gecmis.csv")
fwrite(cbind(kosu = kosu_kimlik, sure_kayit), gecmis, append = file.exists(gecmis))
ilerleme(sprintf("Koşu bitti: toplam %.1f dk", as.numeric(difftime(Sys.time(), t_bas, units = "mins"))))
