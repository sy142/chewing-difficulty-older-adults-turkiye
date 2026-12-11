kronik_say_maddeleri <- c("KRONIKHAST_ASTIM", "KRONIKHAST_KRONIKBRONSIT", "KRONIKHAST_ENFARKTUS", "KRONIKHAST_KORONERKALP", "KRONIKHAST_HPERTNSIYON",
                          "KRONIKHAST_INMEFELC", "KRONIKHAST_ARTHROSIS", "KRONIKHAST_BELBOLGE", "KRONIKHAST_BOYUNBOLGE", "KRONIKHAST_SEKERHAST",
                          "KRONIKHAST_KARCIGERYETMZ", "KRONIKHAST_IDRARKACIRMA", "KRONIKHAST_BOBREK", "KRONIKHAST_DEPRESYON", "KRONIKHAST_YKSEKKANLIPID",
                          "KRONIKHAST_ALZHEIMER", "KRONIKHAST_COLYAK", "KRONIKHAST_KANSER")
kronik_disi <- c("KRONIKHAST_ALERJI", "KRONIKHAST_DOWN", "KRONIKHAST_OTIZM", "KRONIKHAST_MADDEKUL", "KRONIKHAST_DIGER")
adl_maddeleri <- c("ZORLUKCEKME_BESLENME", "ZORLUKCEKME_YATMOTRMKLKM", "ZORLUKCEKME_GIYINMESOYNMA", "ZORLUKCEKME_TUVALETKLLANIM", "ZORLUKCEKME_BANYOYAPMA")
iadl_maddeleri <- c("ZORLUKCEKME_YEMEKHAZIRLA", "ZORLUKCEKME_TELFNKULLANM", "ZORLUKCEKME_ALISVERIS", "ZORLUKCEKME_ILACKULLANIM",
                    "ZORLUKCEKME_HAFIFEVIS", "ZORLUKCEKME_AGIREVIS", "ZORLUKCEKME_IDARIMALIKONU")
who5_maddeleri <- c("NESELI", "HUZURLU", "AKTIF", "ZINDE", "ILGI_CEKEN")
who5_puan <- c("20" = 5L, "21" = 4L, "17" = 3L, "22" = 2L, "23" = 1L, "6" = 0L)
phq_puan <- c("6" = 0L, "16" = 1L, "17" = 2L, "18" = 3L)
egitim_kume <- c("6" = 1L, "1" = 1L, "2" = 2L, "3" = 3L, "41" = 4L, "42" = 4L, "511" = 4L, "512" = 4L, "52" = 4L, "53" = 4L)

esdeger_gelir_kur <- function(d, bant_tablosu, ust_carpan) {
  orta <- bant_tablosu[, .(HANE_GELIR_GRUP = as.character(bant), orta = ifelse(is.na(ust), alt * ust_carpan, (alt + ust) / 2))]
  h <- d[, .(n14 = sum(as.integer(YAS) >= 14L), n0 = sum(as.integer(YAS) < 14L), kayit = .N, HHB = as.integer(HHB[1]),
             HANE_GELIR_GRUP = HANE_GELIR_GRUP[1], gelir_tekil = uniqueN(HANE_GELIR_GRUP)), by = HANE]
  h[, oecd := ifelse(n14 >= 1L, 1 + 0.5 * (n14 - 1L) + 0.3 * n0, 1 + 0.3 * (n0 - 1L))]
  h <- merge(h, orta, by = "HANE_GELIR_GRUP", all.x = TRUE)
  h[, esdeger_gelir := orta / oecd]
  h[]
}

degisken_kur <- function(d, hane_gelir, yas_alt = 65L) {
  u <- d[as.integer(YAS) >= yas_alt]
  u <- merge(u, hane_gelir[, .(HANE, oecd, esdeger_gelir, hane_kayit = kayit)], by = "HANE", all.x = TRUE, sort = FALSE)
  setorder(u, HANE, FERTNO)
  sayi <- function(v) suppressWarnings(as.integer(v))
  u[, `:=`(w = as.numeric(FERTFAKTOR), hh = HANE, kisi = paste(HANE, FERTNO, sep = "_"), yas = sayi(YAS))]
  u[, yas_grup := factor(ifelse(yas < 75L, 1L, 2L), levels = 1:2)]
  if (yas_alt < 65L) u[yas < 65L, yas_grup := NA]
  u[, kadin := as.integer(CINSIYET == "2")]
  u[, cig4 := sayi(CIGNEME)]
  u[, `:=`(cig_ciddi = as.integer(cig4 %in% 3:4), cig_herhangi = as.integer(cig4 %in% 2:4), cig3 = factor(pmin(cig4, 3L), levels = 1:3))]
  u[, bakim_aile := fifelse(UCRETSIZ_BAKIM_ALMA %chin% c("1.134", "1.135"), 1L, fifelse(UCRETSIZ_BAKIM_ALMA == "12", 0L, NA_integer_))]
  u[, bakim_aile_aile := as.integer(UCRETSIZ_BAKIM_ALMA == "1.134")]
  u[, dis12 := fifelse(DIS_HEK_HIZALMAZAMAN %chin% c("1", "2"), 1L, fifelse(DIS_HEK_HIZALMAZAMAN %chin% c("5", "15"), 0L, NA_integer_))]
  u[, dis_hic := as.integer(DIS_HEK_HIZALMAZAMAN == "15")]
  u[, dis_acik := as.integer(cig_ciddi == 1L & dis12 == 0L)]
  u[, `:=`(meyve_gunluk = as.integer(MEYVE_YEMESIKLIK == "7"), sebze_gunluk = as.integer(SEBZE_SALATA_YEMESIKLIK == "7"))]
  u[, ms_hicbiri_gunluk := as.integer(meyve_gunluk == 0L & sebze_gunluk == 0L)]
  u[, kirmizi_et_4 := as.integer(KIRMIZI_ET %chin% c("7", "3"))]
  u[, islenmis_et_1 := as.integer(ISLENMIS_ET %chin% c("7", "3", "4"))]
  u[, seker_icecek_4 := as.integer(LIMONATA_KOLA %chin% c("7", "3"))]
  u[, bki := as.numeric(KILO) / (as.numeric(BOY) / 100)^2]
  u[, bki3 := factor(fifelse(bki < 22, 1L, fifelse(bki < 30, 2L, 3L)), levels = 1:3)]
  u[, bki_dusuk := as.integer(bki < 22)]
  adl <- as.matrix(u[, lapply(.SD, sayi), .SDcols = adl_maddeleri])
  iadl <- as.matrix(u[, lapply(.SD, sayi), .SDcols = iadl_maddeleri])
  u[, adl_guc := as.integer(rowSums(adl >= 2L) > 0L)]
  u[, iadl_guc := as.integer(rowSums(iadl >= 2L) > 0L)]
  u[, karsilanmamis_adl := fifelse(adl_guc == 0L, 0L, fifelse(FAZLAYARDIMALMA_KISSLBAKM_R == "1", 1L, fifelse(FAZLAYARDIMALMA_KISSLBAKM_R == "2", 0L, NA_integer_)))]
  u[, karsilanmamis_iadl := fifelse(iadl_guc == 0L, 0L, fifelse(FAZLAYARD_HNEHALKIFALIYET_R == "1", 1L, fifelse(FAZLAYARD_HNEHALKIFALIYET_R == "2", 0L, NA_integer_)))]
  who <- as.matrix(u[, lapply(.SD, function(v) unname(who5_puan[v])), .SDcols = who5_maddeleri])
  u[, who5 := 4L * as.integer(rowSums(who))]
  u[, who5_dusuk := as.integer(who5 <= 50L)]
  kere <- function(drm, k) fifelse(drm %chin% c("5", "15"), 0L, fifelse(drm == "3", sayi(k), NA_integer_))
  u[, aile_kere := kere(AILE_PRTS_HEK_HIZALMDRM, AILE_PRTS_HEK_HIZALMKERE)]
  u[, uzman_kere := kere(UZMAN_HEK_HIZALMADRM, UZMAN_HEK_HIZALMA_KERE)]
  u[, bb_temas4 := fifelse((!is.na(aile_kere) & aile_kere >= 1L) | (!is.na(uzman_kere) & uzman_kere >= 1L), 1L,
                           fifelse(!is.na(aile_kere) & !is.na(uzman_kere), 0L, NA_integer_))]
  u[, rehab12 := as.integer(SON12AY_FIZYOTERAPIST == "1" | SON12AY_FIZIKTEDVUZMAN == "1" | SON12AY_KINEZITERAPIST == "1")]
  u[, bakim_profesyonel := as.integer(PROFESYONEL_BAKIM_ALMA == "1")]
  u[, egitim4 := factor(unname(egitim_kume[EGITIM]), levels = 1:4)]
  u[, evli := as.integer(MEDENI_DURUM == "2")]
  u[, yalniz := as.integer(HHB == "1")]
  kr <- as.matrix(u[, lapply(.SD, function(v) as.integer(v == "1")), .SDcols = kronik_say_maddeleri])
  u[, kronik_n := as.integer(rowSums(kr))]
  u[, kronik4 := factor(pmin(kronik_n, 3L), levels = 0:3)]
  u[, kis_hareket := as.integer(sayi(DESTEKSIZ_500M_YURUME) >= 2L | sayi(DESTEKSIZ_12_BASAMAK) >= 2L)]
  u[, kis_bilis := as.integer(sayi(HATIRLAMA) >= 2L)]
  u[, phq2 := unname(phq_puan[ZEVK_DUYMA]) + unname(phq_puan[BUNALIM])]
  u[, kis_psiko := as.integer(phq2 >= 3L)]
  u[, gorme := fifelse(GOZLUK_KULLANMA == "3", 4L, sayi(GORMEDE_ZORLUK))]
  u[, duyma := fifelse(ISITME_CIHAZI_KULLANMA == "4", 4L, sayi(DUYMA_SESSIZLIK))]
  u[, kis_duyusal := as.integer(gorme >= 2L | duyma >= 2L)]
  u[, ic_kisit_say := kis_hareket + kis_bilis + kis_psiko + kis_duyusal]
  u[, sgk := as.integer(TEDAVI_MASRAF_SGK == "1")]
  u[, ibbs1 := factor(as.integer(IBBS1_SOZDE), levels = 1:12)]
  u[, istahsiz := as.integer(sayi(ISTAHSIZLIK) >= 17L)]
  u[, dis_durum := factor(sayi(DIS_DURUM), levels = 1:5)]
  kesim <- wq(u$esdeger_gelir, u$w, c(0.2, 0.4, 0.6, 0.8))
  u[, gelir5 := factor(findInterval(esdeger_gelir, kesim, left.open = TRUE) + 1L, levels = 1:5)]
  u[, gelir_bant := sayi(HANE_GELIR_GRUP)]
  u[, gelir_sira := kesirli_sira(esdeger_gelir, w)]
  u[, bant_sira := kesirli_sira(gelir_bant, w)]
  setattr(u, "gelir_kesim", kesim)
  u[]
}

# Kümeler: M1 = Model 1 (sosyodemografik: yaş, cinsiyet, eğitim, gelir, medeni durum, yalnız yaşama, SGK, bölge; v1.1, K98);
# L1 = Model 2 (M1 + kronik durum sayısı + dört kısıtlılık; ana küme); L0 = Model 2'den dört kısıtlılık çıkarılmış; L2 = Model 2 + BKİ, iştah, diş durumu.
# L kümelerinin sütun sırası v1.1 öncesiyle aynı (önbellek anahtarlarında W matrisi var).
w_tasarim <- function(u, kume = c("L1", "L0", "L2", "M1"), yas_ns = FALSE) {
  kume <- match.arg(kume)
  kukla <- function(f, ad, ref = 1L) {
    lv <- levels(f)
    m <- vapply(lv[-ref], function(l) as.numeric(f == l), numeric(length(f)))
    if (is.null(dim(m))) m <- matrix(m, ncol = 1)
    colnames(m) <- paste0(ad, lv[-ref])
    m
  }
  if (kume == "M1") return(as.data.frame(cbind(yas = as.numeric(u$yas), kadin = u$kadin, kukla(u$egitim4, "egitim"), kukla(u$gelir5, "gelir"), evli = u$evli, yalniz = u$yalniz,
                                                sgk = u$sgk, kukla(u$ibbs1, "ibbs"))))
  W <- cbind(yas = as.numeric(u$yas), kadin = u$kadin, kukla(u$egitim4, "egitim"), kukla(u$gelir5, "gelir"), evli = u$evli, yalniz = u$yalniz,
             kukla(u$kronik4, "kronik"), sgk = u$sgk, kukla(u$ibbs1, "ibbs"))
  if (kume != "L0") W <- cbind(W, kis_hareket = u$kis_hareket, kis_bilis = u$kis_bilis, kis_psiko = u$kis_psiko, kis_duyusal = u$kis_duyusal)
  if (kume == "L2") W <- cbind(W, kukla(u$bki3, "bki", ref = 2L), istahsiz = u$istahsiz, kukla(u$dis_durum, "disdurum"))
  as.data.frame(W)
}

# glm_formul'ün gövdesi üç bootstrap önbelleğinin anahtarında (boot_glm, boot_doz, boot_doz_diyet); Model 2 sonuçları yeniden koşulmasın diye
# değiştirilmedi. Model 1 formülü (lojistik karşılaştırıcı yalnız Model 2'de) glm_formul_m1() ile verilir (v1.1, K98).
glm_formul <- function(y, a, kume = c("L1", "L0", "L2")) {
  kume <- match.arg(kume)
  sag <- c("splines::ns(yas, df = 3)", "kadin", "egitim4", "gelir5", "evli", "yalniz", "kronik4", "sgk", "ibbs1")
  if (kume != "L0") sag <- c(sag, "kis_hareket", "kis_bilis", "kis_psiko", "kis_duyusal")
  if (kume == "L2") sag <- c(sag, "bki3", "istahsiz", "dis_durum")
  stats::as.formula(paste(y, "~", paste(c(a, sag), collapse = " + ")))
}

glm_formul_m1 <- function(y, a) {
  sag <- c("splines::ns(yas, df = 3)", "kadin", "egitim4", "gelir5", "evli", "yalniz", "sgk", "ibbs1")
  stats::as.formula(paste(y, "~", paste(c(a, sag), collapse = " + ")))
}
