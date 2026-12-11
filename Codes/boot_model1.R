# Model 1 TMLE hane bootstrap'ı (v1.1, K99). analiz.R'nin önbellek klasörüne aynı anahtarla ve aynı fonksiyonla (Codes/r_boot.R) yazar;
# analiz.R sonraki koşuda tekrarları okur. Uzun koşu Görev Zamanlayıcısında gizli pencereyle başlatılır (Codes/boot_model1_baslat.ps1).
# Kullanım (proje kökünden): Rscript Codes/boot_model1.R [--pilot]
#   --pilot : 1 tekrar tek çekirdekte, sonra ANALIZ_ISCI tekrar ANALIZ_ISCI işçiyle; süreler Results/log/pilot_sureleri_model1.csv
# Dayanıklılık: bootstrap klasöründe KILIT.txt (PID), başarısız tekrar bir kez yeniden denenir, PSOCK master 127.0.0.1 (r_yardimci.R).
t_bas <- Sys.time()
options(stringsAsFactors = FALSE, warn = 1)
if (!file.exists("Codes/boot_model1.R")) stop("boot_model1.R proje kökünden çalıştırılmalı")
suppressPackageStartupMessages({
  library(data.table); library(splines); library(digest); library(SuperLearner); library(tmle)
  library(glmnet); library(gam); library(earth); library(ranger); library(xgboost)
})
veri_dir <- "R_Data ve Python Data"
onb_dir <- file.path(veri_dir, "onbellek")
source("Codes/r_yardimci.R", encoding = "UTF-8")
source("Codes/r_degiskenler.R", encoding = "UTF-8")
source("Codes/r_sl.R", encoding = "UTF-8")
source("Codes/r_boot.R", encoding = "UTF-8")
pilot <- "--pilot" %in% commandArgs(TRUE)
iplik <- as.integer(Sys.getenv("ANALIZ_ISCI", "14"))
if (is.na(iplik) || iplik < 1L || iplik > 14L) stop("ANALIZ_ISCI 1 ile 14 arasında olmalı")
log_yol <- file.path("Results", "log", "boot_model1_log.txt")
yaz <- function(...) {
  m <- sprintf("%s %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), sprintf(...))
  cat(m, "\n", sep = "", file = log_yol, append = TRUE)
  message(m)
}
# analiz.R ile aynı kurulum (sabitler, çarpanlar, SL anahtarı); Model 2 anahtarının mevcut klasörle tutması kurulumun aynı olduğunu gösterir
u <- readRDS(file.path(veri_dir, "analiz_cercevesi.rds"))
B_boot <- 1000L
tohum_boot <- 20261125L
hh_tekil <- unique(u$hh)
hh_idx <- match(u$hh, hh_tekil)
carpan_yol <- file.path(onb_dir, sprintf("boot_carpan_%s.rds", anahtar(hh_tekil, B_boot, tohum_boot, deparse(hane_carpan))))
if (!file.exists(carpan_yol)) stop("Bootstrap çarpanları önbellekte yok; önce analiz.R koşulmalı")
carpan <- readRDS(carpan_yol)
V_kat <- 10L
tohum_kat <- 20261126L
tohum_sl <- 20261127L
gbound <- 0.025
sonuc_birincil <- c("bakim_aile", "dis12")
sl_anahtar <- anahtar(sl_kutuphane, lapply(sl_kutuphane, function(f) deparse(get(f))), deparse(sl_capraz), deparse(ogrenici_uydur), deparse(kor_tara), deparse(tmle_kur), deparse(hane_kat),
                      vapply(c("tmle", "SuperLearner", "glmnet", "gam", "earth", "ranger", "xgboost", "nnls"), function(k) as.character(packageVersion(k)), ""))
boot_x <- u[, c("hh", "w", "cig_ciddi", "dis_acik", sonuc_birincil), with = FALSE]
W1 <- w_tasarim(u, "L1")
W_m1 <- w_tasarim(u, "M1")
k2 <- file.path(onb_dir, paste0("boot_tmle_", anahtar(boot_x, W1, carpan, gbound, V_kat, tohum_kat, tohum_sl, sl_anahtar, deparse(boot_tekrar))))
if (!dir.exists(k2) || length(list.files(k2, "^b[0-9]+[.]rds$")) != B_boot) stop("Model 2 bootstrap klasörü bu kurulumla bulunamadı; kurulum analiz.R ile aynı değil: ", k2)
klasor <- file.path(onb_dir, paste0("boot_tmle_M1_", anahtar(boot_x, W_m1, carpan, gbound, V_kat, tohum_kat, tohum_sl, sl_anahtar, deparse(boot_tekrar))))
dir.create(klasor, showWarnings = FALSE)
if (boot_kilit_canli(klasor)) stop("Model 1 bootstrap'ını başka bir süreç koşuyor (", file.path(klasor, "KILIT.txt"), ")")
kilit <- file.path(klasor, "KILIT.txt")
writeLines(c(paste("pid", Sys.getpid()), paste("baslangic", format(t_bas, "%Y-%m-%d %H:%M:%S")), paste("isci", iplik)), kilit)
bitir <- function(durum) { unlink(kilit); quit(save = "no", status = durum) }
yaz("Model 1 bootstrap %s: klasör %s; işçi %d", if (pilot) "pilotu" else "koşusu", basename(klasor), iplik)
mevcut <- function() as.integer(substr(list.files(klasor, "^b[0-9]+[.]rds$"), 2L, 5L))
guvenli <- function(b, f, ...) tryCatch({ f(b, ...); "" }, error = function(e) paste0("b", b, ": ", conditionMessage(e)))
arg <- list(f = boot_tekrar, veri = boot_x, W = W_m1, carpan = carpan, hh_idx = hh_idx, sonuc_ad = sonuc_birincil, gbound = gbound,
            V = V_kat, tohum_kat = tohum_kat, tohum_sl = tohum_sl, klasor = klasor)
kos <- function(cl, b) unlist(do.call(parallel::parLapplyLB, c(list(cl = cl, X = b, fun = guvenli), arg)))
if (pilot) {
  if (length(mevcut())) stop("Pilot boş klasörde koşulur; klasörde tekrar var: ", klasor)
  tp <- Sys.time()
  h1 <- do.call(guvenli, c(list(b = 1L), arg))
  s1 <- as.numeric(difftime(Sys.time(), tp, units = "secs"))
  cl <- kume_basla(iplik)
  tp <- Sys.time()
  h2 <- kos(cl, 2:(iplik + 1L))
  s2 <- as.numeric(difftime(Sys.time(), tp, units = "secs"))
  parallel::stopCluster(cl)
  hatalar <- c(h1, h2)[nzchar(c(h1, h2))]
  if (length(hatalar)) yaz("Pilot hataları: %s", paste(hatalar, collapse = "; "))
  pt <- data.table(adim = c("Model 1: bootstrap bir tekrar tek çekirdek, saniye", sprintf("Model 1: bootstrap %d tekrar %d işçi, saniye", iplik, iplik),
                            "Model 1: tahmin, 1000 tekrar (13 işçi), dakika", "Model 1: tahmin, 1000 tekrar (14 işçi), dakika"),
                   deger = round(c(s1, s2, 1000 * s2 / 13 / 60, 1000 * s2 / 14 / 60), 1))
  fwrite(pt, file.path("Results", "log", "pilot_sureleri_model1.csv"))
  yaz("Pilot: %s", paste(pt$adim, pt$deger, sep = " = ", collapse = "; "))
  bitir(if (length(hatalar)) 1L else 0L)
}
eksik <- setdiff(seq_len(B_boot), mevcut())
yaz("Eksik tekrar: %d", length(eksik))
if (length(eksik)) {
  cl <- kume_basla(iplik)
  parcalar <- split(eksik, ceiling(seq_along(eksik) / (iplik * 5L)))
  for (p in seq_along(parcalar)) {
    h <- kos(cl, parcalar[[p]])
    h <- h[nzchar(h)]
    if (length(h)) yaz("Hata (yeniden denenecek): %s", paste(h, collapse = "; "))
    gecen <- as.numeric(difftime(Sys.time(), t_bas, units = "mins"))
    tamam <- length(mevcut())
    yaz("%d/%d tamam; geçen %.1f dk", tamam, B_boot, gecen)
  }
  tekrar <- setdiff(seq_len(B_boot), mevcut())
  if (length(tekrar)) {
    yaz("Yeniden deneme: %d tekrar", length(tekrar))
    h <- kos(cl, tekrar)
    h <- h[nzchar(h)]
    if (length(h)) yaz("Yeniden denemede hata: %s", paste(h, collapse = "; "))
  }
  parallel::stopCluster(cl)
}
son <- setdiff(seq_len(B_boot), mevcut())
yaz(if (length(son)) sprintf("EKSIK KALDI: %d tekrar (%s)", length(son), paste(head(son, 20), collapse = ", ")) else sprintf("BOOT_M1_BITTI: 1000/1000; toplam %.1f dk", as.numeric(difftime(Sys.time(), t_bas, units = "mins"))))
bitir(if (length(son)) 1L else 0L)
