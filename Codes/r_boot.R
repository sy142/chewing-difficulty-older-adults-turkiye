# TMLE hane bootstrap'ının tek tekrarı. v1.1'de (K98) analiz.R'den bu dosyaya taşındı; gövde aynen korundu, çünkü deparse(boot_tekrar)
# bootstrap klasörünün önbellek anahtarında (Model 2 tekrarları yeniden koşulmasın). Codes/boot_model1.R aynı fonksiyonu kullanır.

boot_tekrar <- function(b, veri, W, carpan, hh_idx, sonuc_ad, gbound, V, tohum_kat, tohum_sl, klasor) {
  dosya <- file.path(klasor, sprintf("b%04d.rds", b))
  if (file.exists(dosya)) return(readRDS(dosya))
  t_b <- Sys.time()
  m <- carpan[hh_idx, b]
  s <- which(m > 0L)
  xs <- veri[s]
  ww <- xs$w * m[s]
  wn <- length(s) * ww / sum(ww)
  Ws <- W[s, , drop = FALSE]
  kt <- hane_kat(xs$hh, V, tohum_kat + b)
  g <- sl_capraz(xs$cig_ciddi, Ws, wn, kt, tohum = tohum_sl + 100L * b)
  r <- list(b = b, N_toplam = sum(ww), N_maruz = sum(ww * xs$cig_ciddi), N_acik = sum(ww * xs$dis_acik), g_coef = g$coef, g_hata = sum(g$hata))
  for (y in sonuc_ad) {
    f <- tmle_kur(xs[[y]], xs$cig_ciddi, Ws, wn, xs$hh, kt, gbound, tohum_sl + 100L * b, g_hazir = g)
    r[[y]] <- c(ATE = f$ATE, ATT = f$ATT, EY1 = f$EY1, EY0 = f$EY0, RR = f$RR, ATE_se = f$ATE_se, ATT_se = f$ATT_se)
    r[[paste0(y, "_q_hata")]] <- sum(f$q$hata)
  }
  r$saniye <- as.numeric(difftime(Sys.time(), t_b, units = "secs"))
  saveRDS(r, dosya)
  r
}

# v1.1 (K109): analiz.R yolunda (Codes/analiz_r1.R) tekrarları işçilerde koşar. İşçilerde r_boot.R yüklü değildir (kume_basla),
# bu yüzden boot_tekrar işçiye nesne olarak (f) geçer. Hata NULL'a yutulmaz: hatalı tekrar "bNNNN: ileti" döner, başarılı tekrar "".
# Bu iki fonksiyon önbellek anahtarında değildir; anahtarda yalnız deparse(boot_tekrar) var (gövdesi değişmedi).
boot_guvenli <- function(b, f, ...) tryCatch({ f(b, ...); "" }, error = function(e) sprintf("b%04d: %s", as.integer(b), conditionMessage(e)))
boot_kos <- function(cl, b, ...) {
  h <- unlist(parallel::parLapplyLB(cl = cl, X = b, fun = boot_guvenli, f = boot_tekrar, ...))  # fun adıyla: "f" kısmi eşleşmeyle fun'a gitmesin
  h[nzchar(h)]
}

# Kilit: Codes/boot_model1.R arka planda koşarken bootstrap klasörüne KILIT.txt yazar (PID). analiz.R kilit canlıysa eksik tekrarları
# kendisi koşmaz (aynı dosyaya iki süreç yazmasın); kilit sahibi süreç yoksa kilit bayat sayılır.
boot_kilit_canli <- function(klasor) {
  k <- file.path(klasor, "KILIT.txt")
  if (!file.exists(k)) return(FALSE)
  pid <- suppressWarnings(as.integer(sub("^pid ", "", readLines(k, warn = FALSE)[1])))
  if (is.na(pid)) return(FALSE)
  out <- suppressWarnings(system2("tasklist", c("/FI", shQuote(paste0("PID eq ", pid)), "/NH"), stdout = TRUE))
  any(grepl(paste0("(^|\\s)", pid, "(\\s|$)"), out))
}
