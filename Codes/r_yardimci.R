eksi <- "−"
endash <- "–"

sb <- function(x, d = 0) {
  if (length(d) > 1L) return(unname(mapply(sb, x, d)))
  out <- rep(NA_character_, length(x))
  ok <- !is.na(x) & is.finite(x)
  if (!any(ok)) return(out)
  r <- round(x[ok], d)
  r[r == 0] <- 0
  s <- formatC(abs(r), format = "f", digits = d)
  tam <- sub("\\..*$", "", s)
  kes <- ifelse(grepl("\\.", s), sub("^[^.]*", "", s), "")
  uzun <- nchar(tam) >= 4  # APA 7: dört basamakta da binlik virgül (v1.1, K98)
  tam[uzun] <- gsub("(\\d)(?=(\\d{3})+$)", "\\1,", tam[uzun], perl = TRUE)
  out[ok] <- paste0(ifelse(r < 0, eksi, ""), tam, kes)
  out
}

sb_aralik <- function(lo, hi, d = 1) {
  negatif <- (!is.na(lo) & round(lo, d) < 0) | (!is.na(hi) & round(hi, d) < 0)
  ifelse(is.na(lo) | is.na(hi), NA_character_, ifelse(negatif, paste0(sb(lo, d), " to ", sb(hi, d)), paste0(sb(lo, d), endash, sb(hi, d))))
}

sb_ga <- function(e, lo, hi, d = 1) ifelse(is.na(e), NA_character_, paste0(sb(e, d), " (", sb_aralik(lo, hi, d), ")"))

sb_n_yuzde <- function(n, p, d = 1) paste0(sb(n, 0), " (", sb(p, d), ")")

sb_buyuk <- function(x, d = 2) {
  a <- abs(x)
  ifelse(is.na(x), NA_character_,
         ifelse(a >= 1e9, paste(sb(x / 1e9, d), "billion"),
                ifelse(a >= 1e6, paste(sb(x / 1e6, d), "million"), sb(x, 0))))
}

wq <- function(x, w, p) {
  o <- order(x)
  x <- x[o]
  cw <- cumsum(w[o]) / sum(w)
  vapply(p, function(pp) x[which(cw >= pp - 1e-12)[1]], 0)
}

wmean <- function(x, w) sum(w * x) / sum(w)

kesirli_sira <- function(x, w) {
  ux <- sort(unique(x))
  idx <- match(x, ux)
  ag <- as.numeric(rowsum(w, idx, reorder = TRUE))
  orta <- (cumsum(ag) - ag / 2) / sum(w)
  orta[idx]
}

erreygers <- function(y, sira, w) 8 * sum(w * (y - wmean(y, w)) * (sira - wmean(sira, w))) / sum(w)

yogunlasma <- function(y, sira, w) 2 * sum(w * (y - wmean(y, w)) * (sira - wmean(sira, w))) / sum(w) / wmean(y, w)

yogunlasma_egrisi <- function(y, gelir, w, izgara = seq(0, 1, by = 0.01)) {
  o <- order(gelir)
  y <- y[o]
  w <- w[o]
  g <- gelir[o]
  grup_w <- tapply(w, g, sum)
  grup_y <- tapply(w * y, g, sum)
  kx <- c(0, cumsum(grup_w) / sum(w))
  ky <- c(0, cumsum(grup_y) / sum(w * y))
  data.table::data.table(nufus_payi = izgara, sonuc_payi = stats::approx(kx, ky, xout = izgara, ties = "ordered")$y)
}

anahtar <- function(...) substr(digest::digest(list(...), algo = "xxhash64"), 1, 12)

onbellek <- function(ad, anahtar_deger, ifade) {
  dosya <- file.path(onb_dir, sprintf("%s_%s.rds", ad, anahtar_deger))
  if (file.exists(dosya)) return(readRDS(dosya))
  sonuc <- force(ifade)
  saveRDS(sonuc, dosya)
  sonuc
}

sure_kayit <- data.table::data.table(adim = character(), saniye = numeric(), baslangic = character())
sure_ekle <- function(adim, t0) {
  s <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  sure_kayit <<- rbind(sure_kayit, data.table::data.table(adim = adim, saniye = round(s, 1), baslangic = format(t0, "%Y-%m-%d %H:%M:%S")))
  data.table::fwrite(sure_kayit, file.path("Results", "log", "analiz_sureleri.csv"))
  message(sprintf("[%s] %s: %.1f sn", format(Sys.time(), "%H:%M:%S"), adim, s))
  invisible(s)
}

ilerleme <- function(metin) {
  cat(sprintf("%s %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), metin), file = file.path("Results", "log", "ilerleme.txt"), append = TRUE)
  message(metin)
}

hane_carpan <- function(hh_tekil, B, tohum) {
  set.seed(tohum)
  H <- length(hh_tekil)
  vapply(seq_len(B), function(b) tabulate(sample.int(H, H, replace = TRUE), nbins = H), integer(H))
}

hane_kat <- function(hh, V, tohum) {
  set.seed(tohum)
  u <- unique(hh)
  k <- sample(rep_len(seq_len(V), length(u)))
  k[match(hh, u)]
}

kume_basla <- function(n_isci) {
  cl <- parallel::makePSOCKcluster(n_isci, master = "127.0.0.1")  # Wi-Fi yeniden bağlanınca küme düşmesin
  parallel::clusterEvalQ(cl, {
    Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1")
    suppressPackageStartupMessages({
      library(data.table); library(splines); library(SuperLearner); library(tmle); library(glmnet); library(gam); library(earth); library(ranger); library(xgboost)
    })
    data.table::setDTthreads(1L)
    source("Codes/r_yardimci.R", encoding = "UTF-8")
    source("Codes/r_sl.R", encoding = "UTF-8")
    source("Codes/r_degiskenler.R", encoding = "UTF-8")
    onb_dir <- "R_Data ve Python Data/onbellek"
    TRUE
  })
  cl
}

gorev_calistir <- function(cl, gorevler) {
  sonuc <- parallel::parLapplyLB(cl, gorevler, function(g) {
    t_g <- Sys.time()
    r <- onbellek(g$ad, g$anahtar, do.call(g$fonk, g$arg))
    attr(r, "saniye") <- as.numeric(difftime(Sys.time(), t_g, units = "secs"))
    r
  })
  setNames(sonuc, vapply(gorevler, `[[`, "", "etiket"))
}
