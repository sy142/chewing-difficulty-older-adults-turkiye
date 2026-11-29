kilavuz_ayristir <- function(dosya, degiskenler, bas_isaret, tum_adlar = degiskenler) {
  x <- readLines(dosya, encoding = "UTF-8", warn = FALSE)
  bas <- grep(bas_isaret, x)[1]
  x <- x[bas:length(x)]
  x <- sub("\\s+$", "", x)
  x <- x[!grepl("^=== SAYFA", x) & !grepl("^\\s*[0-9]{1,2}\\s*$", x) & nzchar(trimws(x))]
  tum_adlar <- unique(c(tum_adlar, degiskenler))
  tum_adlar <- tum_adlar[order(-nchar(tum_adlar))]
  ad_grup <- paste(tum_adlar, collapse = "|")
  sonda_ad <- paste0("^(.*\\S)\\s+(", ad_grup, ")$")
  bol <- lapply(trimws(x), function(s) {
    m <- regmatches(s, regexec(sonda_ad, s))[[1]]
    if (length(m) && nzchar(m[1]) && !grepl("=", m[2])) c(m[2], m[3]) else s
  })
  x <- unlist(bol)
  ad_re <- paste0("^(", ad_grup, "|[A-Z][A-Z0-9]*(?:_[A-Z0-9]+)+)(\\s+(.*))?$")
  kural_re <- "ise soru|ise Soru|geçiniz|skip to|go to|Go to|is asked|will be asked|sorulacaktır|=[0-9]"
  dur_re <- "^\\s*(Bölüm|Section|Modül|Module|UYARI|WARNING|NOTE)\\b"
  secenek_re <- "^\\s*([0-9]+)\\s*\\.\\s*(\\S.*)$"
  sonuc <- list()
  i <- 1L
  while (i <= length(x)) {
    m <- regmatches(trimws(x[i]), regexec(ad_re, trimws(x[i]), perl = TRUE))[[1]]
    if (length(m) && nzchar(m[1])) {
      ad <- m[2]
      soru <- if (nzchar(m[4])) m[4] else character(0)
      secenek <- list()
      kural <- character(0)
      j <- i + 1L
      soru_bitti <- FALSE
      while (j <= length(x)) {
        satir <- trimws(x[j])
        m2 <- regmatches(satir, regexec(ad_re, satir, perl = TRUE))[[1]]
        if (length(m2) && nzchar(m2[1])) break
        if (grepl(dur_re, satir)) break
        if (grepl(kural_re, satir)) {
          kural <- c(kural, satir)
        } else if (!length(soru)) {
          soru <- satir
        } else if (!soru_bitti && !grepl(secenek_re, satir)) {
          soru <- c(soru, satir)
        } else if (grepl(secenek_re, satir)) {
          soru_bitti <- TRUE
          k <- regmatches(satir, regexec(secenek_re, satir))[[1]]
          secenek[[length(secenek) + 1L]] <- c(k[2], k[3])
        } else if (length(secenek) && !length(kural)) {
          secenek[[length(secenek)]][2] <- paste(secenek[[length(secenek)]][2], satir)
        } else if (length(kural)) {
          kural[length(kural)] <- paste(kural[length(kural)], satir)
        }
        j <- j + 1L
      }
      if (ad %in% degiskenler && is.null(sonuc[[ad]])) {
        sonuc[[ad]] <- list(soru = gsub("\\s+", " ", paste(soru, collapse = " ")),
                            secenek = if (length(secenek)) data.table::data.table(kod = vapply(secenek, `[`, "", 1), etiket = gsub("\\s+", " ", trimws(vapply(secenek, `[`, "", 2)))) else NULL,
                            kural = gsub("\\s+", " ", paste(kural, collapse = " | ")))
      }
      i <- j
    } else {
      i <- i + 1L
    }
  }
  sonuc
}
