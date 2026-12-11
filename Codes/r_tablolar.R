suppressPackageStartupMessages({
  library(flextable)
  library(officer)
  library(openxlsx)
})
ek_tab <- data.table::fread("Codes/ek_numaralari.csv", colClasses = "character", encoding = "UTF-8")
if (anyDuplicated(ek_tab$oge_kimligi) || anyDuplicated(ek_tab$nihai_no) || !all(grepl("^(Table|Figure) S[0-9]+$", ek_tab$nihai_no)))
  stop("Codes/ek_numaralari.csv: öğe kimlikleri ve nihai numaralar tekil ve 'Table Sn' ya da 'Figure Sn' biçiminde olmalı")
ek <- function(k) {
  r <- ek_tab$nihai_no[ek_tab$oge_kimligi == k]
  if (length(r) != 1L) stop("Codes/ek_numaralari.csv içinde öğe yok: ", k)
  r
}
ek_ad <- function(k) paste0(gsub(" ", "", ek(k), fixed = TRUE), "_", k)
# v1.1 (K137): tablo notlarında ek figür atıfı "Fig. S1", birden çoğu "Figs. S4 and S5" (dosya adları "Figure Sn" kalır)
ek_fig <- function(...) {
  n <- vapply(c(...), ek, "")
  if (!all(startsWith(n, "Figure S"))) stop("ek_fig yalnız ek figürler için: ", paste(n, collapse = ", "))
  s <- sub("^Figure ", "", n)
  if (length(s) == 1L) paste0("Fig. ", s) else paste0("Figs. ", paste(s[-length(s)], collapse = ", "), " and ", s[length(s)])
}
# v1.1 (K135): Table S5 analiz harfleri boşluksuz (I harfi yoktu); eski harf → görüntü harfi ek_numaralari.csv'nin harf_eslemesi sütunundan.
# Yalnız görüntü: duyarlilik.csv'deki kod/analiz metinleri ve sayilar.json aynı kalır
duy_harf_tab <- local({
  h <- ek_tab$harf_eslemesi[ek_tab$oge_kimligi == "duyarlilik"]
  if (length(h) != 1L || is.na(h) || !nzchar(h)) stop("Codes/ek_numaralari.csv: duyarlilik satırında harf_eslemesi yok")
  p <- do.call(rbind, strsplit(strsplit(h, ";", fixed = TRUE)[[1]], "=", fixed = TRUE))
  stats::setNames(p[, 2], p[, 1])
})
duy_harf <- function(eski) {
  if (!all(eski %in% c(LETTERS[1:8], names(duy_harf_tab)))) stop("duy_harf: bilinmeyen analiz harfi ", paste(eski, collapse = ", "))
  ifelse(eski %in% names(duy_harf_tab), duy_harf_tab[eski], eski)
}
eski_ek_temizle <- function(ad, klasor) {
  if (!grepl("^TableS[0-9]+_", ad)) return(invisible(NULL))
  kimlik <- sub("^TableS[0-9]+_", "", ad)
  eski <- list.files(klasor, paste0("^TableS[0-9]+_", kimlik, "(_[a-z])?[.](docx|csv)$"), full.names = TRUE)
  eski <- eski[!grepl(paste0("^", ad, "(_[a-z])?[.]"), basename(eski))]
  if (length(eski)) file.remove(eski)
  invisible(NULL)
}
yazi_tipi_t <- "Times New Roman"
word_sablon <- file.path("R_Data ve Python Data", "word_bos.docx")
simge_re <- "(_|\\^|\\*)\\{([^}]*)\\}"  # v1.1: *{...} italik
duz <- function(x) gsub(simge_re, "\\2", x)
duz_csv <- function(x) gsub("\\*\\{([^}]*)\\}", "\\1", gsub("\\^\\{([^}]*)\\}", "\\1", gsub("_\\{([^}]*)\\}", "\\1", x)))
parcala <- function(s) {
  m <- gregexpr(simge_re, s, perl = TRUE)[[1]]
  bas <- c(1, m + attr(m, "match.length"))
  out <- list()
  for (k in seq_along(m)) {
    if (m[k] > bas[k]) out[[length(out) + 1]] <- as_chunk(substr(s, bas[k], m[k] - 1))
    tok <- substr(s, m[k], m[k] + attr(m, "match.length")[k] - 1)
    ic <- sub(simge_re, "\\2", tok)
    out[[length(out) + 1]] <- switch(substr(tok, 1, 1), "_" = as_sub(ic), "^" = as_sup(ic), "*" = as_i(ic))
  }
  if (bas[length(bas)] <= nchar(s)) out[[length(out) + 1]] <- as_chunk(substr(s, bas[length(bas)], nchar(s)))
  out
}
tablo_wb <- createWorkbook()
xl_stil <- list(
  govde = createStyle(fontName = yazi_tipi_t, fontSize = 9, valign = "center"),
  baslik = createStyle(fontName = yazi_tipi_t, fontSize = 9, textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE),
  ust = createStyle(border = "top", borderStyle = "medium"),
  alt_ince = createStyle(border = "bottom", borderStyle = "thin"),
  alt_kalin = createStyle(border = "bottom", borderStyle = "medium"),
  not = createStyle(fontName = yazi_tipi_t, fontSize = 8),
  kalin = createStyle(textDecoration = "bold"),
  girinti = createStyle(indent = 1),
  tbaslik = createStyle(fontName = yazi_tipi_t, fontSize = 10, textDecoration = "bold"),
  orta = createStyle(halign = "center"))
tablo_listesi <- list()

ft_kur <- function(disp, ust = NULL, notlar = character(0), grup_satir = integer(0), girinti = integer(0), yatay = FALSE, ilk_gen = NULL, genislik = NULL, italik = integer(0), sol = integer(0)) {
  disp <- as.data.frame(disp, stringsAsFactors = FALSE, check.names = FALSE)
  disp[] <- lapply(disp, function(x) { x <- as.character(x); x[is.na(x)] <- ""; gsub("(^|[ (\\[,;])-([0-9.])", paste0("\\1", "−", "\\2"), x) })
  anahtarlar <- paste0("s", seq_len(ncol(disp)))
  etiketler <- names(disp)
  names(disp) <- anahtarlar
  ft <- flextable(disp, col_keys = anahtarlar)
  ft <- set_header_labels(ft, values = setNames(as.list(duz(etiketler)), anahtarlar))
  if (!is.null(ust)) ft <- add_header_row(ft, values = duz(ust$degerler), colwidths = ust$genislik, top = TRUE)
  ft <- border_remove(ft)
  kalin <- fp_border(color = "black", width = 1)
  ince <- fp_border(color = "black", width = 0.5)
  ft <- font(ft, fontname = yazi_tipi_t, part = "all")
  ft <- fontsize(ft, size = 9, part = "all")
  ft <- bold(ft, part = "header")
  ft <- align(ft, align = "center", part = "header")
  ft <- align(ft, j = 1, align = "left", part = "all")
  ft <- align(ft, j = seq_len(ncol(disp))[-1], align = "center", part = "body")
  if (length(sol)) ft <- align(ft, j = sol, align = "left", part = "body")
  ft <- valign(ft, valign = "center", part = "header")
  ft <- padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  if (!is.null(ust)) {
    ft <- merge_h(ft, i = 1, part = "header")
    bos <- which(ust$degerler == "")
    bas_j <- cumsum(c(1, head(ust$genislik, -1)))
    for (k in which(ust$degerler != "")) ft <- hline(ft, i = 1, j = bas_j[k]:(bas_j[k] + ust$genislik[k] - 1), border = ince, part = "header")
    for (k in bos) ft <- merge_v(ft, j = bas_j[k], part = "header")
  }
  ft <- hline_top(ft, border = kalin, part = "header")
  ft <- hline_bottom(ft, border = ince, part = "header")
  ft <- hline_bottom(ft, border = kalin, part = "body")
  for (j in seq_len(ncol(disp))) for (i in which(grepl(simge_re, disp[[j]]))) ft <- compose(ft, i = i, j = j, part = "body", value = do.call(as_paragraph, parcala(disp[[j]][i])))
  hi <- nrow_part(ft, "header")
  for (j in which(grepl(simge_re, etiketler))) ft <- compose(ft, i = hi, j = j, part = "header", value = do.call(as_paragraph, parcala(etiketler[j])))
  if (length(grup_satir)) {
    ft <- merge_h_range(ft, i = grup_satir, j1 = 1, j2 = ncol(disp), part = "body")
    ft <- bold(ft, i = grup_satir, j = 1, part = "body")
    ft <- align(ft, i = grup_satir, j = 1, align = "left", part = "body")
  }
  if (length(girinti)) ft <- padding(ft, i = girinti, j = 1, padding.left = 12, part = "body")
  if (length(italik)) ft <- italic(ft, i = italik, j = 1, part = "body")
  for (k in seq_along(notlar)) ft <- add_footer_lines(ft, values = duz(notlar[k]))
  for (k in which(grepl(simge_re, notlar))) ft <- compose(ft, i = k, j = 1, part = "footer", value = do.call(as_paragraph, parcala(notlar[k])))
  if (length(notlar)) {
    ft <- fontsize(ft, size = 8, part = "footer")
    ft <- font(ft, fontname = yazi_tipi_t, part = "footer")
    ft <- padding(ft, padding.top = 0, padding.bottom = 0, part = "footer")
  }
  ft <- autofit(ft, add_w = 0.04, add_h = 0)
  maks <- if (yatay) 9.4 else 6.7
  gen <- dim(ft)$widths
  if (!is.null(genislik)) {
    if (length(genislik) != ncol(disp)) stop("genislik uzunluğu sütun sayısına eşit değil")
    ft <- width(ft, width = genislik)
  } else if (!is.null(ilk_gen)) {
    gen[1] <- ilk_gen
    if (sum(gen) > maks) gen[-1] <- pmin(gen[-1], (maks - ilk_gen) * 0.4)
    if (sum(gen) > maks) gen[-1] <- gen[-1] * (maks - ilk_gen) / sum(gen[-1])
    ft <- width(ft, width = gen)
  } else if (sum(gen) > maks) {
    tavan <- maks * if (ncol(disp) <= 3L) 0.6 else 0.36
    gen <- pmin(gen, tavan)
    ilk_alt <- min(gen[1], 1.9)
    if (sum(gen) > maks) gen[1] <- max(ilk_alt, gen[1] - (sum(gen) - maks))
    if (sum(gen) > maks) gen <- gen * maks / sum(gen)
    ft <- width(ft, width = gen)
  }
  list(ft = ft, disp = disp, etiketler = etiketler)
}

tablo_baslik_fpar <- function(baslik) {
  etiket <- regmatches(baslik, regexpr("^Table S?[0-9]+( \\(continued\\))?\\.", baslik))
  fpar(ftext(etiket, prop = fp_text(font.family = yazi_tipi_t, font.size = 10, bold = TRUE)),
       ftext(duz(substring(baslik, nchar(etiket) + 1)), prop = fp_text(font.family = yazi_tipi_t, font.size = 10)),
       fp_p = fp_par(keep_with_next = TRUE))
}

ek_al <- function(e, alan, bos) if (is.null(e[[alan]])) bos else e[[alan]]

tablo_cikar <- function(disp, ad, baslik, ust = NULL, notlar = character(0), grup_satir = integer(0), girinti = integer(0), yatay = FALSE, klasor = if (startsWith(ad, "TableS")) "Results/Supplementary" else "Results", ilk_gen = NULL, ekler = list(), genislik = NULL, italik = integer(0), sol = integer(0)) {
  eski_ek_temizle(ad, klasor)
  k1 <- ft_kur(disp, ust, notlar, grup_satir, girinti, yatay, ilk_gen, genislik, italik, sol)
  doc <- read_docx(path = word_sablon)
  doc <- body_set_default_section(doc, prop_section(page_size = page_size(orient = if (yatay) "landscape" else "portrait"), page_margins = page_mar(top = 0.8, bottom = 0.8, left = 0.8, right = 0.8)))
  doc <- body_add_fpar(doc, tablo_baslik_fpar(baslik))
  doc <- body_add_flextable(doc, k1$ft)
  ek_k <- lapply(ekler, function(e) ft_kur(e$disp, NULL, ek_al(e, "notlar", character(0)), ek_al(e, "grup_satir", integer(0)), ek_al(e, "girinti", integer(0)), yatay, e$ilk_gen, e$genislik, ek_al(e, "italik", integer(0)), ek_al(e, "sol", integer(0))))
  for (k in seq_along(ekler)) {
    doc <- body_add_par(doc, "")
    doc <- body_add_fpar(doc, tablo_baslik_fpar(ekler[[k]]$baslik))
    doc <- body_add_flextable(doc, ek_k[[k]]$ft)
  }
  print(doc, target = file.path(klasor, paste0(ad, ".docx")))
  tablo_veri_yaz(k1$disp, k1$etiketler, ust, notlar, grup_satir, girinti, ad, baslik, klasor)
  for (k in seq_along(ekler)) {
    e <- ekler[[k]]
    tablo_veri_yaz(ek_k[[k]]$disp, ek_k[[k]]$etiketler, NULL, ek_al(e, "notlar", character(0)), ek_al(e, "grup_satir", integer(0)), ek_al(e, "girinti", integer(0)),
                   paste0(ad, "_", letters[k + 1L]), e$baslik, klasor)
  }
  invisible(k1$ft)
}

tablo_veri_yaz <- function(disp, etiketler, ust, notlar, grup_satir, girinti, ad, baslik, klasor) {
  csv <- as.data.frame(lapply(disp, duz_csv), check.names = FALSE)
  csv_ad <- duz_csv(etiketler)
  if (!is.null(ust)) csv_ad <- ifelse(rep(ust$degerler, ust$genislik) != "", paste(rep(duz_csv(ust$degerler), ust$genislik), csv_ad), csv_ad)
  csv_ad <- trimws(csv_ad)
  names(csv) <- csv_ad
  data.table::fwrite(csv, file.path(klasor, paste0(ad, ".csv")), bom = TRUE)
  if (length(notlar)) cat(paste0("\"", gsub("\"", "\"\"", duz_csv(notlar)), "\""), file = file.path(klasor, paste0(ad, ".csv")), sep = "\n", append = TRUE)
  sayfa <- substr(ad, 1, 31)
  addWorksheet(tablo_wb, sayfa)
  writeData(tablo_wb, sayfa, baslik, startRow = 1, startCol = 1)
  addStyle(tablo_wb, sayfa, xl_stil$tbaslik, rows = 1, cols = 1)
  r0 <- 3
  nc <- ncol(disp)
  if (!is.null(ust)) {
    bas <- unlist(mapply(function(v, g) c(v, rep("", g - 1)), ust$degerler, ust$genislik))
    writeData(tablo_wb, sayfa, t(bas), startRow = r0, startCol = 1, colNames = FALSE)
    cc <- 1
    for (k in seq_along(ust$genislik)) {
      if (ust$genislik[k] > 1) mergeCells(tablo_wb, sayfa, cols = cc:(cc + ust$genislik[k] - 1), rows = r0)
      cc <- cc + ust$genislik[k]
    }
    addStyle(tablo_wb, sayfa, xl_stil$baslik, rows = r0, cols = 1:nc, gridExpand = TRUE)
    addStyle(tablo_wb, sayfa, xl_stil$ust, rows = r0, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
    r0 <- r0 + 1
  }
  writeData(tablo_wb, sayfa, t(etiketler), startRow = r0, startCol = 1, colNames = FALSE)
  addStyle(tablo_wb, sayfa, xl_stil$baslik, rows = r0, cols = 1:nc, gridExpand = TRUE)
  if (is.null(ust)) addStyle(tablo_wb, sayfa, xl_stil$ust, rows = r0, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
  addStyle(tablo_wb, sayfa, xl_stil$alt_ince, rows = r0, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
  writeData(tablo_wb, sayfa, disp, startRow = r0 + 1, startCol = 1, colNames = FALSE)
  satirlar <- (r0 + 1):(r0 + nrow(disp))
  addStyle(tablo_wb, sayfa, xl_stil$govde, rows = satirlar, cols = 1:nc, gridExpand = TRUE)
  if (nc > 1) addStyle(tablo_wb, sayfa, xl_stil$orta, rows = satirlar, cols = 2:nc, gridExpand = TRUE, stack = TRUE)
  if (length(grup_satir)) {
    addStyle(tablo_wb, sayfa, xl_stil$kalin, rows = r0 + grup_satir, cols = 1, stack = TRUE)
    for (i in grup_satir) mergeCells(tablo_wb, sayfa, cols = 1:nc, rows = r0 + i)
  }
  if (length(girinti)) addStyle(tablo_wb, sayfa, xl_stil$girinti, rows = r0 + girinti, cols = 1, stack = TRUE)
  addStyle(tablo_wb, sayfa, xl_stil$alt_kalin, rows = max(satirlar), cols = 1:nc, gridExpand = TRUE, stack = TRUE)
  if (length(notlar)) {
    writeData(tablo_wb, sayfa, notlar, startRow = max(satirlar) + 1, startCol = 1)
    addStyle(tablo_wb, sayfa, xl_stil$not, rows = max(satirlar) + seq_along(notlar), cols = 1)
  }
  setColWidths(tablo_wb, sayfa, cols = 1:nc, widths = c(48, rep(18, nc - 1)))
  tablo_listesi[[ad]] <<- list(ad = ad, baslik = baslik, satir = nrow(disp), sutun = nc)
  invisible(NULL)
}
