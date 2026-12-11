suppressPackageStartupMessages({
  library(flextable)
  library(officer)
  library(openxlsx)
})
yuv0 <- function(x, d) { x <- round(x, d); x[!is.na(x) & x == 0] <- 0; x }
f1 <- function(x) formatC(yuv0(x, 1), format = "f", digits = 1, big.mark = ",")
f2 <- function(x) formatC(yuv0(x, 2), format = "f", digits = 2, big.mark = ",")
nfmt <- function(n) formatC(n, format = "d", big.mark = ",")
dort_basamak <- function(x) gsub("(?<![0-9.,])([0-9]),([0-9]{3})(?![0-9])(?!,[0-9]{3})", "\\1\\2", x, perl = TRUE)
sinir_f <- function(x, d) vapply(x, function(v) {
  if (is.na(v)) return("NA")
  for (dd in d:(d + 2)) if (round(v, dd) != 0) return(formatC(round(v, dd), format = "f", digits = dd))
  formatC(0, format = "f", digits = d)
}, "", USE.NAMES = FALSE)
ga <- function(e, l, u, d = 1) paste0(formatC(yuv0(e, d), format = "f", digits = d), " (", sinir_f(l, d), ", ", sinir_f(u, d), ")")
pfmt <- function(p) fifelse(is.na(p), "", fifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
yazi_tipi_t <- "Times New Roman"
tablo_bicim <- function(ft, notlar = character(0), grup_satir = integer(0)) {
  ft <- font(ft, fontname = yazi_tipi_t, part = "all")
  ft <- fontsize(ft, size = 9, part = "all")
  ft <- border_remove(ft)
  ust <- fp_border(color = "black", width = 1)
  ince <- fp_border(color = "black", width = 0.5)
  ft <- hline_top(ft, border = ust, part = "header")
  ft <- hline_bottom(ft, border = ince, part = "header")
  ft <- hline_bottom(ft, border = ust, part = "body")
  ft <- bold(ft, part = "header")
  ft <- align(ft, align = "center", part = "header")
  ft <- align(ft, j = 1, align = "left", part = "all")
  ft <- valign(ft, valign = "center", part = "header")
  ft <- padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  if (length(grup_satir)) ft <- bold(ft, i = grup_satir, j = 1, part = "body")
  for (k in seq_along(notlar)) ft <- add_footer_lines(ft, values = notlar[k])
  if (length(notlar)) {
    ft <- fontsize(ft, size = 8, part = "footer")
    ft <- font(ft, fontname = yazi_tipi_t, part = "footer")
  }
  ft <- autofit(ft)
  ft
}
simge_re <- "(_|\\^)\\{([^}]*)\\}"
duz_csv <- function(x) gsub("[ ]*\\^\\{([^}]*)\\}", " [\\1]",gsub("_\\{([^}]*)\\}", "_\\1", x))
duz <- function(x) gsub(simge_re, "\\2", x)
parcala <- function(s) {
  m <- gregexpr(simge_re, s, perl = TRUE)[[1]]
  bas <- c(1, m + attr(m, "match.length"))
  out <- list()
  for (k in seq_along(m)) {
    if (m[k] > bas[k]) out[[length(out) + 1]] <- as_chunk(substr(s, bas[k], m[k] - 1))
    tok <- substr(s, m[k], m[k] + attr(m, "match.length")[k] - 1)
    ic <- sub(simge_re, "\\2", tok)
    out[[length(out) + 1]] <- if (substr(tok, 1, 1) == "_") as_sub(ic) else as_sup(ic)
  }
  if (bas[length(bas)] <= nchar(s)) out[[length(out) + 1]] <- as_chunk(substr(s, bas[length(bas)], nchar(s)))
  out
}
simge_uygula <- function(ft, disp, notlar, ust_lab = NULL) {
  for (j in seq_len(ncol(disp))) for (i in which(grepl(simge_re, disp[[j]]))) ft <- compose(ft, i = i, j = j, part = "body", value = do.call(as_paragraph, parcala(disp[[j]][i])))
  for (k in which(grepl(simge_re, notlar))) ft <- compose(ft, i = k, j = 1, part = "footer", value = do.call(as_paragraph, parcala(notlar[k])))
  hi <- nrow_part(ft, "header")
  for (j in which(grepl(simge_re, names(disp)))) ft <- compose(ft, i = hi, j = j, part = "header", value = do.call(as_paragraph, parcala(trimws(names(disp)[j]))))
  ft
}
tablo_yaz <- function(ft, dosya, baslik, yatay = FALSE) {
  doc <- read_docx()
  doc <- body_set_default_section(doc, prop_section(page_size = page_size(orient = if (yatay) "landscape" else "portrait"), page_margins = page_mar(top = 0.8, bottom = 0.8, left = 0.8, right = 0.8)))
  etiket <- regmatches(baslik, regexpr("^Table S?[0-9]+[ab]?\\.", baslik))
  doc <- body_add_fpar(doc, fpar(ftext(etiket, prop = fp_text(font.family = yazi_tipi_t, font.size = 10, bold = TRUE)),
                                 ftext(substring(baslik, nchar(etiket) + 1), prop = fp_text(font.family = yazi_tipi_t, font.size = 10))))
  doc <- body_add_flextable(doc, ft)
  print(doc, target = dosya)
}
wb <- createWorkbook(creator = "")
xl_stil <- list(
  govde = createStyle(fontName = yazi_tipi_t, fontSize = 9, valign = "center"),
  baslik = createStyle(fontName = yazi_tipi_t, fontSize = 9, textDecoration = "bold", halign = "center", valign = "center", wrapText = TRUE),
  ust = createStyle(border = "top", borderStyle = "medium"),
  alt_ince = createStyle(border = "bottom", borderStyle = "thin"),
  alt_kalin = createStyle(border = "bottom", borderStyle = "medium"),
  not = createStyle(fontName = yazi_tipi_t, fontSize = 8),
  kalin = createStyle(textDecoration = "bold"),
  girinti = createStyle(indent = 1),
  tbaslik = createStyle(fontName = yazi_tipi_t, fontSize = 10, textDecoration = "bold")
)
tablo_listesi <- list()
metin_inc <- function(x, kalin = FALSE) {
  x <- duz(as.character(x))
  x[is.na(x)] <- ""
  vapply(x, function(s) {
    ch <- strsplit(s, "")[[1]]
    if (!length(ch)) return(0)
    w <- rep(0.5, length(ch))
    w[grepl("^[a-z]$", ch)] <- 0.47
    w[ch %in% c("i", "j", "l", "t")] <- 0.28
    w[ch %in% c("f", "r")] <- 0.34
    w[ch %in% c("m", "w")] <- 0.75
    w[grepl("^[A-Z]$", ch)] <- 0.68
    w[ch %in% c("I", "J")] <- 0.36
    w[ch %in% c("M", "W")] <- 0.9
    w[ch %in% c(" ", " ", ".", ",", ":", ";", "'")] <- 0.25
    w[ch %in% c("(", ")", "[", "]", "-", "/")] <- 0.333
    w[ch %in% c("=", "+", "<", ">", "−", "≤", "≥", "±", "×", "Δ")] <- 0.6
    w[ch == "%"] <- 0.833
    w[ch == "—"] <- 1
    w[ch == "|"] <- 0.2
    sum(w) * 0.125 * if (kalin) 1.06 else 1
  }, 0, USE.NAMES = FALSE)
}
POST_HOC <- "post hoc, added after the main results were seen"
KISALTMA <- list(c("pp", "percentage points"), c("SSBs", "sugar-sweetened beverages"), c("df", "degrees of freedom"), c("CI", "confidence interval"),
                 c("TL", "Turkish lira"), c("PPP", "purchasing power parity"), c("CPI", "consumer price index"), c("SE", "standard error"),
                 c("SD", "standard deviation"), c("ESS", "effective sample size"), c("AUC", "area under the receiver operating characteristic curve"),
                 c("VPC", "variance partition coefficient"), c("PCV", "proportional change in variance"), c("SED", "social and economic support"),
                 c("SES", "socioeconomic status"), c("MAD", "mean absolute difference"), c("ppp", "posterior predictive p value"),
                 c("PI", "posterior predictive interval"), c("MC", "Monte Carlo"),
                 c("MAIHDA", "multilevel analysis of individual heterogeneity and discriminatory accuracy"))
if (exists("ETIKET") && !is.null(ETIKET$tablo$kisaltma)) KISALTMA <- lapply(names(ETIKET$tablo$kisaltma), function(a) c(a, ETIKET$tablo$kisaltma[[a]]))
kisaltma_ekle <- function(disp, notlar, ust = NULL) {
  govde <- duz_csv(c(names(disp), unlist(disp, use.names = FALSE), ust$degerler))
  not_m <- duz_csv(notlar)
  hepsi <- paste(c(govde, not_m), collapse = " \n ")
  kullanilan <- Filter(function(k) {
    ab <- k[1]
    if (!grepl(paste0("(^|[^A-Za-z0-9])", ab, "(_[A-Za-z0-9]+)?(?![A-Za-z])"), hepsi, perl = TRUE)) return(FALSE)
    ileri <- paste0("(^|[.;] |\\(|: )", ab, "(_[A-Za-z0-9]+)?( and ", ab, "(_[A-Za-z0-9]+)?)?[,:] ")
    !(grepl(ileri, paste(not_m, collapse = " \n "), perl = TRUE) || grepl(paste0(k[2], " (", ab), hepsi, fixed = TRUE, ignore.case = FALSE) ||
        grepl(paste0(tolower(k[2]), " (", ab), tolower(hepsi), fixed = TRUE))
  }, KISALTMA)
  if (!length(kullanilan)) return(notlar)
  c(notlar, paste0("Abbreviations: ", paste(vapply(kullanilan, function(k) paste0(k[1], ", ", k[2]), ""), collapse = "; "), "."))
}
kucuk_yuzde <- function(metin, payda, pay = NULL) {
  pay_kucuk <- if (is.null(pay)) rep(FALSE, length(payda)) else !is.na(pay) & pay > 0 & pay < 3
  fifelse(payda < 20 | pay_kucuk, "–", fifelse(payda <= 50, paste0(metin, "^{a}"), metin))
}
KUCUK_KURAL <- "Small-cell rule (all tables): no percentage is shown when the denominator has fewer than 20 children or the numerator has one or two children (–), and percentages based on 20–50 children are flagged with ^{a}."
tablo_cikar <- function(disp, ad, baslik, ust = NULL, notlar = character(0), grup_satir = integer(0), girinti = integer(0), yatay = FALSE, klasor = "Results", soluk = integer(0), orta = TRUE, ilk_gen = NULL, blok = integer(0), genis = integer(0), bas_yok = FALSE, blok_ust = integer(0)) {
  disp <- as.data.frame(disp, stringsAsFactors = FALSE, check.names = FALSE)
  disp[] <- lapply(disp, function(x) gsub("(^|[ (\\[,;])-([0-9.])", "\\1−\\2", x))
  disp[] <- lapply(disp, dort_basamak)
  names(disp) <- dort_basamak(names(disp))
  baslik <- dort_basamak(baslik)
  if (!is.null(ust)) ust$degerler <- dort_basamak(ust$degerler)
  notlar <- dort_basamak(notlar[nzchar(notlar)])
  notlar <- kisaltma_ekle(disp, notlar, ust)
  notlar <- gsub("(^|[ (\\[,;])-([0-9.])", "\\1−\\2", notlar)
  ft <- flextable(disp)
  jj_cizgi <- integer(0)
  if (!is.null(ust)) {
    seg <- rep(ust$degerler, ust$genislik)
    alt_lab <- trimws(names(disp))
    alt_lab[ust$dikey] <- seg[ust$dikey]
    ft <- set_header_df(ft, mapping = data.frame(col_keys = names(disp), ust = seg, alt = alt_lab, stringsAsFactors = FALSE), key = "col_keys")
    ft <- merge_h(ft, i = 1, part = "header")
    ft <- merge_v(ft, j = ust$dikey, part = "header")
    bas_j <- cumsum(c(1, head(ust$genislik, -1)))
    jj_cizgi <- unlist(lapply(which(ust$genislik > 1), function(k) bas_j[k]:(bas_j[k] + ust$genislik[k] - 1)))
  } else {
    ft <- set_header_labels(ft, values = setNames(as.list(trimws(names(disp))), names(disp)))
  }
  ft <- tablo_bicim(ft, duz(notlar), grup_satir)
  ft <- simge_uygula(ft, disp, notlar)
  if (!is.null(ust)) {
    bas_j <- cumsum(c(1, head(ust$genislik, -1)))
    for (k in which(grepl(simge_re, ust$degerler) & !(bas_j %in% ust$dikey))) ft <- compose(ft, i = 1, j = bas_j[k], part = "header", value = do.call(as_paragraph, parcala(ust$degerler[k])))
    for (j in intersect(ust$dikey, which(grepl(simge_re, rep(ust$degerler, ust$genislik))))) ft <- compose(ft, i = 1, j = j, part = "header", value = do.call(as_paragraph, parcala(rep(ust$degerler, ust$genislik)[j])))
  }
  ft <- font(ft, fontname = yazi_tipi_t, part = "all")
  ft <- fontsize(ft, size = 8, part = "footer")
  if (length(soluk)) {
    ft <- color(ft, i = soluk, color = "#5A5A5A", part = "body")
    ft <- italic(ft, i = soluk, part = "body")
  }
  dar <- ncol(disp) >= 9
  if (dar) ft <- padding(ft, padding.left = 2, padding.right = 2, part = "all")
  if (length(girinti)) ft <- padding(ft, i = girinti, j = 1, padding.left = 12, part = "body")
  if (length(blok)) {
    ft <- merge_h(ft, i = blok, part = "body")
    ft <- bold(ft, i = blok, part = "body")
    if (ncol(disp) > 1) ft <- align(ft, i = blok, j = 2:ncol(disp), align = "center", part = "body")
    ince_b <- fp_border(color = "black", width = 0.5)
    ft <- hline(ft, i = setdiff(blok, blok_ust), border = ince_b, part = "body")
    ust_b <- setdiff(blok[blok > 1] - 1, blok_ust)
    if (length(ust_b)) ft <- hline(ft, i = ust_b, border = ince_b, part = "body")
    for (i in blok_ust) {
      jj <- setdiff(which(trimws(unlist(disp[i, ], use.names = FALSE)) != ""), 1L)
      if (length(jj)) ft <- hline(ft, i = i, j = jj, border = ince_b, part = "body")
    }
  }
  if (length(jj_cizgi)) ft <- hline(ft, i = 1, j = jj_cizgi, border = fp_border(color = "black", width = 0.5), part = "header")
  ft <- align(ft, j = 1, align = "left", part = "header")
  if (orta && ncol(disp) > 1) ft <- align(ft, j = 2:ncol(disp), align = "center", part = "body")
  if (length(genis) && ncol(disp) > 2) for (i in genis) {
    ft <- merge_at(ft, i = i, j = 2:ncol(disp), part = "body")
    ft <- align(ft, i = i, j = 2, align = "left", part = "body")
  }
  disp_w <- disp
  if (length(genis) && ncol(disp) > 1) for (j in 2:ncol(disp)) disp_w[[j]][genis] <- ""
  if (length(blok_ust)) for (j in seq_len(ncol(disp))) disp_w[[j]][blok_ust] <- ""
  pad <- if (dar) 0.21 else 0.32
  bas_m <- lapply(seq_len(ncol(disp)), function(j) if (bas_yok) "" else trimws(names(disp)[j]))
  if (!is.null(ust)) {
    tek <- which(rep(ust$genislik, ust$genislik) == 1)
    ust_m <- rep(ust$degerler, ust$genislik)
    for (j in tek) bas_m[[j]] <- unique(c(bas_m[[j]], ust_m[j]))
  }
  govde_g <- vapply(seq_len(ncol(disp)), function(j) max(c(0, metin_inc(disp_w[[j]][setdiff(seq_len(nrow(disp)), grup_satir)]))), 0) + pad
  if (length(girinti)) govde_g[1] <- max(c(0, metin_inc(disp[[1]][girinti]) + 7 / 72, metin_inc(disp[[1]][setdiff(seq_len(nrow(disp)), c(girinti, grup_satir))]))) + pad
  govde_g <- pmin(govde_g, c(3.6, rep(3.2, ncol(disp) - 1)))
  if (length(grup_satir) && ncol(disp) > 1) for (i in grup_satir) ft <- merge_at(ft, i = i, j = seq_len(ncol(disp)), part = "body")
  if (length(grup_satir)) ft <- align(ft, i = grup_satir, j = 1, align = "left", part = "body")
  bas_tam <- vapply(bas_m, function(b) max(c(0, metin_inc(b, kalin = TRUE))), 0) + pad
  bas_kelime <- vapply(bas_m, function(b) max(c(0, metin_inc(unlist(strsplit(b, " ")), kalin = TRUE))), 0) + pad
  tam <- pmax(govde_g, bas_tam, 0.45)
  en_az <- pmax(govde_g, bas_kelime, 0.45)
  en_az[1] <- max(bas_kelime[1], min(govde_g[1], 1.5))
  maks <- if (yatay) 9.6 else 6.9
  sar <- vapply(seq_len(ncol(disp)), function(j) any(grepl("[A-Za-z]{3,} [A-Za-z(]", duz(disp_w[[j]]))), NA)
  sar[1] <- FALSE
  kelime_g <- vapply(seq_len(ncol(disp)), function(j) max(c(0, metin_inc(unlist(strsplit(duz(disp_w[[j]]), " "))))), 0) + pad
  sar_alt <- pmax(bas_kelime, kelime_g, 1.1)
  daralt <- function(g, alt, j, fazla) {
    pay <- pmax(g[j] - alt[j], 0)
    if (!length(j) || sum(pay) <= 0 || fazla <= 0) return(g)
    g[j] <- g[j] - pay * min(1, fazla / sum(pay))
    g
  }
  gen <- tam
  if (sum(gen) > maks) gen[-1] <- en_az[-1]
  if (sum(gen) > maks) gen <- daralt(gen, replace(en_az, 1, max(en_az[1], min(tam[1], 2))), 1, sum(gen) - maks)
  if (sum(gen) > maks) gen <- daralt(gen, sar_alt, which(sar), sum(gen) - maks)
  if (sum(gen) > maks) gen <- daralt(gen, en_az, 1, sum(gen) - maks)
  if (sum(gen) > maks) {
    gen <- gen * maks / sum(gen)
  } else if (sum(gen) < maks && any(gen[-1] < tam[-1])) {
    ek <- tam[-1] - gen[-1]
    gen[-1] <- gen[-1] + ek * min(1, (maks - sum(gen)) / sum(ek))
  }
  if (!is.null(ilk_gen)) {
    gen[1] <- ilk_gen
    gen[-1] <- (maks - ilk_gen) / (length(gen) - 1)
  }
  bos_s <- which(trimws(names(disp)) == "")
  if (length(bos_s)) {
    fazla <- sum(gen[bos_s]) - 0.1 * length(bos_s)
    gen[bos_s] <- 0.1
    gen[-c(1, bos_s)] <- gen[-c(1, bos_s)] + fazla / (length(gen) - 1 - length(bos_s))
  }
  if (bas_yok) {
    ft <- delete_part(ft, part = "header")
    ft <- hline_top(ft, border = fp_border(color = "black", width = 1), part = "body")
  }
  ft <- width(ft, width = gen)
  ft <- set_table_properties(ft, layout = ft$properties$layout %||% "fixed", opts_word = list(split = FALSE, keep_with_next = FALSE, repeat_headers = !length(blok) && !bas_yok))
  if (!bas_yok) ft <- keep_with_next(ft, value = TRUE, part = "header")
  bagli <- sort(unique(c(grup_satir, blok)))
  bagli <- bagli[bagli < nrow(disp)]
  if (length(bagli)) ft <- keep_with_next(ft, i = bagli, value = TRUE, part = "body")
  tablo_yaz(ft, file.path(klasor, paste0(ad, ".docx")), baslik, yatay)
  names(disp) <- gsub(" ", " ", names(disp), fixed = TRUE)
  disp_x <- disp
  notlar_x <- notlar
  disp[] <- lapply(disp, duz_csv)
  csv_ad <- trimws(names(disp))
  if (!is.null(ust)) csv_ad <- ifelse(rep(ust$genislik, ust$genislik) > 1, paste(rep(ust$degerler, ust$genislik), csv_ad), csv_ad)
  csv_tut <- trimws(names(disp)) != ""
  if (bas_yok) csv_tut <- rep(TRUE, ncol(disp))
  fwrite(setNames(disp, duz_csv(csv_ad))[, csv_tut, drop = FALSE], file.path(klasor, paste0(ad, ".csv")), col.names = !bas_yok)
  if (length(notlar)) cat(c("", paste0("\"Note: ", gsub("\"", "\"\"", trimws(duz_csv(notlar))), "\""), ""), file = file.path(klasor, paste0(ad, ".csv")), sep = "\n", append = TRUE)
  sayfa <- ad
  addWorksheet(wb, sayfa)
  writeData(wb, sayfa, baslik, startRow = 1, startCol = 1)
  addStyle(wb, sayfa, xl_stil$tbaslik, rows = 1, cols = 1)
  r0 <- 3
  nc <- ncol(disp)
  if (!is.null(ust)) {
    bas <- unlist(mapply(function(v, w) c(v, rep("", w - 1)), ust$degerler, ust$genislik))
    writeData(wb, sayfa, t(bas), startRow = r0, startCol = 1, colNames = FALSE)
    cc <- 1
    for (k in seq_along(ust$genislik)) {
      if (ust$genislik[k] > 1) mergeCells(wb, sayfa, cols = cc:(cc + ust$genislik[k] - 1), rows = r0)
      cc <- cc + ust$genislik[k]
    }
    for (j in ust$dikey) {
      mergeCells(wb, sayfa, cols = j, rows = r0:(r0 + 1))
      writeData(wb, sayfa, trimws(names(disp)[j]), startRow = r0, startCol = j)
    }
    addStyle(wb, sayfa, xl_stil$baslik, rows = r0, cols = 1:nc, gridExpand = TRUE)
    addStyle(wb, sayfa, xl_stil$ust, rows = r0, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
    r0 <- r0 + 1
    hdr <- trimws(names(disp))
    hdr[ust$dikey] <- ""
    writeData(wb, sayfa, t(hdr), startRow = r0, startCol = 1, colNames = FALSE)
  } else if (!bas_yok) {
    writeData(wb, sayfa, t(trimws(names(disp))), startRow = r0, startCol = 1, colNames = FALSE)
    addStyle(wb, sayfa, xl_stil$ust, rows = r0, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
  }
  if (bas_yok) {
    r0 <- r0 - 1
    addStyle(wb, sayfa, xl_stil$ust, rows = r0 + 1, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
  } else {
    addStyle(wb, sayfa, xl_stil$baslik, rows = r0, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sayfa, xl_stil$alt_ince, rows = r0, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
  }
  writeData(wb, sayfa, disp_x, startRow = r0 + 1, startCol = 1, colNames = FALSE)
  addStyle(wb, sayfa, xl_stil$govde, rows = (r0 + 1):(r0 + nrow(disp)), cols = 1:nc, gridExpand = TRUE, stack = TRUE)
  if (orta && nc > 1) addStyle(wb, sayfa, createStyle(halign = "center"), rows = (r0 + 1):(r0 + nrow(disp)), cols = 2:nc, gridExpand = TRUE, stack = TRUE)
  addStyle(wb, sayfa, xl_stil$alt_kalin, rows = r0 + nrow(disp), cols = 1:nc, gridExpand = TRUE, stack = TRUE)
  if (length(grup_satir)) addStyle(wb, sayfa, xl_stil$kalin, rows = r0 + grup_satir, cols = 1, stack = TRUE)
  if (length(grup_satir) && nc > 1) for (i in grup_satir) {
    mergeCells(wb, sayfa, cols = 1:nc, rows = r0 + i)
    addStyle(wb, sayfa, createStyle(halign = "left"), rows = r0 + i, cols = 1, stack = TRUE)
  }
  if (length(soluk)) addStyle(wb, sayfa, createStyle(fontColour = "#5A5A5A", textDecoration = "italic"), rows = r0 + soluk, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
  if (length(girinti)) addStyle(wb, sayfa, xl_stil$girinti, rows = r0 + girinti, cols = 1, stack = TRUE)
  if (length(blok)) {
    addStyle(wb, sayfa, createStyle(textDecoration = "bold", border = "TopBottom", borderStyle = "thin", halign = "center"), rows = r0 + blok, cols = 1:nc, gridExpand = TRUE, stack = TRUE)
    addStyle(wb, sayfa, createStyle(halign = "left"), rows = r0 + blok, cols = 1, stack = TRUE)
    for (i in blok_ust) {
      v_ <- trimws(unlist(disp_x[i, ], use.names = FALSE))
      rr <- rle(v_)
      bas_r <- cumsum(c(1, head(rr$lengths, -1)))
      for (k in which(rr$lengths > 1 & rr$values != "")) mergeCells(wb, sayfa, cols = bas_r[k]:(bas_r[k] + rr$lengths[k] - 1), rows = r0 + i)
    }
  }
  if (length(genis) && nc > 2) for (i in genis) {
    mergeCells(wb, sayfa, cols = 2:nc, rows = r0 + i)
    addStyle(wb, sayfa, createStyle(halign = "left", wrapText = TRUE), rows = r0 + i, cols = 2, stack = TRUE)
  }
  if (length(notlar)) {
    writeData(wb, sayfa, notlar_x, startRow = r0 + nrow(disp) + 1, startCol = 1)
    addStyle(wb, sayfa, xl_stil$not, rows = r0 + nrow(disp) + seq_along(notlar), cols = 1, stack = TRUE)
  }
  setColWidths(wb, sayfa, cols = 1:nc, widths = c(48, rep(16, nc - 1)))
  tablo_listesi[[ad]] <<- disp
  invisible(ft)
}

py <- Sys.getenv("PY_YORUMLAYICI", unname(Sys.which(if (.Platform$OS.type == "windows") "python" else "python3")))
ek_kl <- "Results/Supplementary"
kucuk <- function(deger, n) fifelse(n < 20, "–", fifelse(n <= 50, paste0(deger, "^{a}"), deger))
kucuk_n <- function(n, yuzde, payda) {
  sayi <- fifelse(n > 0 & n < 3, "<3", nfmt(n))
  fifelse(payda < 20, paste0(sayi, " (–)"), fifelse(n > 0 & n < 3, paste0(sayi, " (–)"),
          fifelse(payda <= 50, paste0(sayi, " (", f1(yuzde), ")^{a}"), paste0(sayi, " (", f1(yuzde), ")"))))
}
ga2 <- function(e, l, u) ga(e, l, u, 2)
ga3 <- function(e, l, u) ga(e, l, u, 3)
yuzde_f <- function(x) f1(100 * x)
ga1 <- function(e, l, u, d = 1) ga(e, l, u, d)
gay <- function(e, l, u) ga(100 * e, 100 * l, 100 * u, 1)
bloklari_birlestir <- function(bloklar, sutunlar) {
  nc <- length(sutunlar)
  sat <- list(); grp <- integer(0); gir <- integer(0); blk <- integer(0); gen <- integer(0); blk_ust <- integer(0)
  ekle <- function(v) { v <- c(v, rep("", nc - length(v))); sat[[length(sat) + 1]] <<- v; length(sat) }
  for (b in bloklar) {
    if (!is.null(b$baslik)) grp <- c(grp, ekle(b$baslik))
    if (!is.null(b$alt_ust)) { blk_ust <- c(blk_ust, ekle(b$alt_ust)); blk <- c(blk, length(sat)) }
    if (!is.null(b$alt)) { blk <- c(blk, ekle(b$alt)); if (isTRUE(b$alt_genis)) gen <- c(gen, length(sat)) }
    df <- as.data.frame(b$df, stringsAsFactors = FALSE, check.names = FALSE)
    bas <- length(sat)
    for (i in seq_len(nrow(df))) ekle(unlist(df[i, ], use.names = FALSE))
    grp <- c(grp, bas + (b$grup %||% integer(0)))
    gir <- c(gir, bas + (b$girinti %||% integer(0)))
    gen <- c(gen, bas + (b$genis %||% integer(0)))
  }
  out <- as.data.table(do.call(rbind, sat))
  setnames(out, sutunlar)
  list(df = out, grup = grp, girinti = gir, blok = blk, genis = gen, blok_ust = blk_ust)
}
yakinsama_oku <- function() {
  z <- fread(file.path(RES, "maihda_yakinsama.csv"))
  if ("analiz" %in% names(z)) z <- z[analiz == "ana"]
  z
}
tabaka_ess <- function(z, sutun) if (sutun %in% names(z) && any(is.finite(z[[sutun]]))) min(z[[sutun]], na.rm = TRUE) else NA_real_
