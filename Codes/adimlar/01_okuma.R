bolum("Aşama 0: okuma, birleştirme, doğrulama")

oku_csv <- function(dosya) {
  bas <- names(readr::read_delim(file.path(HAM, dosya), delim = ";", n_max = 0, show_col_types = FALSE))
  turler <- rep("d", length(bas))
  turler[bas %in% c("BIRIMNO")] <- "c"
  x <- readr::read_delim(file.path(HAM, dosya), delim = ";",
                         locale = readr::locale(decimal_mark = ",", grouping_mark = ""),
                         col_types = paste(turler, collapse = ""), progress = FALSE, na = c("", "NA"))
  sorun <- readr::problems(x)
  if (nrow(sorun) > 0) {
    fwrite(as.data.table(sorun)[, .(row, col, expected)], file.path(DEN, paste0("okuma_sorunlari_", dosya, ".csv")))
    stop("Okuma sorunu: ", dosya, " (", nrow(sorun), ")")
  }
  as.data.table(x)
}

cocuk_ham <- oku_csv("TCA_Fert_0-17_Mikroveri.csv")
hane_ham <- oku_csv("TCA_Hane_Mikroveri.csv")
fert_ham <- oku_csv("TCA_Fertliste_Mikroveri.csv")
cat(sprintf("  çocuk %d×%d, hane %d×%d, fert listesi %d×%d\n", nrow(cocuk_ham), ncol(cocuk_ham),
            nrow(hane_ham), ncol(hane_ham), nrow(fert_ham), ncol(fert_ham)))

stopifnot(!anyDuplicated(cocuk_ham[, .(BIRIMNO, FERTNO)]), !anyDuplicated(hane_ham$BIRIMNO),
          !anyDuplicated(fert_ham[, .(BIRIMNO, FERTNO)]))

bolum("Kod etiketleri (kayıt desenleri)")
KD <- normalizePath(file.path(kok, "data_raw", "kayitdeseni"), winslash = "/", mustWork = FALSE)
desen_oku <- function(dosya, etiket) {
  x <- as.data.table(readxl::read_excel(file.path(KD, dosya), col_names = FALSE, col_types = "text", .name_repair = "minimal"))
  x <- x[, 1:3]; setnames(x, c("ad", "metin", "kural"))
  x <- x[-1]
  ad_su <- NA_character_; soru <- NA_character_; kural <- NA_character_; out <- list()
  for (i in seq_len(nrow(x))) {
    a <- x$ad[i]; m <- x$metin[i]
    if (!is.na(a) && grepl("^[A-Z0-9_]+$", a)) {
      ad_su <- a; soru <- m; kural <- x$kural[i]
      out[[length(out) + 1]] <- data.table(dosya = etiket, degisken = a, soru = m, kod = NA_character_, etiket = NA_character_, kural = kural)
    } else if (!is.na(ad_su) && !is.na(m) && grepl("^[[:space:]]*[0-9]+[[:space:]]*[.)]", m)) {
      out[[length(out) + 1]] <- data.table(dosya = etiket, degisken = ad_su, soru = soru, kod = sub("^[[:space:]]*([0-9]+).*", "\\1", m),
                                           etiket = trimws(sub("^[[:space:]]*[0-9]+[[:space:]]*[.)][[:space:]]*", "", m)), kural = x$kural[i])
    }
  }
  rbindlist(out)
}
kodlar <- rbind(desen_oku("TCA2022_0-17_Fert_Kayıt_Deseni.xls", "0-17 fert"), desen_oku("TCA2022_Hane_Kayıt_Deseni.xls", "hane"),
                desen_oku("TCA2022_FertListe_Kayıt_Deseni.xls", "fert listesi"))
fwrite(kodlar, file.path(VERI, "kodlar.csv"), bom = TRUE)
cat(sprintf("  kodlar.csv: %d değişken, %d kod satırı\n", uniqueN(kodlar[, .(dosya, degisken)]), sum(!is.na(kodlar$kod))))
eksik_ad <- setdiff(c(names(cocuk_ham), names(hane_ham), names(fert_ham)), kodlar$degisken)
if (length(eksik_ad)) cat("  desende bulunamayan sütunlar:", paste(head(eksik_ad, 20), collapse = ", "), "\n")
