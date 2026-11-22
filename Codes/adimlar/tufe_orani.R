if (!exists("VERI")) source("Codes/adimlar/00_ortak.R")
bolum("TÜFE oranı: gıda ve alkolsüz içecekler endeksinden (OECD SDMX, TÜİK kaynaklı)")

tufe_oku <- function(dosya) {
  x <- fread(file.path(VERI, "dis_veri", "ham", dosya), encoding = "UTF-8", select = c("REF_AREA", "FREQ", "EXPENDITURE", "TIME_PERIOD", "OBS_VALUE"))
  stopifnot(all(x$REF_AREA == "TUR"), all(x$FREQ == "M"), all(x$EXPENDITURE == "CP01"), !anyDuplicated(x$TIME_PERIOD))
  x[order(TIME_PERIOD)]
}
t22 <- tufe_oku("OECD_CPI_CP01_TUR_2022.csv")
t21 <- tufe_oku("OECD_CPI_CP01_TUR_2021_10_11.csv")
stopifnot(identical(t22$TIME_PERIOD, sprintf("2022-%02d", 1:12)), all(c("2021-10", "2021-11") %in% t21$TIME_PERIOD))

endeks <- setNames(t22$OBS_VALUE, t22$TIME_PERIOD)
tufe_oran <- mean(endeks[c("2022-10", "2022-11", "2022-12")]) / mean(endeks)
yillik_ekim <- 100 * (endeks[["2022-10"]] / t21[TIME_PERIOD == "2021-10", OBS_VALUE] - 1)
yillik_kasim <- 100 * (endeks[["2022-11"]] / t21[TIME_PERIOD == "2021-11", OBS_VALUE] - 1)
cat(sprintf("  Ekim-Aralık 2022 ortalaması / 2022 yıllık ortalaması = %.10f\n", tufe_oran))
cat(sprintf("  yıllık değişim: Ekim 2022 %.2f%%, Kasım 2022 %.2f%%\n", yillik_ekim, yillik_kasim))

sab_dosya <- file.path(VERI, "dis_veri", "sabitler.json")
SAB0 <- fromJSON(sab_dosya, simplifyVector = TRUE)
if (is.numeric(SAB0$tufe_oran) && abs(SAB0$tufe_oran - tufe_oran) > 1e-12)
  message(sprintf("  UYARI: sabitler.json'daki tufe_oran (%.12f) türetilen değerden (%.12f) farklı; türetilen yazılıyor", SAB0$tufe_oran, tufe_oran))
SAB0$tufe_oran <- tufe_oran
SAB0$tufe_yillik_degisim_ekim2022 <- yillik_ekim
SAB0$tufe_yillik_degisim_kasim2022 <- yillik_kasim
SAB0$tufe_oran_turetme <- "Codes/adimlar/tufe_orani.R: mean of the October-December 2022 monthly CP01 index divided by the mean of the twelve 2022 monthly values (ham/OECD_CPI_CP01_TUR_2022.csv); annual changes from ham/OECD_CPI_CP01_TUR_2021_10_11.csv"
en_kisa <- function(x) {
  for (b in 15:17) { s <- formatC(x, digits = b, format = "g"); if (as.numeric(s) == x) break }
  structure(trimws(s), class = "json")
}
SAB_yaz <- lapply(SAB0, function(v) if (is.numeric(v) && length(v) == 1) en_kisa(v) else v)
writeLines(toJSON(SAB_yaz, auto_unbox = TRUE, pretty = TRUE, json_verbatim = TRUE), sab_dosya, useBytes = TRUE)
stopifnot(identical(fromJSON(sab_dosya)$tufe_oran, tufe_oran))
cat("  sabitler.json güncellendi (tufe_oran ve yıllık değişimler)\n")
