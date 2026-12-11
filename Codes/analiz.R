t_bas <- Sys.time()
source("Codes/adimlar/00_ortak.R")
sink(file.path(LOG, "analiz_log.txt"), split = TRUE)
cat("Başlangıç:", format(t_bas), "\n")
cat("Makine:", Sys.info()[["sysname"]], Sys.info()[["release"]], "|", R.version.string, "| çekirdek:", parallel::detectCores(), "| işçi:", ISCI, "\n")

rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
ayri_kos <- function(betik, ...) {
  log_ad <- file.path(LOG, paste0(tools::file_path_sans_ext(basename(betik)), "_", paste(c(...), collapse = "_"), ".txt"))
  t0 <- Sys.time()
  durum <- system2(rscript, c(shQuote(betik), ...), stdout = log_ad, stderr = log_ad)
  sn <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  sure_kaydet(paste(basename(betik), paste(c(...), collapse = " ")), sn)
  cat(sprintf("  %s %s: %.1f dk (durum %s)\n", betik, paste(c(...), collapse = " "), sn / 60, durum))
  if (!identical(as.integer(durum), 0L)) stop("Ayrı betik hata verdi: ", betik, " ", paste(c(...), collapse = " "), " (log: ", log_ad, ")")
}

if (!file.exists(file.path(VERI, "tca2022_cocuk.rds")) || Sys.getenv("TCA2022_YENIDEN_OKU") == "1") {
  sure_olc("okuma", source("Codes/adimlar/01_okuma.R"))
  sure_olc("değişkenler", source("Codes/adimlar/02_degiskenler.R"))
  sure_olc("doğrulama", source("Codes/adimlar/03_dogrulama.R"))
  sayilari_yaz()
}
source("Codes/adimlar/04_motor.R")
sure_olc("perde I gradyanlar", source("Codes/adimlar/05_gradyan.R")); sayilari_yaz()
sure_olc("yaş-gelir yüzeyleri", source("Codes/adimlar/05b_yuzey.R"))
sure_olc("TÜFE oranı", source("Codes/adimlar/tufe_orani.R"))
sure_olc("eşitsizlik ve karşılanabilirlik", source("Codes/adimlar/06_esitsizlik.R")); sayilari_yaz()
sure_olc("meyve-sebze ve keyfi besin desenleri (post hoc)", source("Codes/adimlar/06b_desen.R")); sayilari_yaz()

eski_isp <- Sys.getenv("TCA2022_ISPARCACIGI", NA)
Sys.setenv(TCA2022_ISPARCACIGI = "1")
cat("  MAIHDA raporlanan düzenle çağrılıyor: TCA2022_ISPARCACIGI=1 (zincir içi iş parçacığı yok), 4 zincir × 4 çekirdek\n")
if (!file.exists(file.path(ONB, "maihda", "hane_varyansi.rds"))) {
  ayri_kos("Codes/maihda.R", "oncel")
  ayri_kos("Codes/maihda.R", "ana")
  ayri_kos("Codes/maihda.R", "topla")
}
if (!file.exists(file.path(RES, "maihda_duyarlilik_lme4.csv"))) ayri_kos("Codes/maihda.R", "lme4")
if (!file.exists(file.path(RES, "maihda_duyarlilik_bayes.csv"))) ayri_kos("Codes/maihda.R", "duyarlilik")
if (!file.exists(file.path(RES, "maihda_duyarlilik_onsel_b.csv"))) ayri_kos("Codes/maihda.R", "duyarlilik_onsel_b")
ayri_kos("Codes/maihda.R", "tani")
ayri_kos("Codes/maihda.R", "onsel_catisma")
if (!file.exists(file.path(RES, "maihda_ppc.csv"))) {
  ayri_kos("Codes/maihda.R", "ppc", "hepsi", "200")
  ayri_kos("Codes/maihda.R", "ppc_topla", "hepsi", "200")
}
if (is.na(eski_isp)) Sys.unsetenv("TCA2022_ISPARCACIGI") else Sys.setenv(TCA2022_ISPARCACIGI = eski_isp)

sure_olc("hedefleme", source("Codes/adimlar/07_hedefleme.R")); sayilari_yaz()
sure_olc("uzlaştırma ve ikincil", source("Codes/adimlar/07b_ikincil.R")); sayilari_yaz()
sure_olc("S2 senaryolar", source("Codes/adimlar/08_senaryo.R")); sayilari_yaz()
if (!file.exists(file.path(RES, "s1_olcutler.csv"))) {
  if (!file.exists(file.path(DEN, "s1_olcutler_pilot.csv"))) ayri_kos("Codes/simulasyon.R", "pilot")
  ayri_kos("Codes/simulasyon.R", "ana")
}
sure_olc("duyarlılıklar", source("Codes/adimlar/09_duyarlilik.R")); sayilari_yaz()
Sys.setenv(TCA2022_07B_BLOK = "ozgulluk")
sure_olc("H3 özgüllük kontrastları (duyarlılık 15-16 önbelleğiyle)", source("Codes/adimlar/07b_ikincil.R")); sayilari_yaz()
Sys.unsetenv("TCA2022_07B_BLOK")
sure_olc("figür verileri", source("Codes/adimlar/10a_figur_verileri.R"))
sure_olc("sayılar ve tablolar", source("Codes/adimlar/10_tablolar.R")); sayilari_yaz()
sure_olc("Table 2", source("Codes/adimlar/10d_tablo2.R"))
sure_olc("ek tablolar", source("Codes/adimlar/10b_tablolar_ek.R")); sayilari_yaz()
sure_olc("sayılar ek bloklar", source("Codes/adimlar/10c_sayilar.R")); sayilari_yaz()
sure_olc("ortam ve atıflar", source("Codes/adimlar/11_ortam.R"))
cat(sprintf("Toplam: %.1f dk\n", as.numeric(difftime(Sys.time(), t_bas, units = "mins"))))
sink()
