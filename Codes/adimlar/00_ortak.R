suppressPackageStartupMessages({
  library(data.table)
  library(survey)
  library(splines)
  library(jsonlite)
})
options(survey.lonely.psu = "adjust", warn = 1, datatable.print.class = FALSE)

kok <- normalizePath(getwd(), winslash = "/")
if (!file.exists(file.path(kok, "README.md"))) stop("Komutlar proje kökünden çalıştırılmalı: ", kok)
yol <- function(...) file.path(kok, ...)
VERI <- yol("R_Data ve Python Data")
ONB <- file.path(VERI, "onbellek")
FIGV <- file.path(VERI, "figur_verileri")
RES <- yol("Results")
SUPP <- yol("Results", "Supplementary")
DEN <- yol("Results", "denetim")
LOG <- yol("Results", "log")
for (d in c(VERI, ONB, FIGV, RES, SUPP, DEN, LOG, file.path(ONB, "maihda"), file.path(ONB, "simulasyon"), file.path(ONB, "bootstrap")))
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
HAM <- normalizePath(file.path(kok, "data_raw", "TCA_veriler"), winslash = "/", mustWork = FALSE)

DENEME_DIZIN <- Sys.getenv("TCA2022_DENEME_DIZIN", "")
DENEME_R <- suppressWarnings(as.integer(Sys.getenv("TCA2022_DENEME_R", "0")))
if (is.na(DENEME_R)) DENEME_R <- 0L
ONB_YAZ <- ONB
if (nzchar(DENEME_DIZIN)) {
  RES <- file.path(DENEME_DIZIN, "Results"); SUPP <- file.path(RES, "Supplementary"); DEN <- file.path(RES, "denetim")
  LOG <- file.path(RES, "log"); FIGV <- file.path(DENEME_DIZIN, "figur_verileri"); ONB_YAZ <- file.path(DENEME_DIZIN, "onbellek")
  for (d_ in c(RES, SUPP, DEN, LOG, FIGV, file.path(ONB_YAZ, "bootstrap"))) dir.create(d_, showWarnings = FALSE, recursive = TRUE)
  cat("DENEME KİPİ: çıktılar ", DENEME_DIZIN, " altına; yeni ağır hesaplarda en çok ", DENEME_R, " replikat\n", sep = "")
}
deneme_J <- function(J) if (DENEME_R > 0) J[seq_len(min(length(J), DENEME_R))] else J
uydur_kip <- function(spesler, veri, rep, jler) {
  if (DENEME_R == 0) return(modelleri_uydur(spesler, veri, rep, jler))
  f <- modelleri_uydur
  e <- new.env(parent = environment(modelleri_uydur))
  e$split <- function(x, f, ...) list(x)
  environment(f) <- e
  f(spesler, veri, rep, jler)
}
agir_izinli <- function() DENEME_R > 0 || Sys.getenv("TCA2022_AGIR_ATLA") != "1"
agir_onbellek <- function(ad, hesapla) {
  dosya <- file.path(ONB_YAZ, "bootstrap", ad)
  if (file.exists(dosya)) return(readRDS(dosya))
  if (!agir_izinli()) {
    message("Ağır önbellek yok, bu blok atlandı (TCA2022_AGIR_ATLA = 1): ", ad, "; tam koşu Codes/temiz_kosu.sh")
    return(NULL)
  }
  x <- hesapla()
  saveRDS(x, dosya)
  x
}
paralel_lapply <- function(J, f, paketler = c("stats", "splines", "data.table"), globaller = TRUE) {
  if (DENEME_R > 0 || length(J) < 2) return(lapply(J, f))
  future::plan(future::multisession, workers = min(ISCI, length(J)))
  on.exit(future::plan(future::sequential), add = TRUE)
  future.apply::future_lapply(J, f, future.seed = NULL, future.packages = paketler, future.globals = globaller)
}

TOHUM <- list(bootstrap = 20221010L, bootstrap_duy = 20221011L, bootstrap_sira = 20221012L,
              maihda = 20221013L, simulasyon = 20221014L, auc = 20221015L, eslesme = 20221016L)
R_ANA <- 2000L
R_DUY <- 500L
ISCI <- if (.Platform$OS.type == "windows") 14L else 16L

BESIN <- c("et", "sut", "meyve", "sebze", "baklagil", "tahil", "tatli", "atistirmalik", "icecek")
BESIN_DEG <- c(et = "ET_TAVUK_BALIK_YEME", sut = "HAYVAN_URUNU_YEME", meyve = "MEYVE_YEME",
               sebze = "SEBZE_YEME", baklagil = "BAKLIYAT_YEME", tahil = "TAHIL_YEME",
               tatli = "TATLI_YEME", atistirmalik = "ATISTIRMALIK_YEME", icecek = "ALKOLSUZ_ICECEK_ICME")
BESIN_SINIF <- c(et = "hayvansal", sut = "hayvansal", meyve = "bitkisel", sebze = "bitkisel",
                 baklagil = "bitkisel", tahil = "tahil", tatli = "keyfi", atistirmalik = "keyfi", icecek = "keyfi")
BESIN_YUKSEK <- c("et", "sut", "meyve", "sebze", "baklagil")
KEYFI <- c("tatli", "atistirmalik", "icecek")
ODAK <- c("et", "meyve", "icecek")
IZGARA <- round(seq(0.05, 0.95, by = 0.01), 2)
GUN_AY <- 30.4375

ETIKET <- fromJSON(yol("Codes", "etiketler.json"), simplifyVector = TRUE)

bolum <- function(...) cat("==========", ..., "==========\n")
OTURUM <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
sure_kaydet <- function(ad, sn) {
  dosya <- file.path(LOG, "asama_sureleri.csv")
  var_ <- file.exists(dosya) && isTRUE(file.size(dosya) > 0)
  if (var_ && !"oturum" %in% names(fread(dosya, nrows = 0)))
    fwrite(cbind(oturum = "önceki (oturum kaydı yok)", fread(dosya)), dosya)
  fwrite(data.table(oturum = OTURUM, asama = ad, saniye = round(sn, 1)), dosya, append = var_)
}
sure_olc <- function(ad, ifade) {
  t0 <- Sys.time()
  sonuc <- force(ifade)
  sn <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  sure_kaydet(ad, sn)
  cat(sprintf("  [%s] %.1f sn\n", ad, sn))
  invisible(sonuc)
}

agirlikli_sira <- function(x, w) {
  dt <- data.table(x = x, w = w)[, .(W = sum(w)), by = x][order(x)]
  dt[, onceki := cumsum(W) - W]
  dt[, r := (onceki + W / 2) / sum(W)]
  dt$r[match(x, dt$x)]
}

agirlikli_yuzdelik <- function(x, w, p) {
  o <- order(x)
  x <- x[o]; w <- w[o]
  cw <- cumsum(w) / sum(w)
  vapply(p, function(pp) x[which(cw >= pp - 1e-12)[1]], numeric(1))
}

agirlikli_ort <- function(x, w) sum(w * x) / sum(w)
agirlikli_kov <- function(x, y, w) {
  w <- w / sum(w)
  sum(w * (x - sum(w * x)) * (y - sum(w * y)))
}

gelir_bazi <- function(r, df, dugum) {
  if (df == 1) return(matrix(r, ncol = 1, dimnames = list(NULL, "f1")))
  B <- ns(r, knots = dugum$ic, Boundary.knots = dugum$sinir)
  B <- unclass(B)[, seq_len(ncol(B)), drop = FALSE]
  colnames(B) <- paste0("f", seq_len(ncol(B)))
  B
}

dugum_hesapla <- function(r, w, df) {
  if (df == 1) return(list(ic = numeric(0), sinir = range(r)))
  ic <- agirlikli_yuzdelik(r, w, seq_len(df - 1) / df)
  list(ic = ic, sinir = range(r))
}

hizli_logit <- function(X, y, w, baslangic = NULL) {
  w <- w / mean(w)
  f <- suppressWarnings(glm.fit(X, y, weights = w, family = quasibinomial(), start = baslangic,
                               control = glm.control(epsilon = 1e-9, maxit = 60)))
  b <- f$coefficients
  alias <- sum(is.na(b))
  b[is.na(b)] <- 0
  list(b = b, yakinsadi = f$converged, alias = alias)
}

hizli_dogrusal <- function(X, y, w) {
  sw <- sqrt(w)
  q <- qr(X * sw)
  b <- qr.coef(q, y * sw)
  b[is.na(b)] <- 0
  b
}

rep_varyans <- function(tahmin_mat, olcek, rolcek) {
  if (is.null(dim(tahmin_mat))) tahmin_mat <- matrix(tahmin_mat, ncol = 1)
  m <- colMeans(tahmin_mat, na.rm = TRUE)
  D <- sweep(tahmin_mat, 2, m)
  D[is.na(D)] <- 0
  olcek * crossprod(D * sqrt(rolcek))
}

ozet_aralik <- function(nokta, rep, olcek, rolcek) {
  se <- sqrt(as.numeric(rep_varyans(rep, olcek, rolcek)))
  q <- quantile(rep, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  data.table(tahmin = nokta, alt = q[1], ust = q[2], se = se,
             alt_normal = nokta - 1.959964 * se, ust_normal = nokta + 1.959964 * se)
}

wald_test <- function(theta, V, L) {
  Lt <- L %*% theta
  LV <- L %*% V %*% t(L)
  W <- as.numeric(t(Lt) %*% MASS::ginv(LV) %*% Lt)
  sd <- qr(LV)$rank
  list(W = W, sd = sd, p = pchisq(W, sd, lower.tail = FALSE))
}

sayilar <- new.env()
sayilar$liste <- list()
sayilar$sil <- character()
sayi_sil <- function(anahtarlar) sayilar$sil <- union(sayilar$sil, anahtarlar)
sayi_ekle <- function(anahtar, deger, aralik = NULL, tur = NA, agirlikli = NA, aciklama = NA) {
  kayit <- list(deger = deger)
  if (!is.null(aralik)) kayit$aralik <- aralik
  if (!is.na(tur)) kayit$aralik_turu <- tur
  if (!is.na(agirlikli)) kayit$agirlikli <- agirlikli
  if (!is.na(aciklama)) kayit$aciklama <- aciklama
  sayilar$liste[[anahtar]] <- kayit
}
sayilari_yaz <- function() {
  dosya <- file.path(RES, "sayilar.json")
  eski <- if (file.exists(dosya)) fromJSON(dosya, simplifyVector = FALSE) else list()
  for (k in names(sayilar$liste)) eski[[k]] <- sayilar$liste[[k]]
  eski <- eski[setdiff(names(eski), sayilar$sil)]
  eski <- eski[order(names(eski))]
  writeLines(toJSON(eski, auto_unbox = TRUE, pretty = TRUE, digits = NA, na = "null"), dosya, useBytes = TRUE)
}

yaz_rds <- function(x, ad) saveRDS(x, file.path(VERI, ad))
oku_rds <- function(ad) readRDS(file.path(VERI, ad))

ek_veri_yayinla <- function() {
  hedef <- file.path(SUPP, "ek_veri_yayin")
  dir.create(hedef, showWarnings = FALSE, recursive = TRUE)
  bn <- function(k) vapply(as.character(k), function(x) if (!is.na(x) && x %in% names(ETIKET$besin)) ETIKET$besin[[x]] else NA_character_, "", USE.NAMES = FALSE)
  esle <- function(x, s) { y <- unname(s[as.character(x)]); y[is.na(y)] <- as.character(x)[is.na(y)]; y }
  ARALIK <- c(tahmin = "estimate", alt = "ci_lower", ust = "ci_upper", se = "bootstrap_se", alt_normal = "normal_ci_lower", ust_normal = "normal_ci_upper")
  yuvarla <- function(dt, sutun, b) { for (s in intersect(sutun, names(dt))) set(dt, j = s, value = round(dt[[s]], b)); dt }
  EGITIM2_AD <- c("0" = ETIKET$egitim2[["dusuk"]], "1" = ETIKET$egitim2[["yuksek"]])
  ESIK_AD <- c(T52 = paste0(ETIKET$hedefleme[["olcut"]], " (T52)"), Tg = paste0(ETIKET$hedefleme[["olcut_g"]], " (Tg)"))
  liste <- list(
    list(kaynak = "eksiklik_tablosu.csv", ad = "missing_values_by_age_and_income.csv", tablo = "Table S1",
         icerik = "Missing values by variable, age group and equivalized income quintile (all children aged 0-17 years in the child file)",
         donustur = function(x) {
           y <- copy(x); i_ <- match(y$source_variable, unname(BESIN_DEG[BESIN]))
           y[!is.na(i_), variable := paste0("Daily consumption: ", unlist(ETIKET$besin[BESIN]))[i_[!is.na(i_)]]]
           y
         }),
    list(kaynak = "bebek_emzirme_gelir.csv", ad = "infants_daily_consumption_by_breastfeeding_and_income.csv", tablo = "Table S6",
         icerik = "Children aged 7-23 months (published by TurkStat as 6-23 months): weighted % with caregiver-reported daily consumption by breastfeeding status and income tertile (withheld when the denominator has fewer than 20 children or one or two children consumed the food daily)",
         donustur = function(x) {
           y <- data.table(breastfeeding = esle(x$emzirme, c(devam = "Continuing", devam_yok = "Not breastfeeding")), income_tertile = x$gelir_ucte,
                           food_group = bn(x$besin), n_unweighted = x$n, weighted_percent_daily = x$yuzde)
           yuvarla(y, "weighted_percent_daily", 1)
         }),
    list(kaynak = "olcut_tabak.csv", ad = "daily_consumption_by_benchmark_status.csv", tablo = "Table S9",
         icerik = "Weighted % with caregiver-reported daily consumption of the nine food groups among children in households below and at or above the healthy-diet affordability benchmark applied to reported household income",
         donustur = function(x) {
           y <- data.table(group = x$grup, benchmark_status = esle(x$olcut, c(all = "All children", below = "Below the benchmark", at_or_above = "At or above the benchmark",
                                                                            below_minus_at_or_above = "Below minus at or above")),
                           maternal_education = esle(x$egitim2, c(EGITIM2_AD, "NA" = "All")), food_group = x$besin_ad,
                           measure = esle(x$olcu, c(her_gun_yuzde = "Weighted % daily", fark_yuzde_puan = "Difference (percentage points)")),
                           n_unweighted = x$n, weighted_percent_of_children = x$cocuk_payi_agirlikli)
           y[maternal_education == "" | is.na(maternal_education), maternal_education := "All"]
           y <- cbind(y, setnames(x[, names(ARALIK), with = FALSE], ARALIK), data.table(interval_type = x$aralik_turu))
           yuvarla(y, c("weighted_percent_of_children", unname(ARALIK)), 1)
         }),
    list(kaynak = "s2_brut_transfer.csv", ad = "s2_gross_transfer.csv", tablo = "Table S11",
         icerik = "Gross annual transfer that would close the gap between reported household income and the benchmark (2022 TL; household weight); not a program cost",
         donustur = function(x) {
           y <- data.table(benchmark = esle(x$esik, ESIK_AD), annual_TL = x$yillik_TL, households_weighted = x$hane_sayisi, children_weighted = x$cocuk_sayisi,
                           TL_per_child = x$cocuk_basina_TL, sample_households = x$hane_n_orneklem)
           yuvarla(y, c("annual_TL", "households_weighted", "children_weighted", "TL_per_child"), 0)
         }),
    list(kaynak = "s2_brut_transfer_aralik.csv", ad = "s2_gross_transfer_intervals.csv", tablo = "Table S11",
         icerik = "Gross annual transfer with 95% bootstrap confidence intervals (2000 household-cluster replicates); not a program cost",
         donustur = function(x) {
           y <- cbind(data.table(benchmark = esle(x$esik, ESIK_AD), measure = esle(x$olcu, c(yillik_milyar_TL = "Annual transfer, billion TL", hane_milyon = "Households, million",
                                                                                         cocuk_milyon = "Children, million", cocuk_basina_TL = "TL per child")),
                                 sample_households = x$hane_n_orneklem), setnames(x[, names(ARALIK), with = FALSE], ARALIK))
           yuvarla(y, unname(ARALIK), 3)
         }),
    list(kaynak = "s2_ek_cocuk_sayisi.csv", ad = "s2_additional_children_consuming_daily.csv", tablo = "Table S11",
         icerik = "Income scenario projections: change in standardized daily consumption multiplied by the weighted number of analyzed children (95% bootstrap confidence intervals); projections under the scenario assumptions",
         donustur = function(x) {
           y <- cbind(data.table(food_group = bn(x$besin), scenario = esle(x$senaryo, unlist(ETIKET$senaryo)), lambda = x$lambda),
                      setnames(x[, names(ARALIK), with = FALSE], ARALIK))
           yuvarla(y, unname(ARALIK), 0)
         }),
    list(kaynak = "uzlastirma_celik_kecili.csv", ad = "reconciliation_with_previous_estimates.csv", tablo = "Table S14",
         icerik = "Lower minus higher socioeconomic position, standardized % daily (percentage points), by weighting, socioeconomic measure, threshold and adjustment (500 bootstrap replicates)",
         donustur = function(x) {
           s_ <- unlist(ETIKET$uzlastirma_secim)
           y <- cbind(data.table(weighting = esle(x$agirlik, c(agirliksiz = "Unweighted", agirlikli = "Weighted")), socioeconomic_measure = esle(x$ses, s_),
                                 threshold = esle(x$esik, s_), adjustment = esle(x$duzeltme, s_), food_group = bn(x$besin)),
                      setnames(x[, names(ARALIK), with = FALSE], ARALIK), data.table(direction = x$yon))
           yuvarla(y, unname(ARALIK), 1)
         }),
    list(kaynak = "yardim_standart_fark.csv", ad = "current_assistance_standardized_difference.csv", tablo = "Table S10",
         icerik = "Bottom 40% by income: standardized % daily with minus without assistance in the previous 12 months (percentage points; 95% bootstrap confidence intervals)",
         donustur = function(x) {
           y <- cbind(data.table(food_group = bn(x$besin), n_unweighted = x$n), setnames(x[, names(ARALIK), with = FALSE], ARALIK))
           yuvarla(y, unname(ARALIK), 1)
         }))
  dizin <- rbindlist(lapply(liste, function(l) {
    f <- file.path(SUPP, l$kaynak)
    if (!file.exists(f)) { message("ek veri: kaynak yok, atlandı: ", l$kaynak); return(NULL) }
    y <- l$donustur(fread(f, encoding = "UTF-8"))
    stopifnot(!any(grepl("[çğıöşüÇĞİÖŞÜ]", names(y))))
    fwrite(y, file.path(hedef, l$ad), bom = TRUE)
    data.table(file = l$ad, related_table = l$tablo, rows = nrow(y), contents = l$icerik)
  }))
  fwrite(dizin, file.path(hedef, "index.csv"), bom = TRUE)
  cat(sprintf("  yayımlanacak ek veri dosyaları: %d (Results/Supplementary/ek_veri_yayin; kaynak CSV'ler proje içi)\n", nrow(dizin)))
  invisible(dizin)
}

terim_etiket <- function(p) {
  n_ <- sub("^.*[^0-9]([0-9]+)$", "\\1", p)
  fcase(p == "X.Intercept.", "(Intercept)",
        grepl("^yas[0-9]+$", p), paste("Age natural spline, term", n_),
        p == "kiz", "Girl (vs boy)",
        grepl("^k0_5[0-9]$", p), paste0("Children aged 0-5 in household: ", sub("^k0_5", "", p), " (vs 0; 3 = 3+)"),
        grepl("^k6_13[0-9]$", p), paste0("Children aged 6-13 in household: ", sub("^k6_13", "", p), " (vs 0; 3 = 3+)"),
        grepl("^k14_17[0-9]$", p), paste0("Children aged 14-17 in household: ", sub("^k14_17", "", p), " (vs 0; 2 = 2+)"),
        grepl("^k18_64[0-9]$", p), paste0("Adults aged 18-64 in household: ", sub("^k18_64", "", p), " (vs 1 or none; 4 = 4+)"),
        grepl("^k65[0-9]$", p), paste0("Adults aged 65+ in household: ", sub("^k65", "", p), " (vs 0; 2 = 2+)"),
        grepl("^factor[.]egitim5", p), paste0("Maternal (or primary caregiver) education, level ", n_, " (vs 0)"),
        grepl("^f[0-9]+$", p), paste("Income-percentile natural spline, term", n_),
        default = p)
}

ASIRI_B <- 15
protokol_satirlari <- function(M, onek = "", veri = NULL) rbindlist(lapply(names(M), function(nm) {
  h <- M[[nm]]
  if (is.null(h$Brep)) return(NULL)
  if (is.null(h$X) && !is.null(veri)) h$X <- model_tasarim(if (is.null(h$sp$alt)) veri else veri[h$sp$alt(veri)], h$sp)$X
  if (is.null(h$X)) return(NULL)
  stopifnot(nrow(h$X) == h$n)
  rep_max <- apply(abs(h$Brep), 1, max)
  data.table(model = paste0(onek, nm), sonuc = h$sp$sonuc, n_uyum = h$n, olay = h$olay, parametre = length(h$b0),
             yakinsadi = h$yak0, replikat_yakinsama = mean(h$yakrep), egitim = if (is.null(h$sp$egitim)) "" else h$sp$egitim,
             etkilesim = if (is.null(h$sp$etkilesim)) "" else h$sp$etkilesim, f = h$sp$f, df = if (is.null(h$sp$df)) NA_real_ else h$sp$df,
             alias_nokta = if (identical(h$sp$aile, "logit")) hizli_logit(h$X, h$y, h$w0)$alias else NA_integer_,
             alias_replikat_hepsinde = sum(colSums(h$Brep != 0) == 0),
             replikat_asiri_katsayi = sum(rep_max > ASIRI_B), replikat_en_buyuk_mutlak_katsayi = max(rep_max), replikat = nrow(h$Brep))
}))
