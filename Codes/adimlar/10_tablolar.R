bolum("Tablolar")
source("Codes/adimlar/tablo_araclari.R")
E <- ETIKET
d <- readRDS(file.path(VERI, "tca2022_cocuk.rds")); setDT(d)
d <- merge(d, readRDS(file.path(VERI, "olcut_degiskenleri.rds")), by = c("birimno", "FERTNO"), sort = FALSE)
SAB <- readRDS(file.path(ONB, "sabitler_kullanilan.rds"))
eksi <- function(x) gsub("(^|[ (,])-(?=[0-9.])", "\\1−", x, perl = TRUE)
yuzde_w <- function(x, w) 100 * sum(w * x) / sum(w)

bolum("Table 1")
sutun <- c(as.character(1:5), "Toplam")
alt_kume <- function(s) if (s == "Toplam") rep(TRUE, nrow(d)) else d$gelir_q5 == as.integer(s)
oran_satir <- function(etiket, x) {
  c(Characteristic = etiket, setNames(vapply(sutun, function(s) { i <- alt_kume(s); kucuk_n(sum(x[i]), yuzde_w(x[i], d$FAKTOR_FERT[i]), sum(i)) }, ""), sutun))
}
ort_satir <- function(etiket, x, d_ = 1) {
  c(Characteristic = etiket, setNames(vapply(sutun, function(s) { i <- alt_kume(s); w <- d$FAKTOR_FERT[i]; m <- sum(w * x[i]) / sum(w)
    sdv <- sqrt(sum(w * (x[i] - m)^2) / sum(w)); paste0(formatC(m, format = "f", digits = d_), " (", formatC(sdv, format = "f", digits = d_), ")") }, ""), sutun))
}
baslik_satir <- function(etiket) c(Characteristic = etiket, setNames(rep("", length(sutun)), sutun))
satirlar <- list(); grup <- integer(0); gir <- integer(0)
ekle_s <- function(x, grup_mu = FALSE, girinti = FALSE) {
  satirlar[[length(satirlar) + 1]] <<- x
  if (grup_mu) grup <<- c(grup, length(satirlar))
  if (girinti) gir <<- c(gir, length(satirlar))
}
ekle_s(c(Characteristic = "Children, n", setNames(vapply(sutun, function(s) nfmt(sum(alt_kume(s))), ""), sutun)))
ekle_s(baslik_satir("Age group, n (%)"), TRUE)
for (l in 1:5) ekle_s(oran_satir(E$yas_katman[[as.character(l)]], as.integer(d$yas_katman == l)), girinti = TRUE)
ekle_s(oran_satir("Girls, n (%)", d$kiz))
ekle_s(baslik_satir("Maternal (or primary caregiver) education, n (%)"), TRUE)
for (l in 0:4) ekle_s(oran_satir(E$egitim5[[as.character(l)]], as.integer(d$egitim5 == l)), girinti = TRUE)
ekle_s(oran_satir("Education reported for the primary caregiver, n (%)", as.integer(d$egitim_kaynak == "bakim")))
ekle_s(oran_satir("Mother (or primary caregiver) employed, n (%)", d$anne_calisma))
ekle_s(baslik_satir("Household members, mean (SD)"), TRUE)
for (v in c("n0_5", "n6_13", "n14_17", "n18_64", "n65"))
  ekle_s(ort_satir(c(n0_5 = "Aged 0–5 years", n6_13 = "Aged 6–13 years", n14_17 = "Aged 14–17 years", n18_64 = "Aged 18–64 years", n65 = "Aged 65 years or older")[[v]], d[[v]]), girinti = TRUE)
ekle_s(ort_satir("Household size", d$hb), girinti = TRUE)
ekle_s(baslik_satir("Difficulty meeting basic needs with household income, n (%)"), TRUE)
zorluk_k <- list("Very easy or easy" = 1:2, "Moderate" = 3, "Difficult" = 4, "Very difficult" = 5)
for (l in names(zorluk_k)) ekle_s(oran_satir(l, as.integer(d$gelir_zorluk %in% zorluk_k[[l]])), girinti = TRUE)
ekle_s(baslik_satir("Assistance received in the past 12 months, n (%)"), TRUE)
ekle_s(oran_satir("Social assistance for families (household level)", d$yardim_aile), girinti = TRUE)
ekle_s(oran_satir("Housing or food assistance (household level)", d$yardim_barinma), girinti = TRUE)
ekle_s(oran_satir("Social and economic support for the child (SED; child level)", d$yardim_sed), girinti = TRUE)
ekle_s(oran_satir("Any of the above (household or child level)", d$yardim_herhangi), girinti = TRUE)
ekle_s(oran_satir("Living in a household with reported income below the healthy-diet affordability benchmark^{b}, n (%)", d$olcut_alti))
ekle_s(oran_satir("Grocery store or market within walking distance, n (%)", d$market))
ekle_s(ort_satir("Housing and neighborhood problems (0–7), mean (SD)", d$konut_sorun))
ekle_s(baslik_satir("Caregiver-reported daily consumption, n (%)"), TRUE)
for (k in BESIN) ekle_s(oran_satir(E$besin[[k]], d[[paste0("gun_", k)]]), girinti = TRUE)
t1 <- as.data.table(do.call(rbind, satirlar))
t1[] <- lapply(t1, eksi)
setnames(t1, c("Characteristic", "Q1 (lowest)", "Q2", "Q3", "Q4", "Q5 (highest)", "Total"))
kucuk_var <- any(grepl("^{a}", unlist(t1[, -1]), fixed = TRUE))
uc_alti_var <- any(grepl("<3", unlist(t1[, -1]), fixed = TRUE))
sutun_n <- vapply(sutun, function(s) sum(alt_kume(s)), 0)
kucuk_notu <- c(paste0("Small-cell rule, applied to the number of children in the column (the denominator): no percentage is shown when the column has fewer than 20 children and percentages are flagged when it has 20–50 children.",
                       if (kucuk_var) " ^{a} Column based on 20–50 children; interpret with caution." else sprintf(" Every column has at least %s children, so no cell is suppressed or flagged.", nfmt(min(sutun_n))),
                       if (uc_alti_var) " Counts of one or two children are shown as <3 without a percentage." else ""))
harf_olcut <- if (kucuk_var) "b" else "a"
t1[, Characteristic := gsub("^{b}", paste0("^{", harf_olcut, "}"), Characteristic, fixed = TRUE)]
sj_deger <- function(anahtar) {
  if (!is.null(sayilar$liste[[anahtar]])) return(sayilar$liste[[anahtar]]$deger)
  fromJSON(file.path(RES, "sayilar.json"))[[anahtar]]$deger
}
n_egitim_eksik <- sj_deger("orn_n_egitim_eksik"); n_yanitli <- sj_deger("kapi_n_yanitli")
sayi_soz <- function(n) if (n >= 1 && n <= 10) c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")[n] else nfmt(n)
tablo_cikar(t1, "Table1", "Table 1. Characteristics of children and households by quintile of equivalized household income.",
            ust = list(degerler = c("Characteristic", "Equivalized household income quintile", "Total"), genislik = c(1, 5, 1), dikey = c(1, 7)),
            notlar = c("n, unweighted number of children; percentages, means and standard deviations are weighted with the child sampling weight. Household characteristics are attributed to each child living in the household. Quintiles are weighted fractional-rank quintiles of equivalized household income among analyzed children.",
                       kucuk_notu,
                       "Age group 7–23 months: published by TurkStat as 6–23 months; the food questions were asked from the seventh month of age, so all analyzed children in this group were aged 7–23 months. Maternal education levels correspond to about 4–5 (primary), 8 (lower-secondary) and 11–12 (upper-secondary) years of schooling; tertiary includes 2- or 3-year colleges, faculties and postgraduate degrees. Very easy and easy are combined because few households chose very easy.",
                       sprintf("^{%s} Benchmark applied to reported household income: per-capita income below %s TL per person per day (cost of a healthy diet divided by 0.52). With the approximate updated method (%s TL per person per day), the share is %s%%. The share is not the FAO–World Bank affordability indicator, which uses national income distributions.", harf_olcut,
                               formatC(SAB$T52, format = "f", digits = 2), formatC(SAB$Tg, format = "f", digits = 2), f1(yuzde_w(d$olcut_alti_g, d$FAKTOR_FERT))),
                       sprintf("Daily consumption in the total column differs by at most 0.1 percentage point from the TurkStat bulletin; the %s children without maternal (or primary caregiver) education are not in the analytic sample, and on all %s responding children the nine percentages equal the bulletin.", sayi_soz(n_egitim_eksik), nfmt(n_yanitli))),
            grup_satir = grup, girinti = gir)

toplam_kontrol <- sapply(BESIN, function(k) round(yuzde_w(d[[paste0("gun_", k)]], d$FAKTOR_FERT), 1))
stopifnot(all(abs(toplam_kontrol - c(et = 12.7, sut = 57.8, meyve = 50.5, sebze = 33.0, baklagil = 10.9, tahil = 62.4, tatli = 32.6, atistirmalik = 21.4, icecek = 15.1)[BESIN]) < 0.151))

bolum("Supplementary tablolar")
EKNO <- c(degisken = "S1", tahmin = "S2", g0g1 = "S3", esitsizlik = "S4", egitim = "S5", yas = "S6", maihda_model = "S7",
          maihda_tabaka = "S8", olcut = "S9", hedefleme = "S10", s2 = "S11", s1 = "S12", duyarlilik = "S13", uzlastirma = "S14",
          tani = "S15", yazilim = "S16", desen = "S17")
ek_ad <- function(anahtar, ad) paste0("Table", EKNO[[anahtar]], "_", ad)
ek_bas <- function(anahtar, metin) sprintf("Table %s. %s", EKNO[[anahtar]], metin)
BN <- function(k) E$besin[[k]]
sinif_bloklu <- function(satir_f) {
  sat <- list(); grp <- integer(0)
  for (sn in c("hayvansal", "bitkisel", "tahil", "keyfi")) {
    sat[[length(sat) + 1]] <- c(E$sinif[[sn]], rep("", 0)); grp <- c(grp, length(sat))
    for (k in BESIN[BESIN_SINIF[BESIN] == sn]) sat[[length(sat) + 1]] <- satir_f(k)
  }
  n <- max(lengths(sat))
  sat <- lapply(sat, function(x) c(x, rep("", n - length(x))))
  list(df = as.data.table(do.call(rbind, sat)), grup = grp, girinti = setdiff(seq_along(sat), grp))
}
gb <- fread(file.path(RES, "gradyan_buyuklukleri.csv"))
ht <- fread(file.path(RES, "hipotez_testleri.csv"))
ss <- fread(file.path(RES, "h1_sira_sikliklari.csv"))
g <- function(m, k, o) gb[model == m & besin == k & olcu == o]

sira_f <- function(v) if (round(v, 3) == 0) "<0.001" else if (round(v, 3) == 1 && v < 1) ">0.999" else formatC(yuv0(v, 3), format = "f", digits = 3)
x <- sinif_bloklu(function(k) {
  a <- g("G1", k, "p10"); b <- g("G1", k, "p50"); c_ <- g("G1", k, "p90"); pd <- g("G1", k, "PD"); pr <- g("G1", k, "PR"); se <- g("G1-log2", k, "SE")
  c(BN(k), ga(a$tahmin, a$alt, a$ust), ga(b$tahmin, b$alt, b$ust), ga(c_$tahmin, c_$alt, c_$ust), ga(pd$tahmin, pd$alt, pd$ust), ga(pr$tahmin, pr$alt, pr$ust, 2),
    ga(se$tahmin, se$alt, se$ust), sira_f(ss[besin == k, en_dik_PD]))
})
setnames(x$df, c("Food group", "P10, % (95% CI)", "P50, % (95% CI)", "P90, % (95% CI)", "P90 − P10, pp (95% CI)", "P90/P10 (95% CI)", "Average marginal slope per log_{2} unit of income, pp (95% CI)", "Steepest, rank frequency"))
x$df[] <- lapply(x$df, eksi)
TAHMIN_BLOK <- x

ad_h <- c(H1 = "H1. Hierarchy of nine income gradients", "H1 (destekleyici)" = "H1, supporting: common income spline across nine foods (logit scale)",
          H2 = "H2. Sugar-sweetened beverages: rise in lower half (A > 0) and flattening (B < 0)", H3 = "H3. Sugar-sweetened beverages: income × maternal education",
          H4 = "H4. Meat, poultry or fish at 7–23 months: P90 − P10 > 0", H5 = "H5. Legumes among infrequent meat consumers: P10 − P90 < +5 pp")
tek_yon <- c("H2", "H4", "H5")
iki_sut <- grep("iki_yan|two_sided|iki_yanli|holm_2", names(ht), value = TRUE)
iki_sut <- iki_sut[grepl("holm", iki_sut, ignore.case = TRUE)][1]
if (is.na(iki_sut)) {
  birincil_ <- !is.na(ht$p_holm)
  p2_ <- ifelse(ht$hipotez %in% tek_yon, pmin(1, 2 * ht$p), ht$p)
  ht[, p_holm_iki_yanli_tablo := NA_real_]
  ht[birincil_, p_holm_iki_yanli_tablo := p.adjust(p2_[birincil_], "holm")]
  iki_sut <- "p_holm_iki_yanli_tablo"
}
tt <- ht[, .(Test = ad_h[hipotez], Statistic = fifelse(is.na(istatistik), "", f2(istatistik)),
             df = fifelse(is.na(sd), "", as.character(sd)), p = pfmt(p), `Holm-adjusted p` = fifelse(is.na(p_holm), "", pfmt(p_holm)),
             iki = fifelse(is.na(get(iki_sut)), "", pfmt(get(iki_sut))))]
tt[] <- lapply(tt, eksi)
bb_ <- bloklari_birlestir(list(
  list(baslik = "A. Standardized estimates (model G1)", df = TAHMIN_BLOK$df, grup = TAHMIN_BLOK$grup, girinti = TAHMIN_BLOK$girinti),
  list(baslik = "B. Primary tests of the hypotheses", alt = c("Test", "Statistic", "df", "p", "Holm-adjusted p", "Holm-adjusted p, two-sided equivalent"), df = tt)), names(TAHMIN_BLOK$df))
tablo_cikar(bb_$df, ek_ad("tahmin", "gradyanlar_testler"), ek_bas("tahmin", "Income gradients in daily consumption (model G1) and primary tests of the hypotheses."),
            klasor = ek_kl, yatay = TRUE, grup_satir = bb_$grup, girinti = bb_$girinti, blok = bb_$blok,
            notlar = c("Panel A: probabilities are standardized to the covariate distribution of all analyzed children (weighted) with the equivalized income percentile set to the stated value. CI, 95% bootstrap confidence interval (2,000 household-cluster bootstrap replicates; percentile method). Average marginal slope: weighted mean derivative of the predicted probability with respect to log_{2} equivalized income, from a model in which it replaces the income spline; it is not the change predicted when every income is doubled. Rank frequency: share of the 2,000 bootstrap replicates in which the group has the largest P90 − P10 difference; <0.001 includes groups that were steepest in no replicate.",
                       paste0("Panel B: H1 and H3, Wald chi-square statistics with the bootstrap replicate covariance; H2, intersection–union test (the larger of the two one-sided p values); H4 and H5, one-sided z statistics with bootstrap standard errors. p values of H2, H4 and H5 are one-sided; Holm adjustment over the five primary tests, with adjusted p values compared with 0.05. Two-sided equivalent (", POST_HOC, "): the one-sided p values of H2, H4 and H5 doubled before the Holm adjustment. The hypotheses were written after inspection of published percentages and model-free weighted cross-tabulations and before any model was fitted; the tests are formal tests in the same sample, not independent confirmation.")))

ANA <- readRDS(file.path(ONB, "bootstrap", "ana_modeller.rds"))
REP <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds"))
OL <- olcek_al(REP, seq_len(R_ANA))
gi_ <- function(r) which(abs(IZGARA - r) < 1e-9)
pd_rep <- function(h) 100 * (h$Crep[, gi_(0.9)] - h$Crep[, gi_(0.1)])
pd_0 <- function(h) 100 * (h$cikti0[gi_(0.9)] - h$cikti0[gi_(0.1)])
g0g1 <- rbindlist(lapply(BESIN, function(k) {
  h0 <- ANA[[paste0("G0_", k)]]; h1 <- ANA[[paste0("G1_", k)]]
  a0 <- pd_0(h0); a1 <- pd_0(h1); r0 <- pd_rep(h0); r1 <- pd_rep(h1)
  pay0 <- 100 * (a0 - a1) / a0; payr <- 100 * (r0 - r1) / r0
  q <- function(x) quantile(x, c(0.025, 0.975), na.rm = TRUE)
  data.table(besin = k, pd0 = a0, pd0_alt = q(r0)[1], pd0_ust = q(r0)[2], pd1 = a1, pd1_alt = q(r1)[1], pd1_ust = q(r1)[2],
             pay = pay0, pay_alt = q(payr)[1], pay_ust = q(payr)[2], sifir_disi = q(r0)[1] > 0 | q(r0)[2] < 0)
}))
fwrite(g0g1, file.path(RES, "g0_g1_karsilastirma.csv"), bom = TRUE)
for (i in seq_len(nrow(g0g1))) sayi_ekle(paste0("p1_g0g1_pay_", g0g1$besin[i]), g0g1$pay[i], c(g0g1$pay_alt[i], g0g1$pay_ust[i]), "bootstrap", TRUE,
                                         "(PD_G0 − PD_G1)/PD_G0 × 100: share of the gradient that coincides with maternal education")
x <- sinif_bloklu(function(k) {
  r_ <- g0g1[besin == k]
  c(BN(k), ga(r_$pd0, r_$pd0_alt, r_$pd0_ust), ga(r_$pd1, r_$pd1_alt, r_$pd1_ust),
    if (r_$sifir_disi) ga(r_$pay, r_$pay_alt, r_$pay_ust, 0) else "–")
})
setnames(x$df, c("Food group", "G0: P90 − P10, pp (95% CI)", "G1: P90 − P10, pp (95% CI)", "Difference as % of G0 (95% CI)"))
x$df[] <- lapply(x$df, eksi)
tablo_cikar(x$df, ek_ad("g0g1", "g0_g1"), ek_bas("g0g1", "Income-graded differences without (G0) and with (G1) adjustment for maternal education."),
            klasor = ek_kl, grup_satir = x$grup, girinti = x$girinti,
            notlar = c("G0 adjusts for age, sex and household composition; G1 adds maternal (or primary caregiver) education (five levels). The last column is the share of the G0 difference that coincides with maternal education; it is not a mediated or causal share. –, not shown when the G0 interval includes zero. CI, 95% bootstrap confidence interval."))

ay <- fread(file.path(RES, "esitsizlik_ayristirma.csv"))
a_ <- function(k, o, d_ = 3) { r_ <- ay[besin == k & olcu == o]; if (!nrow(r_)) return("–"); ga(r_$tahmin, r_$alt, r_$ust, d_) }
x <- sinif_bloklu(function(k) c(BN(k), a_(k, "C"), a_(k, "E"), a_(k, "gelir"), a_(k, "egitim"), a_(k, "yas"), a_(k, "cinsiyet", 4), a_(k, "kompozisyon"),
                                a_(k, "yuzde_gelir", 0), a_(k, "yuzde_egitim", 0)))
setnames(x$df, c("Food group", "C (95% CI)", "E (95% CI)", "Income", "Maternal education", "Age", "Sex", "Household composition", "Income, %", "Maternal education, %"))
x$df[] <- lapply(x$df, eksi)
tablo_cikar(x$df, ek_ad("esitsizlik", "esitsizlik"), ek_bas("esitsizlik", "Income-related inequality in daily consumption and its decomposition."),
            klasor = ek_kl, yatay = TRUE, grup_satir = x$grup, girinti = x$girinti,
            ust = list(degerler = c("Food group", "Index", "Accounting contribution to E (95% CI)", "Share of E"), genislik = c(1, 2, 5, 2), dikey = 1),
            notlar = c("C, concentration index; E, Erreygers-corrected concentration index (8 × weighted covariance of daily consumption and the income rank). Contributions are 8 × β_{j} × cov(x_{j}, rank) from a linear probability model with the G1 covariates, grouped by determinant; they sum to E. The residual contribution is zero by construction: the income rank is a linear combination of the income spline columns. Sex contributions are shown with four decimals. Shares are shown only when the 95% interval of E excludes zero; –, not shown. For discretionary foods a positive E indicates that daily consumption is concentrated among higher-income children. Intervals are 95% bootstrap confidence intervals."))

h3e <- fread(file.path(RES, "h3_egitim_pd.csv")); h3d <- fread(file.path(RES, "h3_etkilesim.csv"))
P1 <- readRDS(file.path(ONB, "perde1_ozet.rds"))
x <- sinif_bloklu(function(k) {
  lo <- h3e[besin == k & grup == "dusuk" & olcu == "PD(U'−L')"]; hi <- h3e[besin == k & grup == "yuksek" & olcu == "PD(U'−L')"]; dd <- h3d[besin == k]
  c(BN(k), ga(lo$tahmin, lo$alt, lo$ust), ga(hi$tahmin, hi$alt, hi$ust), ga(dd$tahmin, dd$alt, dd$ust), pfmt(dd$p))
})
setnames(x$df, c("Food group", "Lower-secondary or less, pp (95% CI)", "Upper-secondary or higher, pp (95% CI)", "D, pp (95% CI)", "Wald p"))
x$df[] <- lapply(x$df, eksi)
ozg_yol <- file.path(RES, "h3_ozgulluk_kontrastlari.csv")
ozg <- if (file.exists(ozg_yol)) fread(ozg_yol, colClasses = list(character = "analiz")) else NULL
s5_bloklar <- list(list(baslik = "A. Income-graded differences and their difference D (pp, 95% CI)", df = x$df, grup = x$grup, girinti = x$girinti))
ozg_not <- character(0)
if (!is.null(ozg) && all(c("ana", "15", "16") %in% ozg$analiz)) {
  oz_h <- function(a, kn) { r_ <- ozg[analiz == a & kontrast == kn]; if (!nrow(r_)) "" else ga(r_$tahmin[1], r_$alt[1], r_$ust[1]) }
  oz_sat <- function(etk, kn) c(etk, vapply(c("ana", "15", "16"), function(a) oz_h(a, kn), ""), "")
  xo <- sinif_bloklu(function(k) c(BN(k), vapply(c("ana", "15", "16"), function(a) oz_h(a, paste0(k, "_eksi_diger8")), ""), ""))
  oz_df <- rbind(as.data.table(rbind(c("Shared part", rep("", 4)), oz_sat("Sum of the nine D", "ortak_toplam"), oz_sat("Mean of the nine D", "ortak_ortalama"),
                                     c("Group-specific part: D of the food minus the mean D of the other eight groups", rep("", 4)))), xo$df, use.names = FALSE)
  oz_df[] <- lapply(oz_df, eksi)
  s5_bloklar[[2]] <- list(baslik = "B. Shared and group-specific parts of D (pp, 95% CI)",
                          alt = c("Contrast", "Main analysis", "Sensitivity analysis 15", "Sensitivity analysis 16", ""),
                          df = oz_df, grup = c(1L, 4L, 4L + xo$grup), girinti = c(2L, 3L, 4L + xo$girinti))
  ozg_not <- sprintf("Panel B (%s): linear contrasts of the nine D values computed in each bootstrap replicate, with 95%% percentile intervals (main analysis, %s replicates; sensitivity analyses 15 and 16, %s replicates, as in Table %s). Sum of the nine D: D of the expected number of the nine food groups consumed daily (0–9), in percentage points of one group (100 pp = one group). Group-specific part: D of the food minus the mean D of the other eight groups. Sensitivity analysis 15 keeps only children with at least one daily response; sensitivity analysis 16 adds the number of daily responses in the other eight groups as a covariate; both condition on a quantity built from the nine responses (outcome-related).",
                     POST_HOC, nfmt(ozg[analiz == "ana", replikat][1]), nfmt(ozg[analiz == "15", replikat][1]), EKNO[["duyarlilik"]])
}
s5_bb <- bloklari_birlestir(s5_bloklar, names(x$df))
tablo_cikar(s5_bb$df, ek_ad("egitim", "egitim_etkilesimi"), ek_bas("egitim", if (length(s5_bloklar) > 1) "Income-graded differences by maternal education over the common income support (model G1-E), and shared and group-specific parts of the interaction." else "Income-graded differences by maternal education over the common income support (model G1-E)."),
            klasor = ek_kl, grup_satir = s5_bb$grup, girinti = s5_bb$girinti, blok = s5_bb$blok,
            ust = list(degerler = c("Food group", "Difference between percentiles U′ and L′, by maternal education", "Interaction"), genislik = c(1, 2, 2), dikey = 1),
            notlar = c(sprintf("%sL′ = %s and U′ = %s are the larger of the two groups' weighted 5th income percentiles (bounded below by 0.20) and the smaller of their 95th percentiles (bounded above by 0.80); they were computed from the income distribution only. Each group's curve is averaged over the children of that group. D = difference in the lower-education group minus difference in the higher-education group. Wald p: test of the three income-spline × maternal-education coefficients (3 df). CI, 95%% bootstrap confidence interval.",
                       if (length(s5_bloklar) > 1) "Panel A: " else "", formatC(P1$Lp, format = "f", digits = 3), formatC(P1$Up, format = "f", digits = 3)), ozg_not))

yp <- fread(file.path(RES, "h4_yas_pd.csv")); yw <- fread(file.path(RES, "h4_yas_wald.csv"))
YAS_PD_WALD <- NULL
pd_sut <- grep("^p_?pd|^p_.*pd$|pd_p$", names(yw), value = TRUE, ignore.case = TRUE)[1]
if (!is.na(pd_sut)) {
  YAS_PD_WALD <- data.table(besin = yw$besin, p = yw[[pd_sut]], sd = if ("sd_pd" %in% names(yw)) yw$sd_pd else 4L)
} else {
  pd_dosya <- Filter(file.exists, c(file.path(RES, c("h4_yas_wald_pd.csv", "h4_yas_pd_wald.csv", "h4_pd_wald.csv")), file.path(DEN, c("h4_yas_wald_pd.csv", "h4_yas_pd_wald.csv", "h4_pd_wald.csv"))))
  if (length(pd_dosya)) {
    pw_ <- fread(pd_dosya[1])
    p_ad <- intersect(c("p_pd", "p_PD", "p"), names(pw_))[1]
    if (!is.na(p_ad) && "besin" %in% names(pw_)) YAS_PD_WALD <- data.table(besin = pw_$besin, p = pw_[[p_ad]], sd = if ("sd" %in% names(pw_)) pw_$sd else 4L)
  }
}
x <- sinif_bloklu(function(k) c(BN(k), vapply(1:5, function(s) { r_ <- yp[besin == k & yas_katman == s]; ga(r_$tahmin, r_$alt, r_$ust) }, ""), pfmt(yw[besin == k, p]),
                                if (!is.null(YAS_PD_WALD)) pfmt(YAS_PD_WALD[besin == k, p][1])))
setnames(x$df, c("Food group", unlist(E$yas_katman[as.character(1:5)]), if (!is.null(YAS_PD_WALD)) c("Wald p, logit coefficients", "Wald p, P90 − P10 scale") else "Wald p"))
x$df[] <- lapply(x$df, eksi)
YAS_BLOK <- x

bolum("sayilar.json: p1-p4")
anahtar_temiz <- function(x) gsub("_+", "_", gsub("[^A-Za-z0-9]+", "_", chartr("ıİşŞğĞüÜöÖçÇ", "iIsSgGuUoOcC", x)))
aralikli_ekle <- function(anahtar, z, tur, agirlikli, aciklama = NA) {
  for (i in seq_len(nrow(z))) {
    ar <- if (all(c("alt", "ust") %in% names(z)) && !is.na(z$alt[i]) && !is.na(z$ust[i])) c(z$alt[i], z$ust[i]) else NULL
    sayi_ekle(anahtar[i], z$tahmin[i], ar, if (is.null(ar)) NA else tur, agirlikli, if (length(aciklama) > 1) aciklama[i] else aciklama)
  }
}
gb_g <- gb[model %in% c("G0", "G1", "G1-log2") & olcu != "PD farkı"]
ac_g <- paste0("gradyan_buyuklukleri.csv: model ", gb_g$model, ", ", gb_g$olcu, " (p10/p50/p90 %, PD and SE pp, PR ratio, A and B pp, donum = income percentile)")
ac_g[gb_g$model == "G1-log2" & gb_g$olcu == "SE"] <- "gradyan_buyuklukleri.csv: model G1-log2, SE = average marginal slope per log2 unit of equivalized income (pp): weighted mean derivative of the predicted probability with respect to log2 equivalized income, from a model in which it replaces the income spline; not the change predicted when every income is doubled"
aralikli_ekle(paste0("p1_", anahtar_temiz(gb_g$model), "_", gb_g$olcu, "_", gb_g$besin), gb_g, "bootstrap", TRUE, ac_g)
gb_x <- gb[!model %in% c("G0", "G1", "G1-log2") | olcu == "PD farkı"]
aralikli_ekle(paste0("p1_", anahtar_temiz(paste(gb_x$model, fifelse(gb_x$olcu == "PD farkı", "PD_fark", gb_x$olcu), gb_x$besin))), gb_x, "bootstrap", TRUE,
              paste0("gradyan_buyuklukleri.csv: ", gb_x$model, ", ", gb_x$olcu, ", ", gb_x$besin, " (pp)"))
for (i in seq_len(nrow(ht))) {
  h_ <- anahtar_temiz(sub(" \\(destekleyici\\)", "_destek", ht$hipotez[i]))
  if (!is.na(ht$istatistik[i])) sayi_ekle(paste0("p1_test_", h_, "_istatistik"), ht$istatistik[i], agirlikli = TRUE, aciklama = ht$test[i])
  if (!is.na(ht$sd[i])) sayi_ekle(paste0("p1_test_", h_, "_sd"), ht$sd[i], agirlikli = TRUE)
  sayi_ekle(paste0("p1_test_", h_, "_p"), ht$p[i], agirlikli = TRUE, aciklama = ht$test[i])
  if (!is.na(ht$p_holm[i])) sayi_ekle(paste0("p1_test_", h_, "_p_holm"), ht$p_holm[i], agirlikli = TRUE, aciklama = "Holm adjustment over the five primary tests")
}
h2k <- fread(file.path(RES, "h2_kontrastlar.csv"))
for (i in seq_len(nrow(h2k))) for (o in c("pA", "pB", "p")) sayi_ekle(paste0("p1_h2_", o, "_", h2k$besin[i]), h2k[[o]][i], agirlikli = TRUE,
                                                                      aciklama = "H2 one-sided p: pA (A > 0), pB (B < 0), p = intersection-union (larger)")
for (i in seq_len(nrow(ss))) {
  sayi_ekle(paste0("p1_sira_siklik_PD_", ss$besin[i]), ss$en_dik_PD[i], agirlikli = TRUE, aciklama = "Share of bootstrap replicates in which the group has the largest P90 - P10")
  sayi_ekle(paste0("p1_sira_siklik_PR_", ss$besin[i]), ss$en_dik_PR[i], agirlikli = TRUE, aciklama = "Share of bootstrap replicates in which the group has the largest P90/P10")
  sayi_ekle(paste0("p1_sira_PD_", ss$besin[i]), ss$sira_PD[i], agirlikli = TRUE)
  sayi_ekle(paste0("p1_sira_PR_", ss$besin[i]), ss$sira_PR[i], agirlikli = TRUE)
}
for (i in seq_len(nrow(g0g1))) {
  sayi_ekle(paste0("p1_g0g1_pd0_", g0g1$besin[i]), g0g1$pd0[i], c(g0g1$pd0_alt[i], g0g1$pd0_ust[i]), "bootstrap", TRUE, "G0 P90 - P10 (pp)")
  sayi_ekle(paste0("p1_g0g1_pd1_", g0g1$besin[i]), g0g1$pd1[i], c(g0g1$pd1_alt[i], g0g1$pd1_ust[i]), "bootstrap", TRUE, "G1 P90 - P10 (pp)")
}
aralikli_ekle(paste0("p1_yas_PD_", yp$besin, "_", yp$yas_katman), yp, "bootstrap", TRUE, "G1-Y P90 - P10 (pp) by age group (yas_katman 1-5)")
for (i in seq_len(nrow(yw))) {
  sayi_ekle(paste0("p1_yas_wald_W_", yw$besin[i]), yw$W[i], agirlikli = TRUE, aciklama = "income spline x age group, Wald")
  sayi_ekle(paste0("p1_yas_wald_sd_", yw$besin[i]), yw$sd[i], agirlikli = TRUE)
  sayi_ekle(paste0("p1_yas_wald_p_", yw$besin[i]), yw$p[i], agirlikli = TRUE)
}

aralikli_ekle(paste0("p2_", ay$olcu, "_", ay$besin), ay, "bootstrap", TRUE,
              paste0("esitsizlik_ayristirma.csv: ", ay$olcu, " (C, E, mu; accounting contributions; yuzde_ = % share of E)"))
zk <- fread(file.path(RES, "zincir_bagi_keyfi_paylar.csv"))
aralikli_ekle(paste0("p2_zincir_", zk$olcu, "_", zk$besin), zk, "bootstrap", TRUE, "zincir_bagi_keyfi_paylar.csv")
for (i in seq_len(nrow(h3d))) {
  sayi_ekle(paste0("p2_D_", h3d$besin[i]), h3d$tahmin[i], c(h3d$alt[i], h3d$ust[i]), "bootstrap", TRUE, "D = PD(U'-L') lower minus higher maternal education (pp)")
  sayi_ekle(paste0("p2_D_wald_W_", h3d$besin[i]), h3d$W[i], agirlikli = TRUE)
  sayi_ekle(paste0("p2_D_wald_sd_", h3d$besin[i]), h3d$sd[i], agirlikli = TRUE)
  sayi_ekle(paste0("p2_D_wald_p_", h3d$besin[i]), h3d$p[i], agirlikli = TRUE, aciklama = "income spline x maternal education, Wald")
}
h3e_ol <- fifelse(h3e$olcu == "PD(U'−L')", "UL", "kendi_destegi")
aralikli_ekle(paste0("p2_egitim_PD_", h3e$grup, "_", h3e_ol, "_", h3e$besin), h3e, "bootstrap", TRUE, paste0("h3_egitim_pd.csv: ", h3e$olcu, " (pp)"))
sayi_ekle("p2_Lp", P1$Lp); sayi_ekle("p2_Up", P1$Up)

vk_ <- fread(file.path(RES, "maihda_varyans.csv"))
aralikli_ekle(paste0("p3_maihda_", vk_$olcu, "_", vk_$besin), vk_, "credible", FALSE,
              fifelse(vk_$olcu == "PCV", "PCV (proportion): point from posterior medians, interval approximate (randomly paired draws); unweighted fit", "posterior median (95% credible interval); VPC as proportion, sigma2 on the latent logit scale; unweighted fit"))
au_ <- fread(file.path(RES, "maihda_auc.csv"))
aralikli_ekle(paste0("p3_maihda_", au_$olcu, "_", au_$besin), au_, "bootstrap", TRUE, "weighted AUC; household-cluster bootstrap conditional on the fitted model")
yk2 <- yakinsama_oku()
sayi_ekle("p3_maihda_yeniden_uydurulan_n", sum(yk2$iter > min(yk2$iter)), agirlikli = FALSE,
          aciklama = paste("refitted:", paste(yk2[iter > min(iter), paste0(besin, " M", model)], collapse = ", ")))
sayi_ekle("p3_maihda_uyum_n", nrow(yk2), agirlikli = FALSE)
sayi_ekle("p3_maihda_max_rhat", max(yk2$max_rhat), agirlikli = FALSE); sayi_ekle("p3_maihda_min_ess_bulk", min(yk2$min_ess_bulk), agirlikli = FALSE)
sayi_ekle("p3_maihda_min_ess_tail", min(yk2$min_ess_tail), agirlikli = FALSE); sayi_ekle("p3_maihda_iraksak_toplam", sum(yk2$iraksak), agirlikli = FALSE)
if (is.finite(tabaka_ess(yk2, "min_ess_bulk_tabaka"))) sayi_ekle("p3_maihda_min_ess_bulk_tabaka", tabaka_ess(yk2, "min_ess_bulk_tabaka"), agirlikli = FALSE, aciklama = "smallest bulk ESS over the 30 stratum effects, main Models 1 and 2, nine foods")
if (is.finite(tabaka_ess(yk2, "min_ess_tail_tabaka"))) sayi_ekle("p3_maihda_min_ess_tail_tabaka", tabaka_ess(yk2, "min_ess_tail_tabaka"), agirlikli = FALSE, aciklama = "smallest tail ESS over the 30 stratum effects, main Models 1 and 2, nine foods")
tb_ <- fread(file.path(RES, "maihda_tabaka_tablosu.csv"))
sayi_ekle("p3_maihda_bayrak_n", sum(tb_$bayrak %in% TRUE), agirlikli = FALSE, aciklama = "stratum-food cells meeting the flag criteria set in the analysis plan before model fitting")
sayi_ekle("p3_maihda_bayrak_degerlendirilen_n", sum(!is.na(tb_$bayrak)), agirlikli = FALSE, aciklama = "stratum-food cells with at least 20 children")
hd_ <- fread(file.path(RES, "hedefleme_ozet.csv"))
aralikli_ekle(paste0("p3_hedef_", hd_$kural, "_", hd_$olcu, "_", hd_$besin), hd_, "bootstrap", TRUE, "hedefleme_ozet.csv (%)")
hu_ <- hd_[olcu == "ulasilan", .(kural, besin, tahmin = 100 - tahmin, alt = 100 - ust, ust = 100 - alt)]
aralikli_ekle(paste0("p3_hedef_", hu_$kural, "_ulasilmayan_", hu_$besin), hu_, "bootstrap", TRUE, "not reached = 100 - share reached (%)")
op_ <- fread(file.path(RES, "olcut_alti_paylari.csv"))
aralikli_ekle(paste0("p3_olcut_pay_", op_$esik, "_", op_$grup, "_", op_$duzey), op_, "bootstrap", TRUE, paste0("olcut_alti_paylari.csv (%); n = ", op_$n))
yr_ <- fread(file.path(SUPP, "yardim_standart_fark.csv"))
aralikli_ekle(paste0("p3_yardim_fark_", yr_$besin), yr_, "bootstrap", TRUE, paste0("bottom 40%: standardized daily consumption with minus without assistance (pp); n = ", yr_$n))

s2_ <- fread(file.path(RES, "s2_projeksiyon.csv"))
aralikli_ekle(paste0("p4_s2_", s2_$senaryo, "_", s2_$grup, "_l", sprintf("%03d", round(100 * s2_$lambda)), "_", s2_$besin), s2_, "bootstrap", TRUE,
              paste0("s2_projeksiyon.csv: change in standardized daily consumption (pp; scores in expected groups), lambda = ", s2_$lambda))
s2e_ <- fread(file.path(SUPP, "s2_ek_cocuk_sayisi.csv"))
aralikli_ekle(paste0("p4_s2_ek_cocuk_", s2e_$senaryo, "_l", sprintf("%03d", round(100 * s2e_$lambda)), "_", s2e_$besin), s2e_, "bootstrap", TRUE,
              paste0("additional children consuming daily (population), lambda = ", s2e_$lambda))
tr_ <- fread(file.path(SUPP, "s2_brut_transfer.csv"))
for (i in seq_len(nrow(tr_))) for (o in c("yillik_TL", "cocuk_basina_TL", "hane_sayisi", "cocuk_sayisi"))
  sayi_ekle(paste0("p4_s2_brut_", tr_$esik[i], "_", o), tr_[[o]][i], agirlikli = TRUE)
sayilari_yaz()
