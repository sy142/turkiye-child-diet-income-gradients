bolum("Table 2: hipotezlerin özeti")
t2_ht <- fread(file.path(RES, "hipotez_testleri.csv"))
t2_gb <- fread(file.path(RES, "gradyan_buyuklukleri.csv"))[model == "G1"]
t2_h4 <- fread(file.path(RES, "h4_yas_pd.csv"))
t2_h5 <- fromJSON(file.path(RES, "sayilar.json"))$p1_H5_P10_P90_baklagil_seyrek_et
t2_s <- function(x, b = 1) eksi(formatC(yuv0(x, b), format = "f", digits = b))
t2_ga <- function(e, a, u) sprintf("%s pp (%s, %s)", t2_s(e), t2_s(a), t2_s(u))
t2_pd <- function(k) { r_ <- t2_gb[besin == k & olcu == "PD"]; t2_ga(r_$tahmin, r_$alt, r_$ust) }
t2_t <- function(h) t2_ht[hipotez == h]
t2_sira <- rank(-t2_gb[olcu == "PD"][match(BESIN, besin), tahmin]); names(t2_sira) <- BESIN
stopifnot(t2_sira[["meyve"]] == 1, t2_sira[["et"]] == 4, t2_sira[["tahil"]] < 9)
t2_j <- fromJSON(file.path(RES, "sayilar.json"))
t2_p <- vapply(c("p10", "p50", "p90"), function(o) { r_ <- t2_j[[paste0("p1_G1_", o, "_icecek")]]; sprintf("%s%% (%s, %s)", t2_s(r_$deger), t2_s(r_$aralik[1]), t2_s(r_$aralik[2])) }, "")
t2_d <- fread(file.path(RES, "h3_etkilesim.csv"))[besin == "icecek" & olcu == "D"]
t2_r4 <- t2_h4[besin == "et" & yas_katman == 1 & olcu == "PD"]
t2 <- data.table(
  Hypothesis = c("H1. The income gradient differs across the nine food groups: steepest for meat, poultry or fish and weakest for grain staples",
                 "H2. Daily consumption of sugar-sweetened beverages rises in the lower half of the income distribution and levels off in the upper half",
                 "H3. The income gradient for sugar-sweetened beverages is positive when maternal education is lower-secondary or less and near zero or negative when it is higher",
                 "H4. The income gradient in daily consumption of meat, poultry or fish is present at 7–23 months",
                 "H5. Among children eating meat, poultry or fish once a week or less, lower income is not accompanied by more frequent legume consumption"),
  Test = c(sprintf("Wald test of equal P90 − P10 differences (χ² = %s, %d df)", t2_s(t2_t("H1")$istatistik), as.integer(t2_t("H1")$sd)), "Intersection–union test, one-sided",
           sprintf("Wald test of the income × maternal education interaction (χ² = %s, %d df)", t2_s(t2_t("H3")$istatistik), as.integer(t2_t("H3")$sd)),
           "One-sided test of P90 − P10 > 0", "One-sided test of P10 − P90 < 5 pp"),
  Tahmin = c(sprintf("Largest difference for fruit, %s; meat, poultry or fish fourth, %s", t2_pd("meyve"), t2_pd("et")),
             sprintf("P10, P50 and P90: %s, %s and %s", t2_p[1], t2_p[2], t2_p[3]),
             paste("D =", t2_ga(t2_d$tahmin, t2_d$alt, t2_d$ust)), t2_ga(t2_r4$tahmin, t2_r4$alt, t2_r4$ust), t2_ga(t2_h5$deger, t2_h5$aralik[1], t2_h5$aralik[2])),
  p = c(pfmt(t2_t("H1")$p_holm), pfmt(t2_t("H2")$p_holm), pfmt(t2_t("H3")$p_holm), pfmt(t2_t("H4")$p_holm),
        sprintf("%s (%s two-sided equivalent)", pfmt(t2_t("H5")$p_holm), pfmt(t2_t("H5")$p_holm_iki_yanli))),
  Outcome = c("Partially supported", "Not supported", "Partially supported", "Supported", "Partially supported"))
T2_METIN <- list(Tahmin = c("Largest difference for fruit, 25.2 pp (20.1, 29.7); meat, poultry or fish fourth, 13.6 pp (10.3, 16.9)", "P10, P50 and P90: 12.9% (10.8, 14.9), 16.2% (14.3, 18.2) and 16.9% (14.6, 19.3)",
                            "D = 7.3 pp (1.7, 12.6)", "16.5 pp (10.7, 22.4)", "−3.7 pp (−11.1, 3.9)"),
                 p = c("<0.001", "0.167", "0.025", "<0.001", "0.026 (0.052 two-sided equivalent)"),
                 Test = c("Wald test of equal P90 − P10 differences (χ² = 110.1, 8 df)", "Intersection–union test, one-sided", "Wald test of the income × maternal education interaction (χ² = 11.7, 3 df)",
                          "One-sided test of P90 − P10 > 0", "One-sided test of P10 − P90 < 5 pp"))
for (v_ in names(T2_METIN)) if (!identical(t2[[v_]], T2_METIN[[v_]])) stop("Table 2: sonuç dosyaları ile onaylı metin farklı (", v_, "): ", paste(setdiff(t2[[v_]], T2_METIN[[v_]]), collapse = " | "))
setnames(t2, c("Hypothesis", "Primary test", "Main estimate (95% CI)", "Holm-adjusted p", "Outcome"))
tablo_cikar(t2, "Table2", "Table 2. Hypotheses, primary tests and outcomes.", klasor = "Results",
            notlar = c("Hypotheses are abbreviated; full statements are given in Section 2.4. The five primary tests formed one family for the Holm procedure; p values of H2, H4 and H5 are one-sided. Outcomes were classified during peer review from the reported results: supported, primary test significant after Holm adjustment and estimates following the specified pattern in the main and sensitivity analyses; partially supported, primary test significant but the pattern only partly as specified or weakened in sensitivity analyses; not supported, primary test not significant. H1: the differences were unequal, but meat, poultry or fish ranked fourth and grain staples did not show the smallest difference. H2: the test asked whether the increase from P50 to P90 was smaller than the increase from P10 to P50. H3: a similar interaction appeared for most other food groups, and the test was not significant in several sensitivity analyses. H5: the two-sided equivalent was not significant, and the evidence weakened when bootstrap variances were inflated.",
                       "Abbreviations: CI, confidence interval (95% percentile bootstrap); D, difference between the income-graded differences of the two maternal education groups over their common income support; df, degrees of freedom; pp, percentage points; P10, P50 and P90, 10th, 50th and 90th income percentiles."))
