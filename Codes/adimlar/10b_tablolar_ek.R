bolum("Supplementary tablolar: Perde III-IV, duyarlılıklar, tanılar, yazılım")

tabaka_ad <- function(q, e, k) sprintf("%s, %s, %s", E$gelir_q5[[as.character(q)]], E$egitim3[[as.character(e)]], E$cinsiyet[[as.character(k + 1)]])
cri <- function(e, l, u, d_ = 1) ga(e, l, u, d_)

bolum("Değişkenler ve örneklem (S1)")
akis <- fread(file.path(RES, "orneklem_akisi.csv"))
yig <- fread(file.path(RES, "gelir_yigilma.csv"))
dd0 <- readRDS(file.path(VERI, "tca2022_cocuk.rds"))
SAB <- readRDS(file.path(ONB, "sabitler_kullanilan.rds"))
eks_yol <- Sys.getenv("TCA2022_EKSIKLIK", file.path(VERI, "eksiklik_tablosu_tam.csv"))
eks <- if (file.exists(eks_yol)) fread(eks_yol, colClasses = list(character = "yas_katman")) else NULL
olcum_dosya <- file.path(RES, c("olcum_gun_sayisi_dagilimi.csv", "olcum_hic_gunluk_yok.csv", "olcum_diger8_gunluk.csv", "olcum_kardes_uyumu.csv", "h1_tahil_kontrastlari.csv"))
olcum_var <- all(file.exists(olcum_dosya))
s1_nc <- if (is.null(eks) && !olcum_var) 3L else 8L
soru_besin <- c(meyve = "“How often does the child eat fruit?” (F75_1)",
                sebze = "“How often does the child eat vegetables?” (F75_2)",
                et = "“How often does the child eat meat, chicken or fish?” (F75_3)",
                baklagil = "“How often does the child eat dried legumes such as beans, chickpeas or lentils?” (F75_4)",
                sut = "“How often does the child eat foods made from animal milk, such as cheese and yogurt?” (F75_5)",
                tatli = "“How often does the child eat sweets (candy or chocolate)?” (F75_6)",
                atistirmalik = "“How often does the child eat snacks such as chips and crackers?” (F75_7)",
                icecek = "“How often does the child drink cola or other soft drinks containing sugar?” (F75_8)",
                tahil = "“How often does the child eat foods containing grain, such as bread or pasta?” (F75_9)")
tanim_l <- list(
  "Outcomes: caregiver-reported consumption frequency (asked for children older than 6 months)",
  lapply(BESIN, function(k) c(BN(k), soru_besin[[k]])),
  list(c("Response categories (all nine items)", "1, every day; 2, several times a week; 3, once a week; 4, several times a month; 5, once a month; 6, several times a year; 7, once a year; 8, once every two years or less often; 9, never"),
       c("Daily consumption (primary outcome)", "1 = every day (category 1); 0 = categories 2–9"),
       c("Weekly consumption (sensitivity analysis 1)", "1 = every day or several times a week (categories 1–2); 0 = categories 3–9"),
       c("Ordinal consumption (sensitivity analysis 2)", "Five levels: every day; several times a week; once a week; several times a month or once a month; less often or never"),
       c("Expected nutrient-dense score", "Number of the five nutrient-dense groups (meat, poultry or fish; dairy; fruit; vegetables; legumes) consumed daily (0–5)"),
       c("Expected discretionary score", "Number of the three discretionary foods consumed daily (0–3); grain staples enter neither score"),
       c("Targeting outcomes", "Meat, poultry or fish and legumes: once a week or less (categories 3–9); fruit, vegetables and dairy: less than daily (categories 2–9)")),
  "Income",
  list(c("Reported household income", "“Considering the past 12 months, what is the average monthly net income of your household (wages, salaries, rent, interest, entrepreneurial and other income)?” (H9; TL, open answer)"),
       c("Equivalized household income", "Household income divided by the modified OECD scale: 1 for the first member aged 14 years or older, 0.5 for each further member aged 14 years or older and 0.3 for each member younger than 14 years (ages from the household roster)"),
       c("Equivalized household income percentile", "Weighted fractional rank of equivalized income among analyzed children (child sampling weight; ties at the mid-rank), 0–1; quintiles, tertiles, twentieths and tenths are cut from this rank"),
       c("log_{2} equivalized income", "Base-2 logarithm of equivalized income (average marginal slope estimates; sensitivity analysis 3)"),
       c("Per-capita household income", "Household income divided by household size; used only for the affordability benchmark and the benchmark-floor scenarios"),
       c("Difficulty meeting basic needs", "“To what extent does the total income entering your household meet its basic needs?” (H10): very easy; easy; moderate; difficult; very difficult (very easy and easy combined in Table 1 and sensitivity analysis 5)")),
  "Maternal (or primary caregiver) education",
  list(c("Source", "Biological mother if she lives in the household (FL11), otherwise the person providing primary care (FL15); the six children without education for either person are not analyzed"),
       c("Highest completed level", "Highest level attended (FL17), lowered by one level when not completed (FL18); never attended school (FL16) or preschool only, no completed schooling; unknown (99) passes to the primary caregiver"),
       c("Five levels", "No completed schooling; primary; lower-secondary; upper-secondary; tertiary (2- or 3-year college, faculty, master’s degree or doctorate)"),
       c("Two levels (H3)", "Lower-secondary or less (first three levels) versus upper-secondary or higher"),
       c("Three levels (strata)", "Lower-secondary or less; upper-secondary; tertiary"),
       c("Three levels (sensitivity analysis 6)", "Primary or less; lower- or upper-secondary; tertiary")),
  "Covariates",
  list(c("Age", "12 × completed years + months; age groups 7–23 months (published by TurkStat as 6–23 months; answers from 7 months), 2–4, 5–9, 10–13 and 14–17 years"),
       c("Household composition", "Numbers of household members aged 0–5, 6–13, 14–17, 18–64 and 65 years or older, including the child; upper categories combined"),
       c("Mother (or primary caregiver) employed", "Working status of the person whose education is used (FL20) = employed (extended covariate set)"),
       c("Grocery store or market within walking distance", "Grocery store, market or bazaar within walking distance of about 1–2 km (H7_12; extended covariate set)"),
       c("Housing and neighborhood problems", "Number of seven reported problems (roof, damp walls, rotting windows, insufficient light, noise, environmental problems, crime), 0–7 (extended covariate set)"),
       c("Single-parent household", "Only one biological parent lives in the household and that parent has no spouse in the household (extended covariate set)")),
  "Assistance and affordability",
  list(c("Social assistance for families (household level)", "“Did you receive family assistance in the past 12 months?” (H8_1_1; asked if the household had ever received it, otherwise no)"),
       c("Housing or food assistance (household level)", "“Did you receive housing or food assistance in the past 12 months?” (H8_2_1; asked if the household had ever received it, otherwise no)"),
       c("Social and economic support for the child (SED; child level)", "“In the past 12 months, did you receive social and economic support (SED) for the child from the Ministry of Family and Social Services?” (F14)"),
       c("Any assistance (household or child level)", "At least one of the three"),
       c("Below the healthy-diet affordability benchmark", sprintf("Benchmark applied to reported household income: per-capita household income per day (monthly income / household size / 30.4375) below T_{52} = %s TL; approximate updated method, T_{g} = %s TL", formatC(SAB$T52, format = "f", digits = 2), formatC(SAB$Tg, format = "f", digits = 2))),
       c("Intersectional strata", "Income quintile (5) × maternal education (three levels) × sex = 30 strata")))
tsat <- list(); tgrp <- integer(0)
for (b in tanim_l) {
  if (is.character(b)) {
    tsat[[length(tsat) + 1]] <- c(b, ""); tgrp <- c(tgrp, length(tsat))
  } else for (r_ in b) tsat[[length(tsat) + 1]] <- r_
}
tanim_df <- as.data.table(do.call(rbind, tsat))
tanim_gen <- setdiff(seq_len(nrow(tanim_df)), tgrp)
s1 <- rbind(
  data.table(a = "Sample flow", b = "", c = ""),
  data.table(a = c("Children aged 0–17 years in the household file", "Children with answers to the food questions", "With maternal (or primary caregiver) education"),
             b = nfmt(akis$n), c = nfmt(akis$hane)),
  data.table(a = "Source of education", b = "", c = ""),
  data.table(a = c("Biological mother in household", "Primary caregiver"), b = nfmt(c(sum(dd0$egitim_kaynak == "anne"), sum(dd0$egitim_kaynak == "bakim"))), c = ""),
  data.table(a = "Reported monthly household income (households, unweighted)", b = "", c = ""),
  data.table(a = c("Multiple of 500 TL (%)", "Multiple of 1,000 TL (%)", "Multiple of 5,000 TL (%)", "Minimum (TL)", "Median (TL)", "Maximum (TL)", "Households above 100,000 TL, n"),
             b = c(f1(yig$deger[1:3]), nfmt(yig$deger[4:7])), c = ""))
setnames(s1, c("Characteristic", "Children", "Households"))
gr <- which(s1$Children == "" & s1$Households == ""); gr <- gr[s1$Characteristic[gr] %in% c("Sample flow", "Source of education", "Reported monthly household income (households, unweighted)")]
s1[seq_len(nrow(s1)) > max(gr), Households := Children]
s1[seq_len(nrow(s1)) > max(gr), Children := ""]
s1_bloklar <- list(
  list(baslik = "A. Derived variables and survey questions", alt = c("Variable", "Survey question (English translation; item code) or definition and coding"), alt_genis = TRUE,
       df = tanim_df, grup = tgrp, girinti = tanim_gen, genis = tanim_gen),
  list(baslik = "B. Sample flow, source of maternal education and reported household income", alt = c("Characteristic", "Children", "Households"),
       df = s1, grup = gr, girinti = setdiff(seq_len(nrow(s1)), gr)))
eks_not <- character(0)
if (!is.null(eks)) {
  eks_ad <- c(egitim5 = "Maternal (or primary caregiver) education", setNames(paste0(unlist(E$besin_kisa[BESIN]), ", consumption frequency"), paste0("gun_", BESIN)),
              GELIR_HANE = "Reported household income", anne_calisma = "Mother (or primary caregiver) employed", market = "Grocery store or market within walking distance",
              konut_sorun = "Housing and neighborhood problems")
  eks_v <- intersect(names(eks_ad), unique(eks$degisken))
  eks[, yk := fifelse(yas_katman %in% as.character(1:5), yas_katman, "0")]
  yk_sev <- intersect(c("0", as.character(1:5)), unique(eks$yk))
  yk_ad <- c("0" = "Younger than 7 months", unlist(E$yas_katman[as.character(1:5)]))
  n_yk <- eks[degisken == eks_v[1], .(n = sum(n)), by = yk]
  n_q5 <- eks[degisken == eks_v[1], .(n = sum(n)), by = gelir_q5]
  n_top <- sum(n_yk$n)
  e_yk <- eks[, .(eksik = sum(eksik)), by = .(degisken, yk)]
  e_q5 <- eks[, .(eksik = sum(eksik)), by = .(degisken, gelir_q5)]
  uc_alti <- function(n) if (n >= 1 && n <= 2) "<3" else nfmt(n)
  hucre <- function(z, gizle) if (gizle) "–" else if (length(z) && !is.na(z[1])) uc_alti(z[1]) else "0"
  eks_top <- function(v) sum(eks[degisken == v, eksik])
  gizle_v <- function(v) eks_top(v) > 0 && eks_top(v) < 20
  tab_yk <- as.data.table(do.call(rbind, lapply(eks_v, function(v) c(eks_ad[[v]], vapply(yk_sev, function(a) hucre(e_yk[degisken == v & yk == a, eksik], gizle_v(v)), ""), nfmt(eks_top(v))))))
  tab_q5 <- as.data.table(do.call(rbind, lapply(eks_v, function(v) c(eks_ad[[v]], vapply(1:5, function(q) hucre(e_q5[degisken == v & gelir_q5 == q, eksik], gizle_v(v)), ""), nfmt(eks_top(v))))))
  uc_alti_eks <- any(c(unlist(tab_yk[, -1]), unlist(tab_q5[, -1])) == "<3")
  gizli_eks <- any(vapply(eks_v, gizle_v, logical(1)))
  gun_i <- which(eks_v %in% paste0("gun_", BESIN))
  if (length(gun_i) > 1 && uniqueN(tab_yk[gun_i, -1]) == 1 && uniqueN(tab_q5[gun_i, -1]) == 1) {
    tek <- function(tb) { tb <- copy(tb); set(tb, gun_i[1], 1L, sprintf("Each of the %s consumption-frequency items", sayi_soz(length(gun_i)))); tb[-gun_i[-1]] }
    tab_yk <- tek(tab_yk); tab_q5 <- tek(tab_q5)
  }
  s1_bloklar[[3]] <- list(baslik = sprintf("C. Missing values by age group, all surveyed children (n = %s): number of children with a missing value", nfmt(n_top)),
                          alt = c("Variable", sprintf("%s (n = %s)", yk_ad[yk_sev], nfmt(n_yk[match(yk_sev, yk), n])), sprintf("Total (n = %s)", nfmt(n_top))),
                          df = tab_yk, girinti = seq_len(nrow(tab_yk)))
  s1_bloklar[[4]] <- list(baslik = sprintf("D. Missing values by equivalized household income quintile, all surveyed children (n = %s): number of children with a missing value", nfmt(n_top)),
                          alt = c("Variable", sprintf("%s (n = %s)", unlist(E$gelir_q5[as.character(1:5)]), nfmt(n_q5[match(1:5, gelir_q5), n])), sprintf("Total (n = %s)", nfmt(n_top))),
                          df = tab_q5, girinti = seq_len(nrow(tab_q5)))
  n_an <- vapply(1:5, function(a) sum(dd0$yas_katman == a), 0)
  n_bt <- vapply(1:5, function(a) n_yk[yk == as.character(a), n], 0)
  n_kucuk7 <- n_yk[yk == "0", n]
  n_fark <- sum(n_bt) - sum(n_an)
  stopifnot(sum(n_an) == nrow(dd0), sum(n_bt) + n_kucuk7 == n_top, all(n_bt >= n_an), n_kucuk7 == eks_top("gun_meyve"), n_fark == eks_top("egitim5"))
  eks_not <- sprintf("Panels C and D: all %s children aged 0–17 years in the child file, including the %s children not analyzed; income quintiles computed among these children. Missing food answers are structural: the questions were asked from the seventh month of age, so all %s children younger than 7 months lack them. Analyzed children by age group, with all surveyed children in parentheses: %s; the differences are the %s children whose maternal (or primary caregiver) education was unknown (Section 2.1 of the main text).%s Counts cross-tabulated by age group and income quintile are available in missing_values_by_age_and_income.csv in the study’s Zenodo archive (https://doi.org/10.5281/zenodo.24437290).",
                     nfmt(n_top), nfmt(n_top - nrow(dd0)), nfmt(n_kucuk7),
                     paste(sprintf("%s, %s (%s)", unlist(E$yas_katman[as.character(1:5)]), nfmt(n_an), nfmt(n_bt)), collapse = "; "), sayi_soz(n_fark),
                     paste0(if (gizli_eks) " For variables with fewer than 20 missing values in total, only the total is shown (–)." else "",
                            if (uc_alti_eks) " Other counts of one or two children are shown as <3." else ""))
}
olcum_not <- character(0)
if (olcum_var) {
  od <- fread(olcum_dosya[1]); oh <- fread(olcum_dosya[2]); o8 <- fread(olcum_dosya[3]); ok_ <- fread(olcum_dosya[4]); otk <- fread(olcum_dosya[5])
  o_hucre <- function(r_, d_ = 1) {
    if (!nrow(r_) || is.na(r_$tahmin[1])) return("–")
    paste0(ga(r_$tahmin[1], r_$alt[1], r_$ust[1], d_), if (isTRUE(r_$n_20_50[1])) "^{a}" else "")
  }
  gs_ad <- function(g) if (g == 0) "None" else if (g == 9) "All nine" else as.character(g)
  e1 <- as.data.table(do.call(rbind, lapply(0:4, function(g) c(gs_ad(g), o_hucre(od[gun_sayisi == g]), gs_ad(g + 5), o_hucre(od[gun_sayisi == g + 5])))))
  oh_sat <- function(etk, q) {
    s_ <- if (is.na(q)) oh[is.na(gelir_q5)] else oh[gelir_q5 == q]
    c(etk, vapply(c("hic_gunluk_yok_yuzde", "ortalama_gunluk_sayisi"), function(o) vapply(list(NA, 0L, 1L), function(e) {
      z <- if (is.na(e)) s_[olcu == o & is.na(egitim2)] else s_[olcu == o & egitim2 == e]
      o_hucre(z, if (o == "ortalama_gunluk_sayisi") 2 else 1)
    }, ""), character(3)), nfmt(s_[olcu == "hic_gunluk_yok_yuzde" & is.na(egitim2), n][1]))
  }
  e2 <- as.data.table(do.call(rbind, c(list(oh_sat("All income quintiles", NA)), lapply(1:5, function(q) oh_sat(E$gelir_q5[[as.character(q)]], q)))))
  e2[] <- lapply(e2, eksi)
  d8_sev <- c("0", "1-2", "3-4", "5-8")
  xf <- sinif_bloklu(function(k) {
    ku <- ok_[besin == k]
    tkk <- otk[besin == k]
    c(BN(k), vapply(d8_sev, function(l) o_hucre(o8[besin == k & diger8_gunluk == l]), ""),
      if (nrow(ku)) ga(ku$gozlenen_agirlikli, ku$gozlenen_agirlikli_alt, ku$gozlenen_agirlikli_ust) else "",
      if (nrow(ku)) f1(ku$beklenen_bagimsiz_agirlikli) else "",
      if (k == "tahil") "Reference" else if (nrow(tkk)) ga(tkk$tahmin, tkk$alt, tkk$ust) else "")
  })
  ku9 <- ok_[besin == "dokuz_yanit_deseni"]
  f_df <- xf$df; f_grp <- xf$grup; f_gir <- xf$girinti
  if (nrow(ku9)) {
    f_df <- rbind(f_df, as.data.table(rbind(c("All nine items", rep("", 7)), c("Same answers to all nine items", rep("", 4), ga(ku9$gozlenen_agirlikli, ku9$gozlenen_agirlikli_alt, ku9$gozlenen_agirlikli_ust), "", ""))), use.names = FALSE)
    f_grp <- c(f_grp, nrow(f_df) - 1L); f_gir <- c(f_gir, nrow(f_df))
  }
  f_df[] <- lapply(f_df, eksi)
  s1_bloklar[[length(s1_bloklar) + 1]] <- list(baslik = "E. Number of the nine consumption-frequency items answered every day",
                                               alt = c("Items answered every day", "Children, % (95% CI)", "Items answered every day", "Children, % (95% CI)"), df = e1)
  s1_bloklar[[length(s1_bloklar) + 1]] <- list(alt_ust = c("", rep("No item answered every day, % (95% CI)", 3), rep("Mean number of items answered every day (95% CI)", 3), ""),
                                               alt = c("Income quintile", rep(c("All children", E$egitim2$dusuk, E$egitim2$yuksek), 2), "n"),
                                               df = e2, girinti = 2:nrow(e2))
  s1_bloklar[[length(s1_bloklar) + 1]] <- list(baslik = "F. Item-level measurement properties by food group",
                                               alt_ust = c("", rep("Daily consumption (%) by number of the other eight items answered every day (95% CI)", 4), rep("Same answer for all analyzed children in the household, % (95% CI)", 2), ""),
                                               alt = c("Food group", "None", "1–2", "3–4", "5–8", "Observed", "Expected if independent", "P90 − P10 minus that of grain staples, pp (95% CI)"),
                                               df = f_df, grup = f_grp, girinti = f_gir)
  olcum_not <- sprintf("Panels E and F (%s): analyzed children (n = %s); percentages and means are weighted with the child sampling weight; n is unweighted; 95%% bootstrap confidence intervals (2,000 household-cluster bootstrap replicates). Items answered every day: number of the nine consumption-frequency items answered every day (0–9). Panel E, maternal education in two levels; the smallest income quintile × education group has %s children. Panel F: daily consumption of each food among children grouped by the number of the other eight items answered every day; same answer: share of the %s households with two or more analyzed children (%s%% of analyzed children) in which all analyzed children have the same daily or not daily answer, weighted with the household sampling weight; expected if independent: share expected if the children's answers were independent at the weighted prevalence of the food; last column: P90 − P10 difference of the food (model G1) minus that of grain staples, for all nine groups (the analysis plan specified only meat, poultry or fish minus grain staples).",
                       POST_HOC, nfmt(oh[grup == "All children" & olcu == "hic_gunluk_yok_yuzde", n][1]), nfmt(min(oh[!is.na(gelir_q5) & !is.na(egitim2), n])),
                       nfmt(ok_$n_hane[1]), f1(ok_$cocuk_payi_iki_ve_ustu[1]))
}
s1_bb <- bloklari_birlestir(s1_bloklar, paste0("k", seq_len(s1_nc)))
tablo_cikar(s1_bb$df, ek_ad("degisken", "orneklem"), ek_bas("degisken", paste0("Variable definitions and survey questions, sample flow, source of maternal education, reported household income, missing values", if (olcum_var) " and measurement properties of the consumption-frequency items." else ".")),
            klasor = ek_kl, yatay = s1_nc > 3, grup_satir = s1_bb$grup, girinti = s1_bb$girinti, blok = s1_bb$blok, genis = s1_bb$genis, bas_yok = TRUE, orta = TRUE, ilk_gen = if (s1_nc > 3) 2.3 else NULL, blok_ust = s1_bb$blok_ust,
            notlar = c("Panel A: questions are translated from the Turkish questionnaire of the Türkiye Child Survey 2022 (item codes in parentheses; H, household questionnaire; F, child questionnaire; FL, household roster). The Turkish word şeker in the sweets item means candy as well as sugar. The beverage item names cola and other soft drinks containing sugar; sweetened tea and fruit juice are not mentioned. The dairy item names foods made from animal milk such as cheese and yogurt; drinking milk and eggs are not asked about in any item. Children whose education was reported for the primary caregiver are described as having maternal (or primary caregiver) education.",
                       sprintf("Panel B: the 352 children without answers to the food questions were younger than 6 months (298) or exactly 6 months old (54). Reported monthly household income: average monthly household income over the past 12 months as reported in the survey (TL), summarized over all %s households in the child file without weights; heaping percentages are shares of these households.", nfmt(nrow(readRDS(file.path(VERI, "tca2022_hane.rds"))))),
                       eks_not, olcum_not, if (olcum_var && any(grepl("^{a}", unlist(s1_bb$df), fixed = TRUE))) "^{a} 20–50 children." else character(0)))

bolum("6-23 ay emzirme (bebek)")
bb <- fread(file.path(SUPP, "bebek_emzirme_gelir.csv"))
bb_n <- bb[, .(n = unique(n)), by = .(emzirme, gelir_ucte)]
stopifnot(!anyDuplicated(bb_n[, .(emzirme, gelir_ucte)]))
bp_ <- as.data.table(dd0)[yas_katman == 1]
bp_[, emzirme := fcase(ANNE_SUTU == 1 & ANNE_SUTU_DEVAM == 1, "devam", ANNE_SUTU == 2 | (ANNE_SUTU == 1 & ANNE_SUTU_DEVAM == 2), "devam_yok", default = "bilinmiyor")]
bb_pay <- rbindlist(lapply(BESIN, function(k) bp_[emzirme != "bilinmiyor", .(besin = k, n = .N, pay = sum(get(paste0("gun_", k)))), by = .(emzirme, gelir_ucte = gelir_q3)]))
stopifnot(nrow(merge(bb_pay, bb, by = c("emzirme", "gelir_ucte", "besin", "n"))) == nrow(bb))
rm(bp_)
bb_pay_gizli <- 0L
x <- sinif_bloklu(function(k) c(BN(k), vapply(c("devam", "devam_yok"), function(e) vapply(1:3, function(t) {
  r_ <- bb[besin == k & emzirme == e & gelir_ucte == t]; if (!nrow(r_)) return("")
  p_ <- bb_pay[besin == k & emzirme == e & gelir_ucte == t, pay]
  if (p_ > 0 && p_ < 3 && r_$n >= 20) bb_pay_gizli <<- bb_pay_gizli + 1L
  kucuk_yuzde(f1(r_$yuzde), r_$n, p_) }, ""), character(3))))
setnames(x$df, c("Food group", "Continued: T1", "Continued: T2", "Continued: T3", "Not continued: T1", "Not continued: T2", "Not continued: T3"))
bb_bas <- unlist(lapply(c("devam", "devam_yok"), function(e) vapply(1:3, function(t) sprintf("%s, T%d (n = %s)", c(devam = "Continued", devam_yok = "Not continued")[[e]], t, nfmt(bb_n[emzirme == e & gelir_ucte == t, n])), "")))
bb_kucuk <- any(grepl("^{a}", unlist(x$df[, -1]), fixed = TRUE)) || any(unlist(x$df[, -1]) == "–")
sj0 <- fromJSON(file.path(RES, "sayilar.json"))
bb_ <- bloklari_birlestir(list(
  list(baslik = "A. Income-graded differences (P90 − P10, pp; 95% CI) by age group (model G1-Y)", df = YAS_BLOK$df, grup = YAS_BLOK$grup, girinti = YAS_BLOK$girinti),
  list(baslik = "B. Children aged 7–23 months: daily consumption by breastfeeding and income tertile (%)",
       alt = c("Food group", bb_bas),
       df = x$df, grup = x$grup, girinti = x$girinti)), names(YAS_BLOK$df))
tablo_cikar(bb_$df, ek_ad("yas", "yas_bebek"), ek_bas("yas", "Income gradients by age group and daily consumption at 7–23 months by breastfeeding."),
            klasor = ek_kl, yatay = TRUE, grup_satir = bb_$grup, girinti = bb_$girinti, blok = bb_$blok,
            notlar = c(paste0("Panel A: each age group's curve is averaged over the children of that group; 95% bootstrap confidence intervals. ",
                              if (!is.null(YAS_PD_WALD)) sprintf("Wald p, logit coefficients: test of the income-spline × age-group coefficients (12 df), the test set in the analysis plan. Wald p, P90 − P10 scale: supporting test (%s) of equal P90 − P10 differences across the five age groups (%s df) with the bootstrap replicate covariance.", POST_HOC, paste(unique(YAS_PD_WALD$sd), collapse = "/"))
                              else "Wald p, test of the income-spline × age-group coefficients (12 df).",
                              " The 7–23-month group is published by TurkStat as 6–23 months; the food questions were asked from the seventh month of age.",
                              if (file.exists(file.path(DEN, "h4_6_23ay_olay.csv"))) {
                                ol_ <- fread(file.path(DEN, "h4_6_23ay_olay.csv"))[yas_katman == 1]
                                sprintf(" Children aged 7–23 months consuming the food daily (unweighted n): %s.", paste(sprintf("%s (%s)", tolower(unlist(E$besin_kisa[BESIN])), nfmt(unlist(ol_[, paste0("gun_", BESIN), with = FALSE]))), collapse = "; "))
                              } else ""),
                       sprintf("Panel B: n, unweighted number of children in the cell (column); percentages are weighted shares consuming the food daily. Continued, breastfeeding continues; not continued, never breastfed or breastfeeding stopped; children with unknown breastfeeding status (n = %s) are not included. T1–T3, tertiles of equivalized household income (whole sample).%s",
                               nfmt(sj0$orn_6_23_emzirme_bilinmiyor$deger), if (bb_kucuk) paste0(" ", KUCUK_KURAL, if (bb_pay_gizli > 0) sprintf(" Here %s %s withheld because one or two children consumed the food daily.", sayi_soz(bb_pay_gizli), if (bb_pay_gizli == 1) "cell is" else "cells are") else "") else "")))

bolum("MAIHDA model (S7)")
vk <- fread(file.path(RES, "maihda_varyans.csv")); au <- fread(file.path(RES, "maihda_auc.csv")); yk_ <- yakinsama_oku()
ess_tabaka_var <- all(c("min_ess_bulk_tabaka", "min_ess_tail_tabaka") %in% names(yk_))
v_ <- function(k, o, carp = 1, d_ = 2) { r_ <- vk[besin == k & olcu == o]; cri(carp * r_$tahmin, carp * r_$alt, carp * r_$ust, d_) }
yy_ <- yk_[iter > min(iter)]
model_ad <- function(m) if (length(m) == 1) sprintf("Model %d", m) else sprintf("Models %s", paste(sort(m), collapse = " and "))
yeniden_notu <- if (nrow(yy_)) sprintf(" Of the %d models, %d (%s) were refitted with %s iterations and adapt_delta %s to meet these criteria.", nrow(yk_), nrow(yy_),
                                      paste(yy_[, .(m = model_ad(model)), by = besin][, sprintf("%s, %s", sub(" \\(.*\\)$", "", unlist(E$besin)[match(besin, BESIN)]), m)], collapse = "; "),
                                      format(max(yy_$iter), big.mark = ","), format(max(yy_$adapt_delta))) else ""
x <- sinif_bloklu(function(k) {
  a1 <- au[besin == k & olcu == "AUC_yas_tabaka"]; a0 <- au[besin == k & olcu == "AUC_yas"]; da <- au[besin == k & olcu == "dAUC"]
  tk <- yk_[besin == k]
  c(BN(k), v_(k, "VPC_u_M1", 100), v_(k, "VPC_v_M1", 100), v_(k, "VPC_u_M2", 100), v_(k, "PCV", 100, 0),
    ga(a1$tahmin, a1$alt, a1$ust, 3), ga(a0$tahmin, a0$alt, a0$ust, 3), ga(da$tahmin, da$alt, da$ust, 3),
    sprintf("%.3f / %.0f", max(tk$max_rhat), min(tk$min_ess_bulk)))
})
setnames(x$df, c("Food group", "VPC_{u}, Model 1 (%)", "VPC_{v}, Model 1 (%)", "VPC_{u}, Model 2 (%)", "PCV (%)", "AUC, age + strata", "AUC, age only", "ΔAUC", "Max R̂ / min bulk ESS"))
x$df[] <- lapply(x$df, eksi)
ess_t <- function(k, m) { z <- yk_[besin == k & model == m]; if (!ess_tabaka_var || !nrow(z)) "" else sprintf("%s / %s", nfmt(round(z$min_ess_bulk_tabaka[1])), nfmt(round(z$min_ess_tail_tabaka[1]))) }
xv <- sinif_bloklu(function(k) c(BN(k), v_(k, "sigma2_u_M1"), v_(k, "sigma2_v_M1"), v_(k, "sigma2_u_M2"), v_(k, "sigma2_v_M2"), v_(k, "VPC_v_M2", 100),
                                 if (ess_tabaka_var) c(ess_t(k, 1), ess_t(k, 2))))
xv$df[] <- lapply(xv$df, eksi)
ms <- fread(file.path(RES, "maihda_model2_sabit.csv"))
sabit_ad <- c(gq52 = "Q2", gq53 = "Q3", gq54 = "Q4", gq55 = "Q5 (highest)", e32 = "Upper-secondary", e33 = "Tertiary", kiz_f = "Girls")
or_ <- function(k, p_) { r_ <- ms[besin == k & parametre == p_]; if (!nrow(r_)) "" else ga(exp(r_$Estimate), exp(r_$Q2.5), exp(r_$Q97.5), 2) }
xs <- sinif_bloklu(function(k) c(BN(k), vapply(names(sabit_ad), function(p_) or_(k, p_), "")))
xs$df[] <- lapply(xs$df, eksi)
bb_ <- bloklari_birlestir(list(
  list(baslik = "A. Variance partition, proportional change in variance and discriminatory accuracy", df = x$df, grup = x$grup, girinti = x$girinti),
  list(baslik = if (ess_tabaka_var) "B. Variance components on the latent logit scale (posterior median, 95% credible interval) and effective sample size of the stratum effects" else "B. Variance components on the latent logit scale (posterior median, 95% credible interval)",
       alt = c("Food group", "σ²_{u}, Model 1", "σ²_{v}, Model 1", "σ²_{u}, Model 2", "σ²_{v}, Model 2", "VPC_{v}, Model 2 (%)",
               if (ess_tabaka_var) c("Stratum effects, min bulk / tail ESS, Model 1", "Stratum effects, min bulk / tail ESS, Model 2") else c("", ""), ""), df = xv$df, grup = xv$grup, girinti = xv$girinti),
  list(baslik = "C. Model 2 fixed effects: odds ratios (95% credible interval)",
       alt = c("Food group", unname(sabit_ad), ""), df = xs$df, grup = xs$grup, girinti = xs$girinti)), names(x$df))
tablo_cikar(bb_$df, ek_ad("maihda_model", "maihda_model"), ek_bas("maihda_model", "Intersectional multilevel models (MAIHDA): variance partition, proportional change in variance, discriminatory accuracy, variance components and Model 2 fixed effects."),
            klasor = ek_kl, yatay = TRUE, grup_satir = bb_$grup, girinti = bb_$girinti, blok = bb_$blok,
            ust = list(degerler = c("Food group", "Latent-scale variance (95% credible interval)", "Weighted AUC, apparent (in-sample) (95% bootstrap CI)", "Max R̂ / min bulk ESS"), genislik = c(1, 4, 3, 1), dikey = c(1, 9)),
            notlar = c(sprintf("Models were fitted without sampling weights (brms, 4 chains of %s iterations with half as warm-up); strata (30) and households are crossed random intercepts and age enters as a natural spline in both models. Model 1 contains age only; Model 2 adds income quintile, maternal education and sex. VPC_{u} and VPC_{v}, stratum and household shares of latent variance (π²/3 as level-1 variance). PCV, proportional change in stratum variance from Model 1 to Model 2 (point estimate from posterior medians; interval approximate, from randomly paired draws); if VPC_{u} in Model 1 is below 1%%, PCV is reported but not interpreted. AUC: apparent (in-sample) discriminatory accuracy, computed in the sample used for fitting and weighted with the child sampling weight; intervals from household-cluster bootstrap replicate weights conditional on the fitted model. Max R̂ / min bulk ESS: largest R̂ and smallest bulk effective sample size over the parameters of Models 1 and 2 (criteria: R̂ ≤ 1.01, bulk and tail ESS ≥ 400, no divergent transitions).%s", format(min(yk_$iter), big.mark = ","), yeniden_notu),
                       paste0("Panel B: σ²_{u}, stratum variance; σ²_{v}, household variance; VPC_{v}, household share of latent variance in Model 2.",
                              if (ess_tabaka_var) sprintf(" Stratum effects: smallest bulk and tail effective sample sizes over the 30 stratum random effects of each model, computed from the existing draws (smallest over the nine foods and both models: bulk %s, tail %s; largest R̂ %s).",
                                                          nfmt(round(min(yk_$min_ess_bulk_tabaka))), nfmt(round(min(yk_$min_ess_tail_tabaka))),
                                                          if ("max_rhat_tabaka" %in% names(yk_)) sprintf("%.3f", max(yk_$max_rhat_tabaka)) else "–") else ""),
                       "Panel C: exponentiated posterior mean of each Model 2 coefficient with exponentiated 95% credible interval limits. Reference categories: Q1 (lowest) income quintile, lower-secondary or less maternal education and boys; age coefficients (natural spline) are not shown. The odds ratios are conditional on the stratum and household random intercepts; because the household variance is large they are further from 1 than population-averaged odds ratios."))

bolum("MAIHDA tabakalar (S8)")
tb <- fread(file.path(RES, "maihda_tabaka_tablosu.csv"))
setorder(tb, besin, gelir_q5, egitim3, kiz)
sat <- list(); grp <- integer(0)
for (k in BESIN) {
  sat[[length(sat) + 1]] <- c(BN(k), rep("", 6)); grp <- c(grp, length(sat))
  for (i in which(tb$besin == k)) {
    r_ <- tb[i]
    gizle <- r_$n < 20
    sat[[length(sat) + 1]] <- c(tabaka_ad(r_$gelir_q5, r_$egitim3, r_$kiz), paste0(nfmt(r_$n), if (r_$n >= 20 && r_$n <= 50) "^{a}" else ""), f1(r_$nufus_payi),
                               if (gizle) "–" else cri(r_$p1, r_$p1_alt, r_$p1_ust), if (gizle) "–" else cri(r_$p2_toplam, r_$p2_toplam_alt, r_$p2_toplam_ust),
                               if (gizle) "–" else cri(r_$p2_toplamsal, r_$p2_toplamsal_alt, r_$p2_toplamsal_ust),
                               if (gizle) "–" else paste0(cri(r_$sapma, r_$sapma_alt, r_$sapma_ust), if (r_$bayrak) "^{b}" else ""))
  }
}
s9 <- as.data.table(do.call(rbind, sat))
setnames(s9, c("Stratum (income quintile, maternal education, sex)", "n", "Population share (%)", "Model 1, total (%)", "Model 2, total (%)", "Model 2, additive (%)", "Deviation, pp"))
s9[] <- lapply(s9, eksi)
tablo_cikar(s9, ek_ad("maihda_tabaka", "maihda_tabakalar"), ek_bas("maihda_tabaka", "Stratum-specific predicted daily consumption and deviations from the additive expectation."),
            klasor = ek_kl, yatay = TRUE, grup_satir = grp, girinti = setdiff(seq_len(nrow(s9)), grp), orta = TRUE,
            notlar = c("Posterior medians and 95% credible intervals. Probabilities are averaged over the weighted age distribution of analyzed children and marginalized over the household effect. Deviation: posterior median (95% credible interval) of the draw-wise difference between Model 2 total and Model 2 additive (fixed part only) probabilities, in percentage points; it can differ from the difference between the two medians shown. n is unweighted; population share is weighted. –, fewer than 20 children; ^{a} 20–50 children.",
                       if (any(tb$bayrak %in% TRUE)) sprintf("^{b} Flag (criteria set in the analysis plan before model fitting): 95%% credible interval excludes zero and the absolute deviation is at least 5 percentage points (%d of %d stratum–food cells with at least 20 children). The flags are descriptive. Partial pooling shrinks deviations of small strata toward zero.", sum(tb$bayrak %in% TRUE), sum(!is.na(tb$bayrak)))
                       else sprintf("No stratum–food cell met the flag set in the analysis plan before model fitting (95%% credible interval excluding zero and absolute deviation of at least 5 percentage points); the flag was evaluated in the %d cells with at least 20 children. Partial pooling shrinks deviations of small strata toward zero.", sum(!is.na(tb$bayrak)))))

bolum("Karşılanabilirlik (S9) ve hedefleme (S10)")
op <- fread(file.path(RES, "olcut_alti_paylari.csv"))
grp_ad <- function(g, l) switch(g, hepsi = "All children", egitim2 = E$egitim2[[c("dusuk", "yuksek")[as.integer(l) + 1]]],
                                egitim3 = E$egitim3[[as.character(l)]], yas_katman = E$yas_katman[[as.character(l)]])
esikler <- intersect(c("olcut_alti", "olcut_alti_g", "olcut_alti_tufe"), unique(op$esik))
sat <- list(); grp <- integer(0)
for (g_ in c("hepsi", "egitim2", "egitim3", "yas_katman")) {
  if (g_ != "hepsi") { sat[[length(sat) + 1]] <- c(c(egitim2 = "Maternal education (two levels)", egitim3 = "Maternal education (three levels)", yas_katman = "Age group")[[g_]], rep("", 1 + length(esikler))); grp <- c(grp, length(sat)) }
  for (l in unique(op[grup == g_, duzey])) {
    r_ <- op[grup == g_ & duzey == l]
    sat[[length(sat) + 1]] <- c(grp_ad(g_, l), nfmt(r_$n[1]), vapply(esikler, function(e) { z <- r_[esik == e]; ga(z$tahmin, z$alt, z$ust) }, ""))
  }
}
s10 <- as.data.table(do.call(rbind, sat))
setnames(s10, c("Group", "n", c(olcut_alti = "52% rule (T_{52})", olcut_alti_g = "Updated method, approximate (T_{g})", olcut_alti_tufe = "T_{52} at October–December 2022 food prices")[esikler]))
SAB <- readRDS(file.path(ONB, "sabitler_kullanilan.rds"))
s9_bloklar <- list(list(df = s10, grup = grp, girinti = setdiff(seq_len(nrow(s10)), grp)))
tabak_not <- character(0)
tabak_yol <- file.path(SUPP, "olcut_tabak.csv")
ot <- if (file.exists(tabak_yol)) fread(tabak_yol, colClasses = list(character = "egitim2")) else NULL
if (!is.null(ot) && all(c("kod", "besin", "n", "tahmin", "alt", "ust") %in% names(ot)) && all(c("alti", "ustu") %in% ot$kod)) {
  ot_pay <- function(k, kd) {
    i_ <- if (grepl("^alti", kd)) d$olcut_alti == 1 else d$olcut_alti == 0
    if (grepl("_e[01]$", kd)) i_ <- i_ & d$egitim2 == as.integer(sub("^.*_e", "", kd))
    c(n = sum(i_), pay = sum(d[[paste0("gun_", k)]][i_]))
  }
  ot_gizli <- 0L
  ot_h <- function(k, kd) {
    z <- ot[besin == k & kod == kd]; if (!nrow(z) || is.na(z$tahmin[1])) return("–")
    if (kd %in% c("alti", "ustu", "alti_e0", "ustu_e0", "alti_e1", "ustu_e1")) {
      np_ <- ot_pay(k, kd)
      stopifnot(np_[["n"]] == z$n[1])
      h_ <- kucuk_yuzde(ga(z$tahmin[1], z$alt[1], z$ust[1]), np_[["n"]], np_[["pay"]])
      if (h_ == "–") ot_gizli <<- ot_gizli + 1L
      return(h_)
    }
    ga(z$tahmin[1], z$alt[1], z$ust[1])
  }
  ot_n <- function(kd) { z <- ot[kod == kd, n]; if (length(z)) sprintf(" (n = %s)", nfmt(max(z, na.rm = TRUE))) else "" }
  fark_var <- "fark" %in% ot$kod
  xt <- sinif_bloklu(function(k) c(BN(k), ot_h(k, "alti"), ot_h(k, "ustu"), if (fark_var) ot_h(k, "fark")))
  xt$df[] <- lapply(xt$df, eksi)
  s9_bloklar[[2]] <- list(baslik = "B. Caregiver-reported daily consumption by household position relative to the benchmark (T_{52}), % (95% CI)",
                          alt = c("Food group", paste0("Below the benchmark", ot_n("alti")), paste0("At or above the benchmark", ot_n("ustu")), if (fark_var) "Difference, pp (95% CI)"),
                          df = xt$df, grup = xt$grup, girinti = xt$girinti)
  e_kod <- c("alti_e0", "ustu_e0", "alti_e1", "ustu_e1")
  if (all(e_kod %in% ot$kod) && length(names(s10)) >= 5) {
    xe <- sinif_bloklu(function(k) c(BN(k), vapply(e_kod, function(kd) ot_h(k, kd), "")))
    xe$df[] <- lapply(xe$df, eksi)
    s9_bloklar[[3]] <- list(baslik = "C. Caregiver-reported daily consumption by household position relative to the benchmark (T_{52}) and maternal education, % (95% CI)",
                            alt_ust = c("", rep(E$egitim2$dusuk, 2), rep(E$egitim2$yuksek, 2)),
                            alt = c("Food group", paste0("Below", ot_n("alti_e0")), paste0("At or above", ot_n("ustu_e0")), paste0("Below", ot_n("alti_e1")), paste0("At or above", ot_n("ustu_e1"))),
                            df = xe$df, grup = xe$grup, girinti = xe$girinti)
  }
  tabak_not <- paste0("Panel", if (length(s9_bloklar) > 2) "s B and C" else " B", ": weighted share of children consuming each food daily among children living in households with reported income below, or at or above, the benchmark (T_{52})",
                      if (fark_var) "; difference, below minus at or above, in percentage points" else "",
                      "; n is unweighted; descriptive, no model; 95% bootstrap confidence intervals (2,000 household-cluster bootstrap replicates); ", POST_HOC, ". The benchmark is applied to reported household income; household food insecurity was not measured. ",
                      if (ot_gizli > 0) KUCUK_KURAL else sprintf("The small-cell rule of Table 1 (denominator, and numerator of one or two children) was checked in every cell; no cell is suppressed (smallest numerator %s children).", nfmt(min(unlist(lapply(intersect(c("alti", "ustu", "alti_e0", "ustu_e0", "alti_e1", "ustu_e1"), ot$kod), function(kd) vapply(BESIN, function(k) ot_pay(k, kd)[["pay"]], 0)))))))
}
if (length(s9_bloklar) > 1) s9_bloklar[[1]]$baslik <- "A. Children living in households with reported income below the benchmark, % (95% CI)"
s9_bb <- bloklari_birlestir(s9_bloklar, names(s10))
tablo_cikar(s9_bb$df, ek_ad("olcut", "karsilanabilirlik"), ek_bas("olcut", if (length(s9_bloklar) > 1) "Children living in households with reported income below the healthy-diet affordability benchmark, and caregiver-reported daily consumption by household position relative to the benchmark." else "Children living in households with reported income below the healthy-diet affordability benchmark (%)."),
            klasor = ek_kl, grup_satir = s9_bb$grup, girinti = s9_bb$girinti, blok = s9_bb$blok, blok_ust = s9_bb$blok_ust,
            notlar = c(sprintf("%s applied to reported household income: per-capita household income per day below the threshold. Cost of a healthy diet, Türkiye 2022: 4.44 PPP$ per person per day (World Bank Food Prices for Nutrition) × 4.86323 TL per international $ (WDI, household consumption) = %s TL. T_{52} = cost / 0.52 = %s TL; T_{g} = cost + 0.54 × 8.30 $ × PPP = %s TL per person per day.%s n is unweighted; percentages are weighted. Intervals are 95%% bootstrap confidence intervals. The share is not the FAO–World Bank affordability indicator, which uses national income distributions.",
                         if (length(s9_bloklar) > 1) "Panel A: benchmark" else "Benchmark", formatC(SAB$cohd_tl, format = "f", digits = 2), formatC(SAB$T52, format = "f", digits = 2), formatC(SAB$Tg, format = "f", digits = 2),
                         if (is.finite(SAB$tufe_oran %||% NA_real_)) sprintf(" Price-adjusted threshold: T_{52} × %.4f (ratio of the October–December 2022 to the 2022 average food and non-alcoholic beverages CPI).", SAB$tufe_oran) else ""),
                       tabak_not))

hd <- fread(file.path(RES, "hedefleme_ozet.csv"))
kural_ad <- c(gelir_alt40 = "Income rule, bottom 40%", tabaka_alt40 = "Stratum rule, bottom 40%", olcut = "Affordability benchmark (T_{52})",
              olcut_g = "Affordability benchmark (T_{g})", yardim = paste(E$hedefleme$yardim, "(household or child level)"))
ayni_yol <- file.path(RES, "hedefleme_ayni_secim.csv")
ayni <- if (file.exists(ayni_yol)) fread(ayni_yol) else NULL
ayni_h <- function(k, kr, o_, d_) {
  if (is.null(ayni)) return(character(0))
  q <- ayni[besin == k & kural == kr & olcu == o_]
  if (!nrow(q) || is.na(q$tahmin[1])) "–" else ga(q$tahmin[1], q$alt[1], q$ust[1], d_)
}
sonuc_ad <- c(et = E$seyrek$seyrek_et, meyve = E$seyrek$seyrek_meyve, baklagil = E$seyrek$seyrek_baklagil, sebze = E$seyrek$seyrek_sebze, sut = E$seyrek$seyrek_sut)
sat <- list(); grp <- integer(0)
for (k in names(sonuc_ad)) {
  yy <- hd[besin == k & kural == "yayginlik"]
  sat[[length(sat) + 1]] <- c(sprintf("%s (prevalence %s%%)", sonuc_ad[[k]], f1(yy$tahmin)), "", "", "", "", if (!is.null(ayni)) c("", "")); grp <- c(grp, length(sat))
  for (kr in names(kural_ad)) {
    z <- hd[besin == k & kural == kr]
    if (!nrow(z)) next
    o <- function(m) { q <- z[olcu == m]; if (!nrow(q) || is.na(q$tahmin)) "–" else ga(q$tahmin, q$alt, q$ust) }
    u <- z[olcu == "ulasilan"]
    sat[[length(sat) + 1]] <- c(kural_ad[[kr]], o("secilen"), o("ulasilan"), ga(100 - u$tahmin, 100 - u$ust, 100 - u$alt), o("sizinti"),
                                ayni_h(k, kr, "ulasilan_bolu_secilen", 2), ayni_h(k, kr, "gelir_kurali_ayni_secimde_ulasilan", 1))
  }
}
birl_yol <- file.path(RES, "hedefleme_birlesik.csv")
birl <- if (file.exists(birl_yol)) fread(birl_yol) else NULL
birl_satir <- integer(0); birl_not <- ""
if (!is.null(birl)) {
  ob <- function(m, d_ = 1) { q <- birl[olcu == m]; if (!nrow(q) || is.na(q$tahmin)) "–" else ga(q$tahmin, q$alt, q$ust, d_) }
  ub <- birl[olcu == "ulasilan"]
  sat[[length(sat) + 1]] <- c("Either outcome (meat, poultry or fish once a week or less, or fruit less than daily); income rule, bottom 40% (post hoc)",
                              ob("secilen"), ob("ulasilan"), ga(100 - ub$tahmin, 100 - ub$ust, 100 - ub$alt), ob("sizinti"),
                              if (!is.null(ayni)) c(ob("oran", 2), "–"))
  birl_satir <- length(sat)
  birl_not <- sprintf(" Either outcome: added after the main results were seen (post hoc). Weighted prevalence of either outcome, %% (95%% CI): %s.", ob("yayginlik"))
}
s11 <- as.data.table(do.call(rbind, sat))
setnames(s11, c("Outcome and hypothetical targeting rule", "Selected (%)", "Share reached (%)", "Not reached (%)", "Leakage (%)",
                if (!is.null(ayni)) c("Share reached / selected", "Income rule at the same selected share: share reached (%)")))
s11[] <- lapply(s11, eksi)
orts_yol <- file.path(RES, "hedefleme_kural_ortusme.csv")
orts <- if (file.exists(orts_yol)) fread(orts_yol) else NULL
s10c <- NULL
if (!is.null(orts)) {
  oc_ <- function(kr, o_) { q <- orts[kural == kr & olcu == o_]; if (!nrow(q)) "" else ga(q$tahmin[1], q$alt[1], q$ust[1]) }
  oc_ad <- c(ayni_karar_alt40_ile = "Selected by both rules or by neither, bottom 40% income rule (all children)",
             alt40_icinde = "In the bottom 40% by income (children below the benchmark)",
             olcut_altinda = "Below the benchmark (children in the bottom 40% by income)")
  s10c <- as.data.table(do.call(rbind, lapply(names(oc_ad), function(o_) c(oc_ad[[o_]], oc_("olcut_alti", o_), oc_("olcut_alti_g", o_)))))
  s10c[] <- lapply(s10c, eksi)
}
yard_duzey <- function(o_) { if (is.null(orts)) return(NA_real_); q <- orts[kural == "yardim_herhangi" & olcu == o_]; if (!nrow(q)) NA_real_ else q$tahmin[1] }
bolum("Mevcut yardım (S10 Panel B)")
yr <- fread(file.path(SUPP, "yardim_standart_fark.csv"))
x <- sinif_bloklu(function(k) { r_ <- yr[besin == k]; c(BN(k), nfmt(r_$n), ga(r_$tahmin, r_$alt, r_$ust)) })
setnames(x$df, c("Food group", "n", "Standardized difference, pp (95% CI)"))
YRD_BLOK <- x
x$df[] <- lapply(x$df, eksi)
sj <- fromJSON(file.path(RES, "sayilar.json"))
s10_bloklar <- list(
  list(baslik = "A. Hypothetical targeting rules", df = s11, grup = grp, girinti = setdiff(seq_len(nrow(s11)), c(grp, birl_satir))),
  list(baslik = "B. Children in the bottom 40% of the income distribution: daily consumption with versus without any assistance (household or child level) in the past 12 months",
       alt = c("Food group", "n", "Standardized difference, pp (95% CI)"), df = YRD_BLOK$df, grup = YRD_BLOK$grup, girinti = YRD_BLOK$girinti))
if (!is.null(s10c)) s10_bloklar[[3]] <- list(baslik = "C. Overlap between the affordability benchmark rules and the income rule (% of children, 95% CI)",
                                              alt = c("Quantity (denominator)", "Benchmark rule (T_{52})", "Benchmark rule (T_{g})"), df = s10c)
bb_ <- bloklari_birlestir(s10_bloklar, names(s11))
yd_h <- yard_duzey("hane_duzeyi_yardim_var"); yd_c <- yard_duzey("yalniz_cocuk_duzeyi_sed")
tablo_cikar(bb_$df, ek_ad("hedefleme", "hedefleme_yardim"), ek_bas("hedefleme", if (!is.null(s10c)) "Hypothetical targeting rules, daily consumption by receipt of assistance in the previous 12 months and overlap between the targeting rules." else "Hypothetical targeting rules and daily consumption by receipt of assistance in the previous 12 months."),
            klasor = ek_kl, yatay = !is.null(ayni), grup_satir = bb_$grup, girinti = bb_$girinti, blok = bb_$blok,
            notlar = c(paste0("Panel A: share reached, weighted share of children with the outcome who are selected by the rule; leakage, share of selected children without the outcome. Affordability benchmark rules select children in households below the benchmark applied to reported household income. Rules are hypothetical and do not correspond to any program's criteria; not reached is a descriptive share. Stratum rule: strata ordered by the posterior mean Model 1 stratum probability of daily consumption of the food; this order is held fixed in the bootstrap (replicates recompute the shares only).",
                              if (!is.null(ayni)) paste0(" The last two columns are ", POST_HOC, ". Share reached / selected: share reached divided by the share selected, so that rules selecting different shares of children can be compared. Income rule at the same selected share: share reached by an income rule that selects the lowest-income children up to the share selected by the benchmark or the assistance rule; –, not applicable.") else if (any(unlist(s11[, -1]) == "–")) " –, not defined." else "", birl_not),
                       sprintf("Panel B: standardized daily consumption with assistance minus without, conditional on the income spline and G1 covariates. Any assistance combines two household-level programs (social assistance for families; housing or food assistance) and child-level social and economic support (SED)%s. The difference is descriptive: assisted households were already selected by existing programs, and reported income includes transfers. Among children below the benchmark (T_{52}), %s%% live in households receiving any assistance; among children in assisted households, %s%% live above the benchmark. Intervals are 95%% bootstrap confidence intervals.",
                               if (is.finite(yd_h) && is.finite(yd_c)) sprintf(": %s%% of children with any assistance live in households receiving household-level assistance and %s%% receive only child-level SED", f1(yd_h), f1(yd_c)) else "",
                               f1(sj$p3_olcut_alti_yardim$deger), f1(sj$p3_yardim_olcut_ustu$deger)),
                       if (!is.null(s10c)) paste0("Panel C (", POST_HOC, "): agreement between the benchmark rules and the income rule (bottom 40% of equivalized household income); both rules use reported household income. Denominators in parentheses; 95% bootstrap confidence intervals.") else character(0)))

bolum("S2 (S11)")
s2 <- fread(file.path(RES, "s2_projeksiyon.csv"))
sen_ad <- c(olcut_taban = E$senaryo$olcut_taban, olcut_taban_g = E$senaryo$olcut_taban_g, ondalik_kayip = E$senaryo$ondalik_kayip, alt40_taban = E$senaryo$alt40_taban)
sat <- list(); grp <- integer(0)
for (sn in names(sen_ad)) {
  sat[[length(sat) + 1]] <- c(sen_ad[[sn]], rep("", 6)); grp <- c(grp, length(sat))
  for (k in c(BESIN, "skor_besin", "skor_keyfi")) {
    z <- s2[besin == k & senaryo == sn]
    o <- function(g_, l, d_ = if (grepl("^skor", k)) 3 else 2) { q <- z[grup == g_ & lambda == l]; ga(q$tahmin, q$alt, q$ust, d_) }
    ad <- if (k == "skor_besin") "Expected nutrient-dense score" else if (k == "skor_keyfi") "Expected discretionary score" else BN(k)
    sat[[length(sat) + 1]] <- c(ad, o("ulusal", 1), o("ulusal", 0.5), o("ulusal", 0.25), o("dusuk", 1), o("yuksek", 1), o("degisen", 1))
  }
}
s13 <- as.data.table(do.call(rbind, sat))
setnames(s13, c("Scenario and food group", "λ = 1", "λ = 0.5", "λ = 0.25", "Lower-secondary or less, λ = 1", "Upper-secondary or higher, λ = 1", "Children whose income changes, λ = 1"))
s13[] <- lapply(s13, eksi)
tr <- fread(file.path(SUPP, "s2_brut_transfer.csv"))
esik_ad <- c(T52 = "Benchmark floor (T_{52})", Tg = "Benchmark floor, updated method (T_{g})")
tra_yol <- file.path(SUPP, "s2_brut_transfer_aralik.csv")
tra <- if (file.exists(tra_yol)) fread(tra_yol) else NULL
tl_ga <- function(e, l, u) sprintf("%s (%s, %s)", nfmt(round(e)), nfmt(round(l)), nfmt(round(u)))
tr_hucre <- function(es, o_, nokta, d_) {
  q <- if (is.null(tra)) NULL else tra[esik == es & olcu == o_]
  aralik <- !is.null(q) && nrow(q) && all(is.finite(c(q$alt[1], q$ust[1])))
  if (d_ < 0) return(list(deger = if (aralik) tl_ga(nokta, q$alt[1], q$ust[1]) else nfmt(round(nokta)), aralik = aralik))
  list(deger = if (aralik) ga(nokta, q$alt[1], q$ust[1], d_) else formatC(nokta, format = "f", digits = d_), aralik = aralik)
}
tr_aralik_yok <- FALSE
s13b <- rbindlist(lapply(intersect(names(esik_ad), tr$esik), function(es) {
  r_ <- tr[esik == es]
  h_ <- list(tr_hucre(es, "yillik_milyar_TL", r_$yillik_TL / 1e9, 1), tr_hucre(es, "hane_milyon", r_$hane_sayisi / 1e6, 2),
             tr_hucre(es, "cocuk_milyon", r_$cocuk_sayisi / 1e6, 2), tr_hucre(es, "cocuk_basina_TL", r_$cocuk_basina_TL, -1))
  if (!all(vapply(h_, `[[`, NA, "aralik"))) tr_aralik_yok <<- TRUE
  data.table(Threshold = esik_ad[[es]], a = h_[[1]]$deger, b = h_[[2]]$deger, c = h_[[3]]$deger, d = h_[[4]]$deger, e = nfmt(r_$hane_n_orneklem))
}))
tr_aralik_var <- !is.null(tra) && any(is.finite(tra$alt))
ekc <- if (file.exists(file.path(SUPP, "s2_ek_cocuk_sayisi.csv"))) fread(file.path(SUPP, "s2_ek_cocuk_sayisi.csv")) else NULL
s2_bloklar <- list(
  list(baslik = "A. Change in standardized daily consumption (pp) and in expected scores (95% CI)", df = s13, grup = grp, girinti = setdiff(seq_len(nrow(s13)), grp)),
  list(baslik = "B. Gross transfer required to raise household income to the benchmark (2022 prices)",
       alt = c("Threshold", paste0(c("Annual gross transfer, billion TL", "Households, million", "Children, million", "Per child, TL per year"), if (tr_aralik_var) " (95% CI)" else ""), "Sample households below the threshold, n", ""), df = s13b))
if (!is.null(ekc)) {
  ek_sat <- list(); ek_grp <- integer(0)
  for (sn in intersect(c("olcut_taban", "olcut_taban_g"), unique(ekc$senaryo))) {
    ek_sat[[length(ek_sat) + 1]] <- c(sen_ad[[sn]], rep("", 3)); ek_grp <- c(ek_grp, length(ek_sat))
    for (k in intersect(BESIN, unique(ekc$besin))) {
      z <- ekc[besin == k & senaryo == sn]
      ek_sat[[length(ek_sat) + 1]] <- c(BN(k), vapply(c(1, 0.5, 0.25), function(l) { q <- z[abs(lambda - l) < 1e-9]; if (!nrow(q)) "" else ga(q$tahmin / 1000, q$alt / 1000, q$ust / 1000, 1) }, ""))
    }
  }
  ek_df <- as.data.table(do.call(rbind, ek_sat))
  ek_df[] <- lapply(ek_df, eksi)
  s2_bloklar[[3]] <- list(baslik = "C. Additional children consuming the food daily in the population, thousands (95% CI)",
                          alt = c("Scenario and food group", "λ = 1", "λ = 0.5", "λ = 0.25", "", "", ""), df = ek_df, grup = ek_grp, girinti = setdiff(seq_len(nrow(ek_df)), ek_grp))
}
bb_ <- bloklari_birlestir(s2_bloklar, names(s13))
n_hane_analiz <- sj0$orn_n_hane_analiz$deger %||% uniqueN(dd0$birimno)
tablo_cikar(bb_$df, ek_ad("s2", "s2_projeksiyonlar"), ek_bas("s2", "Projections under stated assumptions: change in standardized daily consumption and in expected scores under income scenarios, gross transfer and additional children consuming daily."),
            klasor = ek_kl, yatay = TRUE, grup_satir = bb_$grup, girinti = bb_$girinti, blok = bb_$blok,
            ust = list(degerler = c("Scenario and food group", "All children", "By maternal education", "Changed"), genislik = c(1, 3, 2, 1), dikey = 1),
            notlar = c("Panel A: λ is the fraction of the cross-sectional income gradient carried into the scenario (values set in the analysis plan before model fitting; λ = 1 is the cross-sectional gradient taken at face value). Benchmark floor: household income raised so that per-capita income equals the threshold (benchmark applied to reported household income); the new equivalized income is mapped to its rank in the observed distribution. One-decile income loss: income ranks lowered by 0.10, with the 5th percentile of each maternal education group as a floor (children at or below it keep their rank). Bottom-40% floor: ranks below 0.40 set to 0.40. Scores are expected numbers of food groups consumed daily. Projections use model G1-E; 95% bootstrap confidence intervals.",
                       sprintf("Panel B: sum of the gaps between the threshold and reported household income (× 12 months), weighted with the household sampling weight, over the households of the analytic sample (%s households with at least one analyzed child aged 7 months to 17 years) whose per-capita income is below the threshold; children are the analyzed children in these households, weighted with the child sampling weight. Values in 2022 TL%s. This is not a program cost: targeting and administrative costs, behavioral responses and reporting error are not included.", nfmt(n_hane_analiz),
                               if (tr_aralik_var && tr_aralik_yok) "; 95% bootstrap confidence intervals where shown, no interval was computed for the other values" else if (tr_aralik_var) "; 95% bootstrap confidence intervals (household-cluster bootstrap replicate weights)" else "; no interval was computed"),
                       if (!is.null(ekc)) "Panel C: change in standardized daily consumption multiplied by the weighted number of analyzed children (all children, benchmark-floor scenarios); 95% bootstrap confidence intervals." else character(0)))

bolum("S1 (S12)")
if (file.exists(file.path(RES, "s1_olcutler.csv"))) {
s1o <- fread(file.path(RES, "s1_olcutler.csv"))
s1_ko <- if (file.exists(file.path(RES, "s1_kosullu_olcek.csv"))) fread(file.path(RES, "s1_kosullu_olcek.csv")) else NULL
s1_olcek_metin <- if (!is.null(s1_ko)) sprintf("%s–%s", formatC(min(s1_ko$olcek), format = "f", digits = 2), formatC(max(s1_ko$olcek), format = "f", digits = 2)) else "food-specific"
s1_dtn_metin <- if (!is.null(s1_ko) && "D_uretim_TN" %in% names(s1_ko)) formatC(s1_ko[besin == "icecek", D_uretim_TN], format = "f", digits = 2) else "not zero"
s1_dte_metin <- if (!is.null(s1_ko) && all(c("D_uretim_TE", "D_gozlenen_TE") %in% names(s1_ko)) && all(c("icecek", "tatli") %in% s1_ko$besin))
  sprintf(" Under the interaction model the generated education difference D (pp) is %s for sugar-sweetened beverages and %s for sweets, against %s and %s observed, so the interaction is generated at the observed size.",
          formatC(s1_ko[besin == "icecek", D_uretim_TE], format = "f", digits = 2), formatC(s1_ko[besin == "tatli", D_uretim_TE], format = "f", digits = 2),
          formatC(s1_ko[besin == "icecek", D_gozlenen_TE], format = "f", digits = 2), formatC(s1_ko[besin == "tatli", D_gozlenen_TE], format = "f", digits = 2)) else ""
ol_ad <- c(pd_yanlilik = "Bias of P90 − P10 (pp)", pd_goreli_yanlilik = "Relative bias of P90 − P10", se_orani = "Empirical SE / model SE",
           kapsama = "Coverage of 95% CI, normal approximation with the linearization SE", kapsama_yuzdelik_boot = "Coverage of 95% CI, percentile bootstrap",
           e_yanlilik = "Bias of E", e_goreli_yanlilik = "Relative bias of E", h1_red = "H1 rejection rate", et_en_dik = "Meat, poultry or fish steepest",
           gercek_en_dik_kalir = "True steepest group remains steepest", q5_uyum = "Quintile classification agreement",
           h3_yanlis = "H3 rejection rate, data-generating model without interaction", h3_guc = "H3 power (observed interaction)",
           h3_D_ort_TN = "Mean estimated D (pp), data-generating model without interaction", h3_D_ort_TE = "Mean estimated D (pp), observed interaction",
           boot_se_model_se_orani = "Bootstrap SE / model SE", vpc_zayiflama = "Stratum-share ratio, VPC(observed)/VPC(true)")
ol_basamak <- c(kapsama = 3, kapsama_yuzdelik_boot = 3, h1_red = 3, et_en_dik = 3, gercek_en_dik_kalir = 3, h3_yanlis = 3, h3_guc = 3, e_yanlilik = 4)
f_d <- function(x, d_) formatC(yuv0(x, d_), format = "f", digits = d_)
tekrar_ana <- max(s1o$tekrar)
SEN5 <- c("i", "ii", "iii", "iv", "v")
sat <- list(); grp <- integer(0)
ol_ekle <- function(o) {
  z <- s1o[olcut == o]
  if (!nrow(z)) return(invisible())
  tk_ <- unique(z$tekrar)
  sat[[length(sat) + 1]] <<- c(paste0(ol_ad[[o]], if (length(tk_) == 1 && tk_ != tekrar_ana) sprintf(" (%s repetitions)", nfmt(tk_)) else ""), rep("", 5)); grp <<- c(grp, length(sat))
  d_ <- if (o %in% names(ol_basamak)) ol_basamak[[o]] else 2
  for (k in unique(z$besin)) sat[[length(sat) + 1]] <<- c(if (k == "hepsi") "All groups" else BN(k), vapply(SEN5, function(s_) { q <- z[besin == k & senaryo == s_]; if (nrow(q)) f_d(q$deger, d_) else "" }, ""))
}
for (o in setdiff(names(ol_ad), c("h3_D_ort_TN", "h3_D_ort_TE", "boot_se_model_se_orani", "vpc_zayiflama"))) ol_ekle(o)
esl_yol <- file.path(RES, "s1_h3_eslenmis.csv")
esl <- if (file.exists(esl_yol)) fread(esl_yol) else NULL
if (!is.null(esl) && nrow(esl)) {
  sat[[length(sat) + 1]] <- c("Change in H3 rejection rate from scenario (i), paired (MC SE)", rep("", 5)); grp <- c(grp, length(sat))
  for (m in c("TN", "TE")) for (k in intersect(c("icecek", "tatli"), esl$besin))
    sat[[length(sat) + 1]] <- c(sprintf("%s, %s", BN(k), c(TN = "without interaction", TE = "observed interaction")[[m]]),
                                vapply(SEN5, function(s_) { q <- esl[besin == k & model == m & senaryo == s_]; if (nrow(q)) sprintf("%s (%s)", f_d(q$fark, 3), f_d(q$mcse, 3)) else "" }, ""))
}
for (o in c("h3_D_ort_TN", "h3_D_ort_TE", "boot_se_model_se_orani", "vpc_zayiflama")) ol_ekle(o)
s14 <- as.data.table(do.call(rbind, sat))
setnames(s14, c("Criterion and food group", gsub("\\b1000\\b", "1,000", unlist(E$olcum_senaryo[SEN5]))))
s14[] <- lapply(s14, eksi)
s1_gd <- if (file.exists(file.path(RES, "s1_gercek_degerler.csv"))) fread(file.path(RES, "s1_gercek_degerler.csv")) else NULL
mc_ar <- function(o) { v_ <- s1o[olcut %in% o & is.finite(mcse) & mcse > 0, mcse]; if (!length(v_)) "–" else sprintf("%s–%s", f_d(min(v_), 3), f_d(max(v_), 3)) }
boot_ar <- s1o[olcut == "kapsama_yuzdelik_boot"]
boot_rep <- if (nrow(boot_ar)) sub("^.*\\(([0-9,]+) household-cluster replicates\\).*$", "\\1", boot_ar$aralik_turu[1]) else ""
mc_cumle <- sprintf(" Monte Carlo standard errors (MC SE) of the proportions: H3 rejection rate without interaction %s; H3 power %s; coverage, normal approximation %s; coverage, percentile bootstrap %s. The paired differences use the same repetitions in both scenarios; the MC SE of each difference is in parentheses.",
                    mc_ar("h3_yanlis"), mc_ar("h3_guc"), mc_ar("kapsama"), mc_ar("kapsama_yuzdelik_boot"))
kaps_cumle <- sprintf(" Coverage: share of repetitions in which the 95%% interval contains the true P90 − P10 difference. Normal approximation: estimate ± 1.96 × the household-cluster linearization standard error of the same repetition (model SE). Percentile bootstrap: 2.5th and 97.5th percentiles over %s household-cluster bootstrap replicates, the interval type of the main analysis, computed in the first %s repetitions for the three focal foods.",
                      boot_rep, nfmt(if (nrow(boot_ar)) boot_ar$tekrar[1] else 0))
e_cumle <- if (!is.null(s1_gd) && "icecek" %in% s1_gd$besin) sprintf(" Bias of E is in index units; relative bias of E is not informative for sugar-sweetened beverages, whose true E is %s.", f_d(s1_gd[besin == "icecek", E], 3)) else ""
et_cumle <- if (!is.null(s1_gd)) sprintf(" Meat, poultry or fish steepest: criterion of the analysis plan; in the data-generating process the steepest group is %s (true P90 − P10 %s pp, against %s pp for meat, poultry or fish), so this rate is close to zero by construction (at most %s) and the informative criterion is whether the true steepest group remains steepest.",
                                          tolower(BN(s1_gd[which.max(PD), besin])), f1(max(s1_gd$PD)), f1(s1_gd[besin == "et", PD]), f_d(max(s1o[olcut == "et_en_dik", deger]), 3)) else ""
d_gercek <- s1o[grepl("^h3_D_gercek_", olcut) & senaryo == "i"][, model := sub("^h3_D_gercek_", "", olcut)]
d_besin <- intersect(c("icecek", "tatli"), d_gercek$besin)
d_cumle <- if (length(d_besin)) eksi(sprintf(" Mean estimated D: average over repetitions of D from the fitted model with the income × maternal education interaction; true D (pp) without interaction and with the observed interaction: %s.",
                                             paste(vapply(d_besin, function(k) sprintf("%s %s and %s", tolower(BN(k)), f_d(d_gercek[besin == k & model == "TN", deger], 2), f_d(d_gercek[besin == k & model == "TE", deger], 2)), ""), collapse = "; "))) else
  " The estimated D of each repetition was not stored in this run; only the rejection rates are shown."
tablo_cikar(s14, ek_ad("s1", "s1_plasmode"), ek_bas("s1", "Plasmode simulation of income measurement: performance of the estimators under five measurement scenarios."),
            klasor = ek_kl, yatay = TRUE, grup_satir = grp, girinti = setdiff(seq_len(nrow(s14)), grp),
            notlar = c(sprintf("%s repetitions per scenario unless another number is given in the row label. The analyzed children, covariates, weights and household structure are held fixed; true income adds uniform noise to values that are multiples of 1,000 or 500 TL; outcomes are generated from the fitted G1 (or G1-E) models with a household random intercept whose SD is the Model 2 posterior median from MAIHDA. Because a household effect flattens the population gradient implied by marginal coefficients, all coefficients except the intercept were multiplied by a food-specific factor (%s; %s) and the intercept was set so that, after integrating over the household effect, the population prevalence and P90 − P10 difference equal the observed estimates; interaction models used the factor of the same food.%s The simulation therefore shows how much additional income measurement error would distort a gradient of the observed size; it does not correct the observed estimates. One standard normal household draw, scaled by each food's SD, enters all nine foods (perfectly correlated household tendencies). Within a repetition, all scenarios share the true incomes and household effects; measurement error and outcomes are drawn from different seeds. The model without interaction has a marginal education difference that is not zero (%s for sugar-sweetened beverages), so its rejection rate is a baseline rather than a nominal false-positive rate. Rounded scenarios round to the nearest 1,000 TL (minimum 1,000 TL).",
                               nfmt(tekrar_ana), s1_olcek_metin, POST_HOC, s1_dte_metin, s1_dtn_metin),
                       paste0("Proportions are shown with three decimals. Bias of P90 − P10 and of E: mean estimate minus true value.", kaps_cumle, e_cumle, et_cumle, mc_cumle, d_cumle,
                              " Percentile bootstrap coverage, bias of E, the paired differences", if (length(d_besin)) ", the mean estimated D" else "", " and the MC SE are ", POST_HOC, ".")))
} else message("S12 atlandı: Results/s1_olcutler.csv yok")

bolum("Duyarlılık (S13)")
if (file.exists(file.path(RES, "duyarlilik_tum.csv"))) {
du <- fread(file.path(RES, "duyarlilik_tum.csv"), colClasses = list(character = "analiz"))
an_no <- function(a) as.integer(sub("_.*$", "", a))
an_sira <- function(a) order(an_no(a), a)
soru_ek <- c("06" = "Alternative three-level maternal education",
             "08" = "Without children aged 7–23 months",
             "15" = "Only children with at least one daily response",
             "16" = "Adjusted for the number of daily responses in the other eight groups")
AN_SONUC_KOSUL <- c("15", "16")
an_soru <- function(a) {
  s_ <- du$soru[match(a, du$analiz)]
  s_[a %in% names(soru_ek)] <- soru_ek[a[a %in% names(soru_ek)]]
  sprintf("%d. %s", an_no(a), s_)
}
ana <- gb[model == "G1" & olcu == "PD"]
an <- unique(du[olcu == "PD", .(analiz)])
an <- an[an_sira(analiz)]
pd_sat <- list(c("Main analysis (G1, daily consumption)", vapply(BESIN, function(k) { r_ <- ana[besin == k]; ga(r_$tahmin, r_$alt, r_$ust) }, "")))
pd_satir <- function(a) c(an_soru(a), vapply(BESIN, function(k) { r_ <- du[analiz == a & besin == k & olcu == "PD"]; if (nrow(r_)) ga(r_$tahmin, r_$alt, r_$ust) else "" }, ""))
for (a in setdiff(an$analiz, AN_SONUC_KOSUL)) pd_sat[[length(pd_sat) + 1]] <- pd_satir(a)
a_sat <- list(c("P90 − P10 difference, pp", rep("", length(BESIN)))); a_grp <- 1L
for (r_ in pd_sat) a_sat[[length(a_sat) + 1]] <- r_
an_kosul <- intersect(an$analiz, AN_SONUC_KOSUL)
if (length(an_kosul)) {
  a_sat[[length(a_sat) + 1]] <- c("P90 − P10 difference, pp, conditional on the number of daily responses (outcome-related; not comparable with the main analysis)", rep("", length(BESIN))); a_grp <- c(a_grp, length(a_sat))
  for (a in an_kosul) a_sat[[length(a_sat) + 1]] <- pd_satir(a)
}
olcek_sat <- function(a, o, ad, d_) {
  z <- du[analiz == a & olcu == o]
  if (!nrow(z)) return(NULL)
  c(ad, vapply(BESIN, function(k) { r_ <- z[besin == k]; if (nrow(r_)) ga(r_$tahmin, r_$alt, r_$ust, d_) else "" }, ""))
}
ek_olcek <- list(
  list(bas = "Latent logit difference between income percentiles 90 and 10", satirlar = list(olcek_sat("02", "Latent logit difference", "2. Ordinal model (five frequency levels)", 2))),
  list(bas = "Standardized difference, pp: very easy or easy minus very difficult income adequacy", satirlar = list(olcek_sat("05", "Kolay−Çok zor", "5. Income difficulty as exposure", 2))),
  list(bas = "Erreygers-corrected concentration index (E)",
       satirlar = list(c("Main analysis, E", vapply(BESIN, function(k) { r_ <- ay[besin == k & olcu == "E"]; if (nrow(r_)) ga(r_$tahmin, r_$alt, r_$ust, 3) else "" }, "")),
                       olcek_sat("04", "E", "4. E under the square-root scale", 3),
                       olcek_sat("11", "E", "11. E with the income rank recomputed in each replicate", 3))))
for (e in ek_olcek) {
  ss_ <- Filter(Negate(is.null), e$satirlar)
  if (!length(ss_)) next
  a_sat[[length(a_sat) + 1]] <- c(e$bas, rep("", length(BESIN))); a_grp <- c(a_grp, length(a_sat))
  for (r_ in ss_) a_sat[[length(a_sat) + 1]] <- r_
}
s15 <- as.data.table(do.call(rbind, a_sat))
setnames(s15, c("Sensitivity analysis", unlist(E$besin_cok_kisa[BESIN])))
s15[] <- lapply(s15, eksi)

deff_oran <- NULL
deff_yol <- file.path(RES, "duyarlilik_deff_oran.csv")
if (file.exists(deff_yol)) {
  z <- fread(deff_yol)
  if (all(c("besin", "varyans_orani") %in% names(z)) && all(is.finite(z$varyans_orani))) {
    z <- z[order(match(besin, BESIN))]
    deff_oran <- list(aralik = range(z$varyans_orani),
                      metin = paste(sprintf("%s %s", tolower(unlist(E$besin_kisa)[match(z$besin, BESIN)]), f2(z$varyans_orani)), collapse = "; "),
                      kish = if ("kish_agirlik_deff" %in% names(z)) z$kish_agirlik_deff[1] else NA_real_,
                      R = if ("replikat" %in% names(z)) z$replikat[1] else NA)
  }
}

s16 <- NULL
if (file.exists(file.path(RES, "duyarlilik_testler.csv"))) {
dt_ <- fread(file.path(RES, "duyarlilik_testler.csv"), colClasses = list(character = "analiz"))
dt_ <- dt_[order(an_no(analiz), analiz, test, match(besin, BESIN))]
test_besin <- c(H1 = "All nine", H2 = E$besin_cok_kisa$icecek, H3 = E$besin_cok_kisa$icecek, H4 = E$besin_cok_kisa$et, H5 = E$besin_cok_kisa$baklagil)
s16 <- dt_[, .(Analysis = an_soru(analiz), Test = test, Food = fifelse(is.na(besin) | besin == "", unname(test_besin[test]), unlist(E$besin_cok_kisa)[match(besin, BESIN)]),
               Statistic = fifelse(is.na(istatistik), "", f2(istatistik)), df = fifelse(is.na(sd), "", as.character(sd)), p = pfmt(p),
               `Steepest (frequency)` = fifelse(is.na(en_dik) | en_dik == "", "", paste0(unlist(E$besin_cok_kisa)[match(en_dik, BESIN)], " (", vapply(en_dik_siklik, function(v) if (is.na(v)) "" else sira_f(v), ""), ")")),
               D = fifelse(is.na(D), "", ga(D, D_alt, D_ust)), sira_ = an_no(analiz))]
if (file.exists(file.path(RES, "duyarlilik_deff.csv"))) {
deff <- fread(file.path(RES, "duyarlilik_deff.csv"))
s16 <- rbind(s16, deff[deff > 1, .(Analysis = sprintf("10. Additional variance inflation ×%d", deff), Test = hipotez, Food = "", Statistic = "", df = "", p = pfmt(p_holm), `Steepest (frequency)` = "", D = "", sira_ = 10L)][, Food := unname(test_besin[Test])])
}
s16 <- s16[order(sira_)][, sira_ := NULL]
s16[duplicated(Analysis), Analysis := ""]
s16[] <- lapply(s16, eksi)
}

mb <- if (file.exists(file.path(RES, "maihda_duyarlilik_bayes.csv"))) fread(file.path(RES, "maihda_duyarlilik_bayes.csv")) else NULL
mo_yol <- file.path(RES, "maihda_duyarlilik_onsel_b.csv")
mo <- if (file.exists(mo_yol)) fread(mo_yol) else NULL
mo_genis <- "normal(0, 5)"; mo_ana <- "normal(0, 1.5)"
mo_h <- function(k, o, carp, d_) { if (is.null(mo)) return(""); r_ <- mo[besin == k & onsel_b == mo_genis & olcu == o]; if (!nrow(r_)) "" else formatC(carp * r_$tahmin[1], format = "f", digits = d_) }
ml <- if (file.exists(file.path(RES, "maihda_duyarlilik_lme4.csv"))) fread(file.path(RES, "maihda_duyarlilik_lme4.csv")) else NULL
s17 <- NULL
if (!is.null(ml)) {
  vk1 <- vk[olcu %in% c("VPC_u_M1", "PCV")]
  sat <- list()
  for (k in BESIN) {
    r_ <- ml[besin == k]
    sat[[length(sat) + 1]] <- c(BN(k), f2(100 * vk1[besin == k & olcu == "VPC_u_M1", tahmin]), f2(100 * r_$vpc_u_M1), formatC(100 * vk1[besin == k & olcu == "PCV", tahmin], format = "f", digits = 0),
                               formatC(100 * r_$pcv, format = "f", digits = 0),
                               if (!is.null(mb) && k %in% mb$besin) f2(100 * mb[besin == k & analiz == "b_agirlikli" & model == 1, vpc_u]) else "",
                               if (!is.null(mb) && k %in% mb$besin) f2(100 * mb[besin == k & analiz == "c_18tabaka" & model == 1, vpc_u]) else "",
                               if (!is.null(mb) && k %in% mb$besin) f2(100 * mb[besin == k & analiz == "d_oncel_2.5" & model == 1, vpc_u]) else "",
                               if (!is.null(mo)) c(mo_h(k, "PCV", 100, 0), mo_h(k, "max_abs_sapma_n20", 1, 2)))
  }
  s17 <- as.data.table(do.call(rbind, sat))
  s17[] <- lapply(s17, eksi)
}

bolum("Diğer duyarlılıklar (12, 14)")
o_ad <- c(E = "E", gelir = "Income contribution", egitim = "Maternal education contribution", yas = "Age contribution", cinsiyet = "Sex contribution",
          kompozisyon = "Household composition contribution", artik = "Residual")
d12 <- du[analiz == "12"]
s18c <- as.data.table(do.call(rbind, lapply(intersect(names(o_ad), unique(d12$olcu)), function(o) c(o_ad[[o]], vapply(BESIN, function(k) {
  r_ <- d12[olcu == o & besin == k]; if (nrow(r_)) ga(r_$tahmin, r_$alt, r_$ust, if (o == "cinsiyet") 4 else 3) else "" }, "")))))
s18c[] <- lapply(s18c, eksi)
d14 <- du[analiz == "14"]
op_hepsi <- function(e) op[esik == e & grup == "hepsi"]
s18d <- rbindlist(list(
  if (nrow(op_hepsi("olcut_alti_g"))) data.table(Analysis = "14. Updated-method threshold (T_{g})", Quantity = "Children below benchmark, %", Food = "All children",
                                                 Est = op_hepsi("olcut_alti_g")[, ga(tahmin, alt, ust)]),
  if (nrow(op_hepsi("olcut_alti_tufe"))) data.table(Analysis = "14. Threshold moved to October–December 2022 food prices", Quantity = "Children below benchmark, %", Food = "All children",
                                                    Est = op_hepsi("olcut_alti_tufe")[, ga(tahmin, alt, ust)]),
  d14[!grepl("^Share below", olcu), .(Analysis = paste0("14. ", soru), Quantity = paste0(olcu, " (%)"), Food = unlist(E$besin_cok_kisa)[match(besin, BESIN)], Est = ga(tahmin, alt, ust))]))
s18d[duplicated(Analysis), Analysis := ""]
s18d[] <- lapply(s18d, eksi)

bloklar <- list(list(baslik = "A. Estimates by food group (95% CI)", df = s15, grup = a_grp, girinti = setdiff(seq_len(nrow(s15)), a_grp)),
                if (!is.null(s16)) list(baslik = "B. Hypothesis tests", alt = c("Analysis", "Test", "Food group", "Statistic", "df", "p", "Steepest (rank frequency)", "D, pp (95% CI)"), df = s16),
                if (nrow(s18c)) list(baslik = "C. Decomposition with logit average marginal effects (analysis 12): E and accounting contributions (95% CI)",
                                     alt = c("Quantity", unlist(E$besin_cok_kisa[BESIN])), df = s18c),
                if (nrow(s18d)) list(baslik = "D. Affordability and targeting definitions (analysis 14)",
                                     alt = c("Analysis", "Quantity", "Food group", "Estimate (95% CI)"), df = s18d),
                if (!is.null(s17)) list(baslik = "E. Intersectional multilevel models (stratum share and PCV, Model 1 unless stated; %)",
                                        alt = c("Food group", "Main analysis, VPC_{u}", "(a) Without household effect, VPC_{u}", "Main analysis, PCV", "(a) Without household effect, PCV",
                                                "(b) Weighted fit, VPC_{u}", "(c) 18 strata, VPC_{u}", "(d) Wider prior for the stratum SD, VPC_{u}",
                                                if (!is.null(mo)) c("(e) Wider prior for the fixed effects, PCV", "(e) Wider prior for the fixed effects, largest absolute deviation, pp")), df = s17))
bloklar <- Filter(Negate(is.null), bloklar)
bb_ <- bloklari_birlestir(bloklar, names(s15))
deff_cumle <- if (!is.null(deff_oran)) sprintf(" For the weighted share consuming daily, the household-cluster bootstrap variance is %s times the variance under simple random sampling of children (%s); sampling weights alone give a Kish design effect of %s and household clustering accounts for the rest. The ×2 and ×3 rows therefore correspond to total variance ratios of about %s–%s and %s–%s.",
                                               paste0(f2(deff_oran$aralik[1]), "–", f2(deff_oran$aralik[2])), deff_oran$metin, f2(deff_oran$kish),
                                               f1(2 * deff_oran$aralik[1]), f1(2 * deff_oran$aralik[2]), f1(3 * deff_oran$aralik[1]), f1(3 * deff_oran$aralik[2])) else ""
an_max <- max(an_no(c(du$analiz, if (!is.null(s16)) dt_$analiz)), na.rm = TRUE)
tablo_cikar(bb_$df, ek_ad("duyarlilik", "duyarlilik"), ek_bas("duyarlilik", "Sensitivity analyses."),
            klasor = ek_kl, yatay = TRUE, orta = TRUE, grup_satir = bb_$grup, girinti = bb_$girinti, blok = bb_$blok,
            notlar = c(paste0("Each analysis answers one question (analyses 1–", an_max, "). Panel A: G1 P90 − P10 difference in percentage points; rows on other scales are grouped under their own headings and are not comparable with the P90 − P10 rows. Analysis 2, latent logit difference between income percentiles 90 and 10 from an ordinal model of the five frequency levels; analysis 5, standardized difference between very easy or easy and very difficult income adequacy; analysis 4, Erreygers index under the square-root equivalence scale next to the main-analysis index", if (any(du$analiz == "11" & du$olcu == "E")) "; analysis 11, Erreygers index with the income rank recomputed in each replicate" else "", ". 500 bootstrap replicates (analysis 11: 200).",
                              if (length(an_kosul)) paste0(" Analyses 15 and 16 (", POST_HOC, ") condition on a quantity built from the nine responses themselves: analysis 15 keeps only children with at least one daily response in the nine groups; analysis 16 adds the number of daily responses in the other eight groups (0–8, categorical) as a covariate. They describe the income difference among children with a similar overall level of daily responses, so they are grouped under their own heading and are not estimates of the population gradient.") else ""),
                       paste0("Panel B: H1, Wald test of equal P90 − P10 differences with the steepest group and its bootstrap rank frequency; H2, larger one-sided p of the intersection–union test; H3, Wald test of the income × maternal education interaction and D; df, degrees of freedom; analysis 6 uses primary or less, lower- or upper-secondary and tertiary education and tests the two income-spline × education blocks jointly (6 df). Analysis 10: Holm-adjusted p of the five primary tests when the household-cluster bootstrap variance is multiplied by a further 2 or 3 (standard errors × √2 or √3; assumed values, not estimates).", deff_cumle,
                              if (!is.null(s16) && any(dt_$analiz == "11")) " Analysis 11: tests with the covariance of 200 replicates in which the income rank, and hence the income percentiles, are recomputed in each replicate." else "",
                              if (!is.null(s16) && any(dt_$analiz %in% AN_SONUC_KOSUL & dt_$test == "H3")) " Analyses 15 and 16: H3 and D for each of the nine food groups (income spline × two-level maternal education); unadjusted p values." else ""),
                       "Panel C: analysis 12 is approximate; the residual absorbs the approximation error. Sex contributions are shown with four decimals.",
                       "Panel D: children below benchmark, children in households below the benchmark (%), that is, children living in households with reported income below the healthy-diet affordability benchmark, under alternative thresholds (intervals from the 2,000 main bootstrap replicates, as in the affordability table); share reached (%) when the targeting outcome is defined as not daily (500 replicates).",
                       if (!is.null(s17)) paste0("Panel E: (a) two-level model without the household effect (lme4), all nine foods; (b) weighted pseudo-posterior fit; (c) 18 strata with income tertiles; (d) half-Student-t(3, 0, 2.5) prior for the stratum SD; (b)–(d) in the three focal foods; posterior medians.",
                                                if (!is.null(mo)) {
                                                  mo_k <- intersect(BESIN, unique(mo$besin))
                                                  mo_a <- function(k, o, carp, d_) formatC(carp * mo[besin == k & onsel_b == mo_ana & olcu == o, tahmin][1], format = "f", digits = d_)
                                                  sprintf(" (e) normal(0, 5) instead of normal(0, 1.5) prior for the Model 2 fixed effects in %s (%s); only Model 2 was refitted and Model 1 was kept with the normal(0, 1.5) prior of the main analysis, so PCV compares the refitted Model 2 with the main-analysis Model 1 (main analysis: %s). Largest absolute deviation: largest absolute deviation from the additive expectation over strata with at least 20 children (main analysis: %s). The five variants (a)–(e) are the MAIHDA sensitivity analyses.",
                                                          paste(tolower(sub(" \\(.*\\)$", "", vapply(mo_k, BN, ""))), collapse = " and "), POST_HOC,
                                                          paste(sprintf("%s, %s", tolower(sub(" \\(.*\\)$", "", vapply(mo_k, BN, ""))), vapply(mo_k, function(k) mo_a(k, "PCV", 100, 0), "")), collapse = "; "),
                                                          paste(sprintf("%s, %s", tolower(sub(" \\(.*\\)$", "", vapply(mo_k, BN, ""))), vapply(mo_k, function(k) mo_a(k, "max_abs_sapma_n20", 1, 2), "")), collapse = "; "))
                                                }) else character(0)))
} else message("S13 atlandı: Results/duyarlilik_tum.csv yok")

bolum("Uzlaştırma (S14)")
uz <- fread(file.path(SUPP, "uzlastirma_celik_kecili.csv"))
ses_ad <- c(es_gelir_sira = "Equivalized income rank (Q1 vs Q5)", ham_gelir = "Raw household income (Q1 vs Q5)", anne_egitimi = "Maternal education (lower vs higher)")
s18 <- uz[, .(Weighting = fifelse(agirlik == "agirlikli", "Weighted", "Unweighted"), `SES measure` = ses_ad[ses],
              Threshold = fifelse(esik == "gun", "Daily", "Several times a week or more"),
              Adjustment = fifelse(duzeltme == "karsilikli", "Mutual (income and education)", "Age and sex"),
              w_ = agirlik == "agirlikli", s_ = match(ses, names(ses_ad)), e_ = esik != "gun", a_ = duzeltme == "karsilikli",
              besin, deger = ga(tahmin, alt, ust))]
s18 <- dcast(s18, w_ + s_ + e_ + a_ + Weighting + `SES measure` + Threshold + Adjustment ~ besin, value.var = "deger")
setorder(s18, w_, s_, e_, a_)
s18[, c("w_", "s_", "e_", "a_") := NULL]
uz_besin <- intersect(KEYFI, names(s18))
setcolorder(s18, c("Weighting", "SES measure", "Threshold", "Adjustment", uz_besin))
setnames(s18, uz_besin, unlist(E$besin_kisa[uz_besin]))
s18[] <- lapply(s18, eksi)
tablo_cikar(s18, ek_ad("uzlastirma", "uzlastirma"), ek_bas("uzlastirma", "Reconciliation with the previous analysis of the same survey: lower-minus-higher socioeconomic difference in consumption of discretionary foods (pp, 95% CI) under alternative analytic choices."),
            klasor = ek_kl, yatay = TRUE, orta = TRUE,
            notlar = c(sprintf("Positive values: consumption more frequent among children of lower socioeconomic position. Rows are the %d combinations of four analytic choices, ordered by weighting, socioeconomic measure, consumption threshold and adjustment. Standardized differences from logistic models with an age spline and sex; 500 bootstrap replicates. The previous analysis (Keçili, 2025) used n = 11,802 children aged 0–17 years, binary logistic models and categorical socioeconomic status; this analysis uses 14,347 children aged 7 months to 17 years.", nrow(s18))))

bolum("Tanılar (S15)")
lin <- fread(file.path(DEN, "spline_dogrusallik_wald.csv")); kal <- fread(file.path(DEN, "kalibrasyon_ondalik.csv"))
mad <- if (file.exists(file.path(DEN, "maihda_ulusal_temsil_mad.csv"))) fread(file.path(DEN, "maihda_ulusal_temsil_mad.csv")) else NULL
x <- sinif_bloklu(function(k) c(BN(k), pfmt(lin[besin == k, p]), f2(100 * max(abs(kal[besin == k, gozlenen - tahmin]))),
                                if (!is.null(mad)) f2(mad[besin == k, mad_dogrudan]) else "", if (!is.null(mad)) f2(mad[besin == k, mad_gozlenen]) else "",
                                if (exists("yk_")) sprintf("%.3f", max(yk_[besin == k, max_rhat])) else "", if (exists("yk_")) as.character(max(yk_[besin == k, iraksak])) else "",
                                if (exists("yk_")) sprintf("%s / %s", nfmt(round(min(yk_[besin == k, min_ess_bulk]))), nfmt(round(min(yk_[besin == k, min_ess_tail])))) else "",
                                if (exists("ess_tabaka_var") && ess_tabaka_var) sprintf("%s / %s", nfmt(round(min(yk_[besin == k, min_ess_bulk_tabaka]))), nfmt(round(min(yk_[besin == k, min_ess_tail_tabaka])))) else ""))
setnames(x$df, c("Food group", "Linear vs spline, Wald p", "Max calibration error, pp", "MAIHDA vs direct weighted, MAD (pp)", "MAIHDA vs unweighted observed, MAD (pp)", "Max R̂", "Divergent transitions",
                 "Min bulk / tail ESS, fixed effects and SDs", "Min bulk / tail ESS, stratum effects"))
tani_bloklar <- list(list(baslik = "A. Diagnostics by food group", df = x$df, grup = x$grup, girinti = x$girinti))
oo_yol <- file.path(DEN, "maihda_oncel_ongoru_et.csv")
oo_not <- character(0)
if (file.exists(oo_yol)) {
  oo <- fread(oo_yol)
  q_ <- function(v) sprintf("%s (%s, %s)", f1(100 * median(v)), f1(100 * quantile(v, 0.025)), f1(100 * quantile(v, 0.975)))
  gozl_et <- 100 * mean(dd0$gun_et)
  vpc_post <- vk[besin == "et" & olcu == "VPC_u_M1"]
  oo_df <- data.table(a = c("Mean predicted probability of daily consumption (%)", "Stratum share of latent variance, VPC_{u} (%)"),
                      b = c(q_(oo$ort), q_(oo$vpc)),
                      c = c(sprintf("%s (observed, unweighted)", f1(gozl_et)), sprintf("%s (%s, %s) (posterior, Model 1)", f1(100 * vpc_post$tahmin), f1(100 * vpc_post$alt), f1(100 * vpc_post$ust))))
  tani_bloklar[[2]] <- list(baslik = sprintf("B. Prior predictive check, Model 1 priors (%s; %d draws from the priors only)", tolower(BN("et")), nrow(oo)),
                            alt = c("Quantity", "Prior predictive median (95% interval)", "Value in the data or posterior", "", "", "", ""), df = oo_df, girinti = seq_len(nrow(oo_df)))
  oo_not <- paste0("Panel B (", POST_HOC, "): probabilities and VPC_{u} simulated from the Model 1 priors without the data (mean over children of the predicted probability in each draw); median and 95% prior predictive interval (2.5th and 97.5th percentiles of the draws).")
}
ppc_yol <- file.path(RES, "maihda_ppc.csv")
ppc_not <- character(0)
if (file.exists(ppc_yol)) {
  pp <- fread(ppc_yol)
  stopifnot(all(c("besin", "model", "ppc", "cekilis", "n_tabaka_n20", "n_tabaka_n20_alti_haric", "n_aralikta", "ort_mutlak_fark_pp", "en_buyuk_mutlak_fark_pp",
                  "en_kucuk_ppp", "en_buyuk_ppp", "toplam_gozlenen", "toplam_ppp", "agirlikli") %in% names(pp)),
            setequal(unique(pp$ppc), c("kosullu", "yeni_hane")), !any(pp$agirlikli))
  ppc_h <- function(r_) c(sprintf("%d/%d", r_$n_aralikta, r_$n_tabaka_n20), sprintf("%s / %s", f2(r_$ort_mutlak_fark_pp), f2(r_$en_buyuk_mutlak_fark_pp)),
                          sprintf("%s–%s", f2(r_$en_kucuk_ppp), f2(r_$en_buyuk_ppp)))
  ppc_sat <- list()
  for (k in intersect(BESIN, pp$besin)) for (m in sort(unique(pp[besin == k, model]))) {
    rk <- pp[besin == k & model == m & ppc == "kosullu"]; ry <- pp[besin == k & model == m & ppc == "yeni_hane"]
    if (nrow(rk) != 1 || nrow(ry) != 1) next
    ppc_sat[[length(ppc_sat) + 1]] <- c(if (m == min(pp[besin == k, model])) BN(k) else "", sprintf("Model %d", m), ppc_h(rk), ppc_h(ry),
                                        sprintf("%s (%s / %s)", f1(rk$toplam_gozlenen), f2(rk$toplam_ppp), f2(ry$toplam_ppp)))
  }
  ppc_df <- as.data.table(do.call(rbind, ppc_sat))
  tani_bloklar[[length(tani_bloklar) + 1]] <- list(
    baslik = sprintf("%s. Posterior predictive check, unweighted (%d posterior draws; strata with n ≥ 20)", LETTERS[length(tani_bloklar) + 1], pp$cekilis[1]),
    alt_ust = c("", "", rep("Fitted household effects (in-sample households)", 3), rep("New household effects", 3), ""),
    alt = c("Food group", "Model", "Strata within 95% PI", "Mean / largest |O − P|, pp", "Stratum ppp, range", "Strata within 95% PI", "Mean / largest |O − P|, pp", "Stratum ppp, range",
            "Overall daily share, % (ppp, fitted / new)"),
    df = ppc_df)
  n_haric <- unique(pp$n_tabaka_n20_alti_haric); n_tab <- unique(pp$n_tabaka_n20)
  ppc_not <- sprintf("Panel %s (%s): replicated outcomes drawn from the posterior predictive distribution of the main MAIHDA Models 1 and 2 (unweighted fits) at %d equally spaced posterior draws; fitted household effects, the households' own estimated random intercepts; new household effects, intercepts drawn from N(0, σ²_{v}) for new households and shared by siblings, so that the check also covers the household variance. For each stratum the unweighted observed share of children consuming the food daily (O) is compared with the median (P) and 95%% posterior predictive interval (PI) of the replicated share; ppp, posterior predictive p value, the share of draws in which the replicated share is at least the observed share (values near 0 or 1 indicate misfit). %s strata with n ≥ 20 are shown; the %s with n < 20 are excluded. Overall daily share: unweighted observed share of all analyzed children, with the ppp of the replicated overall share. Unweighted, like the MAIHDA fits; not comparable with the weighted estimates of the main analysis.",
                     LETTERS[length(tani_bloklar)], POST_HOC, pp$cekilis[1], if (length(n_tab) == 1) as.character(n_tab) else paste(range(n_tab), collapse = "–"),
                     if (length(n_haric) == 1) (if (exists("sayi_soz")) sayi_soz(n_haric) else nfmt(n_haric)) else paste(range(n_haric), collapse = "–"))
}
tb_bb <- bloklari_birlestir(tani_bloklar, names(x$df))
tablo_cikar(tb_bb$df, ek_ad("tani", "tanilar"), ek_bas("tani", "Model diagnostics."), klasor = ek_kl, yatay = TRUE, grup_satir = tb_bb$grup, girinti = tb_bb$girinti, blok = tb_bb$blok, blok_ust = tb_bb$blok_ust,
            notlar = c("Panel A: linear vs spline, Wald test of the departure of the G1 income spline from linearity (3 df); the spline was kept regardless. Calibration: largest absolute difference between weighted observed and predicted proportions across income deciles (Figure S2b). MAD: mean absolute difference between the MAIHDA Model 1 stratum proportion (children's own ages) and the survey-weighted direct or unweighted observed proportion, strata with n ≥ 20 (Figure S2c). Max R̂, divergent transitions and ESS: main MAIHDA Models 1 and 2 of each food (smallest effective sample sizes over both models); fixed effects and SDs, the population-level coefficients and the standard deviations of the random intercepts; stratum effects, the 30 stratum random effects, from the existing draws.",
                       oo_not, ppc_not))

bolum("Yazılım (S16)")
py_ort <- file.path(RES, "python_ortam.txt")
py_sat <- if (file.exists(py_ort)) readLines(py_ort, warn = FALSE, encoding = "UTF-8") else tryCatch(suppressWarnings(system2(py, c("-I", shQuote(normalizePath("Codes/python_ortam.py"))), stdout = TRUE)), error = function(e) character(0))
py_surum <- function(desen) { s_ <- grep(desen, py_sat, value = TRUE)[1]; if (is.na(s_)) "" else sub("^\\S+ ([0-9][0-9.]*).*$", "\\1", s_) }
yaz <- data.table(Software = c("R", "survey", "splines", "brms", "cmdstanr", "CmdStan", "posterior", "lme4", "WeightedROC", "MASS", "data.table", "flextable", "Python", "matplotlib"),
                  Version = c(paste(R.version$major, R.version$minor, sep = "."), packageDescription("survey")$Version, packageDescription("splines")$Version,
                              packageDescription("brms")$Version, packageDescription("cmdstanr")$Version, tryCatch(as.character(cmdstanr::cmdstan_version()), error = function(e) ""),
                              packageDescription("posterior")$Version, packageDescription("lme4")$Version, packageDescription("WeightedROC")$Version,
                              packageDescription("MASS")$Version, packageDescription("data.table")$Version, packageDescription("flextable")$Version, py_surum("^Python "), py_surum("^matplotlib ")),
                  Role = c("Analysis environment", "Survey design and bootstrap replicate weights", "Natural splines", "Bayesian multilevel models (MAIHDA)", "Interface to CmdStan",
                           "Sampling", "Posterior summaries", "Two-level sensitivity models and simulation", "Weighted AUC", "Ordinal models", "Data handling (auxiliary)",
                           "Tables (auxiliary)", "Figures", "Figures"))
SAB <- readRDS(file.path(ONB, "sabitler_kullanilan.rds"))
ay_en <- c("January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December")
tarih_en <- function(x) { t_ <- as.Date(x); sprintf("%d %s %s", as.integer(format(t_, "%d")), ay_en[as.integer(format(t_, "%m"))], format(t_, "%Y")) }
dis <- data.table(a = c("Cost of a healthy diet, Türkiye 2022", "Cost of a healthy diet in local currency, 2022 (check)", "PPP conversion factor, private consumption, 2022",
                        "Upper-middle-income poverty line", "Non-food share of basic needs", "Food and non-alcoholic beverages CPI, 2022"),
                  b = c(sprintf("%s PPP$ per person per day", formatC(SAB$cohd_ppp, format = "f", digits = 2)), sprintf("%s TL per person per day", formatC(SAB$cohd_lcu_birincil, format = "f", digits = 2)),
                        sprintf("%s TL per international $", formatC(SAB$ppp, format = "f", digits = 5)), sprintf("%s $ per person per day (2021 PPP)", formatC(SAB$yoksulluk, format = "f", digits = 2)),
                        sprintf("%s%%", formatC(100 * SAB$gida_disi, format = "f", digits = 0)), sprintf("October–December mean / annual mean = %s", formatC(SAB$tufe_oran, format = "f", digits = 4))),
                  c = c("World Bank, Food Prices for Nutrition DataHub 5.0, series CoHD_PPP (last updated 21 July 2026)", "World Bank, Food Prices for Nutrition DataHub 5.0, series CoHD_LCU",
                        "World Bank, World Development Indicators, PA.NUS.PRVT.PP (last updated 11 November 2026)", "World Bank, June 2025 global poverty update",
                        "Bai et al. 2024, FAO Agricultural Development Economics Working Paper", "OECD, DF_PRICES_ALL, national consumer price index (TurkStat source), monthly index"))
yz_bb <- bloklari_birlestir(list(
  list(baslik = "A. Software and packages", df = yaz),
  list(baslik = sprintf("B. External data sources (retrieved %s)", tarih_en(SAB$indirme_tarihi)), alt = c("Quantity", "Value used", "Source"), df = dis)), names(yaz))
tablo_cikar(yz_bb$df, ek_ad("yazilim", "yazilim"), ek_bas("yazilim", "Software, packages and external data sources."), klasor = ek_kl, orta = FALSE, grup_satir = yz_bb$grup, blok = yz_bb$blok,
            notlar = c("Panel A: the full R session information, the Python environment and the package citations are provided with the analysis code. Fonts: Sofia Sans (SIL Open Font License 1.1); color maps: Scientific Colour Maps 8 (Crameri 2023).",
                       sprintf("Panel B: the cost of a healthy diet in TL used in the analysis is %s × %s = %s TL per person per day; the series in local currency (%s TL) differs by %s%% and was used only as a check. All sources are publicly available aggregate data.",
                               formatC(SAB$cohd_ppp, format = "f", digits = 2), formatC(SAB$ppp, format = "f", digits = 5), formatC(SAB$cohd_tl, format = "f", digits = 3), formatC(SAB$cohd_lcu_birincil, format = "f", digits = 2), formatC(100 * abs(SAB$cohd_lcu_birincil / SAB$cohd_tl - 1), format = "f", digits = 2))))

bolum("Desenler (S17)")
if (file.exists(file.path(RES, "desen_paylari.csv"))) {
  ds <- fread(file.path(RES, "desen_paylari.csv"))
  ds_ad <- c(hicbiri = "Neither", yalniz_mv = "Fruit or vegetables without a discretionary food", yalniz_keyfi = "A discretionary food without fruit or vegetables", ikisi = "Both")
  ds_ad_ve <- replace(ds_ad, c("yalniz_mv", "yalniz_keyfi"), c("Fruit and vegetables without a discretionary food", "A discretionary food without both fruit and vegetables"))
  ds_sut <- c("Pattern of daily consumption", unlist(E$gelir_q5[as.character(1:5)], use.names = FALSE), "Difference, Q5 − Q1 (pp)")
  ds_sifir <- function(n) sprintf("0.0 (0/%s)", dort_basamak(nfmt(n)))
  ds_sn <- unique(ds[son != "fark" & tahmin == 0, n])
  ds_satir <- function(tn, ys) {
    z <- ds[tanim == tn & yas == ys]
    h <- function(dn, sn) { r_ <- z[desen == dn & son == sn]; if (!nrow(r_) || is.na(r_$tahmin)) "–" else if (sn != "fark" && r_$tahmin == 0) ds_sifir(r_$n) else ga(r_$tahmin, r_$alt, r_$ust) }
    ad_ <- if (tn == "mv_ve") ds_ad_ve else ds_ad
    n_ <- z[desen == "hicbiri" & son != "fark"][order(son)]$n
    m <- rbind(do.call(rbind, lapply(names(ds_ad), function(dn) c(ad_[[dn]], vapply(c(paste0("q", 1:5), "fark"), function(sn) h(dn, sn), "")))), c("Children, n", nfmt(n_), ""))
    as.data.table(m)
  }
  ds_c <- rbind(as.data.table(t(c(E$yas_katman[["1"]], rep("", 6)))), ds_satir("mv_veya", "ay7_23"), as.data.table(t(c("2–17 years (age-standardized)", rep("", 6)))), ds_satir("mv_veya", "yil2_17"), use.names = FALSE)
  ds_a <- ds_satir("mv_veya", "tum"); ds_b <- ds_satir("mv_ve", "tum")
  for (x_ in list(ds_a, ds_b, ds_c)) for (j_ in names(x_)) set(x_, j = j_, value = eksi(x_[[j_]]))
  ds_bb <- bloklari_birlestir(list(
    list(baslik = "A. Fruit or vegetables daily, all ages (age-standardized)", df = ds_a, girinti = 1:5),
    list(baslik = "B. Fruit and vegetables daily, all ages (age-standardized)", df = ds_b, girinti = 1:5),
    list(baslik = "C. Fruit or vegetables daily, by age", df = ds_c, grup = c(1L, 7L), girinti = c(2:6, 8:12))), ds_sut)
  tablo_cikar(ds_bb$df, ek_ad("desen", "desenler"), ek_bas("desen", "Age-standardized daily consumption patterns of fruit or vegetables and discretionary foods by income quintile."),
              klasor = ek_kl, yatay = TRUE, grup_satir = ds_bb$grup, girinti = ds_bb$girinti,
              notlar = paste0("Shares are weighted percentages; in Panels A and B they are directly standardized to the age-group distribution of all analyzed children, in Panel C the 7–23-month group is not standardized and the 2–17-year group is standardized to its own age-group distribution. Within each quintile the four patterns sum to 100%. Q1–Q5, weighted fractional-rank quintiles of equivalized household income; difference, Q5 minus Q1 in percentage points; CI, 95% percentile bootstrap confidence interval from 2000 household-cluster bootstrap replicates; n, unweighted number of children. Fruit or vegetables daily: fruit, vegetables or both eaten every day (Panel B: both). Discretionary food daily: sweets, salty snacks or sugar-sweetened beverages consumed every day. ",
                              if (length(ds_sn)) paste0(paste(ds_sifir(ds_sn), collapse = "; "), ": no child in the cell showed the pattern; because the percentile bootstrap cannot give an informative confidence interval for a share of zero, the count is shown instead. ") else "",
                              "Added during peer review (post hoc)."))
}

sayfa_sira <- function(ad) {
  if (grepl("^Table[0-9]", ad)) return(as.numeric(sub("^Table([0-9]+).*", "\\1", ad)) / 10)
  as.numeric(sub("^TableS([0-9]+).*", "\\1", ad))
}
worksheetOrder(wb) <- order(vapply(names(wb), function(ad) unname(sayfa_sira(ad)), 0))
saveWorkbook(wb, file.path(RES, "tablolar_tumu.xlsx"), overwrite = TRUE)
system2(py, c("-I", shQuote(normalizePath("Codes/xlsx_simge.py")), shQuote(normalizePath(file.path(RES, "tablolar_tumu.xlsx")))))
