bolum("sayilar.json: duyarlılık, sabitler, kapı, tanılar ve ek bloklar (kaynak CSV'lerden)")

anahtar_temiz <- function(x) gsub("^_|_$", "", gsub("_+", "_", gsub("[^A-Za-z0-9]+", "_", chartr("ıİşŞğĞüÜöÖçÇ", "iIsSgGuUoOcC", x))))
EKLENEN <- new.env(); EKLENEN$k <- character()
ekle <- function(anahtar, deger, alt = NA_real_, ust = NA_real_, tur = NA, agirlikli = NA, aciklama = NA) {
  if (length(deger) != 1 || is.na(deger)) return(invisible(NULL))
  anahtar <- anahtar_temiz(anahtar)
  if (anahtar %in% EKLENEN$k) stop("10c: yinelenen anahtar ", anahtar)
  EKLENEN$k <- c(EKLENEN$k, anahtar)
  ar <- if (is.finite(alt) && is.finite(ust)) c(alt, ust) else NULL
  sayi_ekle(anahtar, deger, ar, if (is.null(ar)) NA else tur, agirlikli, aciklama)
}
oku <- function(...) { f <- file.path(...); if (file.exists(f)) fread(f, encoding = "UTF-8") else { message("10c: dosya yok, atlandı: ", sub(kok, "<proje>", f, fixed = TRUE)); NULL } }
sayi_sil(c("p3_L", "p3_U", "p3_Lp", "p3_Up", "duy_14_pay_Tg_hepsi", "duy_14_pay_tufe_hepsi", "p1_emzirme_devam_u3_icecek"))

bolum("10c: duyarlılık analizleri")
OLCU_KOD <- function(analiz, olcu, soru) {
  fcase(olcu == "PD", "PD", olcu == "E", "E", olcu == "Kolay−Çok zor", "kolay_eksi_cok_zor", olcu == "Latent logit difference", "latent_fark",
        analiz == "12", paste0("ays_", olcu),
        olcu == "Share reached, bottom 40% by income", "ulasilan_gelir_alt40",
        olcu == "Share reached, benchmark rule", "ulasilan_olcut", default = olcu)
}
dt <- oku(RES, "duyarlilik_tum.csv")
if (!is.null(dt)) {
  dt[, kod := OLCU_KOD(analiz, olcu, soru)]
  for (i in seq_len(nrow(dt))) ekle(paste("duy", dt$analiz[i], dt$kod[i], dt$besin[i], sep = "_"), dt$tahmin[i], dt$alt[i], dt$ust[i], "bootstrap", TRUE,
                                    paste0(dt$soru[i], "; ", dt$olcu[i], "; n = ", dt$n[i], "; 95% bootstrap CI (", if (dt$analiz[i] == "11") "200" else "500", " replicates)"))
}
tt <- oku(RES, "duyarlilik_testler.csv")
if (!is.null(tt)) {
  if (!"besin" %in% names(tt)) tt[, besin := NA_character_]
  tt[test %in% c("H2", "H3") & (is.na(besin) | besin == ""), besin := "icecek"]
  tt[is.na(besin), besin := ""]
  for (i in seq_len(nrow(tt))) {
    on <- paste("duy", tt$analiz[i], tt$test[i], tt$besin[i], sep = "_")
    for (s in intersect(c("istatistik", "sd", "p", "en_dik_siklik", "A", "B"), names(tt)))
      ekle(paste(on, s, sep = "_"), tt[[s]][i], agirlikli = TRUE, aciklama = paste0("duyarlilik_testler.csv: ", tt$test[i], " ", s))
    if ("en_dik" %in% names(tt) && !is.na(tt$en_dik[i]) && nzchar(tt$en_dik[i])) ekle(paste(on, "en_dik", sep = "_"), tt$en_dik[i], agirlikli = TRUE)
    if ("D" %in% names(tt)) ekle(paste(on, "D", sep = "_"), tt$D[i], tt$D_alt[i], tt$D_ust[i], "bootstrap", TRUE,
                                 "D = PD(U'-L') lower minus higher maternal education (pp)")
  }
}
df_ <- oku(RES, "duyarlilik_deff.csv")
if (!is.null(df_)) for (i in seq_len(nrow(df_))) for (s in intersect(c("p", "p_holm", "p_iki_yanli_esdeger", "p_holm_iki_yanli"), names(df_)))
  ekle(paste0("duy_10_ek_varyans_x", df_$deff[i], "_", df_$hipotez[i], "_", s), df_[[s]][i], agirlikli = TRUE,
       aciklama = if ("etiket" %in% names(df_)) df_$etiket[i] else paste("deff", df_$deff[i]))
do_ <- oku(RES, "duyarlilik_deff_oran.csv")
if (!is.null(do_)) for (i in seq_len(nrow(do_))) {
  ekle(paste0("duy_10_bootstrap_bro_varyans_orani_", do_$besin[i]), do_$varyans_orani[i], agirlikli = TRUE,
       aciklama = "Household-cluster bootstrap variance (2,000 replicates) of the weighted daily share divided by p(1-p)/n (simple random sampling)")
  ekle(paste0("duy_10_kumelenme_orani_", do_$besin[i]), do_$kumelenme_orani[i], agirlikli = TRUE, aciklama = "variance ratio divided by Kish weighting design effect")
}
if (!is.null(do_)) ekle("duy_10_kish_agirlik_deff", do_$kish_agirlik_deff[1], agirlikli = TRUE, aciklama = "n * sum(w^2) / (sum w)^2, child weights")
mb <- oku(RES, "maihda_duyarlilik_bayes.csv")
if (!is.null(mb)) for (i in seq_len(nrow(mb))) for (s in c("vpc_u", "su", "sv", "pcv"))
  ekle(paste("duy_13", mb$analiz[i], mb$besin[i], paste0("M", mb$model[i]), s, sep = "_"), mb[[s]][i], agirlikli = mb$analiz[i] == "b_agirlikli",
       aciklama = "posterior median (su, sv: variances on the latent logit scale); PCV from medians; b_agirlikli = weighted pseudo-posterior fit, others unweighted")
ml <- oku(RES, "maihda_duyarlilik_lme4.csv")
if (!is.null(ml)) for (i in seq_len(nrow(ml))) for (s in setdiff(names(ml), c("analiz", "besin")))
  ekle(paste("duy_13", ml$analiz[i], ml$besin[i], s, sep = "_"), ml[[s]][i], agirlikli = FALSE,
       aciklama = "lme4 (unweighted; maximum likelihood point estimate); capraz_ = crossed strata and households with nAGQ = 0")
uz <- oku(SUPP, "uzlastirma_celik_kecili.csv")
if (!is.null(uz)) for (i in seq_len(nrow(uz)))
  ekle(paste("duy_uz", uz$agirlik[i], uz$ses[i], uz$esik[i], uz$duzeltme[i], uz$besin[i], sep = "_"), uz$tahmin[i], uz$alt[i], uz$ust[i], "bootstrap",
       uz$agirlik[i] == "agirlikli", paste0("lower minus higher SES, standardized (pp); 500 replicates; ", uz$yon[i]))

bolum("10c: dış sabitler ve kapı")
sab_dosya <- file.path(VERI, "dis_veri", "sabitler.json")
if (file.exists(sab_dosya)) {
  sj <- fromJSON(sab_dosya)
  for (nm in names(sj)) ekle(paste0("p3_sab_", nm), sj[[nm]], agirlikli = NA, aciklama = "dis_veri/sabitler.json")
}
dk <- oku(RES, "dogrulama_kontrolleri.csv")
if (!is.null(dk)) for (i in seq_len(nrow(dk))) {
  b_ <- dk$bulunan[i]; bn <- suppressWarnings(as.numeric(b_))
  ekle(sprintf("kapi_k%02d", i), if (is.finite(bn)) bn else as.character(b_), agirlikli = grepl("Ağırlıklı", dk$kontrol[i]),
       aciklama = paste0(dk$kontrol[i], " | expected: ", dk$beklenen[i], " | holds: ", dk$tutuyor[i], if (!is.na(dk$not[i]) && nzchar(dk$not[i])) paste0(" | ", dk$not[i]) else ""))
}

bolum("10c: model tanıları")
x <- oku(DEN, "spline_dogrusallik_wald.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) for (s in c("W", "sd", "p")) ekle(paste0("p1_tani_dogrusallik_", s, "_", x$besin[i]), x[[s]][i], agirlikli = TRUE,
                                                                         aciklama = "Wald test of departure from linearity of the G1 income spline (replicate covariance)")
x <- oku(DEN, "kalibrasyon_ondalik.csv")
if (!is.null(x)) {
  k_ <- x[, .(fark = max(abs(100 * (gozlenen - tahmin)))), by = besin]
  for (i in seq_len(nrow(k_))) ekle(paste0("p1_tani_kalibrasyon_max_fark_", k_$besin[i]), k_$fark[i], agirlikli = TRUE,
                                    aciklama = "largest absolute weighted observed minus predicted daily share over income deciles (pp)")
}
x <- oku(DEN, "h4_6_23ay_olay.csv")
if (!is.null(x)) for (k in BESIN) ekle(paste0("p1_tani_6_23ay_gunluk_n_", k), x[[paste0("gun_", k)]][1], agirlikli = FALSE, aciklama = "children aged 6-23 months consuming daily (unweighted)")
x <- oku(DEN, "yuzey_hucre_n.csv")
if (!is.null(x)) for (s in c("gizle", "isaretle", "tam")) ekle(paste0("p1_tani_yuzey_hucre_", s, "_n"), sum(x$durum == s), agirlikli = FALSE,
                                                              aciklama = "age-year x income-decile cells: gizle n < 20, isaretle 20-50")
x <- oku(DEN, "seyrek_uclar.csv")
if (!is.null(x)) {
  ekle("p1_tani_seyrek_en_kucuk_n", min(x$n), agirlikli = FALSE, aciklama = "food x income decile x education cells")
  ekle("p1_tani_seyrek_en_kucuk_olay", min(x$olay), agirlikli = FALSE, aciklama = "food x income decile x education cells")
}
x <- oku(DEN, "maihda_ulusal_temsil_mad.csv")
if (!is.null(x)) {
  for (i in seq_len(nrow(x))) for (s in c("mad_gozlenen", "mad_dogrudan"))
    ekle(paste0("p3_maihda_ulusal_", s, "_", x$besin[i]), x[[s]][i], agirlikli = s == "mad_dogrudan",
         aciklama = "mean absolute difference between model-based stratum proportion and unweighted observed (gozlenen) or weighted direct (dogrudan) proportion, strata n >= 20 (pp)")
  for (s in c("mad_gozlenen", "mad_dogrudan")) {
    ekle(paste0("p3_maihda_ulusal_", s, "_en_kucuk"), min(x[[s]]), agirlikli = s == "mad_dogrudan")
    ekle(paste0("p3_maihda_ulusal_", s, "_en_buyuk"), max(x[[s]]), agirlikli = s == "mad_dogrudan")
  }
}
x <- oku(DEN, "maihda_ulusal_temsil.csv")
if (!is.null(x)) {
  m_ <- x[n >= 20, .(fark = max(abs(model - dogrudan))), by = besin]
  for (i in seq_len(nrow(m_))) ekle(paste0("p3_maihda_ulusal_max_fark_dogrudan_", m_$besin[i]), m_$fark[i], agirlikli = TRUE,
                                    aciklama = "largest absolute model-based minus weighted direct stratum proportion, strata n >= 20 (pp)")
}
x <- oku(DEN, "maihda_oncel_ongoru_et.csv")
if (!is.null(x)) for (s in c("ort", "vpc")) {
  q_ <- quantile(x[[s]], c(0.025, 0.5, 0.975), names = FALSE)
  ekle(paste0("p3_maihda_oncel_et_", s, "_medyan"), q_[2], q_[1], q_[3], "prior_predictive_95", FALSE,
       sprintf("prior predictive check, meat Model 1, %d prior draws: median and 95%% prior predictive interval (2.5th and 97.5th percentiles; ort = mean probability, vpc = VPC_u); same interval level as Table S15 Panel B", nrow(x)))
}
x <- oku(RES, "maihda_duyarlilik_onsel_b.csv")
if (!is.null(x)) {
  x[, kod := fcase(onsel_b == "normal(0, 1.5)", "b15", onsel_b == "normal(0, 5)", "b5", default = "fark")]
  for (i in seq_len(nrow(x))) {
    kred <- is.finite(x$alt[i]) && is.finite(x$ust[i])
    ekle(paste("p3_maihda_onsel_b", x$besin[i], x$kod[i], x$olcu[i], sep = "_"), x$tahmin[i], x$alt[i], x$ust[i], if (kred) "credible" else NA, FALSE,
         paste0("MAIHDA sensitivity, fixed-effect prior ", x$onsel_b[i], "; ", x$olcu[i],
                "; only Model 2 refitted with normal(0, 5), Model 1 kept with normal(0, 1.5) (PCV uses the main-analysis Model 1); posterior median",
                if (kred) " (95% credible interval)" else "; n20 = strata with n >= 20 (deviations in pp)", "; unweighted fit"))
  }
}
x <- oku(RES, "maihda_duyarlilik_onsel_b_sabit.csv")
if (!is.null(x)) {
  sut_ <- function(o, b) paste0(o, "_normal(0, ", b, ")")
  for (i in seq_len(nrow(x))) for (b in c("1.5", "5"))
    ekle(paste("p3_maihda_onsel_b_sabit", x$besin[i], paste0("b", sub(".", "", b, fixed = TRUE)), x$parametre[i], sep = "_"), x[[sut_("Estimate", b)]][i], x[[sut_("Q2.5", b)]][i], x[[sut_("Q97.5", b)]][i],
         "credible", FALSE, paste0("MAIHDA Model 2 fixed effect (logit scale, conditional on the household effect) under the normal(0, ", b, ") prior; posterior mean (95% credible interval); unweighted fit"))
}
x <- oku(RES, "maihda_onsel_veri_catismasi.csv")
if (!is.null(x)) {
  for (i in seq_len(nrow(x))) {
    on <- paste("p3_maihda_catisma", x$besin[i], x$parametre[i], sep = "_")
    ekle(paste0(on, "_tahmin"), x$Estimate[i], x$Q2.5[i], x$Q97.5[i], "credible", FALSE,
         paste0("prior-data conflict, MAIHDA Model 2, ", x$terim[i], "; posterior mean (95% credible interval) under the ", x$onsel[i], " prior; unweighted fit"))
    ekle(paste0(on, "_onsel_z"), x$onsel_z[i], agirlikli = FALSE, aciklama = "posterior mean divided by the prior SD")
    ekle(paste0(on, "_aralik_2sd_disinda"), as.character(x$aralik_tumu_2sd_disinda[i]), agirlikli = FALSE, aciklama = "whole 95% credible interval outside +/- 2 prior SD")
  }
  ms_ <- oku(RES, "maihda_model2_sabit.csv")
  if (!is.null(ms_)) {
    ekle("p3_maihda_catisma_sabit_etki_n", nrow(ms_[parametre != "Intercept"]), agirlikli = FALSE, aciklama = "Model 2 fixed effects other than the intercept (nine foods)")
    ekle("p3_maihda_catisma_ort_2sd_disinda_n", nrow(x), agirlikli = FALSE, aciklama = "Model 2 fixed effects whose posterior mean lies beyond 2 prior SD (rows of maihda_onsel_veri_catismasi.csv)")
    ekle("p3_maihda_catisma_2sd_disinda_n",sum(as.logical(x$aralik_tumu_2sd_disinda)), agirlikli = FALSE, aciklama = "Model 2 fixed effects whose whole 95% credible interval lies outside +/- 2 prior SD")
  }
}
x <- oku(RES, "maihda_model2_sabit.csv")
if (!is.null(x)) for (i in seq_len(nrow(x)))
  ekle(paste("p3_maihda_M2_sabit", x$besin[i], x$parametre[i], sep = "_"), x$Estimate[i], x$Q2.5[i], x$Q97.5[i], "credible", FALSE,
       paste0("Table S7 Panel C: MAIHDA Model 2 fixed effect, logit scale, conditional on the household effect; posterior mean (95% credible interval); posterior SD ",
              formatC(x$Est.Error[i], format = "f", digits = 3), "; unweighted fit"))
x <- oku(RES, "maihda_yakinsama.csv")
if (!is.null(x)) {
  yk_ <- x[max_rhat > 1.009 & max_rhat <= 1.01]
  ekle("p3_maihda_rhat_esige_yakin_n", nrow(yk_), agirlikli = FALSE,
       aciklama = paste0("MAIHDA fits with 1.009 < max R-hat <= 1.01 (threshold 1.01; may be refitted in a clean run): ",
                         paste(sprintf("%s %s M%d %.5f", yk_$analiz, yk_$besin, yk_$model, yk_$max_rhat), collapse = "; ")))
  ekle("p3_maihda_rhat_en_buyuk", max(x$max_rhat), agirlikli = FALSE, aciklama = paste0("largest max R-hat over ", nrow(x), " MAIHDA fits"))
  ekle("p3_maihda_olcut_saglanmayan_n", sum(!as.logical(x$olcut_saglandi)), agirlikli = FALSE, aciklama = "MAIHDA fits not meeting R-hat <= 1.01, bulk and tail ESS >= 400 and no divergent transitions")
}
x <- oku(RES, "maihda_varyans.csv")
if (!is.null(x)) {
  vp_ <- merge(x[olcu == "VPC_u_M1", .(besin, vpc = tahmin)], x[olcu == "PCV", .(besin, pcv = tahmin, alt, ust)], by = "besin")
  yv_ <- vp_[vpc >= 0.01]; ny_ <- vp_[vpc < 0.01]
  ac_ <- "PCV (posterior medians; approximate interval from random pairing) over foods with Model 1 VPC_u >= 1% (interpretation rule of the analysis plan); unweighted fit"
  ekle("p3_maihda_pcv_yorumlanabilir_n", nrow(yv_), agirlikli = FALSE, aciklama = paste0(ac_, ": ", paste(yv_$besin, collapse = ", ")))
  ekle("p3_maihda_pcv_yorumlanabilir_en_kucuk", min(yv_$pcv), agirlikli = FALSE, aciklama = paste0(ac_, "; smallest: ", yv_[which.min(pcv), besin]))
  ekle("p3_maihda_pcv_yorumlanabilir_en_buyuk", max(yv_$pcv), agirlikli = FALSE, aciklama = paste0(ac_, "; largest: ", yv_[which.max(pcv), besin]))
  gn_ <- yv_[which.max(ust - alt)]
  ekle("p3_maihda_pcv_yorumlanabilir_en_genis_aralik", gn_$pcv, gn_$alt, gn_$ust, "credible", FALSE, paste0(ac_, "; widest interval: ", gn_$besin))
  if (nrow(ny_)) ekle("p3_maihda_pcv_yorumlanmaz", paste(ny_$besin, collapse = ", "), agirlikli = FALSE,
                      aciklama = paste0("foods with Model 1 VPC_u < 1%, PCV not interpreted: ", paste(sprintf("%s VPC_u %.2f%%, PCV %.0f%%", ny_$besin, 100 * ny_$vpc, 100 * ny_$pcv), collapse = "; ")))
}
x <- oku(RES, "maihda_ppc.csv")
if (!is.null(x)) {
  PPC_AD <- c(kosullu = "fitted household effects (in-sample households)", yeni_hane = "new household effects drawn from N(0, sigma_v^2), shared by siblings")
  ac_ppc <- function(i, s) sprintf("MAIHDA posterior predictive check, Model %d, %s; %d draws; %d strata with n >= 20 (%d with n < 20 excluded); unweighted; %s",
                                   x$model[i], PPC_AD[[x$ppc[i]]], x$cekilis[i], x$n_tabaka_n20[i], x$n_tabaka_n20_alti_haric[i], s)
  for (i in seq_len(nrow(x))) {
    on <- sprintf("p3_maihda_ppc_%s_M%d_%s", x$besin[i], x$model[i], x$ppc[i])
    ekle(paste0(on, "_n_aralikta"), x$n_aralikta[i], agirlikli = FALSE, aciklama = ac_ppc(i, "strata whose observed share lies within the 95% posterior predictive interval"))
    ekle(paste0(on, "_yuzde_aralikta"), x$yuzde_aralikta[i], agirlikli = FALSE, aciklama = ac_ppc(i, "% of strata within the 95% posterior predictive interval"))
    ekle(paste0(on, "_ort_mutlak_fark"), x$ort_mutlak_fark_pp[i], agirlikli = FALSE, aciklama = ac_ppc(i, "mean |observed - predictive median| over strata (pp)"))
    ekle(paste0(on, "_en_buyuk_mutlak_fark"), x$en_buyuk_mutlak_fark_pp[i], agirlikli = FALSE, aciklama = ac_ppc(i, "largest |observed - predictive median| over strata (pp)"))
    ekle(paste0(on, "_en_kucuk_ppp"), x$en_kucuk_ppp[i], agirlikli = FALSE, aciklama = ac_ppc(i, "smallest stratum ppp = share of draws with replicated >= observed"))
    ekle(paste0(on, "_en_buyuk_ppp"), x$en_buyuk_ppp[i], agirlikli = FALSE, aciklama = ac_ppc(i, "largest stratum ppp"))
    ekle(paste0(on, "_toplam_ongoru"), x$toplam_ongoru_medyan[i], x$toplam_ongoru_alt[i], x$toplam_ongoru_ust[i], "posterior_predictive_95", FALSE,
         ac_ppc(i, "overall daily share (%), predictive median and 95% posterior predictive interval"))
    ekle(paste0(on, "_toplam_ppp"), x$toplam_ppp[i], agirlikli = FALSE, aciklama = ac_ppc(i, "ppp of the overall daily share"))
  }
  for (k in unique(x$besin)) ekle(paste0("p3_maihda_ppc_", k, "_toplam_gozlenen"), x[besin == k, toplam_gozlenen][1], agirlikli = FALSE,
                                  aciklama = "unweighted observed % of analyzed children consuming the food daily (MAIHDA fit data)")
  ekle("p3_maihda_ppc_cekilis", x$cekilis[1], agirlikli = FALSE, aciklama = "posterior draws used in the MAIHDA posterior predictive check")
  ekle("p3_maihda_ppc_n_tabaka_n20", max(x$n_tabaka_n20), agirlikli = FALSE, aciklama = "strata with n >= 20 in the MAIHDA posterior predictive check")
  ekle("p3_maihda_ppc_n_tabaka_haric", max(x$n_tabaka_n20_alti_haric), agirlikli = FALSE, aciklama = "strata with n < 20 excluded from the MAIHDA posterior predictive check")
  for (tur in names(PPC_AD)) for (m in sort(unique(x$model))) {
    z <- x[ppc == tur & model == m]
    if (!nrow(z)) next
    on <- sprintf("p3_maihda_ppc_ozet_M%d_%s", m, tur)
    ac_ <- sprintf("over the nine foods; Model %d, %s; unweighted", m, PPC_AD[[tur]])
    ekle(paste0(on, "_en_az_n_aralikta"), min(z$n_aralikta), agirlikli = FALSE, aciklama = paste("fewest strata within the 95% interval", ac_))
    ekle(paste0(on, "_toplam_disarida"), sum(z$n_tabaka_n20 - z$n_aralikta), agirlikli = FALSE, aciklama = paste("food x stratum cells outside the 95% interval", ac_))
    ekle(paste0(on, "_en_buyuk_ort_mutlak_fark"), max(z$ort_mutlak_fark_pp), agirlikli = FALSE, aciklama = paste("largest mean |O - P| (pp)", ac_))
    ekle(paste0(on, "_en_buyuk_mutlak_fark"), max(z$en_buyuk_mutlak_fark_pp), agirlikli = FALSE, aciklama = paste("largest stratum |O - P| (pp)", ac_))
    ekle(paste0(on, "_en_kucuk_ppp"), min(z$en_kucuk_ppp), agirlikli = FALSE, aciklama = paste("smallest stratum ppp", ac_))
    ekle(paste0(on, "_en_buyuk_ppp"), max(z$en_buyuk_ppp), agirlikli = FALSE, aciklama = paste("largest stratum ppp", ac_))
    ekle(paste0(on, "_toplam_ppp_en_kucuk"), min(z$toplam_ppp), agirlikli = FALSE, aciklama = paste("smallest overall-share ppp", ac_))
    ekle(paste0(on, "_toplam_ppp_en_buyuk"), max(z$toplam_ppp), agirlikli = FALSE, aciklama = paste("largest overall-share ppp", ac_))
  }
}
x <- oku(RES, "model_protokolu.csv")
if (!is.null(x)) {
  if ("replikat_asiri_katsayi" %in% names(x)) for (i in which(x$replikat_asiri_katsayi > 0)) {
    ekle(paste0("p1_protokol_", x$model[i], "_replikat_asiri_katsayi"), x$replikat_asiri_katsayi[i], agirlikli = TRUE,
         aciklama = "bootstrap replicates with any |coefficient| > 15 (logit scale)")
    ekle(paste0("p1_protokol_", x$model[i], "_en_buyuk_mutlak_katsayi"), x$replikat_en_buyuk_mutlak_katsayi[i], agirlikli = TRUE)
  }
  if ("alias_nokta" %in% names(x)) for (i in which(x$alias_nokta > 0 | x$alias_replikat_hepsinde > 0)) {
    ekle(paste0("p1_protokol_", x$model[i], "_alias_nokta"), x$alias_nokta[i], agirlikli = TRUE, aciklama = "aliased coefficients in the point fit")
    ekle(paste0("p1_protokol_", x$model[i], "_alias_replikat"), x$alias_replikat_hepsinde[i], agirlikli = TRUE, aciklama = "coefficients aliased in every replicate")
  }
}

bolum("10c: Perde I ve II ek bloklar")
x <- oku(RES, "hipotez_testleri.csv")
if (!is.null(x) && "p_holm_iki_yanli" %in% names(x)) for (i in which(!is.na(x$p_holm_iki_yanli))) {
  ekle(paste0("p1_test_", x$hipotez[i], "_p_iki_yanli_esdeger"), x$p_iki_yanli_esdeger[i], agirlikli = TRUE,
       aciklama = "two-sided equivalent p (2 x one-sided p for H2, H4, H5; Wald p for H1, H3)")
  ekle(paste0("p1_test_", x$hipotez[i], "_p_holm_iki_yanli"), x$p_holm_iki_yanli[i], agirlikli = TRUE, aciklama = "Holm over the five two-sided equivalent p values")
}
x <- oku(RES, "h4_yas_wald.csv")
if (!is.null(x) && "W_pd" %in% names(x)) for (i in seq_len(nrow(x))) for (s in c("W_pd", "sd_pd", "p_pd"))
  ekle(paste0("p1_yas_wald_", s, "_", x$besin[i]), x[[s]][i], agirlikli = TRUE,
       aciklama = "Wald test of equal P90 - P10 across the five age groups (probability scale, 4 df, replicate covariance)")
x <- oku(RES, "h1_tahil_kontrastlari.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) ekle(paste0("p1_PD_eksi_tahil_", x$besin[i]), x$tahmin[i], x$alt[i], x$ust[i], "bootstrap", TRUE,
                                                  "PD_k - PD_grain (pp), G1, 2,000 replicates")
x <- oku(RES, "olcum_gun_sayisi_dagilimi.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) ekle(paste0("p1_olcum_gun_sayisi_", x$gun_sayisi[i], "_yuzde"), x$tahmin[i], x$alt[i], x$ust[i], "bootstrap", TRUE,
                                                  paste0("weighted % of children with this number of daily responses (0-9); n = ", x$n[i]))
x <- oku(RES, "olcum_hic_gunluk_yok.csv")
if (!is.null(x)) {
  x[, kod := paste0(fifelse(is.na(gelir_q5), "", paste0("q", gelir_q5)), fifelse(is.na(egitim2), "", paste0("e", egitim2)))]
  x[kod == "", kod := "hepsi"]
  for (i in seq_len(nrow(x))) ekle(paste0("p1_olcum_", x$olcu[i], "_", x$kod[i]), x$tahmin[i], x$alt[i], x$ust[i], "bootstrap", TRUE,
                                   paste0(x$grup[i], "; n = ", x$n[i], "; e0 = lower-secondary or less, e1 = upper-secondary or higher"))
}
x <- oku(RES, "olcum_diger8_gunluk.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) ekle(paste0("p1_olcum_diger8_", x$diger8_gunluk[i], "_", x$besin[i]), x$tahmin[i], x$alt[i], x$ust[i], "bootstrap", TRUE,
                                                  paste0("weighted % daily for the group by number of daily responses in the other eight groups; n = ", x$n[i]))
x <- oku(RES, "olcum_kardes_uyumu.csv")
if (!is.null(x)) {
  for (i in seq_len(nrow(x))) {
    ekle(paste0("p1_olcum_kardes_gozlenen_agirliksiz_", x$besin[i]), x$gozlenen_agirliksiz[i], agirlikli = FALSE,
         aciklama = paste0("% of households with 2+ analyzed children in which all children give the same daily response; households = ", x$n_hane[i]))
    ekle(paste0("p1_olcum_kardes_gozlenen_agirlikli_", x$besin[i]), x$gozlenen_agirlikli[i], x$gozlenen_agirlikli_alt[i], x$gozlenen_agirlikli_ust[i],
         "bootstrap", TRUE, "same, weighted with the household weight")
    ekle(paste0("p1_olcum_kardes_beklenen_agirliksiz_", x$besin[i]), x$beklenen_bagimsiz_agirliksiz[i], agirlikli = FALSE,
         aciklama = "expected under independence: mean of p^m + (1 - p)^m, p = weighted prevalence")
    if ("beklenen_bagimsiz_agirlikli" %in% names(x))
      ekle(paste0("p1_olcum_kardes_beklenen_agirlikli_", x$besin[i]), x$beklenen_bagimsiz_agirlikli[i], agirlikli = TRUE,
           aciklama = "expected under independence: household-weighted mean of p^m + (1 - p)^m, p = weighted prevalence (value used in Methods 2.2)")
  }
  ekle("p1_olcum_kardes_hane_n", x$n_hane[1], agirlikli = FALSE)
  ekle("p1_olcum_kardes_cocuk_payi", x$cocuk_payi_iki_ve_ustu[1], agirlikli = TRUE, aciklama = "weighted % of children living with another analyzed child")
}
x <- oku(RES, "maihda_sapma_yon_ozet.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) {
  for (s in c("q5_eksi_q1_dusuk", "q5_eksi_q1_yuksek", "fark_dusuk_eksi_yuksek", "en_buyuk_mutlak_sapma_n20"))
    ekle(paste0("p3_maihda_yon_", s, "_", x$besin[i]), x[[s]][i], agirlikli = FALSE,
         aciklama = "Model 2 deviation from the additive expectation (posterior medians, pp), population-share weighted over strata; descriptive, no interval")
  ekle(paste0("p3_maihda_yon_ayni_", x$besin[i]), as.character(x$ayni_yon[i]), agirlikli = FALSE, aciklama = "sign of fark_dusuk_eksi_yuksek equals sign of H3 D")
}
x <- oku(FIGV, "fig3c_diyet_uzayi.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) {
  ac_ <- paste0("expected number of daily groups, standardized, G1-E; decile ", x$ondalik[i], if (isTRUE(x$destek[i])) "" else " (outside the group's income support)")
  ekle(sprintf("p2_diyet_%s_D%02d_besin_skoru", x$grup[i], x$ondalik[i]), x$x[i], x$x_alt[i], x$x_ust[i], "bootstrap", TRUE, ac_)
  ekle(sprintf("p2_diyet_%s_D%02d_keyfi_skoru", x$grup[i], x$ondalik[i]), x$y[i], x$y_alt[i], x$y_ust[i], "bootstrap", TRUE, ac_)
}
x <- oku(SUPP, "bebek_emzirme_gelir.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) ekle(paste0("p1_emzirme_", x$emzirme[i], "_u", x$gelir_ucte[i], "_", x$besin[i]), x$yuzde[i], agirlikli = TRUE,
                                                  aciklama = paste0("6-23 months, weighted % daily, by breastfeeding and income tertile; n = ", x$n[i]))

bolum("10c: MAIHDA tabakaları")
x <- oku(RES, "maihda_tabaka_boyutlari.csv")
if (!is.null(x)) {
  for (i in seq_len(nrow(x))) {
    ekle(sprintf("p3_maihda_tabaka%02d_n", x$tabaka[i]), x$n[i], agirlikli = FALSE,
         aciklama = sprintf("income quintile %d, education %d, girl %d", x$gelir_q5[i], x$egitim3[i], x$kiz[i]))
    ekle(sprintf("p3_maihda_tabaka%02d_nufus_payi", x$tabaka[i]), x$nufus_payi[i], agirlikli = TRUE, aciklama = "weighted % of children")
  }
  ekle("p3_maihda_tabaka_n_en_kucuk", min(x$n), agirlikli = FALSE); ekle("p3_maihda_tabaka_n_ortanca", median(x$n), agirlikli = FALSE)
  ekle("p3_maihda_tabaka_n20_alti", sum(x$n < 20), agirlikli = FALSE); ekle("p3_maihda_tabaka_n20_50", sum(x$n >= 20 & x$n <= 50), agirlikli = FALSE)
}
x <- oku(RES, "maihda_tabaka_tablosu.csv")
if (!is.null(x)) {
  ac8 <- "posterior median (95% credible interval), %, averaged over the weighted age distribution and marginalized over the household effect; unweighted fit"
  for (i in which(!is.na(x$p1))) {
    on <- sprintf("p3_maihda_tabaka%02d_%s", x$tabaka[i], x$besin[i])
    ekle(paste0(on, "_p1"), x$p1[i], x$p1_alt[i], x$p1_ust[i], "credible", FALSE, paste("Model 1 stratum probability;", ac8))
    ekle(paste0(on, "_p2_toplam"), x$p2_toplam[i], x$p2_toplam_alt[i], x$p2_toplam_ust[i], "credible", FALSE, paste("Model 2 total;", ac8))
    ekle(paste0(on, "_p2_toplamsal"), x$p2_toplamsal[i], x$p2_toplamsal_alt[i], x$p2_toplamsal_ust[i], "credible", FALSE, paste("Model 2 additive;", ac8))
    ekle(paste0(on, "_sapma"), x$sapma[i], x$sapma_alt[i], x$sapma_ust[i], "credible", FALSE, "deviation from the additive expectation (pp)")
  }
  x[, fark := p1 - ulusal]
  for (k in unique(x$besin)) {
    xk <- x[besin == k & !is.na(p1)]
    for (u in c("min", "max")) {
      r_ <- if (u == "min") xk[which.min(fark)] else xk[which.max(fark)]
      ac_ <- sprintf("stratum %d (income quintile %d, education %d, girl %d), n = %d", r_$tabaka, r_$gelir_q5, r_$egitim3, r_$kiz, r_$n)
      ekle(paste0("p3_maihda_uc_", u, "_fark_", k), r_$fark, agirlikli = FALSE, aciklama = paste("Model 1 stratum probability minus weighted national share (pp);", ac_))
      ekle(paste0("p3_maihda_uc_", u, "_p1_", k), r_$p1, r_$p1_alt, r_$p1_ust, "credible", FALSE, paste("Model 1 stratum probability (%);", ac_))
      ekle(paste0("p3_maihda_uc_", u, "_tabaka_", k), r_$tabaka, agirlikli = FALSE, aciklama = ac_)
    }
  }
}

bolum("10c: Perde III ve IV ek bloklar")
x <- oku(RES, "hedefleme_ayni_secim.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) ekle(paste0("p3_hedef_", x$kural[i], "_", x$olcu[i], "_", x$besin[i]), x$tahmin[i], x$alt[i], x$ust[i], "bootstrap", TRUE,
                                                  "hedefleme_ayni_secim.csv: share reached / share selected (ratio), or income rule at the same selected share (%)")
x <- oku(RES, "hedefleme_kural_ortusme.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) ekle(paste0("p3_kural_", x$kural[i], "_", x$olcu[i]), x$tahmin[i], x$alt[i], x$ust[i], "bootstrap", TRUE,
                                                  paste0("weighted %; denominator: ", x$payda[i], " (n = ", x$n_payda[i], ")"))
x <- oku(SUPP, "s2_brut_transfer_aralik.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) ekle(paste0("p4_s2_brut_aralik_", x$esik[i], "_", x$olcu[i]), x$tahmin[i], x$alt[i], x$ust[i], "bootstrap", TRUE,
                                                  paste0("gross transfer to close the gap to the benchmark, analyzed households with children, 2022 TL, household weight; sample households = ", x$hane_n_orneklem[i]))

s2d <- oku(RES, "s2_degisen_cocuk.csv")
if (is.null(s2d)) message("10c: s2_degisen_cocuk.csv yok; 08_senaryo.R senaryo tanımlarıyla birlikte yazar, 10c yalnız okur")
if (!is.null(s2d)) for (i in seq_len(nrow(s2d))) {
  ekle(paste0("p4_s2_degisen_n_", s2d$senaryo[i]), s2d$degisen_n[i], agirlikli = FALSE, aciklama = "children whose income rank changes in the scenario (unweighted)")
  ekle(paste0("p4_s2_degisen_yuzde_", s2d$senaryo[i]), s2d$degisen_agirlikli_yuzde[i], agirlikli = TRUE)
  ekle(paste0("p4_s2_ort_sira_degisimi_", s2d$senaryo[i]), s2d$ort_sira_degisimi[i], agirlikli = FALSE, aciklama = "mean change in income percentile among children whose rank changes (unweighted)")
  ekle(paste0("p4_s2_ort_sira_degisimi_agirlikli_", s2d$senaryo[i]), s2d$ort_sira_degisimi_agirlikli[i], agirlikli = TRUE)
}
if (!is.null(s2d) && "ondalik_kayip" %in% s2d$senaryo)
  ekle("s2_ondalik_degisen_pay", s2d[senaryo == "ondalik_kayip", degisen_agirlikli_yuzde], agirlikli = TRUE,
       aciklama = "one-decile income loss scenario: weighted share (%) of children whose income rank changes, i.e. children above the 5th percentile of their maternal education group (weighted mean of degisti x 100; same value as p4_s2_degisen_yuzde_ondalik_kayip)")
xb <- oku(RES, "hedefleme_birlesik.csv")
if (!is.null(xb)) {
  ac_b <- c(secilen = "selected (%)", ulasilan = "share reached (%): weighted share of children with either outcome who are in the bottom 40% by income",
            ulasilamayan = "not reached (%): 100 minus share reached", sizinti = "leakage (%): share of selected children with neither outcome",
            oran = "share reached / share selected (ratio)", yayginlik = "weighted prevalence of either outcome (%)")
  for (i in seq_len(nrow(xb))) ekle(paste0("p4_birlesik_", xb$kural[i], "_", xb$olcu[i]), xb$tahmin[i], xb$alt[i], xb$ust[i], "bootstrap", TRUE,
                                    paste0("hedefleme_birlesik.csv (post hoc): either outcome, meat, poultry or fish less than several times a week or fruit not daily; income rule, bottom 40%; ",
                                           ac_b[[xb$olcu[i]]], "; ", xb$replikat[i], " household-cluster bootstrap replicates, 95% percentile CI"))
  ekle("p4_birlesik_n_sonuc", xb$n_sonuc[1], agirlikli = FALSE, aciklama = "hedefleme_birlesik.csv: children with either outcome (unweighted)")
  ekle("p4_birlesik_n_secilen", xb$n_secilen[1], agirlikli = FALSE, aciklama = "hedefleme_birlesik.csv: children in the bottom 40% by income (unweighted)")
}

bolum("10c: H3 özgüllük kontrastları (dokuz D)")
x <- oku(RES, "h3_ozgulluk_kontrastlari.csv")
if (!is.null(x)) for (i in seq_len(nrow(x)))
  ekle(paste("p1_h3_ozgulluk", x$analiz[i], x$kontrast[i], sep = "_"), x$tahmin[i], x$alt[i], x$ust[i], "bootstrap", TRUE,
       paste0(x$tanim[i], "; D = PD(U'-L') lower minus higher maternal education (pp), G1-E; ", x$analiz_ad[i], "; ", x$replikat[i],
              " replicates; 95% bootstrap CI (percentile); bootstrap SE ", formatC(x$se[i], format = "f", digits = 2)))

bolum("10c: S1 (varsa)")
S1_MC_AC <- "Monte Carlo summary over simulation repetitions of the weighted estimator (not itself a weighted population quantity)"
x <- oku(RES, "s1_olcutler.csv")
if (!is.null(x)) {
  if (!"mcse" %in% names(x)) x[, mcse := NA_real_]
  if (!"aralik_turu" %in% names(x)) x[, aralik_turu := ""]
  x[is.na(aralik_turu), aralik_turu := ""]
  for (i in seq_len(nrow(x))) {
    on <- paste("p4_s1", x$senaryo[i], x$besin[i], x$olcut[i], x$mod[i], sep = "_")
    ac_ <- paste0("s1_olcutler.csv: ", x$olcut[i], "; ", x$tekrar[i], " repetitions", if (nzchar(x$aralik_turu[i])) paste0("; interval: ", x$aralik_turu[i]) else "", "; ", S1_MC_AC)
    ekle(paste0(on, "_deger"), x$deger[i], agirlikli = NA, aciklama = ac_)
    ekle(paste0(on, "_tekrar"), x$tekrar[i], agirlikli = NA, aciklama = "number of simulation repetitions behind this criterion")
    ekle(paste0(on, "_mcse"), x$mcse[i], agirlikli = NA, aciklama = paste0("Monte Carlo standard error of ", x$olcut[i], " (", x$tekrar[i], " repetitions)"))
  }
}
x <- oku(RES, "s1_h3_eslenmis.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) {
  on <- paste("p4_s1_h3_eslenmis", x$besin[i], x$model[i], x$senaryo[i], sep = "_")
  ac_ <- paste0("S1 H3 arm, ", x$model_ad[i], "; scenario ", x$karsilastirma[i], "; paired over ", x$tekrar[i], " repetitions sharing true incomes, household effects and outcome seeds; ", S1_MC_AC)
  ekle(paste0(on, "_red_fark"), x$fark[i], agirlikli = NA, aciklama = paste0("difference in H3 rejection rate (p < 0.05); ", ac_))
  ekle(paste0(on, "_red_fark_mcse"), x$mcse[i], agirlikli = NA, aciklama = paste0("Monte Carlo SE of the paired difference; ", ac_))
  ekle(paste0(on, "_red_fark_z"), x$z[i], agirlikli = NA, aciklama = paste0("paired difference / Monte Carlo SE; ", ac_))
  if ("D_fark" %in% names(x) && is.finite(x$D_fark[i])) {
    ekle(paste0(on, "_D_fark"), x$D_fark[i], agirlikli = NA, aciklama = paste0("difference in mean estimated D (pp); ", ac_))
    ekle(paste0(on, "_D_fark_mcse"), x$D_mcse[i], agirlikli = NA, aciklama = paste0("Monte Carlo SE of the paired D difference; ", ac_))
  }
}
x <- oku(RES, "s1_kosullu_olcek.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) for (s in setdiff(names(x), "besin")) {
  agr <- if (s %in% c("olcek", "kesisim_kaydirma")) NA else TRUE
  ekle(paste("p4_s1_olcek", x$besin[i], s, sep = "_"), x[[s]][i], agirlikli = agr,
       aciklama = paste0("s1_kosullu_olcek.csv: ", s, if (isTRUE(agr)) "; FAKTOR_FERT-weighted population quantity of the data-generating process or of the observed data" else "; calibration constant"))
}
x <- oku(RES, "s1_gercek_degerler.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) for (s in setdiff(names(x), "besin"))
  ekle(paste("p4_s1_gercek", x$besin[i], s, sep = "_"), x[[s]][i], agirlikli = TRUE,
       aciklama = paste0("s1_gercek_degerler.csv: true ", s, " of the data-generating process (FAKTOR_FERT-weighted, marginalized over the household effect)"))

bolum("10c: yardım modeli aşırı katsayıları (denetim özeti)")
x <- oku(DEN, "yardim_asiri_katsayi_ozet.csv")
if (!is.null(x)) for (i in seq_len(nrow(x))) {
  on <- paste0("p3_yardim_asiri_", x$model[i])
  ekle(paste0(on, "_replikat"), x$replikat_asiri[i], agirlikli = TRUE, aciklama = paste0("bootstrap replicates with any |coefficient| > 15; terms: ", x$terimler[i]))
  ekle(paste0(on, "_aralik_degisimi_en_buyuk"), x$aralik_degisimi_en_buyuk[i], agirlikli = TRUE,
       aciklama = "largest absolute change (pp) in the 95% percentile interval of the standardized difference when these replicates are dropped")
}

bolum("10c: yayımlanacak ek veri dosyaları (İngilizce sütun adları)")
ek_veri_yayinla()
cat(sprintf("  10c: %d anahtar eklendi/güncellendi; silinen eski anahtarlar: %s\n", length(EKLENEN$k), paste(sayilar$sil, collapse = ", ")))
sayilari_yaz()
