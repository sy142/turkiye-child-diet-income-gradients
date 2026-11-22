bolum("Perde I: gelir gradyanları (G0, G1, G1-E, G1-Y, H5)")

d <- readRDS(file.path(VERI, "tca2022_cocuk.rds"))
setDT(d)
yas_dugum <- list(ic = quantile(d$yas_ay, c(0.25, 0.5, 0.75), names = FALSE), sinir = range(d$yas_ay))
DUGUM <- list(`4` = dugum_hesapla(d$gelir_sira, d$FAKTOR_FERT, 4),
              `3` = dugum_hesapla(d$gelir_sira, d$FAKTOR_FERT, 3),
              `5` = dugum_hesapla(d$gelir_sira, d$FAKTOR_FERT, 5))
saveRDS(list(yas = yas_dugum, gelir = DUGUM), file.path(ONB, "dugumler.rds"))

rep_dosya <- file.path(ONB, "bootstrap", "replikat_ana.rds")
if (file.exists(rep_dosya)) REP <- readRDS(rep_dosya) else {
  REP <- sure_olc("replikat ağırlıkları", replikat_kur(d, R_ANA, TOHUM$bootstrap))
  saveRDS(REP, rep_dosya)
}
JA <- seq_len(R_ANA)
OL <- olcek_al(REP, JA)
cat(sprintf("  replikat: R = %d, scale = %.6f, mse = %s\n", REP$R, REP$scale, REP$mse))

e2_sinir <- d[, .(p05 = agirlikli_yuzdelik(gelir_sira, FAKTOR_FERT, 0.05),
                  p95 = agirlikli_yuzdelik(gelir_sira, FAKTOR_FERT, 0.95)), by = egitim2][order(egitim2)]
L_ <- max(e2_sinir$p05); U_ <- min(e2_sinir$p95)
Lp <- max(0.20, L_); Up <- min(0.80, U_)
cat(sprintf("  H3 kontrast sınırları: L = %.4f, U = %.4f, L' = %.4f, U' = %.4f\n", L_, U_, Lp, Up))
fwrite(e2_sinir, file.path(RES, "egitim2_gelir_destegi.csv"))
sayi_sil(c("p3_L", "p3_U", "p3_Lp", "p3_Up"))
sayi_ekle("p2_L", L_, aciklama = "H3: max over education groups of the weighted 5th income percentile")
sayi_ekle("p2_U", U_, aciklama = "H3: min over education groups of the weighted 95th income percentile")
GRID_E <- c(IZGARA, Lp, Up)

egri_cikti_g <- function(gruplar, grid = IZGARA) {
  force(gruplar); force(grid)
  function(h, b, w) {
    unlist(lapply(names(gruplar), function(g) {
      gr <- gruplar[[g]]
      secim <- if (is.null(gr$secim)) NULL else h$v[[gr$secim]] == gr$deger
      standart_egri(h$sp, list(X = h$X, idx = h$idx), b, w, secim, gr$duzey, grid)
    }))
  }
}
GR_HEPSI <- list(hepsi = list())
GR_E2 <- list(dusuk = list(secim = "egitim2", deger = 0, duzey = 0), yuksek = list(secim = "egitim2", deger = 1, duzey = 1))
GR_Y <- setNames(lapply(1:5, function(s) list(secim = "yas_katman", deger = s, duzey = s)), paste0("y", 1:5))

ana_spesler <- function(onek = "gun_", f_df = 4, i_df = 3, sira = "gelir_sira", dugum = DUGUM, alt = NULL,
                        ekstra = FALSE, ozellik = c("G0", "G1", "SE", "G1E", "G1Y")) {
  sp <- list()
  for (k in BESIN) {
    y <- paste0(onek, k)
    if ("G0" %in% ozellik) sp[[paste0("G0_", k)]] <- list(aile = "logit", sonuc = y, f = "spline", df = f_df, dugum = dugum[[as.character(f_df)]],
                                     egitim = "yok", sira = sira, alt = alt, ekstra = ekstra, cikti = egri_cikti_g(GR_HEPSI))
    if ("G1" %in% ozellik) sp[[paste0("G1_", k)]] <- list(aile = "logit", sonuc = y, f = "spline", df = f_df, dugum = dugum[[as.character(f_df)]],
                                     egitim = "egitim5", sira = sira, alt = alt, ekstra = ekstra, cikti = egri_cikti_g(GR_HEPSI))
    if ("SE" %in% ozellik) sp[[paste0("SE_", k)]] <- list(aile = "logit", sonuc = y, f = "log2lin", df = 1, egitim = "egitim5",
                                     alt = alt, ekstra = ekstra, cikti = ame_cikti)
    if ("G1E" %in% ozellik) sp[[paste0("G1E_", k)]] <- list(aile = "logit", sonuc = y, f = "spline", df = i_df, dugum = dugum[[as.character(i_df)]],
                                      egitim = "egitim2", etkilesim = "egitim2", duzeyler = c(0, 1), sira = sira,
                                      alt = alt, ekstra = ekstra, cikti = egri_cikti_g(GR_E2, GRID_E))
    if ("G1Y" %in% ozellik) sp[[paste0("G1Y_", k)]] <- list(aile = "logit", sonuc = y, f = "spline", df = i_df, dugum = dugum[[as.character(i_df)]],
                                      egitim = "egitim5", etkilesim = "yas_katman", duzeyler = 1:5, sira = sira,
                                      alt = alt, ekstra = ekstra, cikti = egri_cikti_g(GR_Y))
  }
  sp
}

ana_dosya <- file.path(ONB, "bootstrap", "ana_modeller.rds")
if (file.exists(ana_dosya)) ANA <- readRDS(ana_dosya) else {
  sp <- ana_spesler()
  sp$H5_seyrek <- list(aile = "logit", sonuc = "hafta_baklagil", f = "spline", df = 4, dugum = DUGUM[["4"]], egitim = "egitim5",
                       alt = function(v) v$hafta_et == 0, cikti = egri_cikti_g(GR_HEPSI))
  sp$H5_sik <- list(aile = "logit", sonuc = "hafta_baklagil", f = "spline", df = 4, dugum = DUGUM[["4"]], egitim = "egitim5",
                    alt = function(v) v$hafta_et == 1, cikti = egri_cikti_g(GR_HEPSI))
  ANA <- sure_olc("ana modeller (2000 replikat)", modelleri_uydur(sp, d, REP, JA))
  saveRDS(ANA, ana_dosya)
}

protokol <- protokol_satirlari(ANA, "", d)
cat(sprintf("  |katsayı| > %d olan replikat: %s\n", ASIRI_B,
            paste(protokol[replikat_asiri_katsayi > 0, sprintf("%s %d (en büyük %.1f)", model, replikat_asiri_katsayi, replikat_en_buyuk_mutlak_katsayi)], collapse = "; ")))
protokol[, n_beklenen := fifelse(grepl("^H5_seyrek", model), sum(d$hafta_et == 0),
                         fifelse(grepl("^H5_sik", model), sum(d$hafta_et == 1), nrow(d)))]
stopifnot(all(protokol$n_uyum == protokol$n_beklenen))
fwrite(protokol, file.path(RES, "model_protokolu.csv"), bom = TRUE)

gi <- function(r) which(abs(IZGARA - r) < 1e-9)
i10 <- gi(0.10); i50 <- gi(0.50); i90 <- gi(0.90)
NG <- length(IZGARA)

ozet <- function(nokta, repv) ozet_aralik(nokta, repv, OL$scale, OL$rscales)

egri_tablo <- list(); buyukluk <- list()
PDrep <- matrix(NA_real_, R_ANA, 9, dimnames = list(NULL, BESIN)); PRrep <- PDrep; PD0 <- setNames(numeric(9), BESIN); PR0 <- PD0
for (k in BESIN) {
  for (m in c("G0", "G1")) {
    h <- ANA[[paste0(m, "_", k)]]
    p0 <- h$cikti0; P <- h$Crep
    q <- apply(P, 2, quantile, c(0.025, 0.975), names = FALSE)
    egri_tablo[[paste(m, k)]] <- data.table(model = m, besin = k, grup = "hepsi", r = IZGARA, p = 100 * p0,
                                            alt = 100 * q[1, ], ust = 100 * q[2, ])
    pd0 <- 100 * (p0[i90] - p0[i10]); pdr <- 100 * (P[, i90] - P[, i10])
    pr0 <- p0[i90] / p0[i10]; prr <- P[, i90] / P[, i10]
    A0 <- 100 * (p0[i50] - p0[i10]); Ar <- 100 * (P[, i50] - P[, i10])
    B0 <- 100 * (p0[i90] - p0[i50]) - A0; Br <- 100 * (P[, i90] - P[, i50]) - Ar
    tp0 <- IZGARA[which.max(p0)]; tpr <- IZGARA[apply(P, 1, which.max)]
    for (b in list(list("p10", 100 * p0[i10], 100 * P[, i10]), list("p50", 100 * p0[i50], 100 * P[, i50]),
                   list("p90", 100 * p0[i90], 100 * P[, i90]), list("PD", pd0, pdr), list("PR", pr0, prr),
                   list("A", A0, Ar), list("B", B0, Br), list("donum", tp0, tpr)))
      buyukluk[[paste(m, k, b[[1]])]] <- cbind(data.table(model = m, besin = k, olcu = b[[1]]), ozet(b[[2]], b[[3]]))
    if (m == "G1") { PDrep[, k] <- pdr; PD0[k] <- pd0; PRrep[, k] <- prr; PR0[k] <- pr0 }
  }
  h <- ANA[[paste0("SE_", k)]]
  buyukluk[[paste("SE", k)]] <- cbind(data.table(model = "G1-log2", besin = k, olcu = "SE"), ozet(h$cikti0, h$Crep[, 1]))
}
skor_k <- function(m) {
  p0 <- Reduce(`+`, lapply(KEYFI, function(k) ANA[[paste0(m, "_", k)]]$cikti0))
  P <- Reduce(`+`, lapply(KEYFI, function(k) ANA[[paste0(m, "_", k)]]$Crep))
  list(p0 = p0, P = P)
}
sk <- skor_k("G1")
egri_tablo[["G1 skor_keyfi"]] <- data.table(model = "G1", besin = "skor_keyfi", grup = "hepsi", r = IZGARA, p = sk$p0,
                                            alt = apply(sk$P, 2, quantile, 0.025), ust = apply(sk$P, 2, quantile, 0.975))
skA0 <- sk$p0[i50] - sk$p0[i10]; skAr <- sk$P[, i50] - sk$P[, i10]
skB0 <- (sk$p0[i90] - sk$p0[i50]) - skA0; skBr <- (sk$P[, i90] - sk$P[, i50]) - skAr
buyukluk[["skor A"]] <- cbind(data.table(model = "G1", besin = "skor_keyfi", olcu = "A"), ozet(skA0, skAr))
buyukluk[["skor B"]] <- cbind(data.table(model = "G1", besin = "skor_keyfi", olcu = "B"), ozet(skB0, skBr))
buyukluk[["skor donum"]] <- cbind(data.table(model = "G1", besin = "skor_keyfi", olcu = "donum"),
                                  ozet(IZGARA[which.max(sk$p0)], IZGARA[apply(sk$P, 1, which.max)]))

testler <- list()
V_PD <- rep_varyans(PDrep, OL$scale, OL$rscales)
L8 <- cbind(-1, diag(8))
h1 <- wald_test(PD0, V_PD, L8)
testler$H1 <- data.table(hipotez = "H1", test = "Equality of nine P90 − P10 differences (Wald, replicate covariance)",
                         istatistik = h1$W, sd = h1$sd, p = h1$p)
d_et_tahil0 <- PD0["et"] - PD0["tahil"]
buyukluk[["H1 et-tahil"]] <- cbind(data.table(model = "G1", besin = "et−tahil", olcu = "PD farkı"), ozet(d_et_tahil0, PDrep[, "et"] - PDrep[, "tahil"]))
sira_pd <- table(factor(BESIN[apply(PDrep, 1, which.max)], levels = BESIN)) / R_ANA
sira_pr <- table(factor(BESIN[apply(PRrep, 1, which.max)], levels = BESIN)) / R_ANA
sira_tab <- data.table(besin = BESIN, PD = PD0, en_dik_PD = as.numeric(sira_pd), PR = PR0, en_dik_PR = as.numeric(sira_pr),
                       sira_PD = rank(-PD0), sira_PR = rank(-PR0))
fwrite(sira_tab, file.path(RES, "h1_sira_sikliklari.csv"), bom = TRUE)

BF <- do.call(cbind, lapply(BESIN, function(k) ANA[[paste0("G1_", k)]]$Brep[, ANA[[paste0("G1_", k)]]$idx$f]))
bf0 <- unlist(lapply(BESIN, function(k) ANA[[paste0("G1_", k)]]$b0[ANA[[paste0("G1_", k)]]$idx$f]))
nf <- length(ANA$G1_et$idx$f)
Lst <- do.call(rbind, lapply(2:9, function(j) { L <- matrix(0, nf, 9 * nf); L[, 1:nf] <- -diag(nf); L[, (j - 1) * nf + 1:nf] <- diag(nf); L }))
h1y <- wald_test(bf0, rep_varyans(BF, OL$scale, OL$rscales), Lst)
testler$H1_yigilmis <- data.table(hipotez = "H1 (destekleyici)", test = "Stacked logit: common income spline across nine foods (Wald)",
                                  istatistik = h1y$W, sd = h1y$sd, p = h1y$p)

h2_tek <- function(A0, Ar, B0, Br) {
  seA <- sqrt(as.numeric(rep_varyans(Ar, OL$scale, OL$rscales))); seB <- sqrt(as.numeric(rep_varyans(Br, OL$scale, OL$rscales)))
  pA <- pnorm(A0 / seA, lower.tail = FALSE); pB <- pnorm(B0 / seB)
  c(A = A0, B = B0, pA = pA, pB = pB, p = max(pA, pB))
}
h2 <- rbindlist(lapply(c(KEYFI, BESIN_YUKSEK, "tahil"), function(k) {
  b <- buyukluk; P <- ANA[[paste0("G1_", k)]]
  p0 <- P$cikti0; Pm <- P$Crep
  A0 <- 100 * (p0[i50] - p0[i10]); Ar <- 100 * (Pm[, i50] - Pm[, i10])
  B0 <- 100 * (p0[i90] - p0[i50]) - A0; Br <- 100 * (Pm[, i90] - Pm[, i50]) - Ar
  as.data.table(as.list(c(besin = NA, h2_tek(A0, Ar, B0, Br))))[, besin := k]
}))
h2 <- rbind(h2, as.data.table(as.list(h2_tek(skA0, skAr, skB0, skBr)))[, besin := "skor_keyfi"], fill = TRUE)
fwrite(h2, file.path(RES, "h2_kontrastlar.csv"), bom = TRUE)
testler$H2 <- data.table(hipotez = "H2", test = "Sugar-sweetened beverages: A > 0 and B < 0 (intersection–union, larger one-sided p)",
                         istatistik = NA_real_, sd = NA_real_, p = h2[besin == "icecek", p])

Ei <- length(GRID_E)
iL <- NG + 1; iU <- NG + 2
e_egri <- list(); Dk <- list(); e_pd <- list(); h3w <- list()
for (k in BESIN) {
  h <- ANA[[paste0("G1E_", k)]]
  p0 <- h$cikti0; P <- h$Crep
  dus0 <- p0[1:Ei]; yuk0 <- p0[Ei + 1:Ei]; dusr <- P[, 1:Ei]; yukr <- P[, Ei + 1:Ei]
  for (g in c("dusuk", "yuksek")) {
    x0 <- if (g == "dusuk") dus0 else yuk0; xr <- if (g == "dusuk") dusr else yukr
    sn <- e2_sinir[egitim2 == (g == "yuksek")]
    e_egri[[paste(k, g)]] <- data.table(model = "G1-E", besin = k, grup = g, r = IZGARA, p = 100 * x0[1:NG],
                                        alt = 100 * apply(xr[, 1:NG], 2, quantile, 0.025), ust = 100 * apply(xr[, 1:NG], 2, quantile, 0.975),
                                        destek = IZGARA >= round(sn$p05, 2) - 1e-9 & IZGARA <= round(sn$p95, 2) + 1e-9)
    e_pd[[paste(k, g)]] <- cbind(data.table(besin = k, grup = g, olcu = "PD(U'−L')"),
                                 ozet(100 * (x0[iU] - x0[iL]), 100 * (xr[, iU] - xr[, iL])))
    lo <- max(0.10, round(sn$p05, 2)); hi <- min(0.90, round(sn$p95, 2))
    e_pd[[paste(k, g, "pd")]] <- cbind(data.table(besin = k, grup = g, olcu = sprintf("PD(%.2f−%.2f)", hi, lo)),
                                       ozet(100 * (x0[gi(hi)] - x0[gi(lo)]), 100 * (xr[, gi(hi)] - xr[, gi(lo)])))
  }
  D0 <- 100 * ((dus0[iU] - dus0[iL]) - (yuk0[iU] - yuk0[iL]))
  Dr <- 100 * ((dusr[, iU] - dusr[, iL]) - (yukr[, iU] - yukr[, iL]))
  Dk[[k]] <- cbind(data.table(besin = k, olcu = "D"), ozet(D0, Dr))
  ii <- h$idx$int[["1"]]
  w <- wald_test(h$b0[ii], rep_varyans(h$Brep[, ii, drop = FALSE], OL$scale, OL$rscales), diag(length(ii)))
  h3w[[k]] <- data.table(besin = k, W = w$W, sd = w$sd, p = w$p)
}
e_egri <- rbindlist(e_egri); Dk <- rbindlist(Dk); e_pd <- rbindlist(e_pd); h3w <- rbindlist(h3w)
skE <- function() {
  p0 <- Reduce(`+`, lapply(c(KEYFI), function(k) ANA[[paste0("G1E_", k)]]$cikti0))
  P <- Reduce(`+`, lapply(c(KEYFI), function(k) ANA[[paste0("G1E_", k)]]$Crep))
  pb <- Reduce(`+`, lapply(c(BESIN_YUKSEK), function(k) ANA[[paste0("G1E_", k)]]$cikti0))
  Pb <- Reduce(`+`, lapply(c(BESIN_YUKSEK), function(k) ANA[[paste0("G1E_", k)]]$Crep))
  list(k0 = p0, K = P, b0 = pb, B = Pb)
}
SKE <- skE()
fwrite(merge(Dk, h3w, by = "besin"), file.path(RES, "h3_etkilesim.csv"), bom = TRUE)
fwrite(e_pd, file.path(RES, "h3_egitim_pd.csv"), bom = TRUE)
testler$H3 <- data.table(hipotez = "H3", test = "Sugar-sweetened beverages: income spline × maternal education (Wald)",
                         istatistik = h3w[besin == "icecek", W], sd = h3w[besin == "icecek", sd], p = h3w[besin == "icecek", p])

y_pd <- list(); h4w <- list()
for (k in BESIN) {
  h <- ANA[[paste0("G1Y_", k)]]
  for (s in 1:5) {
    x0 <- h$cikti0[(s - 1) * NG + 1:NG]; xr <- h$Crep[, (s - 1) * NG + 1:NG]
    y_pd[[paste(k, s)]] <- cbind(data.table(besin = k, yas_katman = s, olcu = "PD"), ozet(100 * (x0[i90] - x0[i10]), 100 * (xr[, i90] - xr[, i10])))
  }
  ii <- unlist(h$idx$int)
  w <- wald_test(h$b0[ii], rep_varyans(h$Brep[, ii, drop = FALSE], OL$scale, OL$rscales), diag(length(ii)))
  pdy0 <- vapply(1:5, function(s) 100 * (h$cikti0[(s - 1) * NG + i90] - h$cikti0[(s - 1) * NG + i10]), numeric(1))
  pdyr <- vapply(1:5, function(s) 100 * (h$Crep[, (s - 1) * NG + i90] - h$Crep[, (s - 1) * NG + i10]), numeric(R_ANA))
  wp <- wald_test(pdy0, rep_varyans(pdyr, OL$scale, OL$rscales), cbind(-1, diag(4)))
  h4w[[k]] <- data.table(besin = k, W = w$W, sd = w$sd, p = w$p, W_pd = wp$W, sd_pd = wp$sd, p_pd = wp$p)
}
y_pd <- rbindlist(y_pd); h4w <- rbindlist(h4w)
y_olay <- d[yas_katman == 1, lapply(.SD, sum), .SDcols = paste0("gun_", BESIN)]
fwrite(y_pd, file.path(RES, "h4_yas_pd.csv"), bom = TRUE)
fwrite(h4w, file.path(RES, "h4_yas_wald.csv"), bom = TRUE)
h4r <- y_pd[besin == "et" & yas_katman == 1]
testler$H4 <- data.table(hipotez = "H4", test = "Meat, poultry or fish at 6–23 months: P90 − P10 > 0 (one-sided)",
                         istatistik = h4r$tahmin / h4r$se, sd = NA_real_, p = pnorm(h4r$tahmin / h4r$se, lower.tail = FALSE))

h5s <- ANA$H5_seyrek; h5k <- ANA$H5_sik
pdh5_0 <- 100 * (h5s$cikti0[i10] - h5s$cikti0[i90]); pdh5_r <- 100 * (h5s$Crep[, i10] - h5s$Crep[, i90])
H5oz <- ozet(pdh5_0, pdh5_r)
testler$H5 <- data.table(hipotez = "H5", test = "Legumes among infrequent meat consumers: P10 − P90 < +5 pp (one-sided)",
                         istatistik = (pdh5_0 - 5) / H5oz$se, sd = NA_real_, p = pnorm((pdh5_0 - 5) / H5oz$se))
h5_egri <- rbind(
  data.table(grup = "seyrek", r = IZGARA, p = 100 * h5s$cikti0, alt = 100 * apply(h5s$Crep, 2, quantile, 0.025), ust = 100 * apply(h5s$Crep, 2, quantile, 0.975)),
  data.table(grup = "sik", r = IZGARA, p = 100 * h5k$cikti0, alt = 100 * apply(h5k$Crep, 2, quantile, 0.025), ust = 100 * apply(h5k$Crep, 2, quantile, 0.975)))
buyukluk[["H5"]] <- cbind(data.table(model = "H5", besin = "baklagil|seyrek et", olcu = "P10−P90"), H5oz)
buyukluk[["H5 sik"]] <- cbind(data.table(model = "H5", besin = "baklagil|sık et", olcu = "P10−P90"),
                              ozet(100 * (h5k$cikti0[i10] - h5k$cikti0[i90]), 100 * (h5k$Crep[, i10] - h5k$Crep[, i90])))

testler <- rbindlist(testler, fill = TRUE)
ana5 <- testler$hipotez %in% paste0("H", 1:5)
testler[ana5, p_holm := p.adjust(p, "holm")]
testler[, yon := fifelse(hipotez %in% c("H2", "H4", "H5"), "one-sided", fifelse(ana5, "Wald (chi-square)", ""))]
testler[ana5, p_iki_yanli_esdeger := fifelse(yon == "one-sided", pmin(1, 2 * p), p)]
testler[ana5, p_holm_iki_yanli := p.adjust(p_iki_yanli_esdeger, "holm")]
fwrite(testler, file.path(RES, "hipotez_testleri.csv"), bom = TRUE)
print(testler)

buyukluk <- rbindlist(buyukluk, fill = TRUE)
fwrite(buyukluk, file.path(RES, "gradyan_buyuklukleri.csv"), bom = TRUE)
egri_tablo <- rbindlist(egri_tablo)
fwrite(egri_tablo, file.path(FIGV, "fig1a_egriler.csv"))
fwrite(e_egri, file.path(FIGV, "fig3b_makas.csv"))
fwrite(h5_egri, file.path(FIGV, "fig1c_h5.csv"))
pd_fig <- buyukluk[model == "G1" & olcu %in% c("PD", "PR")]
pd_fig <- merge(dcast(pd_fig, besin ~ olcu, value.var = c("tahmin", "alt", "ust")), sira_tab[, .(besin, en_dik_PD, en_dik_PR)], by = "besin")
fwrite(pd_fig, file.path(FIGV, "fig1b_hiyerarsi.csv"))
ham_ondalik <- rbindlist(lapply(BESIN, function(k) d[, .(besin = k, p = 100 * sum(FAKTOR_FERT * get(paste0("gun_", k))) / sum(FAKTOR_FERT),
                                                         r = sum(FAKTOR_FERT * gelir_sira) / sum(FAKTOR_FERT), n = .N), by = gelir_o10]))
fwrite(ham_ondalik, file.path(FIGV, "fig1a_ham_ondalik.csv"))

bolum("Model tanıları: doğrusallık, kalibrasyon, seyrek uçlar")
dogrusal_test <- rbindlist(lapply(BESIN, function(k) {
  h <- ANA[[paste0("G1_", k)]]; ii <- h$idx$f
  Bm <- gelir_bazi(d$gelir_sira, 4, DUGUM[["4"]])
  a <- coef(lm(d$gelir_sira ~ Bm))[-1]
  N <- MASS::Null(matrix(a, ncol = 1))
  w <- wald_test(h$b0[ii], rep_varyans(h$Brep[, ii], OL$scale, OL$rscales), t(N))
  data.table(besin = k, W = w$W, sd = w$sd, p = w$p)
}))
fwrite(dogrusal_test, file.path(RES, "denetim", "spline_dogrusallik_wald.csv"))
kal <- rbindlist(lapply(BESIN, function(k) {
  h <- ANA[[paste0("G1_", k)]]
  X <- model_tasarim(d, h$sp)$X
  ph <- plogis(as.numeric(X %*% h$b0))
  d[, .(besin = k, gozlenen = sum(FAKTOR_FERT * get(paste0("gun_", k))) / sum(FAKTOR_FERT),
        tahmin = sum(FAKTOR_FERT * ph[.I]) / sum(FAKTOR_FERT), n = .N), by = gelir_o10]
}))
fwrite(kal, file.path(DEN, "kalibrasyon_ondalik.csv"))
seyrek <- rbindlist(lapply(BESIN, function(k) d[, .(besin = k, n = .N, olay = sum(get(paste0("gun_", k)))), by = .(gelir_o10, egitim2)]))
fwrite(seyrek, file.path(DEN, "seyrek_uclar.csv"))
fwrite(cbind(yas_katman = 1, y_olay), file.path(DEN, "h4_6_23ay_olay.csv"))
saveRDS(list(PD0 = PD0, PDrep = PDrep, PR0 = PR0, PRrep = PRrep, SKE = SKE, sk = sk, Lp = Lp, Up = Up, e2_sinir = e2_sinir),
        file.path(ONB, "perde1_ozet.rds"))
