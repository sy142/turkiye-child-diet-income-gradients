bolum("Duyarlılık analizleri (Bölüm 10)")

if (!exists("REP")) REP <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds"))
d <- readRDS(file.path(VERI, "tca2022_cocuk.rds")); setDT(d)
d <- merge(d, readRDS(file.path(VERI, "olcut_degiskenleri.rds")), by = c("birimno", "FERTNO"), sort = FALSE)
setorder(d, birimno, FERTNO)
dg <- readRDS(file.path(ONB, "dugumler.rds")); yas_dugum <- dg$yas; DUGUM <- dg$gelir
P1 <- readRDS(file.path(ONB, "perde1_ozet.rds"))
Lp <- P1$Lp; Up <- P1$Up
GRID_E <- c(IZGARA, Lp, Up)
JD <- seq_len(R_DUY); OLD <- olcek_al(REP, JD)
ozd <- function(nokta, repv) ozet_aralik(nokta, repv, OLD$scale, OLD$rscales)
NG <- length(IZGARA); gi <- function(r) which(abs(IZGARA - r) < 1e-9); i10 <- gi(0.10); i50 <- gi(0.50); i90 <- gi(0.90)
iL <- NG + 1; iU <- NG + 2
d[, gelir_zorluk_k := pmax(2L, gelir_zorluk)]

egri_cikti_g <- function(gruplar, grid = IZGARA) {
  force(gruplar); force(grid)
  function(h, b, w) unlist(lapply(names(gruplar), function(g) {
    gr <- gruplar[[g]]
    secim <- if (is.null(gr$secim)) NULL else h$v[[gr$secim]] == gr$deger
    standart_egri(h$sp, list(X = h$X, idx = h$idx), b, w, secim, gr$duzey, grid)
  }))
}
GR_HEPSI <- list(hepsi = list())
GR_E2 <- list(dusuk = list(secim = "egitim2", deger = 0, duzey = 0), yuksek = list(secim = "egitim2", deger = 1, duzey = 1))
GR_E3 <- list(e1 = list(secim = "egitim3_duy", deger = 1, duzey = 1), e3 = list(secim = "egitim3_duy", deger = 3, duzey = 3))

g1 <- function(onek = "gun_", df = 4, sira = "gelir_sira", dugum = DUGUM[[as.character(df)]], alt = NULL, ekstra = FALSE, grid = IZGARA)
  setNames(lapply(BESIN, function(k) list(aile = "logit", sonuc = paste0(onek, k), f = "spline", df = df, dugum = dugum, egitim = "egitim5",
                                         sira = sira, alt = alt, ekstra = ekstra, cikti = egri_cikti_g(GR_HEPSI, grid))), paste0("G1_", BESIN))
g1e <- function(onek = "gun_", besinler = BESIN, alt = NULL, ekstra = FALSE)
  setNames(lapply(besinler, function(k) list(aile = "logit", sonuc = paste0(onek, k), f = "spline", df = 3, dugum = DUGUM[["3"]],
                                            egitim = "egitim2", etkilesim = "egitim2", duzeyler = c(0, 1), alt = alt, ekstra = ekstra,
                                            cikti = egri_cikti_g(GR_E2, GRID_E))), paste0("G1E_", besinler))

pd_ozet <- function(M, etiket, soru, ol = OLD) {
  rbindlist(lapply(BESIN, function(k) {
    h <- M[[paste0("G1_", k)]]
    p0 <- h$cikti0; P <- h$Crep
    cbind(data.table(analiz = etiket, soru = soru, besin = k, olcu = "PD", n = h$n), ozet_aralik(100 * (p0[i90] - p0[i10]), 100 * (P[, i90] - P[, i10]), ol$scale, ol$rscales))
  }))
}
h1_testi <- function(M, ol = OLD) {
  pd0 <- sapply(BESIN, function(k) { p <- M[[paste0("G1_", k)]]$cikti0; 100 * (p[i90] - p[i10]) })
  pdr <- sapply(BESIN, function(k) { P <- M[[paste0("G1_", k)]]$Crep; 100 * (P[, i90] - P[, i10]) })
  w <- wald_test(pd0, rep_varyans(pdr, ol$scale, ol$rscales), cbind(-1, diag(8)))
  data.table(test = "H1", istatistik = w$W, sd = w$sd, p = w$p, en_dik = BESIN[which.max(pd0)],
             en_dik_siklik = mean(BESIN[apply(pdr, 1, which.max)] == BESIN[which.max(pd0)]))
}
h2_testi <- function(M, k = "icecek") {
  h <- M[[paste0("G1_", k)]]; p0 <- h$cikti0; P <- h$Crep
  A0 <- 100 * (p0[i50] - p0[i10]); Ar <- 100 * (P[, i50] - P[, i10])
  B0 <- 100 * (p0[i90] - p0[i50]) - A0; Br <- 100 * (P[, i90] - P[, i50]) - Ar
  sa <- sqrt(as.numeric(rep_varyans(Ar, OLD$scale, OLD$rscales))); sb <- sqrt(as.numeric(rep_varyans(Br, OLD$scale, OLD$rscales)))
  data.table(test = "H2", istatistik = NA_real_, sd = NA_real_, p = max(pnorm(A0 / sa, lower.tail = FALSE), pnorm(B0 / sb)), A = A0, B = B0)
}
h3_testi <- function(M, k = "icecek", duzey = "1", ol = OLD) {
  h <- M[[paste0("G1E_", k)]]; ii <- unlist(h$idx$int)
  w <- wald_test(h$b0[ii], rep_varyans(h$Brep[, ii, drop = FALSE], ol$scale, ol$rscales), diag(length(ii)))
  Ei <- length(GRID_E); p0 <- h$cikti0; P <- h$Crep
  D0 <- 100 * ((p0[iU] - p0[iL]) - (p0[Ei + iU] - p0[Ei + iL])); Dr <- 100 * ((P[, iU] - P[, iL]) - (P[, Ei + iU] - P[, Ei + iL]))
  cbind(data.table(test = "H3", istatistik = w$W, sd = w$sd, p = w$p), setnames(ozet_aralik(D0, Dr, ol$scale, ol$rscales)[, .(tahmin, alt, ust)], c("D", "D_alt", "D_ust")))
}

DUY <- list(); TEST <- list()
calistir <- function(ad, spes, veri = d) {
  dosya <- file.path(ONB, "bootstrap", paste0("duy_", ad, ".rds"))
  if (file.exists(dosya)) return(readRDS(dosya))
  M <- sure_olc(paste("duyarlılık", ad), modelleri_uydur(spes, veri, REP, JD))
  saveRDS(M, dosya)
  M
}

M <- calistir("01_haftalik", c(g1("hafta_"), g1e("hafta_", KEYFI)))
DUY$d01 <- pd_ozet(M, "01", "Weekly threshold (several times a week or more)")
TEST$d01 <- rbind(h1_testi(M), h2_testi(M), h3_testi(M), fill = TRUE)[, analiz := "01"]

M <- calistir("03_log2", g1(sira = "log2_es_gelir", dugum = dugum_hesapla(d$log2_es_gelir, d$FAKTOR_FERT, 4),
                            grid = agirlikli_yuzdelik(d$log2_es_gelir, d$FAKTOR_FERT, IZGARA)))
DUY$d03 <- pd_ozet(M, "03", "Log2 equivalized income (spline) as exposure")
TEST$d03 <- h1_testi(M)[, analiz := "03"]

M <- calistir("04_kok", g1(sira = "gelir_sira_kok", dugum = dugum_hesapla(d$gelir_sira_kok, d$FAKTOR_FERT, 4)))
DUY$d04 <- pd_ozet(M, "04", "Square-root equivalence scale")
TEST$d04 <- h1_testi(M)[, analiz := "04"]
hm <- match(d$birimno, REP$hane)
e_kok <- rbindlist(lapply(BESIN, function(k) {
  y <- d[[paste0("gun_", k)]]
  e0 <- 8 * agirlikli_kov(y, d$gelir_sira_kok, d$FAKTOR_FERT)
  er <- vapply(JD, function(j) { w <- d$FAKTOR_FERT * REP$M[hm, j]; 8 * agirlikli_kov(y, d$gelir_sira_kok, w) }, numeric(1))
  cbind(data.table(analiz = "04", soru = "Square-root equivalence scale", besin = k, olcu = "E", n = nrow(d)), ozd(e0, er))
}))
DUY$d04e <- e_kok

zorluk_cikti <- function(h, b, w) {
  X <- h$X; ii <- h$idx$kat
  p <- vapply(0:length(ii), function(l) { Xl <- X; Xl[, ii] <- 0; if (l > 0) Xl[, ii[l]] <- 1; sum(w * plogis(Xl %*% b)) / sum(w) }, numeric(1))
  100 * c(p, p[1] - p[length(p)])
}
M <- calistir("05_zorluk", setNames(lapply(BESIN, function(k) list(aile = "logit", sonuc = paste0("gun_", k), f = "yok", kategorik = "gelir_zorluk_k",
                                                                   egitim = "egitim5", cikti = zorluk_cikti)), paste0("Z_", BESIN)))
DUY$d05 <- rbindlist(lapply(BESIN, function(k) {
  h <- M[[paste0("Z_", k)]]; j <- length(h$cikti0)
  cbind(data.table(analiz = "05", soru = "Income difficulty (very easy/easy minus very difficult)", besin = k, olcu = "Kolay−Çok zor", n = h$n),
        ozd(h$cikti0[j], h$Crep[, j]))
}))

e3_sinir <- d[egitim3_duy %in% c(1, 3), .(p05 = agirlikli_yuzdelik(gelir_sira, FAKTOR_FERT, 0.05),
                                          p95 = agirlikli_yuzdelik(gelir_sira, FAKTOR_FERT, 0.95)), by = egitim3_duy]
Lp3 <- max(0.20, max(e3_sinir$p05)); Up3 <- min(0.80, min(e3_sinir$p95))
cat(sprintf("  duyarlılık 6: L'3 = %.4f, U'3 = %.4f
", Lp3, Up3))
sayi_ekle("duy_06_Lp", Lp3); sayi_ekle("duy_06_Up", Up3)
GRID_E3 <- c(IZGARA, Lp3, Up3)
spes6 <- setNames(lapply(KEYFI, function(k) list(aile = "logit", sonuc = paste0("gun_", k), f = "spline", df = 3, dugum = DUGUM[["3"]],
                                                 egitim = "egitim3_duy", etkilesim = "egitim3_duy", duzeyler = 1:3,
                                                 cikti = egri_cikti_g(GR_E3, GRID_E3))), paste0("G1E_", KEYFI))
M <- calistir("06_egitim3", spes6)
TEST$d06 <- rbindlist(lapply(KEYFI, function(k) h3_testi(M, k)[, besin := k]))[, analiz := "06"]

for (df in c(3, 5)) {
  M <- calistir(sprintf("07_df%d", df), g1(df = df))
  DUY[[paste0("d07_", df)]] <- pd_ozet(M, sprintf("07_df%d", df), sprintf("Income spline with %d df", df))
  TEST[[paste0("d07_", df)]] <- h1_testi(M)[, analiz := sprintf("07_df%d", df)]
}

M <- calistir("08_bebeksiz", c(g1(alt = function(v) v$yas_katman != 1), g1e(besinler = KEYFI, alt = function(v) v$yas_katman != 1)))
DUY$d08 <- pd_ozet(M, "08", "Children aged 6–23 months excluded")
TEST$d08 <- rbind(h1_testi(M), h2_testi(M), h3_testi(M), fill = TRUE)[, analiz := "08"]

M <- calistir("09_genis", c(g1(ekstra = TRUE), g1e(besinler = KEYFI, ekstra = TRUE)))
DUY$d09 <- pd_ozet(M, "09", "Extended covariate set")
TEST$d09 <- rbind(h1_testi(M), h2_testi(M), h3_testi(M), fill = TRUE)[, analiz := "09"]

bolum("Duyarlılık 15-16: genel her gün bileşeni (Hakem 3, H3.1)")
d[, gun_sayisi := as.integer(rowSums(as.matrix(.SD))), .SDcols = paste0("gun_", BESIN)]
for (k in BESIN) d[, paste0("diger8_", k) := gun_sayisi - get(paste0("gun_", k))]
J15 <- deneme_J(JD)
calistir_yeni <- function(ad, spes, veri = d)
  agir_onbellek(paste0("duy_", ad, ".rds"), function() sure_olc(paste("duyarlılık", ad), uydur_kip(spes, veri, REP, J15)))
yeni_ozet <- function(M, etiket, soru) {
  if (is.null(M)) return(invisible(NULL))
  olm <- olcek_al(REP, M[[1]]$jler)
  DUY[[paste0("d", etiket)]] <<- pd_ozet(M, etiket, soru, olm)
  TEST[[paste0("d", etiket)]] <<- rbind(h1_testi(M, olm)[, besin := NA_character_],
                                         rbindlist(lapply(BESIN, function(k) h3_testi(M, k, ol = olm)[, besin := k])), fill = TRUE)[
                                           , `:=`(analiz = etiket, replikat = length(M[[1]]$jler))]
}
gunluk_var <- function(v) v$gun_sayisi >= 1
M <- calistir_yeni("15_gunluk_var", c(g1(alt = gunluk_var), g1e(besinler = BESIN, alt = gunluk_var)))
yeni_ozet(M, "15", "Children with at least one daily response across the nine groups (conditioning on an outcome-related variable)")
spes16 <- c(setNames(lapply(BESIN, function(k) list(aile = "logit", sonuc = paste0("gun_", k), f = "spline", df = 4, dugum = DUGUM[["4"]], egitim = "egitim5",
                                                    kategorik = paste0("diger8_", k), cikti = egri_cikti_g(GR_HEPSI))), paste0("G1_", BESIN)),
            setNames(lapply(BESIN, function(k) list(aile = "logit", sonuc = paste0("gun_", k), f = "spline", df = 3, dugum = DUGUM[["3"]],
                                                    egitim = "egitim2", etkilesim = "egitim2", duzeyler = c(0, 1), kategorik = paste0("diger8_", k),
                                                    cikti = egri_cikti_g(GR_E2, GRID_E))), paste0("G1E_", BESIN)))
M <- calistir_yeni("16_diger8_kovaryat", spes16)
yeni_ozet(M, "16", "Adjusted for the number of daily responses in the other eight groups (categorical; outcome-related covariate)")

bolum("Duyarlılık 2: sıralı model")
polr_dosya <- file.path(ONB, "bootstrap", "duy_02_sirali.rds")
if (!file.exists(polr_dosya)) {
  tas <- model_tasarim(d, list(f = "spline", df = 4, dugum = DUGUM[["4"]], egitim = "egitim5"))
  X <- tas$X[, -1]; idf <- tas$idx$f - 1
  Bg <- gelir_bazi(c(0.10, 0.90), 4, DUGUM[["4"]])
  sirali <- function(k, w, bas = NULL) {
    y <- factor(d[[paste0("sira_", k)]], levels = 1:5, ordered = TRUE)
    f <- suppressWarnings(tryCatch(MASS::polr(y ~ X, weights = w / mean(w), method = "logistic", start = bas, Hess = FALSE), error = function(e) MASS::polr(y ~ X, weights = w / mean(w), method = "logistic", Hess = FALSE)))
    list(fark = sum((Bg[2, ] - Bg[1, ]) * coef(f)[idf]), bas = c(coef(f), f$zeta))
  }
  future::plan(future::multisession, workers = ISCI)
  sonuc <- lapply(BESIN, function(k) {
    s0 <- sirali(k, d$FAKTOR_FERT)
    rr <- unlist(future.apply::future_lapply(JD, function(j) sirali(k, d$FAKTOR_FERT * REP$M[hm, j], s0$bas)$fark,
                                             future.seed = NULL, future.packages = c("MASS", "stats")))
    list(nokta = s0$fark, rep = rr)
  })
  future::plan(future::sequential)
  names(sonuc) <- BESIN
  saveRDS(sonuc, polr_dosya)
}
S <- readRDS(polr_dosya)
DUY$d02 <- rbindlist(lapply(BESIN, function(k) cbind(data.table(analiz = "02", soru = "Ordinal model (five frequency levels), latent P90 − P10", besin = k,
                                                                 olcu = "Latent logit difference", n = nrow(d)), ozd(S[[k]]$nokta, S[[k]]$rep))))
pdS <- sapply(BESIN, function(k) S[[k]]$nokta); prS <- sapply(BESIN, function(k) S[[k]]$rep)
w <- wald_test(pdS, rep_varyans(prS, OLD$scale, OLD$rscales), cbind(-1, diag(8)))
TEST$d02 <- data.table(test = "H1", istatistik = w$W, sd = w$sd, p = w$p, en_dik = BESIN[which.max(pdS)],
                       en_dik_siklik = mean(BESIN[apply(prS, 1, which.max)] == BESIN[which.max(pdS)]), analiz = "02")

bolum("Duyarlılık 10: tasarım etkisi şişirmesi")
tt <- fread(file.path(RES, "hipotez_testleri.csv"))[hipotez %in% paste0("H", 1:5)]
deff <- rbindlist(lapply(c(1, 2, 3), function(f) {
  x <- copy(tt)
  x[hipotez %in% c("H1", "H3"), p := pchisq(istatistik / f, sd, lower.tail = FALSE)]
  x[hipotez %in% c("H4"), p := pnorm(istatistik / sqrt(f), lower.tail = FALSE)]
  x[hipotez %in% c("H5"), p := pnorm(istatistik / sqrt(f))]
  if (f > 1) {
    h2 <- fread(file.path(RES, "h2_kontrastlar.csv"))[besin == "icecek"]
    zA <- qnorm(h2$pA, lower.tail = FALSE) / sqrt(f); zB <- qnorm(h2$pB) / sqrt(f)
    x[hipotez == "H2", p := max(pnorm(zA, lower.tail = FALSE), pnorm(zB))]
  }
  x[, p_holm := p.adjust(p, "holm")]
  x[, p_iki_yanli_esdeger := fifelse(hipotez %in% c("H2", "H4", "H5"), pmin(1, 2 * p), p)]
  x[, p_holm_iki_yanli := p.adjust(p_iki_yanli_esdeger, "holm")]
  x[, .(deff = f, etiket = if (f == 1) "Household-cluster bootstrap variance (no additional inflation)" else
          sprintf("Additional variance inflation ×%d over the household-cluster bootstrap variance", f),
        hipotez, p, p_holm, sonuc_05 = p_holm < 0.05, p_iki_yanli_esdeger, p_holm_iki_yanli)]
}))
fwrite(deff, file.path(RES, "duyarlilik_deff.csv"), bom = TRUE)
print(dcast(deff, hipotez ~ deff, value.var = "p_holm"))

bolum("Duyarlılık 10 ek: hane kümeli bootstrap varyansının basit rastgele örneklemeye oranı")
JA_ <- seq_len(R_ANA); OLA_ <- olcek_al(REP, JA_)
kish <- nrow(d) * sum(d$FAKTOR_FERT^2) / sum(d$FAKTOR_FERT)^2
deff_oran <- rbindlist(lapply(ODAK, function(k) {
  y <- d[[paste0("gun_", k)]]
  p0 <- sum(d$FAKTOR_FERT * y) / sum(d$FAKTOR_FERT)
  r <- vapply(JA_, function(j) { w <- d$FAKTOR_FERT * REP$M[hm, j]; sum(w * y) / sum(w) }, numeric(1))
  v_boot <- as.numeric(rep_varyans(r, OLA_$scale, OLA_$rscales))
  v_bro <- p0 * (1 - p0) / nrow(d)
  data.table(besin = k, olcu = "Weighted share consuming daily", tahmin = 100 * p0, n = nrow(d), replikat = R_ANA,
             se_bootstrap = 100 * sqrt(v_boot), se_basit_rastgele = 100 * sqrt(v_bro), varyans_orani = v_boot / v_bro,
             kish_agirlik_deff = kish, kumelenme_orani = (v_boot / v_bro) / kish)
}))
fwrite(deff_oran, file.path(RES, "duyarlilik_deff_oran.csv"), bom = TRUE)
print(deff_oran[, .(besin, tahmin = round(tahmin, 1), varyans_orani = round(varyans_orani, 2), kish = round(kish_agirlik_deff, 2), kumelenme = round(kumelenme_orani, 2))])

bolum("Duyarlılık 11: gelir sırası her replikatta yeniden")
sira_dosya <- file.path(ONB, "bootstrap", "duy_11_sira.rds")
if (!file.exists(sira_dosya)) {
  J11 <- seq_len(200)
  sp <- g1()
  tas <- lapply(sp, function(s) model_tasarim(d, s))
  b0 <- lapply(BESIN, function(k) hizli_logit(tas[[paste0("G1_", k)]]$X, d[[paste0("gun_", k)]], d$FAKTOR_FERT)$b)
  names(b0) <- BESIN
  bir <- function(j) {
    w <- d$FAKTOR_FERT * REP$M[hm, j]
    s <- w > 0
    r <- rep(NA_real_, nrow(d)); r[s] <- agirlikli_sira(d$es_gelir[s], w[s]); r[!s] <- 0.5
    v <- copy(d); v[, gelir_sira := r]
    vapply(BESIN, function(k) {
      h <- list(sp = sp[[paste0("G1_", k)]]); t2 <- model_tasarim(v, h$sp)
      b <- hizli_logit(t2$X, d[[paste0("gun_", k)]], w, b0[[k]])$b
      e <- standart_egri(h$sp, t2, b, w, NULL, NULL, c(0.10, 0.90))
      100 * (e[2] - e[1])
    }, numeric(1))
  }
  future::plan(future::multisession, workers = ISCI)
  rr <- do.call(rbind, future.apply::future_lapply(J11, bir, future.seed = NULL, future.packages = c("data.table", "splines", "stats")))
  future::plan(future::sequential)
  saveRDS(rr, sira_dosya)
}
rr <- readRDS(sira_dosya)
ana_pd <- fread(file.path(RES, "gradyan_buyuklukleri.csv"))[model == "G1" & olcu == "PD"]
OL11 <- list(scale = REP$scale * (R_ANA - 1) / (200 - 1), rscales = rep(1, 200))
DUY$d11 <- rbindlist(lapply(BESIN, function(k) {
  o <- ozet_aralik(ana_pd[besin == k, tahmin], rr[, k], OL11$scale, OL11$rscales)
  cbind(data.table(analiz = "11", soru = "Income rank recomputed in each replicate (200 replicates)", besin = k, olcu = "PD", n = nrow(d)), o)
}))
pd11_0 <- setNames(ana_pd$tahmin[match(BESIN, ana_pd$besin)], BESIN)
w11 <- wald_test(pd11_0, rep_varyans(rr[, BESIN], OL11$scale, OL11$rscales), cbind(-1, diag(8)))
TEST$d11 <- data.table(test = "H1", istatistik = w11$W, sd = w11$sd, p = w11$p, en_dik = BESIN[which.max(pd11_0)],
                       en_dik_siklik = mean(BESIN[apply(rr[, BESIN], 1, which.max)] == BESIN[which.max(pd11_0)]), analiz = "11")

bolum("Duyarlılık 11 ek: H3 (şekerli içecek) ve dokuz E_k, sıra her replikatta yeniden")
sp11e <- g1e(besinler = "icecek")$G1E_icecek
tas11e <- model_tasarim(d, sp11e)
b0_11e <- hizli_logit(tas11e$X, d$gun_icecek, d$FAKTOR_FERT)$b
D11_ <- function(t2, b, w) {
  dus <- standart_egri(sp11e, t2, b, w, d$egitim2 == 0, 0, c(Lp, Up))
  yuk <- standart_egri(sp11e, t2, b, w, d$egitim2 == 1, 1, c(Lp, Up))
  100 * ((dus[2] - dus[1]) - (yuk[2] - yuk[1]))
}
EK11 <- agir_onbellek("duy_11_ek.rds", function() {
  J11e <- deneme_J(seq_len(200))
  bir_ek <- function(j) {
    w <- d$FAKTOR_FERT * REP$M[hm, j]
    s <- w > 0
    r <- rep(NA_real_, nrow(d)); r[s] <- agirlikli_sira(d$es_gelir[s], w[s]); r[!s] <- 0.5
    v <- copy(d); v[, gelir_sira := r]
    t2 <- model_tasarim(v, sp11e)
    f <- hizli_logit(t2$X, d$gun_icecek, w, b0_11e)
    E <- vapply(BESIN, function(k) 8 * agirlikli_kov(d[[paste0("gun_", k)]], r, w), numeric(1))
    list(b = f$b, yakinsadi = f$yakinsadi, D = D11_(t2, f$b, w), E = E)
  }
  sonuc <- sure_olc("duyarlılık 11 ek", paralel_lapply(J11e, bir_ek))
  list(jler = J11e, B = do.call(rbind, lapply(sonuc, `[[`, "b")), yak = vapply(sonuc, `[[`, logical(1), "yakinsadi"),
       D = vapply(sonuc, `[[`, numeric(1), "D"), E = do.call(rbind, lapply(sonuc, `[[`, "E")))
})
if (!is.null(EK11)) {
  OL11e <- list(scale = REP$scale * (R_ANA - 1) / (length(EK11$jler) - 1), rscales = rep(1, length(EK11$jler)))
  ii11 <- unlist(tas11e$idx$int)
  w11e <- wald_test(b0_11e[ii11], rep_varyans(EK11$B[, ii11, drop = FALSE], OL11e$scale, OL11e$rscales), diag(length(ii11)))
  D11_0 <- D11_(tas11e, b0_11e, d$FAKTOR_FERT)
  TEST$d11_h3 <- cbind(data.table(test = "H3", istatistik = w11e$W, sd = w11e$sd, p = w11e$p),
                       setnames(ozet_aralik(D11_0, EK11$D, OL11e$scale, OL11e$rscales)[, .(tahmin, alt, ust)], c("D", "D_alt", "D_ust")))[
                         , `:=`(analiz = "11", besin = "icecek", replikat = length(EK11$jler), replikat_yakinsama = mean(EK11$yak))]
  DUY$d11e <- rbindlist(lapply(BESIN, function(k) {
    e0 <- 8 * agirlikli_kov(d[[paste0("gun_", k)]], d$gelir_sira, d$FAKTOR_FERT)
    cbind(data.table(analiz = "11", soru = sprintf("Income rank recomputed in each replicate (%d replicates)", length(EK11$jler)), besin = k, olcu = "E", n = nrow(d)),
          ozet_aralik(e0, EK11$E[, k], OL11e$scale, OL11e$rscales))
  }))
}

bolum("Duyarlılık 12: logit marjinal etkilerle ayrıştırma")
ays12_dosya <- file.path(ONB, "bootstrap", "duy_12_ayristirma.rds")
ornek_tas <- model_tasarim(d, list(f = "spline", df = 4, dugum = DUGUM[["4"]], egitim = "egitim5"))
cn <- colnames(ornek_tas$X)
GRUP <- list(gelir = ornek_tas$idx$f, egitim = grep("^factor.egitim5", cn), yas = grep("^yas", cn),
             cinsiyet = which(cn == "kiz"), kompozisyon = grep("^k(0_5|6_13|14_17|18_64|65)", cn))
ame_ayr <- function(h, b, w) {
  X <- h$X; y <- h$y; r <- h$v$gelir_sira
  wn <- w / sum(w); rc <- r - sum(wn * r)
  p <- plogis(as.numeric(X %*% b)); m <- sum(wn * p * (1 - p))
  kov <- as.numeric(crossprod(X, wn * rc)); katki <- 8 * m * b * kov
  E <- 8 * sum(wn * y * rc)
  gr <- h$sp$gruplar
  k <- c(gelir = sum(katki[gr$gelir]), egitim = sum(katki[gr$egitim]), yas = sum(katki[gr$yas]), cinsiyet = sum(katki[gr$cinsiyet]),
         kompozisyon = sum(katki[gr$kompozisyon]))
  c(E = E, k, artik = E - sum(k))
}
M <- calistir("12_ame", setNames(lapply(BESIN, function(k) list(aile = "logit", sonuc = paste0("gun_", k), f = "spline", df = 4, dugum = DUGUM[["4"]],
                                                                egitim = "egitim5", gruplar = GRUP, cikti = ame_ayr)), paste0("A_", BESIN)))
nm12 <- c("E", "gelir", "egitim", "yas", "cinsiyet", "kompozisyon", "artik")
DUY$d12 <- rbindlist(lapply(BESIN, function(k) {
  h <- M[[paste0("A_", k)]]
  rbindlist(lapply(seq_along(nm12), function(j) cbind(data.table(analiz = "12", soru = "Decomposition with logit average marginal effects", besin = k,
                                                                  olcu = nm12[j], n = h$n), ozd(h$cikti0[j], h$Crep[, j]))))
}))

bolum("Duyarlılık 14: karşılanabilirlik ve hedefleme")
SAB <- readRDS(file.path(ONB, "sabitler_kullanilan.rds"))
d14 <- list()
yak <- function(y, sec) { n0 <- sum(d$FAKTOR_FERT * sec * y) / sum(d$FAKTOR_FERT * y)
  r <- vapply(JD, function(j) { w <- d$FAKTOR_FERT * REP$M[hm, j]; sum(w * sec * y) / sum(w * y) }, numeric(1)); ozd(100 * n0, 100 * r) }
for (k in c("et", "baklagil")) {
  y <- d[[paste0("seyrek_gun_", k)]]
  d14[[length(d14) + 1]] <- cbind(data.table(analiz = "14", soru = "Targeting outcome defined as not daily", besin = k, olcu = "Share reached, bottom 40% by income", n = nrow(d)),
                                  yak(y, d$gelir_sira < 0.40))
  d14[[length(d14) + 1]] <- cbind(data.table(analiz = "14", soru = "Targeting outcome defined as not daily", besin = k, olcu = "Share reached, benchmark rule", n = nrow(d)),
                                  yak(y, d$olcut_alti == 1))
}
DUY$d14 <- rbindlist(d14)

bolum("Duyarlılık modellerinin protokolü (model_protokolu.csv'ye eklenir)")
duy_dosya <- c("01_haftalik", "03_log2", "04_kok", "05_zorluk", "06_egitim3", "07_df3", "07_df5", "08_bebeksiz", "09_genis", "12_ame", "15_gunluk_var", "16_diger8_kovaryat")
dprot <- rbindlist(lapply(duy_dosya, function(ad) {
  f <- file.path(ONB, "bootstrap", paste0("duy_", ad, ".rds"))
  if (!file.exists(f)) return(NULL)
  protokol_satirlari(readRDS(f), paste0("duy", ad, "_"), d)
}))
if (!is.null(EK11)) dprot <- rbind(dprot, data.table(model = "duy11_ek_G1E_icecek", sonuc = "gun_icecek", n_uyum = nrow(d), olay = sum(d$gun_icecek), parametre = length(b0_11e),
                                                     yakinsadi = TRUE, replikat_yakinsama = mean(EK11$yak), egitim = "egitim2", etkilesim = "egitim2", f = "spline", df = 3,
                                                     alias_nokta = hizli_logit(tas11e$X, d$gun_icecek, d$FAKTOR_FERT)$alias, alias_replikat_hepsinde = sum(colSums(EK11$B != 0) == 0),
                                                     replikat_asiri_katsayi = sum(apply(abs(EK11$B), 1, max) > ASIRI_B), replikat_en_buyuk_mutlak_katsayi = max(abs(EK11$B)),
                                                     replikat = nrow(EK11$B)), fill = TRUE)
pdos <- file.path(RES, "model_protokolu.csv")
prot_eski <- if (file.exists(pdos)) fread(pdos)[!grepl("^duy", model)] else NULL
fwrite(rbind(prot_eski, dprot, fill = TRUE), pdos, bom = TRUE)
cat(sprintf("  duyarlılık modelleri: %d; nokta yakınsamayan %d; replikat yakınsaması en düşük %.4f; alias (nokta) > 0: %d; |b| > %d olan replikat içeren model: %s
",
            nrow(dprot), sum(!dprot$yakinsadi), min(dprot$replikat_yakinsama), sum(dprot$alias_nokta > 0, na.rm = TRUE), ASIRI_B,
            paste(dprot[replikat_asiri_katsayi > 0, sprintf("%s %d/%d (en büyük %.1f)", model, replikat_asiri_katsayi, replikat, replikat_en_buyuk_mutlak_katsayi)], collapse = "; ")))

duy <- rbindlist(DUY, fill = TRUE)
fwrite(duy, file.path(RES, "duyarlilik_tum.csv"), bom = TRUE)
fwrite(rbindlist(TEST, fill = TRUE), file.path(RES, "duyarlilik_testler.csv"), bom = TRUE)
fwrite(rbind(ana_pd[, .(analiz = "00", soru = "Main analysis", besin, olcu, tahmin, alt, ust)],
             duy[olcu == "PD", .(analiz, soru, besin, olcu, tahmin, alt, ust)], fill = TRUE), file.path(FIGV, "figS_duyarlilik_orman.csv"))
print(rbindlist(TEST, fill = TRUE))
