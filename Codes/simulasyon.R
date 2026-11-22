source("Codes/adimlar/00_ortak.R")
source("Codes/adimlar/04_motor.R")
bolum("Perde IV, halka 7: S1 plasmode simülasyonu")

arg <- commandArgs(trailingOnly = TRUE)
MOD <- if (length(arg)) arg[1] else "ana"
N_TEKRAR <- if (MOD == "pilot") 50L else 1000L
N_BOOT_ALT <- if (MOD == "pilot") 10L else 200L
N_BOOT_R <- 100L
N_TABAKA <- if (MOD == "pilot") 10L else 200L
SDIR <- file.path(ONB, "simulasyon", MOD)
dir.create(SDIR, recursive = TRUE, showWarnings = FALSE)

d <- readRDS(file.path(VERI, "tca2022_cocuk.rds")); setDT(d)
setorder(d, birimno, FERTNO)
dg <- readRDS(file.path(ONB, "dugumler.rds")); yas_dugum <- dg$yas; DUGUM <- dg$gelir
ANA <- readRDS(file.path(ONB, "bootstrap", "ana_modeller.rds"))
REP <- local({ r <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds")); list(M = r$M[, seq_len(N_BOOT_R)], hane = r$hane, scale = r$scale) })
hv_dosya <- file.path(ONB, "maihda", "hane_varyansi.rds")
if (!file.exists(hv_dosya)) stop("S1, MAIHDA Model 2'nin hane varyansını gerektirir: ", hv_dosya)
SIGMA_V <- readRDS(hv_dosya)
cat("  MAIHDA'dan okunan σ_v (Model 2 posterior medyanı):\n"); print(round(SIGMA_V, 3))
H3_BESIN <- c("icecek", "tatli")
SENARYO <- c("i", "ii", "iii", "iv", "v")
GH <- statmod_gh <- local({
  n <- 100; i <- seq_len(n - 1); b <- sqrt(i / 2)
  J <- matrix(0, n, n); J[cbind(i, i + 1)] <- b; J[cbind(i + 1, i)] <- b
  e <- eigen(J, symmetric = TRUE)
  list(x = e$values * sqrt(2), w = e$vectors[1, ]^2)
})
marjinal_p <- function(eta, s) as.numeric(plogis(outer(eta, s * GH$x, "+")) %*% GH$w)

w0 <- d$FAKTOR_FERT
hane_id <- d$birimno
H <- max(hane_id)
G_ham <- d$GELIR_HANE

spec_g1 <- function(dugum) list(aile = "logit", f = "spline", df = 4, dugum = dugum, egitim = "egitim5")
spec_e <- function(dugum) list(aile = "logit", f = "spline", df = 3, dugum = dugum, egitim = "egitim2", etkilesim = "egitim2", duzeyler = c(0, 1))
spec_e0 <- function(dugum) list(aile = "logit", f = "spline", df = 3, dugum = dugum, egitim = "egitim2")

dogruluk <- local({
  T1 <- lapply(BESIN, function(k) ANA[[paste0("G1_", k)]]$b0); names(T1) <- BESIN
  TE <- lapply(H3_BESIN, function(k) ANA[[paste0("G1E_", k)]]$b0); names(TE) <- H3_BESIN
  X0 <- model_tasarim(d, spec_e0(DUGUM[["3"]]))$X
  TN <- lapply(H3_BESIN, function(k) hizli_logit(X0, d[[paste0("gun_", k)]], w0)$b); names(TN) <- H3_BESIN
  list(T1 = T1, TE = TE, TN = TN)
})
GOZLENEN_PD <- sapply(BESIN, function(k) { p <- ANA[[paste0("G1_", k)]]$cikti0; 100 * (p[which(abs(IZGARA - 0.9) < 1e-9)] - p[which(abs(IZGARA - 0.1) < 1e-9)]) })
P1_OZ <- readRDS(file.path(ONB, "perde1_ozet.rds")); P1_LP <- P1_OZ$Lp; P1_UP <- P1_OZ$Up
GOZ_GB <- fread(file.path(RES, "gradyan_buyuklukleri.csv"), encoding = "UTF-8")[model == "G1" & olcu %in% c("p10", "p50", "p90")]
GOZ_D <- local({
  h <- fread(file.path(RES, "h3_egitim_pd.csv"), encoding = "UTF-8")[olcu == "PD(U'−L')"]
  sapply(H3_BESIN, function(k) h[besin == k & grup == "dusuk", tahmin] - h[besin == k & grup == "yuksek", tahmin])
})
rm(ANA); invisible(gc())

kalibre <- function(eta, s, hedef) {
  f <- function(c) sum(w0 * marjinal_p(eta + c, s)) / sum(w0) - hedef
  aralik <- c(-30, 30)
  stopifnot(f(aralik[1]) < 0, f(aralik[2]) > 0)
  uniroot(f, aralik, tol = 1e-11)$root
}
X_T1 <- model_tasarim(d, spec_g1(DUGUM[["4"]]))$X
X_TE <- model_tasarim(d, spec_e(DUGUM[["3"]]))$X
X_TN <- model_tasarim(d, spec_e0(DUGUM[["3"]]))$X
idx_T1 <- model_tasarim(d, spec_g1(DUGUM[["4"]]))$idx
idx_TE <- model_tasarim(d, spec_e(DUGUM[["3"]]))$idx
Bg_T1 <- gelir_bazi(c(0.10, 0.90), 4, DUGUM[["4"]])
olcekli <- function(b, c_) { b[-1] <- b[-1] * c_; b }
HEDEF <- list(T1 = sapply(BESIN, function(k) sum(w0 * plogis(as.numeric(X_T1 %*% dogruluk$T1[[k]]))) / sum(w0)),
              TE = sapply(H3_BESIN, function(k) sum(w0 * plogis(as.numeric(X_TE %*% dogruluk$TE[[k]]))) / sum(w0)),
              TN = sapply(H3_BESIN, function(k) sum(w0 * plogis(as.numeric(X_TN %*% dogruluk$TN[[k]]))) / sum(w0)))
marjinal_egri <- function(X, b, idx_f, idx_int, k, hedef, dugum, df, r = c(0.10, 0.90), secim = NULL, duzey = NULL) {
  kk <- kalibre(as.numeric(X %*% b), SIGMA_V[[k]], hedef)
  bf <- b; bf[c(idx_f, unlist(idx_int))] <- 0
  e0 <- as.numeric(X %*% bf) + kk
  Bg <- gelir_bazi(r, df, dugum)
  ww <- if (is.null(secim)) w0 else w0 * secim
  vapply(seq_along(r), function(i) {
    sh <- sum(Bg[i, ] * b[idx_f])
    if (!is.null(duzey)) sh <- sh + sum(Bg[i, ] * b[idx_int[[as.character(duzey)]]])
    sum(ww * marjinal_p(e0 + sh, SIGMA_V[[k]])) / sum(ww)
  }, numeric(1))
}
marjinal_pd <- function(b, k) {
  p <- marjinal_egri(X_T1, b, idx_T1$f, NULL, k, HEDEF$T1[[k]], DUGUM[["4"]], 4)
  100 * (p[2] - p[1])
}
OLCEK <- sapply(BESIN, function(k) {
  f <- function(c_) marjinal_pd(olcekli(dogruluk$T1[[k]], c_), k) - GOZLENEN_PD[[k]]
  stopifnot(f(1) < 0, f(8) > 0)
  uniroot(f, c(1, 8), tol = 1e-5)$root
})
cat("  koşullu ölçek çarpanları (marjinal PD = gözlenen G1 PD, yaygınlık = gözlenen):\n"); print(round(OLCEK, 3))
dogruluk$T1 <- setNames(lapply(BESIN, function(k) olcekli(dogruluk$T1[[k]], OLCEK[[k]])), BESIN)
dogruluk$TE <- setNames(lapply(H3_BESIN, function(k) olcekli(dogruluk$TE[[k]], OLCEK[[k]])), H3_BESIN)
dogruluk$TN <- setNames(lapply(H3_BESIN, function(k) olcekli(dogruluk$TN[[k]], OLCEK[[k]])), H3_BESIN)
KAL <- list(
  T1 = sapply(BESIN, function(k) kalibre(as.numeric(X_T1 %*% dogruluk$T1[[k]]), SIGMA_V[[k]], HEDEF$T1[[k]])),
  TE = sapply(H3_BESIN, function(k) kalibre(as.numeric(X_TE %*% dogruluk$TE[[k]]), SIGMA_V[[k]], HEDEF$TE[[k]])),
  TN = sapply(H3_BESIN, function(k) kalibre(as.numeric(X_TN %*% dogruluk$TN[[k]]), SIGMA_V[[k]], HEDEF$TN[[k]])))
dogrulama <- rbindlist(lapply(BESIN, function(k) {
  p <- marjinal_egri(X_T1, dogruluk$T1[[k]], idx_T1$f, NULL, k, HEDEF$T1[[k]], DUGUM[["4"]], 4, r = c(0.10, 0.50, 0.90))
  yay <- sum(w0 * marjinal_p(as.numeric(X_T1 %*% dogruluk$T1[[k]]) + KAL$T1[[k]], SIGMA_V[[k]])) / sum(w0)
  data.table(besin = k, olcek = OLCEK[[k]], kesisim_kaydirma = KAL$T1[[k]], yayginlik_gozlenen = 100 * HEDEF$T1[[k]], yayginlik_uretim = 100 * yay,
             p10 = 100 * p[1], p50 = 100 * p[2], p90 = 100 * p[3],
             p10_gozlenen = GOZ_GB[besin == k & olcu == "p10", tahmin], p50_gozlenen = GOZ_GB[besin == k & olcu == "p50", tahmin],
             p90_gozlenen = GOZ_GB[besin == k & olcu == "p90", tahmin],
             pd_uretim = 100 * (p[3] - p[1]), pd_gozlenen = GOZLENEN_PD[[k]],
             E_uretim = 8 * agirlikli_kov(marjinal_p(as.numeric(X_T1 %*% dogruluk$T1[[k]]) + KAL$T1[[k]], SIGMA_V[[k]]), d$gelir_sira, w0),
             E_gozlenen = 8 * agirlikli_kov(d[[paste0("gun_", k)]], d$gelir_sira, w0))
}))
dogrulama_d <- rbindlist(lapply(H3_BESIN, function(k) {
  dd <- function(m) {
    X <- if (m == "TE") X_TE else X_TN
    b <- dogruluk[[m]][[k]]
    if (m == "TN") {
      p_d <- marjinal_egri(X_TN, b, model_tasarim(d, spec_e0(DUGUM[["3"]]))$idx$f, NULL, k, HEDEF$TN[[k]], DUGUM[["3"]], 3, r = c(P1_LP, P1_UP), secim = d$egitim2 == 0)
      p_y <- marjinal_egri(X_TN, b, model_tasarim(d, spec_e0(DUGUM[["3"]]))$idx$f, NULL, k, HEDEF$TN[[k]], DUGUM[["3"]], 3, r = c(P1_LP, P1_UP), secim = d$egitim2 == 1)
    } else {
      p_d <- marjinal_egri(X_TE, b, idx_TE$f, idx_TE$int, k, HEDEF$TE[[k]], DUGUM[["3"]], 3, r = c(P1_LP, P1_UP), secim = d$egitim2 == 0, duzey = NULL)
      p_y <- marjinal_egri(X_TE, b, idx_TE$f, idx_TE$int, k, HEDEF$TE[[k]], DUGUM[["3"]], 3, r = c(P1_LP, P1_UP), secim = d$egitim2 == 1, duzey = 1)
    }
    100 * ((p_d[2] - p_d[1]) - (p_y[2] - p_y[1]))
  }
  data.table(besin = k, D_uretim_TE = dd("TE"), D_gozlenen_TE = GOZ_D[[k]], D_uretim_TN = dd("TN"))
}))
dogrulama <- merge(dogrulama, dogrulama_d, by = "besin", all.x = TRUE)
fwrite(dogrulama, file.path(RES, "s1_kosullu_olcek.csv"), bom = TRUE)
print(dogrulama[, .(besin, olcek = round(olcek, 3), yay_g = round(yayginlik_gozlenen, 2), yay_u = round(yayginlik_uretim, 2),
                    pd_u = round(pd_uretim, 2), pd_g = round(pd_gozlenen, 2), D_TE = round(D_uretim_TE, 2), D_TN = round(D_uretim_TN, 2))])
stopifnot(max(abs(dogrulama$yayginlik_uretim - dogrulama$yayginlik_gozlenen)) < 0.1, max(abs(dogrulama$pd_uretim - dogrulama$pd_gozlenen)) < 0.01)

gercek_gelir <- function() {
  g <- G_ham
  k1000 <- g %% 1000 == 0; k500 <- !k1000 & g %% 500 == 0
  hg <- unique(data.table(h = hane_id, g = g, k1000, k500))
  hg[, gs := g + fifelse(k1000, runif(.N, -500, 500), fifelse(k500, runif(.N, -250, 250), 0))]
  hg$gs[match(hane_id, hg$h)]
}
gozlenen_gelir <- function(gs, sen) {
  hg <- unique(data.table(h = hane_id, gs = gs))
  x <- hg$gs
  yuv <- pmax(1000, 1000 * round(x / 1000))
  x <- switch(sen, i = x, ii = yuv, iii = exp(log(x) + rnorm(length(x), 0, 0.2)), iv = exp(log(x) + rnorm(length(x), 0, 0.4)),
              v = { z <- exp(log(x) + rnorm(length(x), 0, 0.4)); pmax(1000, 1000 * round(z / 1000)) })
  x[match(hane_id, hg$h)]
}
sira_yap <- function(g) agirlikli_sira(g / d$oecd, w0)

pd_ve_if <- function(X, y, b, idx_f, idx_int, dugum, df, grup = NULL, duzey = NULL) {
  p <- plogis(as.numeric(X %*% b))
  wn <- w0 / mean(w0)
  A <- crossprod(X * (wn * p * (1 - p)), X)
  Ai <- solve(A)
  U <- X * (wn * (y - p))
  Uh <- rowsum(U, hane_id)
  V <- (nrow(Uh) / (nrow(Uh) - 1)) * Ai %*% crossprod(Uh) %*% Ai
  bf <- b; bf[c(idx_f, unlist(idx_int))] <- 0
  eta0 <- as.numeric(X %*% bf)
  Bg <- gelir_bazi(c(0.10, 0.90), df, dugum)
  egri <- function(r_i) {
    s <- as.numeric(Bg[r_i, ] %*% b[idx_f])
    pr <- plogis(eta0 + s)
    Xr <- X; Xr[, idx_f] <- matrix(Bg[r_i, ], nrow(X), length(idx_f), byrow = TRUE)
    list(p = sum(w0 * pr) / sum(w0), g = as.numeric(crossprod(Xr, w0 * pr * (1 - pr))) / sum(w0))
  }
  a <- egri(1); z <- egri(2)
  gpd <- z$g - a$g
  list(pd = 100 * (z$p - a$p), se = 100 * sqrt(as.numeric(t(gpd) %*% V %*% gpd)), ifh = 100 * as.numeric(Uh %*% Ai %*% gpd),
       b = b, V = V)
}

tek_tekrar <- function(t, sen, tohum_taban) {
  set.seed(TOHUM$simulasyon * 10 + t)
  gs <- gercek_gelir()
  r_star <- sira_yap(gs)
  z_hane <- rnorm(H)[hane_id]
  tohum_sonuc <- TOHUM$simulasyon * 10 + 500000L + t
  stopifnot(tohum_taban + t != tohum_sonuc)
  set.seed(tohum_taban + t)
  g_obs <- gozlenen_gelir(gs, sen)
  r_obs <- sira_yap(g_obs)
  vstar <- copy(d); vstar[, gelir_sira := r_star]
  vobs <- copy(d); vobs[, gelir_sira := r_obs]
  dg4 <- dugum_hesapla(r_obs, w0, 4); dg3 <- dugum_hesapla(r_obs, w0, 3)
  Xs1 <- model_tasarim(vstar, spec_g1(DUGUM[["4"]]))$X
  XsE <- model_tasarim(vstar, spec_e(DUGUM[["3"]]))$X
  XsN <- model_tasarim(vstar, spec_e0(DUGUM[["3"]]))$X
  t1 <- model_tasarim(vobs, spec_g1(dg4)); tE <- model_tasarim(vobs, spec_e(dg3))
  set.seed(tohum_sonuc)
  uret <- function(eta, k) rbinom(length(eta), 1, plogis(eta + SIGMA_V[[k]] * z_hane))
  E_gercek <- sapply(BESIN, function(k) 8 * agirlikli_kov(marjinal_p(as.numeric(Xs1 %*% dogruluk$T1[[k]]) + KAL$T1[[k]], SIGMA_V[[k]]), r_star, w0))
  pd <- se <- E <- setNames(numeric(9), BESIN); IF <- matrix(0, H, 9)
  Y1 <- list(); B1 <- list()
  for (k in BESIN) {
    y <- uret(as.numeric(Xs1 %*% dogruluk$T1[[k]]) + KAL$T1[[k]], k)
    Y1[[k]] <- y
    f <- hizli_logit(t1$X, y, w0)
    B1[[k]] <- f$b
    o <- pd_ve_if(t1$X, y, f$b, t1$idx$f, NULL, dg4, 4)
    pd[k] <- o$pd; se[k] <- o$se; IF[, match(k, BESIN)] <- o$ifh
    E[k] <- 8 * agirlikli_kov(y, r_obs, w0)
  }
  VH <- (H / (H - 1)) * crossprod(IF)
  h1 <- wald_test(pd, VH, cbind(-1, diag(8)))
  h3 <- list(); h3D <- list()
  Bg3 <- gelir_bazi(c(P1_LP, P1_UP), 3, dg3)
  s_dus <- d$egitim2 == 0; s_yuk <- d$egitim2 == 1
  D_tahmin <- function(b) {
    bf <- b; bf[c(tE$idx$f, unlist(tE$idx$int))] <- 0
    e0 <- as.numeric(tE$X %*% bf)
    gd <- as.numeric(Bg3 %*% b[tE$idx$f]); gy <- gd + as.numeric(Bg3 %*% b[tE$idx$int[["1"]]])
    p_ <- function(s, g) vapply(g, function(x) sum(w0[s] * plogis(e0[s] + x)) / sum(w0[s]), numeric(1))
    pd_ <- p_(s_dus, gd); py_ <- p_(s_yuk, gy)
    100 * ((pd_[2] - pd_[1]) - (py_[2] - py_[1]))
  }
  for (k in H3_BESIN) for (m in c("TN", "TE")) {
    eta <- if (m == "TN") as.numeric(XsN %*% dogruluk$TN[[k]]) + KAL$TN[[k]] else as.numeric(XsE %*% dogruluk$TE[[k]]) + KAL$TE[[k]]
    y <- uret(eta, k)
    f <- hizli_logit(tE$X, y, w0)
    o <- pd_ve_if(tE$X, y, f$b, tE$idx$f, tE$idx$int, dg3, 3)
    ii <- tE$idx$int[["1"]]
    w <- wald_test(f$b[ii], o$V[ii, ii], diag(length(ii)))
    h3[[paste(k, m)]] <- w$p
    h3D[[paste(k, m)]] <- D_tahmin(f$b)
  }
  boot <- NULL
  if (t <= N_BOOT_ALT) {
    hm <- match(hane_id, REP$hane)
    bpd <- t(vapply(seq_len(N_BOOT_R), function(j) {
      wr <- w0 * REP$M[hm, j]
      vapply(ODAK, function(k) {
        f <- hizli_logit(t1$X, Y1[[k]], wr, baslangic = B1[[k]])
        b <- f$b; bf <- b; bf[t1$idx$f] <- 0
        e0 <- as.numeric(t1$X %*% bf); Bg <- gelir_bazi(c(0.10, 0.90), 4, dg4)
        100 * (sum(wr * plogis(e0 + sum(Bg[2, ] * b[t1$idx$f]))) - sum(wr * plogis(e0 + sum(Bg[1, ] * b[t1$idx$f])))) / sum(wr)
      }, numeric(1))
    }, numeric(length(ODAK))))
    bse <- sqrt(diag(rep_varyans(bpd, REP$scale * (R_ANA - 1) / (N_BOOT_R - 1), rep(1, N_BOOT_R))))
    bq <- apply(bpd, 2, quantile, c(0.025, 0.975))
    boot <- data.table(besin = ODAK, boot_se = bse, boot_alt = bq[1, ], boot_ust = bq[2, ], model_se = se[ODAK])
  }
  list(t = t, sen = sen, pd = pd, se = se, E = E, E_gercek = E_gercek, h1_p = h1$p, en_dik = BESIN[which.max(pd)],
       h3 = unlist(h3), h3_D = unlist(h3D), boot = boot, q5_uyum = sum(w0 * (pmin(5, floor(r_star * 5) + 1) == pmin(5, floor(r_obs * 5) + 1))) / sum(w0))
}

gercek_deger <- local({
  r <- d$gelir_sira
  Bg <- gelir_bazi(c(0.10, 0.90), 4, DUGUM[["4"]])
  sapply(BESIN, function(k) {
    b <- dogruluk$T1[[k]]; idx <- model_tasarim(d, spec_g1(DUGUM[["4"]]))$idx
    bf <- b; bf[idx$f] <- 0
    e0 <- as.numeric(X_T1 %*% bf) + KAL$T1[[k]]
    p <- function(i) sum(w0 * marjinal_p(e0 + sum(Bg[i, ] * b[idx$f]), SIGMA_V[[k]])) / sum(w0)
    pm <- marjinal_p(as.numeric(X_T1 %*% b) + KAL$T1[[k]], SIGMA_V[[k]])
    c(PD = 100 * (p(2) - p(1)), E = 8 * agirlikli_kov(pm, r, w0))
  })
})
fwrite(as.data.table(t(gercek_deger), keep.rownames = "besin"), file.path(RES, "s1_gercek_degerler.csv"), bom = TRUE)

for (sen in SENARYO) {
  dosya <- file.path(SDIR, sprintf("senaryo_%s.rds", sen))
  if (file.exists(dosya)) next
  t0 <- Sys.time()
  future::plan(future::multisession, workers = ISCI)
  sonuc <- future.apply::future_lapply(seq_len(N_TEKRAR), function(t) tek_tekrar(t, sen, TOHUM$simulasyon * 10 + 1000000L + match(sen, SENARYO) * 100000L),
                                       future.seed = NULL, future.packages = c("data.table", "splines", "stats"))
  future::plan(future::sequential)
  saveRDS(sonuc, dosya)
  cat(sprintf("  senaryo %s: %d tekrar, %.1f dk\n", sen, N_TEKRAR, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

bolum("S1 tabaka payı kolu")
tabaka_kolu <- function(t, sen) {
  suppressPackageStartupMessages(library(lme4))
  set.seed(TOHUM$simulasyon * 20 + t)
  gs <- gercek_gelir(); r_star <- sira_yap(gs)
  z_hane <- rnorm(H)[hane_id]
  y_tohum <- TOHUM$simulasyon * 20 + 500000L + t
  set.seed(TOHUM$simulasyon * 20 + 1000000L + match(sen, SENARYO) * 100000L + t)
  r_obs <- sira_yap(gozlenen_gelir(gs, sen))
  set.seed(y_tohum)
  vstar <- copy(d); vstar[, gelir_sira := r_star]
  Xs1 <- model_tasarim(vstar, spec_g1(DUGUM[["4"]]))$X
  q_s <- pmin(5, floor(r_star * 5) + 1); q_o <- pmin(5, floor(r_obs * 5) + 1)
  ts <- (q_s - 1) * 6 + (d$egitim3 - 1) * 2 + d$kiz + 1; to <- (q_o - 1) * 6 + (d$egitim3 - 1) * 2 + d$kiz + 1
  Y <- unclass(ns(d$yas_ay, knots = yas_dugum$ic, Boundary.knots = yas_dugum$sinir))[, 1:4]
  vapply(ODAK, function(k) {
    y <- rbinom(nrow(d), 1, plogis(as.numeric(Xs1 %*% dogruluk$T1[[k]]) + KAL$T1[[k]] + SIGMA_V[[k]] * z_hane))
    m1 <- glmer(y ~ Y + (1 | ts), family = binomial, nAGQ = 0)
    m2 <- glmer(y ~ Y + (1 | to), family = binomial, nAGQ = 0)
    s1 <- as.numeric(VarCorr(m1)$ts); s2 <- as.numeric(VarCorr(m2)$to)
    c(s1 / (s1 + pi^2 / 3), s2 / (s2 + pi^2 / 3))
  }, numeric(2))
}
tk_dosya <- file.path(SDIR, "tabaka_kolu.rds")
if (!file.exists(tk_dosya)) {
  future::plan(future::multisession, workers = ISCI)
  tk <- rbindlist(lapply(SENARYO, function(sen) {
    o <- future.apply::future_lapply(seq_len(N_TABAKA), function(t) tabaka_kolu(t, sen), future.seed = NULL,
                                     future.packages = c("data.table", "splines", "stats", "lme4"))
    rbindlist(lapply(seq_along(o), function(t) data.table(senaryo = sen, t = t, besin = ODAK, vpc_gercek = o[[t]][1, ], vpc_gozlenen = o[[t]][2, ])))
  }))
  future::plan(future::sequential)
  saveRDS(tk, tk_dosya)
} else tk <- readRDS(tk_dosya)

bolum("S1 ölçütleri")
mcse_oran <- function(p, n) sqrt(p * (1 - p) / n)
oran_mcse <- function(a, b) { r <- mean(a) / mean(b); sd(a - r * b) / (sqrt(length(a)) * abs(mean(b))) }
D_GERCEK <- c(setNames(dogrulama_d$D_uretim_TN, paste(dogrulama_d$besin, "TN")), setNames(dogrulama_d$D_uretim_TE, paste(dogrulama_d$besin, "TE")))
AR_NORMAL <- "95% normal-approximation interval with the model SE (household-cluster linearization)"
AR_BOOT <- sprintf("95%% percentile bootstrap interval (%d household-cluster replicates)", N_BOOT_R)
S1_HAM <- list()
ol <- rbindlist(lapply(SENARYO, function(sen) {
  s <- readRDS(file.path(SDIR, sprintf("senaryo_%s.rds", sen)))
  n <- length(s)
  pd <- do.call(rbind, lapply(s, `[[`, "pd")); se <- do.call(rbind, lapply(s, `[[`, "se")); E <- do.call(rbind, lapply(s, `[[`, "E"))
  gercek_pd <- gercek_deger["PD", ]; Eg <- do.call(rbind, lapply(s, `[[`, "E_gercek"))
  kaps <- colMeans(abs(sweep(pd, 2, gercek_pd)) <= 1.959964 * se)
  h3 <- do.call(rbind, lapply(s, `[[`, "h3"))
  Dm <- if (all(vapply(s, function(x) length(x$h3_D) > 0, logical(1)))) do.call(rbind, lapply(s, `[[`, "h3_D")) else NULL
  S1_HAM[[sen]] <<- list(t = vapply(s, `[[`, numeric(1), "t"), h3 = h3, D = Dm)
  en_dik <- vapply(s, `[[`, character(1), "en_dik")
  gercek_en_dik <- BESIN[which.max(gercek_pd)]
  bt <- rbindlist(lapply(s, `[[`, "boot"))
  q5v <- vapply(s, `[[`, numeric(1), "q5_uyum")
  satir <- function(besin, olcut, deger, mcse, tekrar = n, aralik = "")
    data.table(senaryo = sen, besin = besin, olcut = olcut, deger = as.numeric(deger), mcse = as.numeric(mcse), tekrar = tekrar, aralik_turu = aralik)
  sor <- apply(pd, 2, sd) / colMeans(se)
  sor_mcse <- sor * sqrt(1 / (2 * (n - 1)) + apply(se, 2, var) / (n * colMeans(se)^2))
  hp <- c(h1_red = mean(vapply(s, `[[`, numeric(1), "h1_p") < 0.05), et_en_dik = mean(en_dik == "et"), gercek_en_dik_kalir = mean(en_dik == gercek_en_dik))
  yanlis <- colMeans(h3[, paste(H3_BESIN, "TN"), drop = FALSE] < 0.05); guc <- colMeans(h3[, paste(H3_BESIN, "TE"), drop = FALSE] < 0.05)
  rbind(
    satir(BESIN, "pd_yanlilik", colMeans(pd) - gercek_pd, apply(pd, 2, sd) / sqrt(n)),
    satir(BESIN, "pd_goreli_yanlilik", colMeans(pd) / gercek_pd - 1, apply(pd, 2, sd) / (sqrt(n) * abs(gercek_pd))),
    satir(BESIN, "se_orani", sor, sor_mcse),
    satir(BESIN, "kapsama", kaps, mcse_oran(kaps, n), aralik = AR_NORMAL),
    satir(BESIN, "e_goreli_yanlilik", colMeans(E) / colMeans(Eg) - 1, vapply(BESIN, function(k) oran_mcse(E[, k], Eg[, k]), numeric(1))),
    satir(BESIN, "e_yanlilik", colMeans(E) - colMeans(Eg), apply(E - Eg, 2, sd) / sqrt(n)),
    satir("hepsi", c(names(hp), "q5_uyum"), c(hp, mean(q5v)), c(mcse_oran(hp, n), sd(q5v) / sqrt(n))),
    satir(H3_BESIN, "h3_yanlis", yanlis, mcse_oran(yanlis, n)),
    satir(H3_BESIN, "h3_guc", guc, mcse_oran(guc, n)),
    if (!is.null(Dm)) rbindlist(lapply(c("TN", "TE"), function(m) {
      Dk <- Dm[, paste(H3_BESIN, m), drop = FALSE]; Dg <- D_GERCEK[paste(H3_BESIN, m)]
      rbind(satir(H3_BESIN, paste0("h3_D_ort_", m), colMeans(Dk), apply(Dk, 2, sd) / sqrt(n)),
            satir(H3_BESIN, paste0("h3_D_gercek_", m), Dg, NA_real_),
            satir(H3_BESIN, paste0("h3_D_yanlilik_", m), colMeans(Dk) - Dg, apply(Dk, 2, sd) / sqrt(n)))
    })),
    if (nrow(bt)) bt[, {
      r_ <- mean(boot_se) / mean(model_se); kb <- mean(boot_alt <= gercek_pd[[besin]] & gercek_pd[[besin]] <= boot_ust)
      list(senaryo = sen, olcut = c("boot_se_model_se_orani", "kapsama_yuzdelik_boot"), deger = c(r_, kb),
           mcse = c(oran_mcse(boot_se, model_se), mcse_oran(kb, .N)), tekrar = .N, aralik_turu = c("", AR_BOOT))
    }, by = besin][, .(senaryo, besin, olcut, deger, mcse, tekrar, aralik_turu)],
    tk[senaryo == sen, .(senaryo = sen, olcut = "vpc_zayiflama", deger = mean(vpc_gozlenen) / mean(vpc_gercek),
                         mcse = oran_mcse(vpc_gozlenen, vpc_gercek), tekrar = .N, aralik_turu = ""), by = besin][, .(senaryo, besin, olcut, deger, mcse, tekrar, aralik_turu)],
    fill = TRUE)
}), fill = TRUE)
ol[, mod := MOD]
fwrite(ol, file.path(if (MOD == "pilot") DEN else RES, sprintf("s1_olcutler%s.csv", if (MOD == "pilot") "_pilot" else "")), bom = TRUE)
if (MOD != "pilot") fwrite(ol, file.path(FIGV, "fig5b_s1.csv"))
print(dcast(ol[besin %in% c("et", "icecek", "hepsi") & olcut %in% c("pd_goreli_yanlilik", "kapsama", "kapsama_yuzdelik_boot", "h1_red", "gercek_en_dik_kalir", "h3_yanlis", "h3_guc", "e_goreli_yanlilik", "e_yanlilik", "vpc_zayiflama")],
            besin + olcut ~ senaryo, value.var = "deger"))
print(dcast(ol[besin %in% c("et", "icecek", "tatli", "hepsi") & olcut %in% c("kapsama", "kapsama_yuzdelik_boot", "h3_yanlis", "h3_guc")], besin + olcut ~ senaryo, value.var = "mcse"))

bolum("S1 H3 kolu: senaryolar arası eşlenmiş farklar (aynı tekrar, aynı sonuç tohumu)")
MODEL_AD <- c(TN = "data-generating model without interaction", TE = "data-generating model with the observed interaction")
eslenmis <- rbindlist(lapply(setdiff(SENARYO, "i"), function(sen) {
  a <- S1_HAM[["i"]]; b <- S1_HAM[[sen]]
  stopifnot(identical(a$t, b$t))
  rbindlist(lapply(H3_BESIN, function(k) rbindlist(lapply(c("TN", "TE"), function(m) {
    sut <- paste(k, m)
    ia <- as.numeric(a$h3[, sut] < 0.05); ib <- as.numeric(b$h3[, sut] < 0.05); fk <- ib - ia
    n <- length(fk); mc <- sd(fk) / sqrt(n)
    x <- data.table(besin = k, model = m, model_ad = MODEL_AD[[m]], senaryo = sen, karsilastirma = sprintf("(%s) minus (i)", sen), tekrar = n,
                    red_i = mean(ia), red_senaryo = mean(ib), fark = mean(fk), mcse = mc, z = if (mc > 0) mean(fk) / mc else NA_real_,
                    yalniz_senaryoda_red = sum(fk == 1), yalniz_i_de_red = sum(fk == -1))
    if (!is.null(a$D) && !is.null(b$D)) {
      fD <- b$D[, sut] - a$D[, sut]; mD <- sd(fD) / sqrt(n)
      x[, `:=`(D_ort_i = mean(a$D[, sut]), D_ort_senaryo = mean(b$D[, sut]), D_fark = mean(fD), D_mcse = mD, D_z = if (mD > 0) mean(fD) / mD else NA_real_)]
    }
    x
  }))))
}), fill = TRUE)
fwrite(eslenmis, file.path(if (MOD == "pilot") DEN else RES, sprintf("s1_h3_eslenmis%s.csv", if (MOD == "pilot") "_pilot" else "")), bom = TRUE)
print(eslenmis[, .(besin, model, senaryo, red_i = round(red_i, 3), red_senaryo = round(red_senaryo, 3), fark = round(fark, 3), mcse = round(mcse, 4), z = round(z, 2))])
