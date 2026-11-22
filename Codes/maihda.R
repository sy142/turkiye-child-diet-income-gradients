source("Codes/adimlar/00_ortak.R")
suppressPackageStartupMessages({ library(brms); library(posterior) })
bolum("Perde III, halka 4: MAIHDA (brms + cmdstanr)")

arg <- commandArgs(trailingOnly = TRUE)
MOD <- if (length(arg)) arg[1] else "ana"
BESIN_SEC <- if (length(arg) > 1) strsplit(arg[2], ",")[[1]] else BESIN
MDIR <- file.path(ONB, "maihda")
DENEME_DIR <- Sys.getenv("TCA2022_MAIHDA_DENEME", "")
DENEME <- nzchar(DENEME_DIR)
if (DENEME) { MDIR <- DENEME_DIR; dir.create(MDIR, showWarnings = FALSE, recursive = TRUE) }
CIKTI <- if (DENEME) MDIR else RES
ZINCIR <- if (DENEME) 2L else 4L
CEKIRDEK <- if (DENEME) 1L else 4L
ILK_ITER <- if (DENEME) 200L else 2000L
ITER_SINIR <- if (DENEME) 0L else 6000L
CEKILIS_OZET <- 1000L
GH_DUGUM <- 100L
GH <- local({ i <- seq_len(GH_DUGUM - 1); b <- sqrt(i / 2); J <- matrix(0, GH_DUGUM, GH_DUGUM)
  J[cbind(i, i + 1)] <- b; J[cbind(i + 1, i)] <- b; e <- eigen(J, symmetric = TRUE); list(x = e$values * sqrt(2), w = e$vectors[1, ]^2) })
IS_PARCACIGI <- as.integer(Sys.getenv("TCA2022_ISPARCACIGI", if (.Platform$OS.type == "windows") "3" else "4"))
options(mc.cores = CEKIRDEK, cmdstanr_write_stan_file_dir = file.path(ONB, "maihda", "stan"))
dir.create(file.path(ONB, "maihda", "stan"), showWarnings = FALSE, recursive = TRUE)

d <- readRDS(file.path(VERI, "tca2022_cocuk.rds")); setDT(d)
d <- d[!is.na(egitim3)]
if (DENEME) {
  d <- d[birimno %% 5L == 0L]
  cat(sprintf("  DENEME: %s altında, hanelerin beşte biri (%d çocuk), %d zincir × %d iterasyon, %d çekirdek; Results/ yazılmaz\n",
              MDIR, nrow(d), ZINCIR, ILK_ITER, CEKIRDEK))
}
dg <- readRDS(file.path(ONB, "dugumler.rds"))
Y <- ns(d$yas_ay, knots = dg$yas$ic, Boundary.knots = dg$yas$sinir)
Y <- unclass(Y)[, 1:4]; colnames(Y) <- paste0("ya", 1:4)
d <- cbind(d, Y)
d[, `:=`(tabaka_f = factor(tabaka), hane_f = factor(birimno), gq5 = factor(gelir_q5), gq3 = factor(gelir_q3), e3 = factor(egitim3), kiz_f = kiz)]
d[, w_norm := FAKTOR_FERT / mean(FAKTOR_FERT)]

tabaka_bilgi <- d[, .(n = .N, nufus_payi = sum(FAKTOR_FERT)), by = .(tabaka, gelir_q5, egitim3, kiz)][order(tabaka)]
tabaka_bilgi[, nufus_payi := 100 * nufus_payi / sum(nufus_payi)]
fwrite(tabaka_bilgi, file.path(CIKTI, "maihda_tabaka_boyutlari.csv"), bom = TRUE)
yas_dag <- d[, .(w = sum(FAKTOR_FERT)), by = .(yas_ay, ya1, ya2, ya3, ya4)][, w := w / sum(w)][order(yas_ay)]

oncel <- function(sd_olcek = 1, sabit = TRUE, b_olcek = 1.5) {
  p <- c(set_prior("student_t(3, 0, 2.5)", class = "Intercept"),
         set_prior(sprintf("student_t(3, 0, %s)", sd_olcek), class = "sd", group = "tabaka_f"),
         set_prior("student_t(3, 0, 1)", class = "sd", group = "hane_f"))
  if (sabit) p <- c(p, set_prior(sprintf("normal(0, %s)", b_olcek), class = "b"))
  p
}
olcut_tamam <- function(t) t$max_rhat <= 1.01 && t$min_ess_bulk >= 400 && t$min_ess_tail >= 400 && t$iraksak == 0
formul <- function(k, model, hane = TRUE, tabaka = "tabaka_f", agirlik = FALSE, gelir = "gq5") {
  sol <- if (agirlik) sprintf("gun_%s | weights(w_norm)", k) else sprintf("gun_%s", k)
  sag <- c("ya1 + ya2 + ya3 + ya4", if (model == 2) paste(gelir, "+ e3 + kiz_f"), sprintf("(1 | %s)", tabaka), if (hane) "(1 | hane_f)")
  bf(as.formula(paste(sol, "~", paste(sag, collapse = " + "))))
}

uydur <- function(k, model, etiket, hane = TRUE, tabaka = "tabaka_f", agirlik = FALSE, sd_olcek = 1, iter = ILK_ITER, adapt = 0.95, b_olcek = 1.5) {
  dosya <- file.path(MDIR, sprintf("fit_%s_%s_M%d.rds", etiket, k, model))
  if (file.exists(dosya)) return(readRDS(dosya))
  vv <- copy(d); if (tabaka != "tabaka_f") set(vv, j = "tabaka_f", value = factor(vv[[tabaka]]))
  gelir_terim <- if (tabaka == "tabaka18") "gq3" else "gq5"
  pr <- oncel(sd_olcek, sabit = TRUE, b_olcek = b_olcek)
  pr <- pr[!(pr$class == "sd" & pr$group == "tabaka_f"), ]
  pr <- c(pr, set_prior(sprintf("student_t(3, 0, %s)", sd_olcek), class = "sd", group = "tabaka_f"))
  t0 <- Sys.time()
  fit <- brm(formul(k, model, hane, "tabaka_f", agirlik, gelir_terim), data = vv, family = bernoulli(), prior = pr,
             chains = ZINCIR, iter = iter, warmup = iter / 2, cores = CEKIRDEK, threads = if (IS_PARCACIGI > 1) threading(IS_PARCACIGI) else NULL,
             backend = "cmdstanr", seed = TOHUM$maihda + match(k, BESIN) * 10 + model,
             control = list(adapt_delta = adapt), refresh = 0, silent = 2, init = 0.5)
  sure <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  ns_ <- nuts_params(fit)
  tani <- list(sure_dk = sure, iraksak = sum(ns_$Value[ns_$Parameter == "divergent__"]),
               max_rhat = max(rhat(fit), na.rm = TRUE),
               min_ess_bulk = min(summarise_draws(as_draws_df(fit, variable = c("^b_", "^sd_"), regex = TRUE), "ess_bulk")$ess_bulk),
               min_ess_tail = min(summarise_draws(as_draws_df(fit, variable = c("^b_", "^sd_"), regex = TRUE), "ess_tail")$ess_tail),
               iter = iter, adapt_delta = adapt, b_onsel_sd = b_olcek)
  tani$olcut_saglandi <- olcut_tamam(tani)
  sonuc <- list(fit = fit, tani = tani)
  if (!tani$olcut_saglandi && iter < ITER_SINIR) {
    cat(sprintf("  %s %s M%d ölçüt sağlanmadı (R̂ %.3f, ESS %.0f/%.0f, ıraksak %d); iterasyon ve adapt_delta artırılıyor\n",
                etiket, k, model, tani$max_rhat, tani$min_ess_bulk, tani$min_ess_tail, tani$iraksak))
    return(uydur(k, model, etiket, hane, tabaka, agirlik, sd_olcek, iter * 2, min(0.99, adapt + 0.03), b_olcek))
  }
  if (!tani$olcut_saglandi) {
    uyari <- sprintf("UYARI: %s %s M%d son denemede (%d iterasyon, adapt_delta %.2f) yakınsama ölçütü sağlanmadı (R̂ %.3f, ESS %.0f/%.0f, ıraksak %d); uyum kaydedildi, maihda_yakinsama.csv'de olcut_saglandi = FALSE",
                     etiket, k, model, iter, adapt, tani$max_rhat, tani$min_ess_bulk, tani$min_ess_tail, tani$iraksak)
    cat("  ", uyari, "\n", sep = ""); message(uyari)
  }
  saveRDS(sonuc, dosya)
  cat(sprintf("  %s %s M%d: %.1f dk, R̂ %.3f, ESS %.0f/%.0f, ıraksak %d\n", etiket, k, model, sure,
              tani$max_rhat, tani$min_ess_bulk, tani$min_ess_tail, tani$iraksak))
  sonuc
}

ceki <- function(fit, n = CEKILIS_OZET) {
  dr <- as_draws_df(fit$fit)
  secim <- round(seq(1, nrow(dr), length.out = n))
  dr[secim, ]
}

tabaka_olasilik <- function(dr, model, tabakalar, sadece_sabit = FALSE, seed = 1) {
  set.seed(seed)
  z <- GH$x; gw <- GH$w
  b0 <- dr$b_Intercept
  by <- as.matrix(dr[, paste0("b_ya", 1:4)])
  sv <- dr$sd_hane_f__Intercept
  A <- as.matrix(yas_dag[, paste0("ya", 1:4), with = FALSE]); wa <- yas_dag$w
  out <- matrix(NA_real_, nrow(dr), length(tabakalar))
  for (s in seq_len(nrow(dr))) {
    eta_yas <- b0[s] + as.numeric(A %*% by[s, ])
    for (jj in seq_along(tabakalar)) {
      j <- tabakalar[jj]
      sb <- 0
      if (model == 2) {
        tb <- tabaka_bilgi[tabaka == j]
        if (tb$gelir_q5 > 1) sb <- sb + dr[[paste0("b_gq5", tb$gelir_q5)]][s]
        if (tb$egitim3 > 1) sb <- sb + dr[[paste0("b_e3", tb$egitim3)]][s]
        sb <- sb + tb$kiz * dr$b_kiz_f[s]
      }
      u <- if (sadece_sabit) 0 else dr[[sprintf("r_tabaka_f[%d,Intercept]", j)]][s]
      eta <- outer(eta_yas + sb + u, sv[s] * z, "+")
      out[s, jj] <- sum(wa * as.numeric(plogis(eta) %*% gw))
    }
  }
  out
}

AUC_ORNEK <- "apparent (in-sample): computed in the sample used to fit the model"
AUC_ARALIK <- "95% bootstrap confidence interval, conditional on the fitted model"

TANI_DIR <- file.path(MDIR, "tani")
fit_dosyalari <- function() {
  f <- list.files(MDIR, pattern = "^fit_[a-z0-9]+_[a-z]+_M[12]\\.rds$", full.names = TRUE)
  f[!grepl("^fit_pilot_", basename(f))]
}
fit_anahtar <- function(dosya) {
  p <- regmatches(basename(dosya), regexec("^fit_([a-z0-9]+)_([a-z]+)_M([12])\\.rds$", basename(dosya)))[[1]]
  list(analiz = p[2], besin = p[3], model = as.integer(p[4]))
}
fit_tanisi <- function(dosya, yeniden = FALSE) {
  dir.create(TANI_DIR, showWarnings = FALSE)
  bilgi <- file.info(dosya)
  onb <- file.path(TANI_DIR, sub("^fit_", "tani_", basename(dosya)))
  if (!yeniden && file.exists(onb)) {
    x <- readRDS(onb)
    if (identical(x$boyut, bilgi$size) && identical(x$zaman, as.numeric(bilgi$mtime))) return(x)
  }
  a <- fit_anahtar(dosya)
  t0 <- Sys.time()
  f <- readRDS(dosya)
  sm <- f$fit$fit@sim
  ad <- names(sm$samples[[1]])
  tab_ad <- grep("^r_tabaka_f\\[", ad, value = TRUE)
  bsd_ad <- grep("^(b|sd)_", ad, value = TRUE)
  dizi <- function(p) sapply(sm$samples, function(ch) as.numeric(ch[[p]]))
  esss <- rbindlist(lapply(c(tab_ad, bsd_ad), function(p) {
    m <- dizi(p)
    data.table(parametre = p, ess_bulk = posterior::ess_bulk(m), ess_tail = posterior::ess_tail(m), rhat = posterior::rhat(m))
  }))
  tt <- esss[parametre %in% tab_ad]; bb <- esss[parametre %in% bsd_ad]
  t_ <- f$tani
  satir <- data.table(analiz = a$analiz, besin = a$besin, model = a$model,
                      sure_dk = t_$sure_dk, iraksak = t_$iraksak, max_rhat = t_$max_rhat,
                      min_ess_bulk = t_$min_ess_bulk, min_ess_tail = t_$min_ess_tail, iter = t_$iter, adapt_delta = t_$adapt_delta,
                      b_onsel_sd = if (is.null(t_$b_onsel_sd)) 1.5 else t_$b_onsel_sd,
                      n_tabaka_parametre = nrow(tt), min_ess_bulk_tabaka = min(tt$ess_bulk), min_ess_tail_tabaka = min(tt$ess_tail),
                      max_rhat_tabaka = max(tt$rhat), kontrol_min_ess_bulk_b_sd = min(bb$ess_bulk))
  satir[, olcut_saglandi := max_rhat <= 1.01 & min_ess_bulk >= 400 & min_ess_tail >= 400 & iraksak == 0 &
                            min_ess_bulk_tabaka >= 400 & min_ess_tail_tabaka >= 400]
  fe <- as.data.table(fixef(f$fit), keep.rownames = "parametre")
  vc <- VarCorr(f$fit)
  vcd <- rbindlist(lapply(names(vc), function(g) as.data.table(vc[[g]]$sd, keep.rownames = "terim")[, grup := g]))
  x <- list(satir = satir, fixef = fe, varcorr = vcd, boyut = bilgi$size, zaman = as.numeric(bilgi$mtime))
  saveRDS(x, onb)
  cat(sprintf("  tanı: %s (%.1f sn; tabaka etkileri en küçük ESS %.0f/%.0f)\n", basename(dosya),
              as.numeric(difftime(Sys.time(), t0, units = "secs")), satir$min_ess_bulk_tabaka, satir$min_ess_tail_tabaka))
  rm(f, sm); gc(verbose = FALSE)
  x
}
yakinsama_yaz <- function(ana_tani = NULL) {
  onb <- list.files(TANI_DIR, pattern = "^tani_.*\\.rds$", full.names = TRUE)
  ek <- if (length(onb)) rbindlist(lapply(onb, function(f) readRDS(f)$satir), fill = TRUE) else data.table(analiz = character())
  ek_sutun <- c("b_onsel_sd", "n_tabaka_parametre", "min_ess_bulk_tabaka", "min_ess_tail_tabaka", "max_rhat_tabaka", "kontrol_min_ess_bulk_b_sd")
  if (!is.null(ana_tani)) {
    ana <- copy(ana_tani)[, analiz := "ana"]
    ana[, intersect(names(ana), c(ek_sutun, "olcut_saglandi")) := NULL]
    ek_ana <- ek[analiz == "ana"]
    if (nrow(ek_ana)) {
      kontrol <- merge(ana[, .(besin, model, max_rhat)], ek_ana[, .(besin, model, max_rhat_onb = max_rhat)], by = c("besin", "model"))
      if (nrow(kontrol) < nrow(ana) || any(abs(kontrol$max_rhat - kontrol$max_rhat_onb) > 1e-12))
        message("  UYARI: tanı önbelleği ana uyumlarla uyuşmuyor; 'Rscript Codes/maihda.R tani' yeniden koşulmalı")
      ana <- merge(ana, ek_ana[, c("besin", "model", ek_sutun), with = FALSE], by = c("besin", "model"), all.x = TRUE)
    }
    for (s_ in setdiff(ek_sutun, names(ana))) set(ana, j = s_, value = NA_real_)
    ana[, olcut_saglandi := max_rhat <= 1.01 & min_ess_bulk >= 400 & min_ess_tail >= 400 & iraksak == 0 &
                            min_ess_bulk_tabaka >= 400 & min_ess_tail_tabaka >= 400]
    tum <- rbind(ana, ek[analiz != "ana"], fill = TRUE)
  } else tum <- ek
  tum[, `:=`(s1_ = match(analiz, c("ana", "agirlikli", "t18", "oncel25", "onselb5"), nomatch = 99L), s2_ = match(besin, BESIN))]
  setorder(tum, s1_, s2_, model); tum[, c("s1_", "s2_") := NULL]
  setcolorder(tum, c("analiz", "besin", "model"))
  fwrite(tum, file.path(CIKTI, "maihda_yakinsama.csv"), bom = TRUE)
  tum
}

agirlikli_auc <- function(tahmin, y, w) {
  r <- WeightedROC::WeightedROC(tahmin, y, w)
  WeightedROC::WeightedAUC(r)
}

ana_ozet <- function(k) {
  ozet_dosya <- file.path(MDIR, sprintf("ozet_ana_%s.rds", k))
  if (file.exists(ozet_dosya)) return(readRDS(ozet_dosya))
  f1 <- uydur(k, 1, "ana"); f2 <- uydur(k, 2, "ana")
  dr1 <- ceki(f1); dr2 <- ceki(f2)
  su1 <- dr1$sd_tabaka_f__Intercept^2; sv1 <- dr1$sd_hane_f__Intercept^2
  su2 <- dr2$sd_tabaka_f__Intercept^2; sv2 <- dr2$sd_hane_f__Intercept^2
  pi3 <- pi^2 / 3
  vpcu1 <- su1 / (su1 + sv1 + pi3); vpcv1 <- sv1 / (su1 + sv1 + pi3)
  vpcu2 <- su2 / (su2 + sv2 + pi3); vpcv2 <- sv2 / (su2 + sv2 + pi3)
  set.seed(TOHUM$eslesme + match(k, BESIN))
  es <- sample(length(su2))
  pcv_d <- (su1 - su2[es]) / su1
  pcv_nokta <- (median(su1) - median(su2)) / median(su1)
  tab <- sort(unique(d$tabaka))
  P1 <- tabaka_olasilik(dr1, 1, tab, seed = 1)
  P2t <- tabaka_olasilik(dr2, 2, tab, seed = 2)
  P2a <- tabaka_olasilik(dr2, 2, tab, sadece_sabit = TRUE, seed = 2)
  D <- 100 * (P2t - P2a)
  q <- function(x) c(median(x), quantile(x, c(0.025, 0.975), names = FALSE))
  ulusal <- 100 * sum(d$FAKTOR_FERT * d[[paste0("gun_", k)]]) / sum(d$FAKTOR_FERT)
  tablo <- rbindlist(lapply(seq_along(tab), function(jj) {
    a <- q(100 * P1[, jj]); b <- q(100 * P2t[, jj]); c_ <- q(100 * P2a[, jj]); dd <- q(D[, jj])
    data.table(besin = k, tabaka = tab[jj], p1 = a[1], p1_alt = a[2], p1_ust = a[3], p1_ort = mean(100 * P1[, jj]),
               p2_toplam = b[1], p2_toplam_alt = b[2], p2_toplam_ust = b[3],
               p2_toplamsal = c_[1], p2_toplamsal_alt = c_[2], p2_toplamsal_ust = c_[3],
               sapma = dd[1], sapma_alt = dd[2], sapma_ust = dd[3], ulusal = ulusal)
  }))
  tablo[, bayrak := (sapma_alt > 0 | sapma_ust < 0) & abs(sapma) >= 5]
  tablo <- merge(tablo, tabaka_bilgi, by = "tabaka")

  pm <- function(dr, nm) median(dr[[nm]])
  u_ort <- sapply(tab, function(j) mean(dr1[[sprintf("r_tabaka_f[%d,Intercept]", j)]]))
  eta_yas_i <- mean(dr1$b_Intercept) + as.numeric(as.matrix(d[, paste0("ya", 1:4), with = FALSE]) %*% colMeans(as.matrix(dr1[, paste0("b_ya", 1:4)])))
  eta_tam <- eta_yas_i + u_ort[match(d$tabaka, tab)]
  y <- d[[paste0("gun_", k)]]
  yas_glm <- glm(y ~ ya1 + ya2 + ya3 + ya4, data = d, family = quasibinomial(), weights = w_norm)
  eta_yas_glm <- predict(yas_glm, type = "link")
  auc_t <- agirlikli_auc(eta_tam, y, d$FAKTOR_FERT); auc_y <- agirlikli_auc(eta_yas_glm, y, d$FAKTOR_FERT)
  REP <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds"))
  hm <- match(d$birimno, REP$hane)
  auc_rep <- t(vapply(seq_len(REP$R), function(j) {
    w <- d$FAKTOR_FERT * REP$M[hm, j]; s <- w > 0
    c(agirlikli_auc(eta_tam[s], y[s], w[s]), agirlikli_auc(eta_yas_glm[s], y[s], w[s]))
  }, numeric(2)))
  ozet_auc <- data.table(besin = k, olcu = c("AUC_yas_tabaka", "AUC_yas", "dAUC"),
                         tahmin = c(auc_t, auc_y, auc_t - auc_y),
                         alt = c(quantile(auc_rep[, 1], 0.025), quantile(auc_rep[, 2], 0.025), quantile(auc_rep[, 1] - auc_rep[, 2], 0.025)),
                         ust = c(quantile(auc_rep[, 1], 0.975), quantile(auc_rep[, 2], 0.975), quantile(auc_rep[, 1] - auc_rep[, 2], 0.975)))
  ozet_auc[, `:=`(ornek = AUC_ORNEK, aralik = AUC_ARALIK)]

  sv_i <- median(dr1$sd_hane_f__Intercept)
  p_model_i <- as.numeric(plogis(outer(eta_tam, sv_i * GH$x, "+")) %*% GH$w)
  temsil <- d[, .(n = .N, model = 100 * mean(p_model_i[.I]), gozlenen = 100 * mean(get(paste0("gun_", k))),
                  dogrudan = 100 * sum(FAKTOR_FERT * get(paste0("gun_", k))) / sum(FAKTOR_FERT)), by = tabaka][order(tabaka)]
  temsil[, besin := k]
  temsil[n < 20, c("model", "gozlenen", "dogrudan") := NA_real_]

  vk <- data.table(besin = k, olcu = c("sigma2_u_M1", "sigma2_v_M1", "VPC_u_M1", "VPC_v_M1", "sigma2_u_M2", "sigma2_v_M2", "VPC_u_M2", "VPC_v_M2", "PCV"),
                   tahmin = c(median(su1), median(sv1), median(vpcu1), median(vpcv1), median(su2), median(sv2), median(vpcu2), median(vpcv2), pcv_nokta),
                   alt = c(quantile(su1, .025), quantile(sv1, .025), quantile(vpcu1, .025), quantile(vpcv1, .025), quantile(su2, .025), quantile(sv2, .025), quantile(vpcu2, .025), quantile(vpcv2, .025), quantile(pcv_d, .025)),
                   ust = c(quantile(su1, .975), quantile(sv1, .975), quantile(vpcu1, .975), quantile(vpcv1, .975), quantile(su2, .975), quantile(sv2, .975), quantile(vpcu2, .975), quantile(vpcv2, .975), quantile(pcv_d, .975)))
  vk[, aralik := "credible"]; vk[olcu == "PCV", aralik := "credible (approximate, random pairing)"]
  sabit2 <- as.data.table(fixef(f2$fit), keep.rownames = "parametre")[, besin := k]
  sonuc <- list(vk = vk, tablo = tablo, auc = ozet_auc, temsil = temsil, sabit2 = sabit2,
                sigma_v_M2 = median(dr2$sd_hane_f__Intercept), tani = rbind(cbind(model = 1, as.data.table(f1$tani)), cbind(model = 2, as.data.table(f2$tani))),
                vpcu1_cekilis = vpcu1, pcv_cekilis = pcv_d)
  saveRDS(sonuc, ozet_dosya)
  sonuc
}

if (MOD == "derle") {
  for (m in 1:2) for (a in c(FALSE, TRUE)) {
    f <- brm(formul("et", m, agirlik = a), data = d, family = bernoulli(), prior = oncel(1, TRUE), chains = 0,
             backend = "cmdstanr", threads = if (IS_PARCACIGI > 1) threading(IS_PARCACIGI) else NULL, silent = 2, refresh = 0)
    cat(sprintf("  derlendi: M%d, ağırlık %s
", m, a))
  }
  f <- brm(formul("et", 1), data = d, family = bernoulli(), prior = oncel(2.5, TRUE), chains = 0, backend = "cmdstanr",
           threads = if (IS_PARCACIGI > 1) threading(IS_PARCACIGI) else NULL, silent = 2, refresh = 0)
  vv <- copy(d); vv[, tabaka_f := factor(tabaka18)]
  f <- brm(formul("et", 2, gelir = "gq3"), data = vv, family = bernoulli(), prior = oncel(1, TRUE), chains = 0, backend = "cmdstanr",
           threads = if (IS_PARCACIGI > 1) threading(IS_PARCACIGI) else NULL, silent = 2, refresh = 0)
  cat("  derlendi: önsel 2,5 ve 18 tabaka M2
")
}

if (MOD == "oncel") {
  k <- "et"
  pr <- oncel(1, TRUE)
  fit <- brm(formul(k, 1), data = d, family = bernoulli(), prior = pr, sample_prior = "only",
             chains = 2, iter = 1000, backend = "cmdstanr", seed = TOHUM$maihda, refresh = 0, silent = 2)
  ids <- unique(round(seq(1, posterior::ndraws(fit), length.out = 200)))
  pp <- posterior_epred(fit, draw_ids = ids)
  orn <- data.table(cekilis = ids, ort = rowMeans(pp), vpc = NA_real_)
  dr <- as_draws_df(fit)
  orn$vpc <- (dr$sd_tabaka_f__Intercept^2 / (dr$sd_tabaka_f__Intercept^2 + dr$sd_hane_f__Intercept^2 + pi^2 / 3))[ids]
  fwrite(orn, file.path(DEN, "maihda_oncel_ongoru_et.csv"))
  cat(sprintf("  önsel öngörü (et): %d çekiliş; ortalama olasılık medyan %.3f [%.3f, %.3f]; VPC_u medyan %.3f [%.3f, %.3f]\n",
              nrow(orn), median(orn$ort), quantile(orn$ort, .025), quantile(orn$ort, .975), median(orn$vpc), quantile(orn$vpc, .025), quantile(orn$vpc, .975)))
}

if (MOD == "pilot") {
  t0 <- Sys.time()
  f <- uydur("icecek", 1, "pilot", iter = 400)
  cat(sprintf("  pilot (400 iter): %.1f dk\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

if (MOD == "ana") {
  for (k in BESIN_SEC) { cat("  besin:", k, "\n"); ana_ozet(k) }
}

if (MOD == "topla") {
  oz <- lapply(BESIN, function(k) readRDS(file.path(MDIR, sprintf("ozet_ana_%s.rds", k))))
  vk <- rbindlist(lapply(oz, `[[`, "vk")); tablo <- rbindlist(lapply(oz, `[[`, "tablo")); auc <- rbindlist(lapply(oz, `[[`, "auc"))
  temsil <- rbindlist(lapply(oz, `[[`, "temsil")); sabit2 <- rbindlist(lapply(oz, `[[`, "sabit2"))
  tani <- rbindlist(lapply(seq_along(oz), function(i) cbind(besin = BESIN[i], oz[[i]]$tani)), fill = TRUE)
  auc[, `:=`(ornek = AUC_ORNEK, aralik = AUC_ARALIK)]
  hv <- setNames(sapply(oz, `[[`, "sigma_v_M2"), BESIN)
  saveRDS(hv, file.path(MDIR, "hane_varyansi.rds"))
  fwrite(vk, file.path(RES, "maihda_varyans.csv"), bom = TRUE)
  tablo_tam <- copy(tablo)
  fwrite(tablo_tam, file.path(MDIR, "maihda_tabaka_tablosu_tam.csv"))
  sutun_gizle <- setdiff(names(tablo), c("besin", "tabaka", "gelir_q5", "egitim3", "kiz", "n", "nufus_payi", "ulusal"))
  for (s_ in sutun_gizle) set(tablo, i = which(tablo$n < 20), j = s_, value = NA)
  fwrite(tablo, file.path(RES, "maihda_tabaka_tablosu.csv"), bom = TRUE)
  fwrite(auc, file.path(RES, "maihda_auc.csv"), bom = TRUE)
  fwrite(temsil, file.path(DEN, "maihda_ulusal_temsil.csv"))
  fwrite(sabit2, file.path(RES, "maihda_model2_sabit.csv"), bom = TRUE)
  yk <- yakinsama_yaz(tani)
  if (any(!yk$olcut_saglandi, na.rm = TRUE)) message("  UYARI: maihda_yakinsama.csv'de ölçütü sağlamayan uyum var: ",
                                                     paste(yk[olcut_saglandi %in% FALSE, paste(analiz, besin, paste0("M", model))], collapse = "; "))
  mad <- temsil[n >= 20, .(mad_gozlenen = mean(abs(model - gozlenen)), mad_dogrudan = mean(abs(model - dogrudan))), by = besin]
  fwrite(mad, file.path(DEN, "maihda_ulusal_temsil_mad.csv"))
  print(vk[olcu %in% c("VPC_u_M1", "VPC_v_M1", "PCV")]); print(auc); print(mad)
}

if (MOD %in% c("duyarlilik", "duyarlilik_uydur")) {
  sec <- if (length(arg) > 1) BESIN_SEC else ODAK
  sonuc <- list()
  for (k in sec) {
    for (m in 1:2) {
      f <- uydur(k, m, "agirlikli", agirlik = TRUE); dr <- ceki(f)
      sonuc[[paste("agirlikli", k, m)]] <- data.table(analiz = "b_agirlikli", besin = k, model = m,
        vpc_u = median(dr$sd_tabaka_f__Intercept^2 / (dr$sd_tabaka_f__Intercept^2 + dr$sd_hane_f__Intercept^2 + pi^2 / 3)),
        su = median(dr$sd_tabaka_f__Intercept^2), sv = median(dr$sd_hane_f__Intercept^2))
      f <- uydur(k, m, "t18", tabaka = "tabaka18"); dr <- ceki(f)
      sonuc[[paste("t18", k, m)]] <- data.table(analiz = "c_18tabaka", besin = k, model = m,
        vpc_u = median(dr$sd_tabaka_f__Intercept^2 / (dr$sd_tabaka_f__Intercept^2 + dr$sd_hane_f__Intercept^2 + pi^2 / 3)),
        su = median(dr$sd_tabaka_f__Intercept^2), sv = median(dr$sd_hane_f__Intercept^2))
    }
    f <- uydur(k, 1, "oncel25", sd_olcek = 2.5); dr <- ceki(f)
    sonuc[[paste("oncel", k)]] <- data.table(analiz = "d_oncel_2.5", besin = k, model = 1,
      vpc_u = median(dr$sd_tabaka_f__Intercept^2 / (dr$sd_tabaka_f__Intercept^2 + dr$sd_hane_f__Intercept^2 + pi^2 / 3)),
      su = median(dr$sd_tabaka_f__Intercept^2), sv = median(dr$sd_hane_f__Intercept^2))
  }
  s <- rbindlist(sonuc)
  if (MOD == "duyarlilik_uydur") quit(save = "no")
  s[, pcv := NA_real_]
  for (a in unique(s$analiz)) for (k in sec) if (nrow(s[analiz == a & besin == k]) == 2)
    s[analiz == a & besin == k, pcv := (su[model == 1] - su[model == 2]) / su[model == 1]]
  fwrite(s, file.path(RES, "maihda_duyarlilik_bayes.csv"), bom = TRUE)
  print(s)
}

if (MOD == "lme4") {
  suppressPackageStartupMessages(library(lme4))
  s <- rbindlist(lapply(BESIN, function(k) {
    y <- d[[paste0("gun_", k)]]
    m1 <- glmer(as.formula(sprintf("gun_%s ~ ya1 + ya2 + ya3 + ya4 + (1 | tabaka_f)", k)), data = d, family = binomial, nAGQ = 1)
    m2 <- glmer(as.formula(sprintf("gun_%s ~ ya1 + ya2 + ya3 + ya4 + gq5 + e3 + kiz_f + (1 | tabaka_f)", k)), data = d, family = binomial, nAGQ = 1)
    m3 <- glmer(as.formula(sprintf("gun_%s ~ ya1 + ya2 + ya3 + ya4 + (1 | tabaka_f) + (1 | hane_f)", k)), data = d, family = binomial, nAGQ = 0)
    su1 <- as.numeric(VarCorr(m1)$tabaka_f); su2 <- as.numeric(VarCorr(m2)$tabaka_f)
    data.table(analiz = "a_hane_etkisiz_lme4", besin = k, vpc_u_M1 = su1 / (su1 + pi^2 / 3), vpc_u_M2 = su2 / (su2 + pi^2 / 3),
               pcv = (su1 - su2) / su1, su_M1 = su1,
               capraz_su_M1 = as.numeric(VarCorr(m3)$tabaka_f), capraz_sv_M1 = as.numeric(VarCorr(m3)$hane_f))
  }))
  fwrite(s, file.path(RES, "maihda_duyarlilik_lme4.csv"), bom = TRUE)
  print(s)
}

if (MOD == "tani") {
  fl <- fit_dosyalari()
  cat(sprintf("  %d uyum okunuyor (yeni uyum yok; yalnız tanı)\n", length(fl)))
  for (f_ in fl) fit_tanisi(f_)
  oz_var <- all(file.exists(file.path(MDIR, sprintf("ozet_ana_%s.rds", BESIN))))
  ana_t <- if (oz_var) rbindlist(lapply(BESIN, function(k) cbind(besin = k, readRDS(file.path(MDIR, sprintf("ozet_ana_%s.rds", k)))$tani)), fill = TRUE) else NULL
  yk <- yakinsama_yaz(ana_t)
  print(yk[, .(analiz, besin, model, iter, max_rhat = round(max_rhat, 4), ess_b_sd = round(min_ess_bulk), ess_tabaka = round(min_ess_bulk_tabaka),
               ess_tail_tabaka = round(min_ess_tail_tabaka), olcut_saglandi)])
  cat(sprintf("  r_tabaka_f en küçük bulk/tail ESS: ana %.0f/%.0f; duyarlılık %.0f/%.0f; ölçütü sağlamayan uyum: %d\n",
              min(yk[analiz == "ana", min_ess_bulk_tabaka]), min(yk[analiz == "ana", min_ess_tail_tabaka]),
              if (any(yk$analiz != "ana")) min(yk[analiz != "ana", min_ess_bulk_tabaka]) else NA, if (any(yk$analiz != "ana")) min(yk[analiz != "ana", min_ess_tail_tabaka]) else NA,
              sum(yk$olcut_saglandi %in% FALSE)))
  kontrol <- yk[!is.na(kontrol_min_ess_bulk_b_sd), max(abs(kontrol_min_ess_bulk_b_sd - min_ess_bulk))]
  cat(sprintf("  denetim: b_/sd_ ESS'nin yeniden hesabı ile kayıtlı değer arasındaki en büyük fark %.3g\n", kontrol))
}

if (MOD == "onsel_catisma") {
  terim_adi <- function(p) fcase(grepl("^ya[0-9]$", p), paste("age spline term", sub("^ya", "", p)),
                                 grepl("^gq5[0-9]$", p), paste0("income quintile ", sub("^gq5", "", p), " (vs 1)"),
                                 grepl("^e3[0-9]$", p), paste0("maternal education ", sub("^e3", "", p), " (vs 1)"),
                                 p == "kiz_f", "girl (vs boy)", default = p)
  s2 <- fread(file.path(RES, "maihda_model2_sabit.csv"))[parametre != "Intercept"]
  s2[, `:=`(terim = terim_adi(parametre), onsel = "normal(0, 1.5)", onsel_sd = 1.5, onsel_z = Estimate / 1.5)]
  s2[, aralik_tumu_2sd_disinda := Q2.5 > 3 | Q97.5 < -3]
  ozet_c <- s2[, .(parametre_n = .N, iki_sd_disinda_n = sum(abs(onsel_z) > 2), en_buyuk_abs_z = max(abs(onsel_z))), by = besin]
  catisma <- s2[abs(onsel_z) > 2][order(-abs(onsel_z))]
  setcolorder(catisma, c("besin", "parametre", "terim", "Estimate", "Est.Error", "Q2.5", "Q97.5", "onsel", "onsel_sd", "onsel_z", "aralik_tumu_2sd_disinda"))
  fwrite(catisma, file.path(CIKTI, "maihda_onsel_veri_catismasi.csv"), bom = TRUE)
  print(ozet_c); print(catisma[, .(besin, terim, Estimate = round(Estimate, 2), onsel_z = round(onsel_z, 2), aralik_tumu_2sd_disinda)])
  cat(sprintf("  Model 2 sabit etkileri: %d / %d parametre normal(0, 1.5) önselinin 2 SD (|β| > 3) dışında; posterior ortalama, koşullu (hane etkisine göre) logit ölçeği\n",
              nrow(catisma), nrow(s2)))
}

if (MOD == "duyarlilik_onsel_b") {
  sec <- if (length(arg) > 1) BESIN_SEC else c("tatli", "et")
  tab <- sort(unique(d$tabaka))
  q <- function(x) c(median(x), quantile(x, c(0.025, 0.975), names = FALSE))
  n_tab <- tabaka_bilgi[match(tab, tabaka), n]
  ozet_l <- list(); sabit_l <- list(); tabaka_l <- list()
  for (k in sec) {
    cat("  besin:", k, "\n")
    f1 <- uydur(k, 1, "ana"); f2 <- uydur(k, 2, "ana"); f2b <- uydur(k, 2, "onselb5", b_olcek = 5)
    dr1 <- ceki(f1); su1 <- dr1$sd_tabaka_f__Intercept^2
    for (v in list(list(ad = "normal(0, 1.5)", f = f2), list(ad = "normal(0, 5)", f = f2b))) {
      dr2 <- ceki(v$f)
      su2 <- dr2$sd_tabaka_f__Intercept^2; sv2 <- dr2$sd_hane_f__Intercept^2
      set.seed(TOHUM$eslesme + match(k, BESIN))
      es <- sample(length(su2))
      pcv_d <- (su1 - su2[es]) / su1
      Pt <- tabaka_olasilik(dr2, 2, tab, seed = 2); Pa <- tabaka_olasilik(dr2, 2, tab, sadece_sabit = TRUE, seed = 2)
      D <- 100 * (Pt - Pa)
      dt <- rbindlist(lapply(seq_along(tab), function(jj) { z <- q(D[, jj]); data.table(besin = k, onsel_b = v$ad, tabaka = tab[jj], n = n_tab[jj], sapma = z[1], sapma_alt = z[2], sapma_ust = z[3]) }))
      dt[, bayrak := (sapma_alt > 0 | sapma_ust < 0) & abs(sapma) >= 5]
      tabaka_l[[paste(k, v$ad)]] <- dt
      g <- dt[n >= 20]
      vpcu <- su2 / (su2 + sv2 + pi^2 / 3)
      ozet_l[[paste(k, v$ad)]] <- data.table(besin = k, onsel_b = v$ad,
        olcu = c("sigma2_u_M2", "VPC_u_M2", "sigma_v_M2", "PCV", "max_abs_sapma_n20", "bayrak_n_n20"),
        tahmin = c(median(su2), median(vpcu), median(sqrt(sv2)), (median(su1) - median(su2)) / median(su1), max(abs(g$sapma)), sum(g$bayrak)),
        alt = c(quantile(su2, .025), quantile(vpcu, .025), quantile(sqrt(sv2), .025), quantile(pcv_d, .025), NA, NA),
        ust = c(quantile(su2, .975), quantile(vpcu, .975), quantile(sqrt(sv2), .975), quantile(pcv_d, .975), NA, NA),
        aralik = c(rep("credible", 3), "credible (approximate, random pairing; Model 1 from the main analysis)", NA, NA))
      sabit_l[[paste(k, v$ad)]] <- as.data.table(fixef(v$f$fit), keep.rownames = "parametre")[, `:=`(besin = k, onsel_b = v$ad)]
    }
    a_ <- tabaka_l[[paste(k, "normal(0, 1.5)")]][n >= 20]; b_ <- tabaka_l[[paste(k, "normal(0, 5)")]][n >= 20]
    ozet_l[[paste(k, "fark")]] <- data.table(besin = k, onsel_b = "normal(0, 5) vs normal(0, 1.5)",
      olcu = c("ort_abs_sapma_farki_n20", "en_buyuk_abs_sapma_farki_n20", "sapma_korelasyonu_n20"),
      tahmin = c(mean(abs(b_$sapma - a_$sapma)), max(abs(b_$sapma - a_$sapma)), cor(a_$sapma, b_$sapma)), alt = NA, ust = NA, aralik = NA)
  }
  oz_ <- rbindlist(ozet_l)
  sb_ <- rbindlist(sabit_l)
  sb_ <- dcast(sb_, besin + parametre ~ onsel_b, value.var = c("Estimate", "Q2.5", "Q97.5"))
  fwrite(oz_, file.path(CIKTI, "maihda_duyarlilik_onsel_b.csv"), bom = TRUE)
  fwrite(sb_, file.path(CIKTI, "maihda_duyarlilik_onsel_b_sabit.csv"), bom = TRUE)
  fwrite(rbindlist(tabaka_l), file.path(MDIR, "onsel_b_tabaka_sapmalari.csv"))
  print(oz_[, .(besin, onsel_b, olcu, tahmin = signif(tahmin, 4), alt = signif(alt, 3), ust = signif(ust, 3))])
}

if (MOD %in% c("ppc", "ppc_topla")) {
  PPC_N <- if (length(arg) > 2) as.integer(arg[3]) else 200L
  stopifnot(is.finite(PPC_N), PPC_N >= 10L)
  PPC_ENV <- Sys.getenv("TCA2022_PPC_DIZIN", "")
  PPC_DIR <- if (nzchar(PPC_ENV)) PPC_ENV else file.path(MDIR, "ppc")
  dir.create(PPC_DIR, showWarnings = FALSE, recursive = TRUE)
  PPC_RES <- if (nzchar(PPC_ENV)) PPC_DIR else CIKTI
  PPC_DEN <- if (nzchar(PPC_ENV)) PPC_DIR else DEN
  PPC_TUR <- c(kosullu = "fitted household effects (in-sample households)",
               yeni_hane = "new household effects drawn from N(0, sigma_v^2), shared by siblings")
  ppc_onb <- function(k) file.path(PPC_DIR, sprintf("ppc_%s_%d.rds", k, PPC_N))
  ppc_besin <- function(k) {
    if (file.exists(ppc_onb(k))) return(readRDS(ppc_onb(k)))
    tabaka_l <- list(); ozet_l <- list()
    for (m in 1:2) {
      dosya <- file.path(MDIR, sprintf("fit_ana_%s_M%d.rds", k, m))
      if (!file.exists(dosya)) stop("ppc: ana uyum yok (bu mod yeni uyum yapmaz): ", dosya)
      t0 <- Sys.time()
      f <- readRDS(dosya)$fit
      veri <- as.data.frame(f$data)
      y <- veri[[paste0("gun_", k)]]
      tb <- as.integer(as.character(veri$tabaka_f))
      stopifnot(length(y) == nrow(veri), !anyNA(y), !anyNA(tb))
      tab <- sort(unique(tb))
      Z <- outer(tb, tab, "==") * 1
      n_s <- colSums(Z)
      gozlenen <- colSums(y * Z) / n_s
      ids <- unique(round(seq(1, posterior::ndraws(f), length.out = PPC_N)))
      yeni <- veri
      yeni$hane_f <- factor(paste0("yeni_", veri$hane_f))
      for (tur in names(PPC_TUR)) {
        set.seed(TOHUM$maihda + 1000L + match(k, BESIN) * 10L + m * 2L + match(tur, names(PPC_TUR)))
        Yr <- if (tur == "kosullu") posterior_predict(f, draw_ids = ids) else
          posterior_predict(f, newdata = yeni, draw_ids = ids, allow_new_levels = TRUE, sample_new_levels = "gaussian")
        P <- sweep(Yr %*% Z, 2, n_s, "/")
        toplam <- rowMeans(Yr)
        qs <- apply(P, 2, quantile, c(0.025, 0.5, 0.975), names = FALSE)
        ppp <- colMeans(sweep(P, 2, gozlenen, ">=") * 1)
        dt <- data.table(besin = k, model = m, ppc = tur, tabaka = tab, n = n_s, gozlenen = 100 * gozlenen,
                         ongoru_medyan = 100 * qs[2, ], ongoru_alt = 100 * qs[1, ], ongoru_ust = 100 * qs[3, ], ppp = ppp)
        dt[, aralikta := gozlenen >= ongoru_alt - 1e-9 & gozlenen <= ongoru_ust + 1e-9]
        dt <- merge(dt, tabaka_bilgi[, .(tabaka, gelir_q5, egitim3, kiz)], by = "tabaka", sort = FALSE)
        tabaka_l[[paste(m, tur)]] <- dt[n >= 20]
        g <- dt[n >= 20]
        ozet_l[[paste(m, tur)]] <- data.table(besin = k, model = m, ppc = tur, ppc_tanim = PPC_TUR[[tur]], cekilis = length(ids),
          n_tabaka_n20 = nrow(g), n_tabaka_n20_alti_haric = sum(dt$n < 20), n_aralikta = sum(g$aralikta), yuzde_aralikta = 100 * mean(g$aralikta),
          ort_mutlak_fark_pp = mean(abs(g$gozlenen - g$ongoru_medyan)), en_buyuk_mutlak_fark_pp = max(abs(g$gozlenen - g$ongoru_medyan)),
          en_kucuk_ppp = min(g$ppp), en_buyuk_ppp = max(g$ppp),
          toplam_gozlenen = 100 * mean(y), toplam_ongoru_medyan = 100 * median(toplam),
          toplam_ongoru_alt = 100 * quantile(toplam, 0.025, names = FALSE), toplam_ongoru_ust = 100 * quantile(toplam, 0.975, names = FALSE),
          toplam_ppp = mean(toplam >= mean(y)), agirlikli = FALSE)
        rm(Yr, P)
      }
      cat(sprintf("  ppc %s M%d: %d çekiliş, %.1f dk\n", k, m, length(ids), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
      rm(f, veri, yeni); invisible(gc(verbose = FALSE))
    }
    x <- list(ozet = rbindlist(ozet_l), tabaka = rbindlist(tabaka_l))
    saveRDS(x, ppc_onb(k))
    x
  }
  ppc_yaz <- function(liste, tam) {
    oz <- rbindlist(lapply(liste, `[[`, "ozet")); tb <- rbindlist(lapply(liste, `[[`, "tabaka"))
    oz[, s_ := match(besin, BESIN)]; setorder(oz, s_, model, ppc); oz[, s_ := NULL]
    tb[, s_ := match(besin, BESIN)]; setorder(tb, s_, model, ppc, tabaka); tb[, s_ := NULL]
    ek <- if (tam) "" else "_kismi"
    fwrite(oz, file.path(PPC_RES, sprintf("maihda_ppc%s.csv", ek)), bom = TRUE)
    fwrite(tb, file.path(PPC_DEN, sprintf("maihda_ppc_tabaka%s.csv", ek)), bom = TRUE)
    print(oz[, .(besin, model, ppc, cekilis, n_tabaka_n20, yuzde_aralikta = round(yuzde_aralikta, 1), ort_mutlak_fark_pp = round(ort_mutlak_fark_pp, 2),
                 toplam_gozlenen = round(toplam_gozlenen, 2), toplam_ongoru = sprintf("%.2f (%.2f-%.2f)", toplam_ongoru_medyan, toplam_ongoru_alt, toplam_ongoru_ust))])
  }
  if (MOD == "ppc") {
    sec <- if (length(arg) > 1 && arg[2] != "hepsi") strsplit(arg[2], ",")[[1]] else BESIN
    stopifnot(all(sec %in% BESIN))
    sonuc <- lapply(setNames(sec, sec), function(k) { cat("  ppc besin:", k, "\n"); ppc_besin(k) })
    if (setequal(sec, BESIN) && !nzchar(PPC_ENV)) ppc_yaz(sonuc[BESIN], TRUE) else if (nzchar(PPC_ENV)) ppc_yaz(sonuc, FALSE)
  }
  if (MOD == "ppc_topla") {
    eksik <- BESIN[!file.exists(vapply(BESIN, ppc_onb, ""))]
    if (length(eksik)) stop("ppc_topla: önbellek eksik (", PPC_N, " çekiliş): ", paste(eksik, collapse = ", "))
    ppc_yaz(lapply(BESIN, function(k) readRDS(ppc_onb(k))), TRUE)
  }
}
