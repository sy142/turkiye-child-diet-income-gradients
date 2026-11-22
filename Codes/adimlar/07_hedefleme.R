bolum("Perde III, halka 5: varsayımsal hedefleme kuralları")
BLOK_07 <- Filter(nzchar, trimws(strsplit(Sys.getenv("TCA2022_07_BLOK", ""), ",", fixed = TRUE)[[1]]))
BLOK_07_TUM <- c("kurallar", "ortusme", "yardim", "birlesik")
if (length(setdiff(BLOK_07, BLOK_07_TUM))) stop("07: bilinmeyen blok: ", paste(setdiff(BLOK_07, BLOK_07_TUM), collapse = ", "), "; geçerli: ", paste(BLOK_07_TUM, collapse = ", "))
blok07 <- function(ad) !length(BLOK_07) || ad %in% BLOK_07
if (length(BLOK_07)) cat("  07 yalnız şu bloklar (TCA2022_07_BLOK): ", paste(BLOK_07, collapse = ", "), "\n", sep = "")

if (!exists("REP")) REP <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds"))
d <- readRDS(file.path(VERI, "tca2022_cocuk.rds")); setDT(d)
d <- merge(d, readRDS(file.path(VERI, "olcut_degiskenleri.rds")), by = c("birimno", "FERTNO"), sort = FALSE)
setorder(d, birimno, FERTNO)
JA <- seq_len(R_ANA); OL <- olcek_al(REP, JA)
ozet <- function(nokta, repv) ozet_aralik(nokta, repv, OL$scale, OL$rscales)
hm <- match(d$birimno, REP$hane)
tablo_m1 <- fread(file.path(ONB, "maihda", "maihda_tabaka_tablosu_tam.csv"))
SONUC_H <- c(et = "seyrek_et", meyve = "seyrek_meyve", baklagil = "seyrek_baklagil", sebze = "seyrek_sebze", sut = "seyrek_sut")
stopifnot(all(names(SONUC_H) %in% tablo_m1$besin),
          tablo_m1[besin %in% names(SONUC_H), .N == 30 && !anyNA(p1_ort) && uniqueN(tabaka) == 30, by = besin]$V1,
          all(d$tabaka %in% tablo_m1$tabaka))
SECIM <- seq(0, 1, by = 0.01)

egri_kural <- function(sira, y, w, xout = SECIM) {
  o <- order(sira)
  s <- sira[o]; yy <- y[o]; ww <- w[o]
  grp <- rleid(s)
  dt <- data.table(g = grp, w = ww, wy = ww * yy)[, .(w = sum(w), wy = sum(wy)), by = g]
  cw <- c(0, cumsum(dt$w)) / sum(dt$w)
  cy <- c(0, cumsum(dt$wy)) / sum(dt$wy)
  approx(cw, cy, xout = xout, ties = "ordered")$y
}
nokta_kural <- function(sec, y, w) {
  c(secilen = sum(w * sec) / sum(w), ulasilan = sum(w * sec * y) / sum(w * y),
    sizinti = sum(w * sec * (1 - y)) / sum(w * sec))
}

NOKTA_KURAL <- c("olcut", "olcut_g", "yardim")
ADLAR <- c(NOKTA_KURAL, "gelir_alt40", "tabaka_alt40")
if (blok07("kurallar")) {
egri_t <- list(); nokta_t <- list(); ayni_t <- list()
for (k in names(SONUC_H)) {
  y <- d[[SONUC_H[[k]]]]
  tb <- tablo_m1[besin == k, .(tabaka, p1 = p1_ort)]
  tsira <- rank(tb$p1, ties.method = "first")[match(d$tabaka, tb$tabaka)]
  stopifnot(!anyNA(tsira))
  hesap <- function(w) {
    eg_g <- egri_kural(d$gelir_sira, y, w)
    eg_t <- egri_kural(tsira, y, w)
    pn <- rbind(nokta_kural(d$olcut_alti, y, w), nokta_kural(d$olcut_alti_g, y, w), nokta_kural(d$yardim_herhangi, y, w))
    s40g <- nokta_kural(d$gelir_sira < 0.40, y, w)
    s40t <- {
      ag <- data.table(t = tsira, w = w, wy = w * y)[, .(w = sum(w), wy = sum(wy)), by = t][order(t)]
      ag[, onceki := cumsum(w) - w]
      hedef <- 0.40 * sum(ag$w)
      ag[, f := pmin(1, pmax(0, (hedef - onceki) / w))]
      c(secilen = 0.40, ulasilan = sum(ag$f * ag$wy) / sum(ag$wy), sizinti = sum(ag$f * (ag$w - ag$wy)) / sum(ag$f * ag$w))
    }
    yay <- sum(w * y) / sum(w)
    ayni <- egri_kural(d$gelir_sira, y, w, xout = pn[, "secilen"])
    c(eg_g, eg_t, as.numeric(t(pn)), s40g, s40t, yay, ayni)
  }
  w0 <- d$FAKTOR_FERT
  h0 <- hesap(w0)
  hr <- t(vapply(JA, function(j) hesap(w0 * REP$M[hm, j]), numeric(length(h0))))
  ns_ <- length(SECIM)
  q <- function(a, b) apply(hr[, a:b, drop = FALSE], 2, quantile, c(0.025, 0.975), na.rm = TRUE)
  qg <- q(1, ns_); qt <- q(ns_ + 1, 2 * ns_)
  egri_t[[k]] <- rbind(data.table(besin = k, kural = "gelir", secilen = SECIM, ulasilan = h0[1:ns_], alt = qg[1, ], ust = qg[2, ]),
                       data.table(besin = k, kural = "tabaka", secilen = SECIM, ulasilan = h0[ns_ + 1:ns_], alt = qt[1, ], ust = qt[2, ]))
  bas <- 2 * ns_
  i_yay <- bas + 3 * length(ADLAR) + 1
  i_ayni <- i_yay + seq_along(NOKTA_KURAL)
  stopifnot(length(h0) == max(i_ayni))
  for (i in seq_along(ADLAR)) {
    ii <- bas + (i - 1) * 3 + 1:3
    nokta_t[[paste(k, ADLAR[i])]] <- rbindlist(lapply(1:3, function(m)
      cbind(data.table(besin = k, kural = ADLAR[i], olcu = c("secilen", "ulasilan", "sizinti")[m]),
            ozet(100 * h0[ii[m]], 100 * hr[, ii[m]]))))
    ayni_t[[paste(k, ADLAR[i], "oran")]] <- cbind(data.table(besin = k, kural = ADLAR[i], olcu = "ulasilan_bolu_secilen"),
                                                  ozet(h0[ii[2]] / h0[ii[1]], hr[, ii[2]] / hr[, ii[1]]))
  }
  for (i in seq_along(NOKTA_KURAL)) {
    ii <- bas + (i - 1) * 3 + 1:3
    ayni_t[[paste(k, NOKTA_KURAL[i], "gelir")]] <- cbind(data.table(besin = k, kural = NOKTA_KURAL[i], olcu = "gelir_kurali_ayni_secimde_ulasilan"),
                                                         ozet(100 * h0[i_ayni[i]], 100 * hr[, i_ayni[i]]))
    ayni_t[[paste(k, NOKTA_KURAL[i], "fark")]] <- cbind(data.table(besin = k, kural = NOKTA_KURAL[i], olcu = "ulasilan_eksi_gelir_kurali"),
                                                        ozet(100 * (h0[ii[2]] - h0[i_ayni[i]]), 100 * (hr[, ii[2]] - hr[, i_ayni[i]])))
  }
  nokta_t[[paste(k, "yayginlik")]] <- cbind(data.table(besin = k, kural = "yayginlik", olcu = "yayginlik"), ozet(100 * h0[i_yay], 100 * hr[, i_yay]))
}
egri_t <- rbindlist(egri_t); nokta_t <- rbindlist(nokta_t); ayni_t <- rbindlist(ayni_t)
nokta_t[olcu == "ulasilan", ulasilamayan := 100 - tahmin]
egri_t[, `:=`(ulasilan = 100 * ulasilan, alt = 100 * alt, ust = 100 * ust, secilen = 100 * secilen)]
fwrite(egri_t, file.path(FIGV, "fig4c_yakalama.csv"))
fwrite(nokta_t, file.path(FIGV, "fig4c_noktalar.csv"))
fwrite(nokta_t, file.path(RES, "hedefleme_ozet.csv"), bom = TRUE)
fwrite(ayni_t, file.path(RES, "hedefleme_ayni_secim.csv"), bom = TRUE)
print(nokta_t[besin %in% c("et", "meyve"), .(besin, kural, olcu, tahmin = round(tahmin, 1), alt = round(alt, 1), ust = round(ust, 1))])
print(ayni_t[besin %in% c("et", "meyve"), .(besin, kural, olcu, tahmin = round(tahmin, 2), alt = round(alt, 2), ust = round(ust, 2))])
}

if (blok07("ortusme")) {
bolum("Kuralların örtüşmesi ve yardım bileşenleri")
pay_rep <- function(pay, payda) {
  w0 <- d$FAKTOR_FERT
  n0 <- 100 * sum(w0 * pay) / sum(w0 * payda)
  r <- vapply(JA, function(j) { w <- w0 * REP$M[hm, j]; 100 * sum(w * pay) / sum(w * payda) }, numeric(1))
  cbind(data.table(n_payda = sum(payda > 0)), ozet(n0, r))
}
alt40 <- as.integer(d$gelir_sira < 0.40)
bir <- rep(1, nrow(d))
ortusme <- list()
for (v in c("olcut_alti", "olcut_alti_g")) {
  o <- d[[v]]
  ortusme[[paste(v, 1)]] <- cbind(data.table(kural = v, olcu = "ayni_karar_alt40_ile", payda = "all children"), pay_rep(as.integer(o == alt40), bir))
  ortusme[[paste(v, 2)]] <- cbind(data.table(kural = v, olcu = "alt40_icinde", payda = "children below the benchmark"), pay_rep(o * alt40, o))
  ortusme[[paste(v, 3)]] <- cbind(data.table(kural = v, olcu = "olcut_altinda", payda = "children in the bottom 40% by income"), pay_rep(o * alt40, alt40))
}
for (v in c("yardim_aile", "yardim_barinma", "yardim_sed", "yardim_herhangi"))
  ortusme[[v]] <- cbind(data.table(kural = v, olcu = "pay", payda = "all children"), pay_rep(d[[v]], bir))
yh <- d$yardim_herhangi
ortusme$hane_duzeyi <- cbind(data.table(kural = "yardim_herhangi", olcu = "hane_duzeyi_yardim_var", payda = "children with any assistance"),
                             pay_rep(as.integer(d$yardim_aile == 1 | d$yardim_barinma == 1) * yh, yh))
ortusme$yalniz_sed <- cbind(data.table(kural = "yardim_herhangi", olcu = "yalniz_cocuk_duzeyi_sed", payda = "children with any assistance"),
                            pay_rep(as.integer(d$yardim_aile == 0 & d$yardim_barinma == 0 & d$yardim_sed == 1) * yh, yh))
ortusme <- rbindlist(ortusme)
fwrite(ortusme, file.path(RES, "hedefleme_kural_ortusme.csv"), bom = TRUE)
print(ortusme[, .(kural, olcu, n_payda, tahmin = round(tahmin, 1), alt = round(alt, 1), ust = round(ust, 1))])
}

if (blok07("yardim")) {
bolum("Mevcut yardımın işaretlediği yoksunluk (Supplementary)")
dg <- readRDS(file.path(ONB, "dugumler.rds")); yas_dugum <- dg$yas
alt_d <- d[gelir_sira < 0.40]
DUGUM_ALT <- dugum_hesapla(alt_d$gelir_sira, alt_d$FAKTOR_FERT, 4)
cat(sprintf("  alt %%40 gelir spline düğümleri (alt örneklemin ağırlıklı çeyreklikleri): %s; sınır %s\n",
            paste(round(DUGUM_ALT$ic, 4), collapse = ", "), paste(round(DUGUM_ALT$sinir, 4), collapse = "-")))
yardim_spes <- setNames(lapply(BESIN, function(k) list(aile = "logit", sonuc = paste0("gun_", k), f = "spline", df = 4, dugum = DUGUM_ALT,
                                                       kategorik = "yardim_herhangi", egitim = "egitim5",
                                                       cikti = function(h, b, w) {
                                                         X <- h$X; ii <- h$idx$kat
                                                         X1 <- X; X1[, ii] <- 1; X0 <- X; X0[, ii] <- 0
                                                         100 * (sum(w * plogis(X1 %*% b)) - sum(w * plogis(X0 %*% b))) / sum(w)
                                                       })), paste0("Y_", BESIN))
yardim_alias <- vapply(yardim_spes, function(sp) hizli_logit(model_tasarim(alt_d, sp)$X, alt_d[[sp$sonuc]], alt_d$FAKTOR_FERT)$alias, integer(1))
cat("  yardım modelleri, ana tahminde aliaslanan katsayı:", paste(names(yardim_alias), yardim_alias, sep = " = ", collapse = "; "), "\n")
ydos <- file.path(ONB_YAZ, "bootstrap", "yardim_modelleri.rds")
YRD <- NULL
if (file.exists(ydos)) {
  YRD <- readRDS(ydos)
  if (!isTRUE(all.equal(YRD[[1]]$sp$dugum, DUGUM_ALT))) {
    if (agir_izinli()) stop("yardim_modelleri.rds tam örneklemin düğümleriyle uydurulmuş; önce Hakem/agir_kuyruk.sh'deki taşıma komutunu çalıştırın")
    message("yardim_modelleri.rds tam örneklemin düğümleriyle uydurulmuş; yardım bloğu atlandı, eski çıktılar korunuyor (tam koşu Hakem/agir_kuyruk.sh)")
    YRD <- NULL
  }
} else if (agir_izinli()) {
  YRD <- sure_olc("yardım modelleri", uydur_kip(yardim_spes, alt_d, REP, deneme_J(JA)))
  saveRDS(YRD, ydos)
} else message("yardim_modelleri.rds yok; yardım bloğu atlandı (TCA2022_AGIR_ATLA = 1)")
if (!is.null(YRD)) {
  JY <- YRD[[1]]$jler; OLY <- olcek_al(REP, JY)
  yrd <- rbindlist(lapply(BESIN, function(k) { h <- YRD[[paste0("Y_", k)]]
    cbind(data.table(besin = k, n = h$n), ozet_aralik(h$cikti0, h$Crep[, 1], OLY$scale, OLY$rscales)) }))
  fwrite(yrd, file.path(SUPP, "yardim_standart_fark.csv"), bom = TRUE)
  print(yrd)
  yprot <- rbindlist(lapply(names(YRD), function(nm) {
    h <- YRD[[nm]]
    rep_max <- apply(abs(h$Brep), 1, max)
    data.table(model = nm, sonuc = h$sp$sonuc, n_uyum = h$n, olay = h$olay, parametre = length(h$b0),
               yakinsadi = h$yak0, replikat_yakinsama = mean(h$yakrep), egitim = h$sp$egitim, etkilesim = "", f = h$sp$f, df = h$sp$df,
               n_beklenen = nrow(alt_d), alias_nokta = yardim_alias[[nm]], alias_replikat_hepsinde = sum(colSums(h$Brep != 0) == 0),
               replikat_asiri_katsayi = sum(rep_max > 15), replikat_en_buyuk_mutlak_katsayi = max(rep_max))
  }))
  stopifnot(all(yprot$n_uyum == yprot$n_beklenen))
  pdos <- file.path(RES, "model_protokolu.csv")
  prot <- if (file.exists(pdos)) fread(pdos)[!grepl("^Y_", model)] else NULL
  fwrite(rbind(prot, yprot, fill = TRUE), pdos, bom = TRUE)
}
ort <- function(x, s, w) 100 * sum(w[s] * x[s]) / sum(w[s])
yk <- c(olcut_alti_yardim = ort(d$yardim_herhangi, d$olcut_alti == 1, d$FAKTOR_FERT),
        yardim_olcut_ustu = ort(1 - d$olcut_alti, d$yardim_herhangi == 1, d$FAKTOR_FERT))
for (nm in names(yk)) sayi_ekle(paste0("p3_", nm), unname(yk[nm]), agirlikli = TRUE)
print(yk)
}

if (blok07("birlesik")) {
bolum("İki sonuçtan en az biri, gelir kuralı alt %40 (post hoc)")
yb <- as.integer(d$seyrek_et == 1 | d$seyrek_meyve == 1)
sec40 <- d$gelir_sira < 0.40
stopifnot(!anyNA(yb), !anyNA(sec40), !anyNA(d$FAKTOR_FERT), length(JA) == R_ANA)
hesap_b <- function(w) {
  nk <- nokta_kural(sec40, yb, w)
  c(nk, oran = nk[["ulasilan"]] / nk[["secilen"]], yayginlik = sum(w * yb) / sum(w))
}
w0 <- d$FAKTOR_FERT
hb0 <- hesap_b(w0)
hbr <- t(vapply(JA, function(j) hesap_b(w0 * REP$M[hm, j]), hb0))
olc_b <- c(secilen = 100, ulasilan = 100, sizinti = 100, oran = 1, yayginlik = 100)
birlesik <- rbindlist(lapply(names(olc_b), function(o) cbind(data.table(sonuc = "seyrek_et_veya_seyrek_meyve", kural = "gelir_alt40", olcu = o),
                                                             ozet(olc_b[[o]] * hb0[[o]], olc_b[[o]] * hbr[, o]))))
birlesik <- rbind(birlesik, cbind(data.table(sonuc = "seyrek_et_veya_seyrek_meyve", kural = "gelir_alt40", olcu = "ulasilamayan"),
                                  ozet(100 * (1 - hb0[["ulasilan"]]), 100 * (1 - hbr[, "ulasilan"]))))
birlesik[, `:=`(n_cocuk = nrow(d), n_sonuc = sum(yb), n_secilen = sum(sec40), n_sonuc_secilen = sum(yb * sec40), replikat = length(JA))]
fwrite(birlesik, file.path(RES, "hedefleme_birlesik.csv"), bom = TRUE)
print(birlesik[, .(olcu, tahmin = round(tahmin, 2), alt = round(alt, 2), ust = round(ust, 2))])
}
