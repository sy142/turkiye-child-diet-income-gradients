BLOK_07B <- Filter(nzchar, trimws(strsplit(Sys.getenv("TCA2022_07B_BLOK", ""), ",", fixed = TRUE)[[1]]))
BLOK_07B_TUM <- c("uzlastirma", "bebek", "yigilma", "olcum", "ozgulluk", "maihda_yon", "transfer", "tabak", "yardim_asiri")
if (length(setdiff(BLOK_07B, BLOK_07B_TUM))) stop("07b: bilinmeyen blok: ", paste(setdiff(BLOK_07B, BLOK_07B_TUM), collapse = ", "), "; geçerli: ", paste(BLOK_07B_TUM, collapse = ", "))
blok <- function(ad) !length(BLOK_07B) || ad %in% BLOK_07B
bolum("İkincil analizler: önceki çalışmayla uzlaştırma, 6-23 ay, eksiklik, yığılma, ölçüm niteliği, ölçüt ve tabak")
if (length(BLOK_07B)) cat("  07b yalnız şu bloklar (TCA2022_07B_BLOK): ", paste(BLOK_07B, collapse = ", "), "\n", sep = "")

if (!exists("REP")) REP <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds"))
d <- readRDS(file.path(VERI, "tca2022_cocuk.rds")); setDT(d)
setorder(d, birimno, FERTNO)
dg <- readRDS(file.path(ONB, "dugumler.rds")); yas_dugum <- dg$yas
JD <- seq_len(R_DUY); OLD <- olcek_al(REP, JD)
hm <- match(d$birimno, REP$hane)
JA <- seq_len(R_ANA); OLA <- olcek_al(REP, JA)
oza <- function(nokta, repv) ozet_aralik(nokta, repv, OLA$scale, OLA$rscales)

hane_gelir_q5 <- pmin(5L, as.integer(floor(agirlikli_sira(d$GELIR_HANE, d$FAKTOR_FERT) * 5)) + 1L)
d[, ham_gelir_q5 := hane_gelir_q5]
d[, dusuk_es := as.integer(gelir_q5 == 1)]

if (blok("uzlastirma")) {
uz_spes <- CJ(agirlik = c("agirliksiz", "agirlikli"), ses = c("es_gelir_sira", "ham_gelir", "anne_egitimi"),
              esik = c("gun", "hafta"), duzeltme = c("yas_cinsiyet", "karsilikli"), sorted = FALSE)
yas_m <- unclass(ns(d$yas_ay, knots = yas_dugum$ic, Boundary.knots = yas_dugum$sinir))[, 1:4]
fark_hesapla <- function(y, ses, duz, w) {
  if (ses == "es_gelir_sira") { g <- factor(d$gelir_q5); dus <- "1"; yuk <- "5" }
  if (ses == "ham_gelir") { g <- factor(d$ham_gelir_q5); dus <- "1"; yuk <- "5" }
  if (ses == "anne_egitimi") { g <- factor(d$egitim2); dus <- "0"; yuk <- "1" }
  X <- cbind(1, yas_m, d$kiz, model.matrix(~ g)[, -1, drop = FALSE])
  if (duz == "karsilikli") X <- cbind(X, if (ses == "anne_egitimi") model.matrix(~ factor(d$gelir_q5))[, -1] else model.matrix(~ factor(d$egitim5))[, -1])
  b <- hizli_logit(X, y, w)$b
  kol <- 1 + 4 + 1 + seq_len(nlevels(g) - 1)
  tahmin <- function(l) { Xl <- X; Xl[, kol] <- 0; if (l != levels(g)[1]) Xl[, kol[match(l, levels(g)[-1])]] <- 1; sum(w * plogis(Xl %*% b)) / sum(w) }
  100 * (tahmin(dus) - tahmin(yuk))
}
uz_dosya <- file.path(ONB, "bootstrap", "uzlastirma.rds")
if (!file.exists(uz_dosya)) {
  future::plan(future::multisession, workers = ISCI)
  UZ <- rbindlist(lapply(seq_len(nrow(uz_spes)), function(i) {
    s <- uz_spes[i]
    rbindlist(lapply(KEYFI, function(k) {
      y <- d[[paste0(s$esik, "_", k)]]
      w0 <- if (s$agirlik == "agirlikli") d$FAKTOR_FERT else rep(1, nrow(d))
      n0 <- fark_hesapla(y, s$ses, s$duzeltme, w0)
      rr <- unlist(future.apply::future_lapply(JD, function(j) fark_hesapla(y, s$ses, s$duzeltme, w0 * REP$M[hm, j]),
                                               future.seed = NULL, future.packages = c("stats", "data.table")))
      cbind(s, data.table(besin = k), ozet_aralik(n0, rr, OLD$scale, OLD$rscales))
    }))
  }))
  future::plan(future::sequential)
  saveRDS(UZ, uz_dosya)
}
UZ <- readRDS(uz_dosya)
UZ[, yon := fifelse(alt > 0, "Lower SES higher", fifelse(ust < 0, "Lower SES lower", "Interval includes 0"))]
fwrite(UZ, file.path(SUPP, "uzlastirma_celik_kecili.csv"), bom = TRUE)
fwrite(UZ, file.path(FIGV, "figS_uzlastirma.csv"))
print(UZ[, .(agirlik, ses, esik, duzeltme, besin, tahmin = round(tahmin, 1), alt = round(alt, 1), ust = round(ust, 1))])
}

if (blok("bebek")) {
bolum("6-23 ay: anne sütü devamına göre")
b <- d[yas_katman == 1]
b[, emzirme := fcase(ANNE_SUTU == 1 & ANNE_SUTU_DEVAM == 1, "devam", ANNE_SUTU == 2 | (ANNE_SUTU == 1 & ANNE_SUTU_DEVAM == 2), "devam_yok",
                     default = "bilinmiyor")]
b[, gelir_ucte := gelir_q3]
bebek <- rbindlist(lapply(BESIN, function(k) b[emzirme != "bilinmiyor", .(besin = k, n = .N, pay_ = sum(get(paste0("gun_", k))), yuzde = 100 * sum(FAKTOR_FERT * get(paste0("gun_", k))) / sum(FAKTOR_FERT)),
                                                by = .(emzirme, gelir_ucte)]))
bebek[n < 20 | pay_ %in% 1:2, yuzde := NA_real_]
bebek[, pay_ := NULL]
fwrite(bebek, file.path(SUPP, "bebek_emzirme_gelir.csv"), bom = TRUE)
sayi_ekle("orn_6_23_emzirme_bilinmiyor", b[emzirme == "bilinmiyor", .N], agirlikli = FALSE)
}

if (blok("yigilma")) {
bolum("Eksiklik ve yığılma")
d0 <- readRDS(file.path(VERI, "tca2022_cocuk.rds"))
hane <- readRDS(file.path(VERI, "tca2022_hane.rds"))
g <- hane$GELIR_HANE
yig <- data.table(olcu = c("500'ün katı", "1.000'in katı", "5.000'in katı", "En küçük", "Medyan", "En büyük", "100.000 üstü hane"),
                  deger = c(100 * mean(g %% 500 == 0), 100 * mean(g %% 1000 == 0), 100 * mean(g %% 5000 == 0), min(g), median(g), max(g), sum(g > 100000)))
ant <- d0[!is.na(KILO) & KILO > 0, .(kilo_0_5 = 100 * mean(round(KILO) %% 5 == 0 & KILO == round(KILO)))]
ant2 <- d0[!is.na(BOY) & BOY > 0, .(boy_0_5 = 100 * mean(round(BOY) %% 5 == 0 & BOY == round(BOY)))]
yig <- rbind(yig, data.table(olcu = c("KILO tam sayı ve 0/5 ile biten %", "BOY tam sayı ve 0/5 ile biten %"), deger = c(ant$kilo_0_5, ant2$boy_0_5)))
fwrite(yig, file.path(RES, "gelir_yigilma.csv"), bom = TRUE)
print(yig)
for (i in seq_len(3)) sayi_ekle(paste0("orn_gelir_kat_", c(500, 1000, 5000)[i]), yig$deger[i], agirlikli = FALSE)
}

if (blok("olcum")) {
bolum("Ölçüm niteliği: genel her gün bileşeni ve hane düzeyinde bildirim (betimsel)")
w0 <- d$FAKTOR_FERT
G <- as.matrix(d[, paste0("gun_", BESIN), with = FALSE])
d[, gun_sayisi := as.integer(rowSums(G))]
agirlikli_ozet <- function(x, s = rep(TRUE, nrow(d)), carpan = 100) {
  n0 <- carpan * sum(w0[s] * x[s]) / sum(w0[s])
  r <- vapply(JA, function(j) { w <- w0[s] * REP$M[hm[s], j]; carpan * sum(w * x[s]) / sum(w) }, numeric(1))
  cbind(data.table(n = sum(s)), oza(n0, r))
}
gizle <- function(dt) {
  dt[n < 20, c("tahmin", "alt", "ust", "se", "alt_normal", "ust_normal") := NA_real_]
  dt[, n_20_50 := n >= 20 & n <= 50]
  dt
}
dag <- rbindlist(lapply(0:9, function(g) cbind(data.table(gun_sayisi = g), agirlikli_ozet(as.integer(d$gun_sayisi == g)))))
fwrite(gizle(dag), file.path(RES, "olcum_gun_sayisi_dagilimi.csv"), bom = TRUE)
gruplar <- c(list(hepsi = list(etiket = "All children", s = rep(TRUE, nrow(d)), q = NA_integer_, e = NA_integer_)),
             setNames(lapply(1:5, function(q) list(etiket = paste0("Income Q", q), s = d$gelir_q5 == q, q = q, e = NA_integer_)), paste0("q", 1:5)),
             setNames(lapply(0:1, function(e) list(etiket = paste0("egitim2 = ", e), s = d$egitim2 == e, q = NA_integer_, e = e)), paste0("e", 0:1)),
             unlist(lapply(1:5, function(q) setNames(lapply(0:1, function(e) list(etiket = paste0("Income Q", q, " x egitim2 = ", e),
                                                                                  s = d$gelir_q5 == q & d$egitim2 == e, q = q, e = e)),
                                                     paste0("q", q, "e", 0:1))), recursive = FALSE))
hic <- rbindlist(lapply(gruplar, function(g) {
  rbind(cbind(data.table(grup = g$etiket, gelir_q5 = g$q, egitim2 = g$e, olcu = "hic_gunluk_yok_yuzde"), agirlikli_ozet(as.integer(d$gun_sayisi == 0), g$s)),
        cbind(data.table(grup = g$etiket, gelir_q5 = g$q, egitim2 = g$e, olcu = "ortalama_gunluk_sayisi"), agirlikli_ozet(d$gun_sayisi, g$s, carpan = 1)))
}))
fwrite(gizle(hic), file.path(RES, "olcum_hic_gunluk_yok.csv"), bom = TRUE)
print(hic[, .(grup, olcu, n, tahmin = round(tahmin, 2), alt = round(alt, 2), ust = round(ust, 2))])
diger_kat <- function(x) factor(fcase(x == 0, "0", x <= 2, "1-2", x <= 4, "3-4", default = "5-8"), levels = c("0", "1-2", "3-4", "5-8"))
d8 <- rbindlist(lapply(BESIN, function(k) {
  dk <- diger_kat(d$gun_sayisi - d[[paste0("gun_", k)]])
  rbindlist(lapply(levels(dk), function(l) cbind(data.table(besin = k, diger8_gunluk = l), agirlikli_ozet(d[[paste0("gun_", k)]], dk == l))))
}))
fwrite(gizle(d8), file.path(RES, "olcum_diger8_gunluk.csv"), bom = TRUE)
print(d8[besin %in% c("tahil", "icecek"), .(besin, diger8_gunluk, n, tahmin = round(tahmin, 1), alt = round(alt, 1), ust = round(ust, 1))])
hh <- d[, .N, by = birimno][N >= 2, birimno]
dk_ <- d[birimno %in% hh]
desen <- dk_[, .(desen_ayni = as.integer(uniqueN(do.call(paste0, .SD)) == 1)), by = birimno, .SDcols = paste0("gun_", BESIN)]
hane_w <- dk_[, .(FAKTOR_HANE = FAKTOR_HANE[1]), by = birimno]
hmh <- match(hane_w$birimno, REP$hane)
hane_pay <- function(x) {
  wh <- hane_w$FAKTOR_HANE
  n0 <- 100 * sum(wh * x) / sum(wh)
  r <- vapply(JA, function(j) { w <- wh * REP$M[hmh, j]; 100 * sum(w * x) / sum(w) }, numeric(1))
  oza(n0, r)[, .(gozlenen_agirlikli = tahmin, gozlenen_agirlikli_alt = alt, gozlenen_agirlikli_ust = ust)]
}
uyum <- rbindlist(lapply(BESIN, function(k) {
  y <- paste0("gun_", k)
  p <- sum(w0 * d[[y]]) / sum(w0)
  a <- dk_[, .(ayni = as.integer(uniqueN(get(y)) == 1), m = .N), by = birimno]
  stopifnot(identical(a$birimno, hane_w$birimno))
  beklenen <- p^a$m + (1 - p)^a$m
  cbind(data.table(besin = k, n_hane = nrow(a), yayginlik_agirlikli = 100 * p, gozlenen_agirliksiz = 100 * mean(a$ayni),
                   beklenen_bagimsiz_agirliksiz = 100 * mean(beklenen),
                   beklenen_bagimsiz_agirlikli = 100 * sum(hane_w$FAKTOR_HANE * beklenen) / sum(hane_w$FAKTOR_HANE)),
        hane_pay(a$ayni))
}))
stopifnot(identical(desen$birimno, hane_w$birimno))
uyum <- rbind(uyum, cbind(data.table(besin = "dokuz_yanit_deseni", n_hane = nrow(desen), yayginlik_agirlikli = NA_real_,
                                     gozlenen_agirliksiz = 100 * mean(desen$desen_ayni), beklenen_bagimsiz_agirliksiz = NA_real_,
                                     beklenen_bagimsiz_agirlikli = NA_real_), hane_pay(desen$desen_ayni)))
uyum[, cocuk_payi_iki_ve_ustu := 100 * sum(w0[d$birimno %in% hh]) / sum(w0)]
fwrite(uyum, file.path(RES, "olcum_kardes_uyumu.csv"), bom = TRUE)
print(uyum[, .(besin, n_hane, gozlenen_agirliksiz = round(gozlenen_agirliksiz, 1), gozlenen_agirlikli = round(gozlenen_agirlikli, 1),
               beklenen = round(beklenen_bagimsiz_agirliksiz, 1))])
P1 <- readRDS(file.path(ONB, "perde1_ozet.rds"))
stopifnot(nrow(P1$PDrep) == R_ANA)
tk <- rbindlist(lapply(setdiff(BESIN, "tahil"), function(k)
  cbind(data.table(besin = k, olcu = "PD_k - PD_tahil"), oza(P1$PD0[[k]] - P1$PD0[["tahil"]], P1$PDrep[, k] - P1$PDrep[, "tahil"]))))
fwrite(tk, file.path(RES, "h1_tahil_kontrastlari.csv"), bom = TRUE)
print(tk[, .(besin, tahmin = round(tahmin, 1), alt = round(alt, 1), ust = round(ust, 1))])
}


if (blok("ozgulluk")) {
bolum("H3 özgüllüğü: dokuz D'nin ortak bileşeni ve gruba özgü kontrastlar (mevcut replikatlardan, yeni uyum yok)")
NG_ <- length(IZGARA); Ei_ <- NG_ + 2L; iL_ <- NG_ + 1L; iU_ <- NG_ + 2L
D_cek <- function(M) {
  D0 <- setNames(numeric(9), BESIN); Dr <- NULL
  for (k in BESIN) {
    h <- M[[paste0("G1E_", k)]]; p0 <- h$cikti0; P <- h$Crep
    D0[k] <- 100 * ((p0[iU_] - p0[iL_]) - (p0[Ei_ + iU_] - p0[Ei_ + iL_]))
    Dr <- cbind(Dr, 100 * ((P[, iU_] - P[, iL_]) - (P[, Ei_ + iU_] - P[, Ei_ + iL_])))
  }
  colnames(Dr) <- BESIN
  list(D0 = D0, Dr = Dr, jler = M[[paste0("G1E_", BESIN[1])]]$jler)
}
kontrast_tablo <- function(DD, analiz, analiz_ad) {
  ol_ <- olcek_al(REP, DD$jler)
  oz_ <- function(n0, r) ozet_aralik(n0, r, ol_$scale, ol_$rscales)
  L <- list(ortak_ortalama = rep(1 / 9, 9), ortak_toplam = rep(1, 9))
  for (k in BESIN) L[[paste0(k, "_eksi_diger8")]] <- ifelse(BESIN == k, 1, -1 / 8)
  tanim <- c(ortak_ortalama = "mean of the nine D (component shared by the nine groups)",
             ortak_toplam = "sum of the nine D = D of the expected number of daily groups (0-9)",
             setNames(sprintf("D for %s minus the mean D of the other eight groups (group-specific part)", unlist(ETIKET$besin[BESIN])), paste0(BESIN, "_eksi_diger8")))
  rbindlist(lapply(names(L), function(nm) cbind(data.table(analiz = analiz, analiz_ad = analiz_ad, kontrast = nm, tanim = tanim[[nm]], replikat = length(DD$jler)),
                                                oz_(sum(L[[nm]] * DD$D0), as.numeric(DD$Dr %*% L[[nm]])))))
}
if (!exists("ANA")) ANA <- readRDS(file.path(ONB, "bootstrap", "ana_modeller.rds"))
DA_ <- D_cek(ANA)
h3e_ <- fread(file.path(RES, "h3_etkilesim.csv"))
stopifnot(nrow(DA_$Dr) == R_ANA, max(abs(DA_$D0[h3e_$besin] - h3e_$tahmin)) < 1e-8)
ozg <- list(kontrast_tablo(DA_, "ana", "Main analysis"))
for (a_ in list(c("15", "duy_15_gunluk_var.rds", "Sensitivity 15: children with at least one daily response"),
                c("16", "duy_16_diger8_kovaryat.rds", "Sensitivity 16: adjusted for the number of daily responses in the other eight groups"))) {
  f_ <- file.path(ONB, "bootstrap", a_[2])
  if (file.exists(f_)) ozg[[length(ozg) + 1]] <- kontrast_tablo(D_cek(readRDS(f_)), a_[1], a_[3]) else message("07b: ", a_[2], " yok; analiz ", a_[1], " kontrastları atlandı")
}
ozg <- rbindlist(ozg)
fwrite(ozg, file.path(RES, "h3_ozgulluk_kontrastlari.csv"), bom = TRUE)
print(ozg[kontrast %in% c("ortak_ortalama", "ortak_toplam", "icecek_eksi_diger8", "tahil_eksi_diger8"),
          .(analiz, kontrast, replikat, tahmin = round(tahmin, 2), alt = round(alt, 2), ust = round(ust, 2))])
}

if (blok("maihda_yon")) {
bolum("MAIHDA Model 2 sapmalarının gelir × anne eğitimi örüntüsü (betimsel, test yok)")
tbt <- fread(file.path(ONB, "maihda", "maihda_tabaka_tablosu_tam.csv"))
tbt[, egitim2 := as.integer(egitim3 >= 2)]
yon <- tbt[, .(sapma_nufus_ort = sum(nufus_payi * sapma) / sum(nufus_payi),
               sapma_en_kucuk_n20 = if (any(n >= 20)) min(sapma[n >= 20]) else NA_real_,
               sapma_en_buyuk_n20 = if (any(n >= 20)) max(sapma[n >= 20]) else NA_real_,
               n = sum(n), nufus_payi = sum(nufus_payi), tabaka_sayisi = .N, tabaka_n20_alti = sum(n < 20)), by = .(besin, gelir_q5, egitim2)]
setorder(yon, besin, egitim2, gelir_q5)
fwrite(yon, file.path(RES, "maihda_sapma_gelir_egitim.csv"), bom = TRUE)
h3e <- fread(file.path(RES, "h3_etkilesim.csv"))
yon_ozet <- yon[, {
  g <- function(q, e) sapma_nufus_ort[gelir_q5 == q & egitim2 == e]
  dus <- g(5, 0) - g(1, 0); yuk <- g(5, 1) - g(1, 1)
  .(q5_eksi_q1_dusuk = dus, q5_eksi_q1_yuksek = yuk, fark_dusuk_eksi_yuksek = dus - yuk)
}, by = besin]
yon_ozet <- merge(yon_ozet, tbt[n >= 20, .(en_buyuk_mutlak_sapma_n20 = max(abs(sapma)), bayrak_n20 = sum(bayrak)), by = besin], by = "besin")
yon_ozet <- merge(yon_ozet, h3e[, .(besin, H3_D = tahmin, H3_D_alt = alt, H3_D_ust = ust)], by = "besin")
yon_ozet[, ayni_yon := sign(fark_dusuk_eksi_yuksek) == sign(H3_D)]
fwrite(yon_ozet, file.path(RES, "maihda_sapma_yon_ozet.csv"), bom = TRUE)
print(yon_ozet[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])
}

if (blok("transfer")) {
bolum("Birincil S2 senaryosunun brüt transfer tutarı: bootstrap aralığı")
SAB_ <- readRDS(file.path(ONB, "sabitler_kullanilan.rds"))
hane_s <- readRDS(file.path(VERI, "tca2022_hane.rds")); setDT(hane_s)
hane_s <- hane_s[BIRIMNO %in% d$BIRIMNO]
hane_s[, birimno := d$birimno[match(BIRIMNO, d$BIRIMNO)]]
hmt <- match(hane_s$birimno, REP$hane)
stopifnot(!anyNA(hmt))
cocuk_w <- d[, .(wc = sum(FAKTOR_FERT)), by = birimno]
wch <- cocuk_w$wc[match(hane_s$birimno, cocuk_w$birimno)]
transfer_aralik <- rbindlist(lapply(c("T52", "Tg"), function(es) {
  ac <- pmax(0, SAB_[[es]] * GUN_AY * hane_s$hb - hane_s$GELIR_HANE); deg <- ac > 0
  f <- function(m) {
    wh <- hane_s$FAKTOR_HANE * m; y <- 12 * sum(wh * ac); cw <- sum(wch[deg] * m[deg])
    c(yillik_milyar_TL = y / 1e9, hane_milyon = sum(wh[deg]) / 1e6, cocuk_milyon = cw / 1e6, cocuk_basina_TL = y / cw)
  }
  n0 <- f(rep(1, nrow(hane_s)))
  r <- t(vapply(JA, function(j) f(REP$M[hmt, j]), numeric(4)))
  rbindlist(lapply(seq_along(n0), function(i) cbind(data.table(esik = es, olcu = names(n0)[i], hane_n_orneklem = sum(deg)), oza(n0[[i]], r[, i]))))
}))
fwrite(transfer_aralik, file.path(SUPP, "s2_brut_transfer_aralik.csv"), bom = TRUE)
print(transfer_aralik[, .(esik, olcu, tahmin = round(tahmin, 3), alt = round(alt, 3), ust = round(ust, 3), hane_n_orneklem)])
}

if (blok("tabak")) {
bolum("Ölçüt altı ve üstündeki çocuklarda dokuz grubun her gün payı (betimsel, ağırlıklı, model yok; H3.22)")
od_ <- readRDS(file.path(VERI, "olcut_degiskenleri.rds")); setDT(od_)
oi_ <- match(paste(d$birimno, d$FERTNO), paste(od_$birimno, od_$FERTNO))
stopifnot(!anyNA(oi_))
olc_ <- od_$olcut_alti[oi_]
stopifnot(!anyNA(olc_), all(olc_ %in% 0:1), !anyNA(d$egitim2), !anyNA(hm))
wt_ <- d$FAKTOR_FERT
Gt_ <- as.matrix(d[, paste0("gun_", BESIN), with = FALSE])
stopifnot(!anyNA(Gt_))
MJ_ <- REP$M[, JA, drop = FALSE]
H_ <- nrow(MJ_)
tabak_hesap <- function(s) {
  X <- cbind(wt_, wt_ * Gt_)[s, , drop = FALSE]
  A <- matrix(0, H_, ncol(X))
  a <- rowsum(X, hm[s])
  A[as.integer(rownames(a)), ] <- a
  R <- crossprod(A, MJ_)
  list(n = sum(s), w = sum(wt_[s]), nokta = 100 * colSums(X[, -1, drop = FALSE]) / sum(X[, 1]),
       rep = 100 * sweep(R[-1, , drop = FALSE], 2, R[1, ], "/"))
}
tabak_gruplar <- list(
  list(kod = "hepsi", grup = "All children", olcut = "all", egitim2 = NA_integer_, s = rep(TRUE, nrow(d))),
  list(kod = "alti", grup = "Children in households below the benchmark (T52)", olcut = "below", egitim2 = NA_integer_, s = olc_ == 1),
  list(kod = "ustu", grup = "Children in households at or above the benchmark (T52)", olcut = "at_or_above", egitim2 = NA_integer_, s = olc_ == 0))
for (e in 0:1) for (o in 1:0) tabak_gruplar[[length(tabak_gruplar) + 1]] <- list(
  kod = paste0(if (o == 1) "alti" else "ustu", "_e", e), grup = paste0("Children in households ", if (o == 1) "below" else "at or above", " the benchmark (T52), maternal education ", ETIKET$egitim2[[if (e == 1) "yuksek" else "dusuk"]]),
  olcut = if (o == 1) "below" else "at_or_above", egitim2 = e, s = olc_ == o & d$egitim2 == e)
tabak_sonuc <- lapply(tabak_gruplar, function(g) tabak_hesap(g$s))
names(tabak_sonuc) <- vapply(tabak_gruplar, `[[`, "", "kod")
w_top <- sum(wt_)
tabak <- rbindlist(lapply(seq_along(tabak_gruplar), function(i) {
  g <- tabak_gruplar[[i]]; x <- tabak_sonuc[[i]]
  rbindlist(lapply(seq_along(BESIN), function(j)
    cbind(data.table(kod = g$kod, grup = g$grup, olcut = g$olcut, egitim2 = g$egitim2, besin = BESIN[j], olcu = "her_gun_yuzde",
                     n = x$n, cocuk_payi_agirlikli = 100 * x$w / w_top), oza(x$nokta[j], x$rep[j, ]))))
}))
fark_ciftleri <- list(c("fark", "alti", "ustu", NA), c("fark_e0", "alti_e0", "ustu_e0", 0L), c("fark_e1", "alti_e1", "ustu_e1", 1L))
tabak_fark <- rbindlist(lapply(fark_ciftleri, function(fc) {
  a <- tabak_sonuc[[fc[2]]]; b <- tabak_sonuc[[fc[3]]]
  rbindlist(lapply(seq_along(BESIN), function(j)
    cbind(data.table(kod = fc[1], grup = paste0("Below minus at or above the benchmark (T52)", if (is.na(fc[4])) "" else paste0(", maternal education ", ETIKET$egitim2[[if (fc[4] == "1") "yuksek" else "dusuk"]])),
                     olcut = "below_minus_at_or_above", egitim2 = as.integer(fc[4]), besin = BESIN[j], olcu = "fark_yuzde_puan",
                     n = a$n + b$n, cocuk_payi_agirlikli = 100 * (a$w + b$w) / w_top),
          oza(a$nokta[j] - b$nokta[j], a$rep[j, ] - b$rep[j, ]))))
}))
tabak <- rbind(tabak, tabak_fark)
tabak[n < 20, c("tahmin", "alt", "ust", "se", "alt_normal", "ust_normal") := NA_real_]
tabak[, `:=`(besin_ad = vapply(besin, function(k) ETIKET$besin[[k]], ""), agirlikli = TRUE,
             aralik_turu = sprintf("95%% bootstrap confidence interval (percentile, %s household-cluster replicates)", format(length(JA), big.mark = ",")))]
setcolorder(tabak, c("kod", "grup", "olcut", "egitim2", "besin", "besin_ad", "olcu", "n", "cocuk_payi_agirlikli"))
fwrite(tabak, file.path(SUPP, "olcut_tabak.csv"), bom = TRUE)
for (i in seq_len(nrow(tabak))) if (is.finite(tabak$tahmin[i]))
  sayi_ekle(paste0("p3_tabak_", tabak$kod[i], "_", tabak$besin[i]), tabak$tahmin[i], c(tabak$alt[i], tabak$ust[i]), "bootstrap", TRUE,
            paste0(tabak$grup[i], "; ", if (tabak$olcu[i] == "fark_yuzde_puan") "difference in weighted % with caregiver-reported daily consumption (percentage points)" else "weighted % with caregiver-reported daily consumption",
                   "; ", tabak$aralik_turu[i]))
for (g in tabak_gruplar) sayi_ekle(paste0("p3_tabak_n_", g$kod), sum(g$s), agirlikli = FALSE, aciklama = paste0(g$grup, "; children in the analysis sample"))
for (g in tabak_gruplar) sayi_ekle(paste0("p3_tabak_cocuk_payi_", g$kod), 100 * sum(wt_[g$s]) / w_top, agirlikli = TRUE, aciklama = paste0(g$grup, "; weighted % of children"))
print(dcast(tabak[kod %in% c("hepsi", "alti", "ustu", "fark")], besin ~ kod, value.var = "tahmin")[match(BESIN, besin)][, lapply(.SD, function(x) if (is.numeric(x)) round(x, 1) else x)])
print(tabak[kod %in% c("alti", "ustu", "fark"), .(kod, besin, n, tahmin = round(tahmin, 1), alt = round(alt, 1), ust = round(ust, 1))])
rm(MJ_); invisible(gc(verbose = FALSE))
}

if (blok("yardim_asiri")) {
bolum("Yardım modelleri: |katsayı| > 15 olan replikatların kaynağı (denetim özeti)")
ydos_ <- file.path(ONB, "bootstrap", "yardim_modelleri.rds")
if (file.exists(ydos_)) {
  YRD_ <- readRDS(ydos_)
  yas_ <- rbindlist(lapply(names(YRD_), function(nm) {
    h <- YRD_[[nm]]; B <- h$Brep; tn <- names(h$b0)
    asiri <- which(apply(abs(B), 1, max) > 15)
    if (!length(asiri)) return(NULL)
    jm <- apply(abs(B[asiri, , drop = FALSE]), 1, which.max)
    say <- sort(table(tn[jm]), decreasing = TRUE)
    q_h <- quantile(h$Crep[, 1], c(0.025, 0.975), names = FALSE); q_x <- quantile(h$Crep[-asiri, 1], c(0.025, 0.975), names = FALSE)
    data.table(model = nm, replikat = nrow(B), replikat_asiri = length(asiri),
               terimler = paste(sprintf("%s (%s): %d", names(say), terim_etiket(names(say)), as.integer(say)), collapse = "; "),
               negatif_katsayi = sum(B[cbind(asiri, jm)] < 0), nokta_katsayi = paste(sprintf("%s %.2f", names(say), h$b0[names(say)]), collapse = "; "),
               standart_fark = h$cikti0, alt_hepsi = q_h[1], ust_hepsi = q_h[2], alt_haric = q_x[1], ust_haric = q_x[2],
               aralik_degisimi_en_buyuk = max(abs(q_h - q_x)),
               ozet = sprintf("%d of %d replicates with |b| > 15; term with the largest |b|: %s; standardized difference (pp) 95%% interval %.2f to %.2f with all replicates, %.2f to %.2f without them",
                              length(asiri), nrow(B), paste(names(say), collapse = ", "), q_h[1], q_h[2], q_x[1], q_x[2]))
  }))
  fwrite(yas_, file.path(DEN, "yardim_asiri_katsayi_ozet.csv"), bom = TRUE)
  print(yas_[, .(model, replikat_asiri, terimler, negatif_katsayi, aralik_degisimi_en_buyuk = round(aralik_degisimi_en_buyuk, 3))])
} else message("07b: yardim_modelleri.rds yok; aşırı katsayı özeti atlandı")
}
