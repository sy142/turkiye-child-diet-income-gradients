bolum("Post hoc: günlük meyve-sebze ve keyfi besin desenleri (Table S17)")

if (!exists("REP")) REP <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds"))
ds_d <- as.data.table(readRDS(file.path(VERI, "tca2022_cocuk.rds")))
setorder(ds_d, birimno, FERTNO)
ds_J <- seq_len(R_ANA); ds_OL <- olcek_al(REP, ds_J)
DS_MADDE <- paste0("gun_", c("meyve", "sebze", "tatli", "atistirmalik", "icecek"))
DS_DESEN <- c("hicbiri", "yalniz_mv", "yalniz_keyfi", "ikisi")
ds_eksik <- rowSums(is.na(ds_d[, DS_MADDE, with = FALSE])) > 0
ds_dislanan <- sum(ds_eksik)
ds_d <- ds_d[!ds_eksik]
stopifnot(!anyNA(ds_d$gelir_q5), !anyNA(ds_d$yas_katman), !anyNA(ds_d$FAKTOR_FERT), all(ds_d$FAKTOR_FERT > 0), all(unlist(ds_d[, DS_MADDE, with = FALSE]) %in% 0:1))
ds_d[, keyfi := as.integer(gun_tatli == 1 | gun_atistirmalik == 1 | gun_icecek == 1)]
ds_d[, mv_veya := as.integer(gun_meyve == 1 | gun_sebze == 1)]
ds_d[, mv_ve := as.integer(gun_meyve == 1 & gun_sebze == 1)]
DS_PANEL <- list(list(tanim = "mv_veya", yas = "tum", kat = 1:5), list(tanim = "mv_veya", yas = "ay7_23", kat = 1L),
                 list(tanim = "mv_veya", yas = "yil2_17", kat = 2:5), list(tanim = "mv_ve", yas = "tum", kat = 1:5))
ds_hucre_n <- ds_d[, .(n = .N), by = .(yas_katman, gelir_q5)][order(yas_katman, gelir_q5)]
stopifnot(nrow(ds_hucre_n) == 25L)
ds_hm <- match(ds_d$birimno, REP$hane)
stopifnot(!anyNA(ds_hm))

ds_hesap <- function(P, w) {
  ic <- ds_d$yas_katman %in% P$kat
  hid <- (match(ds_d$yas_katman[ic], P$kat) - 1L) * 5L + ds_d$gelir_q5[ic]
  K <- length(P$kat)
  wi <- w[ic]
  mv <- ds_d[[P$tanim]][ic]; kf <- ds_d$keyfi[ic]
  top <- function(x) { o <- numeric(K * 5L); s <- rowsum(x, hid); o[as.integer(rownames(s))] <- s[, 1]; matrix(o, nrow = K, byrow = TRUE) }
  W <- top(wi)
  s_a <- rowSums(W) / sum(W)
  pay <- list(hicbiri = wi * (mv == 0 & kf == 0), yalniz_mv = wi * (mv == 1 & kf == 0), yalniz_keyfi = wi * (mv == 0 & kf == 1), ikisi = wi * (mv == 1 & kf == 1))
  unlist(lapply(pay[DS_DESEN], function(x) { q <- 100 * colSums(s_a * (top(x) / W)); c(q, q[5] - q[1]) }), use.names = FALSE)
}

ds_w0 <- ds_d$FAKTOR_FERT
ds_sonuc <- rbindlist(lapply(DS_PANEL, function(P) {
  h0 <- ds_hesap(P, ds_w0)
  hr <- t(vapply(ds_J, function(j) ds_hesap(P, ds_w0 * REP$M[ds_hm, j]), numeric(length(h0))))
  stopifnot(!anyNA(h0), !anyNA(hr))
  ad <- CJ(d = seq_along(DS_DESEN), s = 1:6)
  kucuk_hucre <- vapply(1:5, function(q) min(ds_hucre_n[yas_katman %in% P$kat & gelir_q5 == q, n]), 0)
  nq <- vapply(1:5, function(q) sum(ds_hucre_n[yas_katman %in% P$kat & gelir_q5 == q, n]), 0)
  rbindlist(lapply(seq_along(h0), function(i) {
    s_ <- ad$s[i]
    gizli <- if (s_ <= 5) kucuk_hucre[s_] < 20 || nq[s_] < 20 else any(c(kucuk_hucre, nq)[c(1, 5, 6, 10)] < 20)
    z <- cbind(data.table(tanim = P$tanim, yas = P$yas, desen = DS_DESEN[ad$d[i]], son = if (s_ <= 5) paste0("q", s_) else "fark",
                          n = if (s_ <= 5) nq[s_] else NA_real_, en_kucuk_yas_hucresi = if (s_ <= 5) kucuk_hucre[s_] else NA_real_),
               ozet_aralik(h0[i], hr[, i], ds_OL$scale, ds_OL$rscales))
    if (gizli) z[, `:=`(tahmin = NA_real_, alt = NA_real_, ust = NA_real_)]
    z
  }))
}))
ds_sonuc[, aralik_turu := "bootstrap"]
ds_denet <- ds_sonuc[son != "fark", .(t = sum(tahmin)), by = .(tanim, yas, son)]
stopifnot(all(abs(ds_denet$t - 100) < 1e-8))
ds_gen <- dcast(ds_sonuc, tanim + yas + desen ~ son, value.var = "tahmin")
stopifnot(all(abs(ds_gen$fark - (ds_gen$q5 - ds_gen$q1)) < 1e-8), nrow(ds_sonuc) == 96L)
fwrite(ds_sonuc, file.path(RES, "desen_paylari.csv"), bom = TRUE)
fwrite(ds_hucre_n, file.path(DEN, "desen_yas_gelir_hucre_n.csv"), bom = TRUE)

ds_tad <- c(mv_veya = "fruit or vegetables daily", mv_ve = "fruit and vegetables daily")
ds_yad <- c(tum = "all ages, age-standardized", ay7_23 = "7-23 months, not standardized", yil2_17 = "2-17 years, age-standardized")
ds_dad <- c(hicbiri = "neither criterion nor any discretionary food daily", yalniz_mv = "criterion met, no discretionary food daily",
            yalniz_keyfi = "criterion not met, at least one discretionary food daily", ikisi = "criterion met and at least one discretionary food daily")
for (i in seq_len(nrow(ds_sonuc))) {
  r_ <- ds_sonuc[i]
  if (is.na(r_$tahmin)) next
  sayi_ekle(paste("r2_desen", r_$tanim, r_$yas, r_$desen, r_$son, sep = "_"), r_$tahmin, c(r_$alt, r_$ust), "bootstrap", TRUE,
            sprintf("TableS17_desenler.csv (post hoc): %s; %s; %s; %s%s", ds_tad[[r_$tanim]], ds_yad[[r_$yas]], ds_dad[[r_$desen]],
                    if (r_$son == "fark") "Q5 minus Q1 (percentage points)" else sprintf("income quintile %s, weighted share (%%)", sub("q", "", r_$son)),
                    if (r_$son != "fark" && r_$tahmin == 0) "; the share is zero, so the interval is not informative" else ""))
}
for (r_ in split(unique(ds_sonuc[son != "fark", .(tanim, yas, son, n)]), by = c("tanim", "yas", "son")))
  sayi_ekle(paste("r2_desen", r_$tanim, r_$yas, "n", r_$son, sep = "_"), r_$n, agirlikli = FALSE,
            aciklama = sprintf("TableS17_desenler.csv (post hoc): %s; children in income quintile %s (unweighted)", ds_yad[[r_$yas]], sub("q", "", r_$son)))
sayi_ekle("r2_desen_dislanan_n", ds_dislanan, agirlikli = FALSE, aciklama = "analyzed children excluded from Table S17 because an answer to one of the five items was missing (unweighted)")
cat(sprintf("  örneklem %d, dışlanan %d; en küçük yaş × beşte birlik hücresi n = %d\n", nrow(ds_d), ds_dislanan, min(ds_hucre_n$n)))
print(dcast(ds_sonuc[, .(tanim, yas, desen, son, x = sprintf("%.1f (%.1f, %.1f)", tahmin, alt, ust))], tanim + yas + desen ~ son, value.var = "x"))
