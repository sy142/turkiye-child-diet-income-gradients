bolum("Perde IV, halka 6: S2 gelir senaryosu projeksiyonları")

if (!exists("ANA")) ANA <- readRDS(file.path(ONB, "bootstrap", "ana_modeller.rds"))
if (!exists("REP")) REP <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds"))
d <- readRDS(file.path(VERI, "tca2022_cocuk.rds")); setDT(d)
d <- merge(d, readRDS(file.path(VERI, "olcut_degiskenleri.rds")), by = c("birimno", "FERTNO"), sort = FALSE)
setorder(d, birimno, FERTNO)
dg <- readRDS(file.path(ONB, "dugumler.rds")); yas_dugum <- dg$yas; DUGUM <- dg$gelir
SAB <- readRDS(file.path(ONB, "sabitler_kullanilan.rds"))
P1 <- readRDS(file.path(ONB, "perde1_ozet.rds"))
JA <- seq_len(R_ANA); OL <- olcek_al(REP, JA)
ozet <- function(nokta, repv) ozet_aralik(nokta, repv, OL$scale, OL$rscales)
hm <- match(d$birimno, REP$hane)
LAMBDA <- c(1, 0.5, 0.25)

es_sira_donustur <- function(x_yeni) {
  tab <- d[, .(W = sum(FAKTOR_FERT)), by = es_gelir][order(es_gelir)]
  tab[, onceki := cumsum(W) - W]
  top <- sum(tab$W)
  vapply(x_yeni, function(x) {
    alt <- sum(tab$W[tab$es_gelir < x]); es <- sum(tab$W[tab$es_gelir == x])
    (alt + es / 2) / top
  }, numeric(1))
}
olcut_taban <- function(T, deg) {
  r <- d$gelir_sira
  s <- d[[deg]] == 1
  yeni_gelir <- T * GUN_AY * d$hb[s]
  es_yeni <- yeni_gelir / d$oecd[s]
  u <- unique(es_yeni)
  r[s] <- es_sira_donustur(u)[match(es_yeni, u)]
  list(r = r, degisti = s)
}
p05 <- P1$e2_sinir$p05[match(d$egitim2, P1$e2_sinir$egitim2)]
SEN <- list(
  olcut_taban = olcut_taban(SAB$T52, "olcut_alti"),
  olcut_taban_g = olcut_taban(SAB$Tg, "olcut_alti_g"),
  ondalik_kayip = list(r = pmax(d$gelir_sira - 0.10, pmin(p05, d$gelir_sira)), degisti = d$gelir_sira > p05),
  alt40_taban = list(r = pmax(d$gelir_sira, 0.40), degisti = d$gelir_sira < 0.40)
)
s2d <- rbindlist(lapply(names(SEN), function(nm) { s <- SEN[[nm]]$degisti; dr <- SEN[[nm]]$r[s] - d$gelir_sira[s]; w <- d$FAKTOR_FERT[s]
  data.table(senaryo = nm, degisen_n = sum(s), degisen_agirlikli_yuzde = 100 * sum(w) / sum(d$FAKTOR_FERT), ort_sira_degisimi = mean(dr), ort_sira_degisimi_agirlikli = sum(w * dr) / sum(w)) }))
fwrite(s2d, file.path(RES, "s2_degisen_cocuk.csv"), bom = TRUE)
for (nm in names(SEN)) cat(sprintf("  %s: değişen çocuk %d, ortalama sıra değişimi %.3f\n", nm, sum(SEN[[nm]]$degisti),
                                   mean(SEN[[nm]]$r[SEN[[nm]]$degisti] - d$gelir_sira[SEN[[nm]]$degisti])))

tas_sen <- function(h, r) {
  v <- copy(d); v[, gelir_sira := r]
  model_tasarim(v, h$sp)$X
}
s2_dosya <- file.path(ONB, "bootstrap", "s2.rds")
if (file.exists(s2_dosya)) S2 <- readRDS(s2_dosya) else {
  S2 <- sure_olc("S2 projeksiyonları", {
    gruplar <- list(ulusal = rep(TRUE, nrow(d)), dusuk = d$egitim2 == 0, yuksek = d$egitim2 == 1)
    sonuc <- list()
    for (k in BESIN) {
      h <- ANA[[paste0("G1E_", k)]]
      X0 <- model_tasarim(d, h$sp)$X
      for (sn in names(SEN)) {
        X1 <- tas_sen(h, SEN[[sn]]$r)
        gr <- c(gruplar, list(degisen = SEN[[sn]]$degisti))
        hesap <- function(b, w) {
          e0 <- as.numeric(X0 %*% b); e1 <- as.numeric(X1 %*% b); p0 <- plogis(e0)
          unlist(lapply(LAMBDA, function(l) {
            dp <- plogis(e0 + l * (e1 - e0)) - p0
            vapply(gr, function(s) 100 * sum(w[s] * dp[s]) / sum(w[s]), numeric(1))
          }))
        }
        nokta <- hesap(h$b0, d$FAKTOR_FERT)
        rr <- t(vapply(JA, function(j) hesap(h$Brep[j, ], d$FAKTOR_FERT * REP$M[hm, j]), numeric(length(nokta))))
        etiket <- expand.grid(grup = names(gr), lambda = LAMBDA, stringsAsFactors = FALSE)
        sonuc[[paste(k, sn)]] <- list(etiket = etiket, nokta = nokta, rep = rr)
      }
    }
    sonuc
  })
  saveRDS(S2, s2_dosya)
}
s2 <- rbindlist(lapply(names(S2), function(nm) {
  x <- S2[[nm]]; p <- strsplit(nm, " ")[[1]]
  rbindlist(lapply(seq_along(x$nokta), function(i) cbind(data.table(besin = p[1], senaryo = p[2], grup = x$etiket$grup[i], lambda = x$etiket$lambda[i]),
                                                          ozet(x$nokta[i], x$rep[, i]))))
}))
skor <- rbindlist(lapply(list(besin = BESIN_YUKSEK, keyfi = KEYFI), function(kk) NULL))
skor <- rbindlist(lapply(c("skor_besin", "skor_keyfi"), function(sk) {
  kk <- if (sk == "skor_besin") BESIN_YUKSEK else KEYFI
  rbindlist(lapply(names(SEN), function(sn) {
    x <- S2[[paste(kk[1], sn)]]
    nok <- Reduce(`+`, lapply(kk, function(k) S2[[paste(k, sn)]]$nokta)) / 100
    rr <- Reduce(`+`, lapply(kk, function(k) S2[[paste(k, sn)]]$rep)) / 100
    rbindlist(lapply(seq_along(nok), function(i) cbind(data.table(besin = sk, senaryo = sn, grup = x$etiket$grup[i], lambda = x$etiket$lambda[i]),
                                                        ozet(nok[i], rr[, i]))))
  }))
}))
s2 <- rbind(s2, skor)
fwrite(s2, file.path(RES, "s2_projeksiyon.csv"), bom = TRUE)
fwrite(s2[senaryo %in% c("olcut_taban", "ondalik_kayip")], file.path(FIGV, "fig5a_s2.csv"))
print(s2[grup == "ulusal" & lambda == 1 & senaryo %in% c("olcut_taban", "ondalik_kayip"), .(besin, senaryo, tahmin = round(tahmin, 2), alt = round(alt, 2), ust = round(ust, 2))])

bolum("Birincil senaryonun brüt transfer tutarı")
hane <- readRDS(file.path(VERI, "tca2022_hane.rds")); setDT(hane)
hane <- hane[BIRIMNO %in% d$BIRIMNO]
transfer <- function(T) {
  ac <- pmax(0, T * GUN_AY * hane$hb - hane$GELIR_HANE)
  yillik <- sum(hane$FAKTOR_HANE * ac) * 12
  hh <- hane$BIRIMNO[ac > 0]
  cocuk <- sum(d$FAKTOR_FERT[d$BIRIMNO %in% hh])
  c(yillik_TL = yillik, hane_sayisi = sum(hane$FAKTOR_HANE[ac > 0]), cocuk_sayisi = cocuk, cocuk_basina_TL = yillik / cocuk,
    hane_n_orneklem = length(hh))
}
tr <- rbind(T52 = transfer(SAB$T52), Tg = transfer(SAB$Tg))
ek <- rbindlist(lapply(c("et", "icecek"), function(k) rbindlist(lapply(c("olcut_taban", "olcut_taban_g"), function(sn) {
  x <- S2[[paste(k, sn)]]
  rbindlist(lapply(LAMBDA, function(l) {
    i <- which(x$etiket$grup == "ulusal" & x$etiket$lambda == l)
    toplam <- sum(d$FAKTOR_FERT)
    cbind(data.table(besin = k, senaryo = sn, lambda = l), ozet(x$nokta[i] / 100 * toplam, x$rep[, i] / 100 * toplam))
  }))
}))))
fwrite(as.data.table(tr, keep.rownames = "esik"), file.path(SUPP, "s2_brut_transfer.csv"), bom = TRUE)
fwrite(ek, file.path(SUPP, "s2_ek_cocuk_sayisi.csv"), bom = TRUE)
print(tr); print(ek)
et_deg <- s2[besin == "et" & senaryo == "olcut_taban" & grup == "degisen" & lambda == 1]
sayi_ekle("p4_s2_et_degisen_lambda1", et_deg$tahmin, c(et_deg$alt, et_deg$ust), "bootstrap", TRUE,
          "Geliri değişen çocuklarda λ = 1 altında her gün et-tavuk-balık değişimi (yüzde puan)")
sayi_ekle("p4_s2_brut_transfer_yillik_TL", tr["T52", "yillik_TL"], agirlikli = TRUE)
sayi_ekle("p4_s2_brut_transfer_cocuk_basina_TL", tr["T52", "cocuk_basina_TL"], agirlikli = TRUE)
sayi_ekle("p4_s2_degisen_cocuk_sayisi", tr["T52", "cocuk_sayisi"], agirlikli = TRUE)
