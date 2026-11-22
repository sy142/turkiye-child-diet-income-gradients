bolum("Perde II, halka 2: gelire bağlı eşitsizlik ve ayrıştırma")

if (!exists("ANA")) ANA <- readRDS(file.path(ONB, "bootstrap", "ana_modeller.rds"))
if (!exists("REP")) REP <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds"))
d <- readRDS(file.path(VERI, "tca2022_cocuk.rds")); setDT(d)
dg <- readRDS(file.path(ONB, "dugumler.rds")); yas_dugum <- dg$yas; DUGUM <- dg$gelir
JA <- seq_len(R_ANA); OL <- olcek_al(REP, JA)
ozet <- function(nokta, repv) ozet_aralik(nokta, repv, OL$scale, OL$rscales)

ayristirma_cikti <- function(h, b, w) {
  X <- h$X; y <- h$y; r <- h$v$gelir_sira
  wn <- w / sum(w)
  rc <- r - sum(wn * r)
  kov <- as.numeric(crossprod(X, wn * rc))
  e <- y - as.numeric(X %*% b)
  katki <- 8 * b * kov
  gr <- h$sp$gruplar
  c(E = 8 * sum(wn * y * rc), C = 2 * sum(wn * y * rc) / sum(wn * y), mu = sum(wn * y),
    gelir = sum(katki[gr$gelir]), egitim = sum(katki[gr$egitim]), yas = sum(katki[gr$yas]),
    cinsiyet = sum(katki[gr$cinsiyet]), kompozisyon = sum(katki[gr$kompozisyon]),
    artik = 8 * sum(wn * e * rc), disari = sum(wn * ((X %*% b) < 0 | (X %*% b) > 1)))
}

ornek_tas <- model_tasarim(d, list(f = "spline", df = 4, dugum = DUGUM[["4"]], egitim = "egitim5"))
cn <- colnames(ornek_tas$X)
GRUP <- list(gelir = ornek_tas$idx$f, egitim = grep("^factor.egitim5", cn), yas = grep("^yas", cn),
             cinsiyet = which(cn == "kiz"), kompozisyon = grep("^k(0_5|6_13|14_17|18_64|65)", cn))
ays_dosya <- file.path(ONB, "bootstrap", "ayristirma.rds")
if (file.exists(ays_dosya)) AYS <- readRDS(ays_dosya) else {
  sp <- setNames(lapply(BESIN, function(k) list(aile = "dogrusal", sonuc = paste0("gun_", k), f = "spline", df = 4,
                                                dugum = DUGUM[["4"]], egitim = "egitim5", gruplar = GRUP,
                                                cikti = ayristirma_cikti)), paste0("LPM_", BESIN))
  AYS <- sure_olc("ayrıştırma (2000 replikat)", modelleri_uydur(sp, d, REP, JA))
  saveRDS(AYS, ays_dosya)
}
olc <- c("E", "C", "mu", "gelir", "egitim", "yas", "cinsiyet", "kompozisyon", "artik", "disari")
ays <- rbindlist(lapply(BESIN, function(k) {
  h <- AYS[[paste0("LPM_", k)]]
  rbindlist(lapply(seq_along(olc), function(j) cbind(data.table(besin = k, olcu = olc[j]), ozet(h$cikti0[j], h$Crep[, j]))))
}))
toplam_kontrol <- ays[olcu %in% c("gelir", "egitim", "yas", "cinsiyet", "kompozisyon", "artik"), .(toplam = sum(tahmin)), by = besin]
toplam_kontrol <- merge(toplam_kontrol, ays[olcu == "E", .(besin, E = tahmin)], by = "besin")
stopifnot(max(abs(toplam_kontrol$toplam - toplam_kontrol$E)) < 1e-8)
E_sifir_disi <- ays[olcu == "E", .(besin, sifir_disi = alt > 0 | ust < 0)]
yuzde <- rbindlist(lapply(BESIN, function(k) {
  if (!E_sifir_disi[besin == k, sifir_disi]) return(NULL)
  h <- AYS[[paste0("LPM_", k)]]
  rbindlist(lapply(c("gelir", "egitim", "yas", "cinsiyet", "kompozisyon", "artik"), function(g) {
    j <- match(g, olc)
    cbind(data.table(besin = k, olcu = paste0("yuzde_", g)), ozet(100 * h$cikti0[j] / h$cikti0[1], 100 * h$Crep[, j] / h$Crep[, 1]))
  }))
}))
ays <- rbind(ays, yuzde)
fwrite(ays, file.path(RES, "esitsizlik_ayristirma.csv"), bom = TRUE)
fig3a <- dcast(ays[olcu %in% c("E", "gelir", "egitim", "yas", "cinsiyet", "kompozisyon", "artik")], besin ~ olcu, value.var = "tahmin")
fig3a[, yas_cins_komp := yas + cinsiyet + kompozisyon]
fig3a <- merge(fig3a, ays[olcu == "E", .(besin, E_alt = alt, E_ust = ust)], by = "besin")
fwrite(fig3a, file.path(FIGV, "fig3a_ayristirma.csv"))
zincir <- ays[besin %in% KEYFI & olcu %in% c("gelir", "egitim")]
fwrite(zincir, file.path(RES, "zincir_bagi_keyfi_paylar.csv"), bom = TRUE)
print(ays[olcu %in% c("E", "gelir", "egitim", "artik"), .(besin, olcu, tahmin = round(tahmin, 4), alt = round(alt, 4), ust = round(ust, 4))])

bolum("Karşılanabilirlik ölçütü")
sab_dosya <- file.path(VERI, "dis_veri", "sabitler.json")
if (!file.exists(sab_dosya)) message("UYARI: ", sab_dosya, " yok; Talimat 4.5 tablosundaki sabitler kullanılıyor ve TÜFE (Ekim-Aralık 2022) duyarlılığı atlanıyor.")
SAB <- if (file.exists(sab_dosya)) fromJSON(sab_dosya) else list(cohd_ppp = 4.44, ppp = 4.86323, yoksulluk = 8.30, gida_disi = 0.54,
                                                                  tufe_oran = NA_real_, kaynak = "Talimat 4.5 tablosu")
if (!is.finite(SAB$tufe_oran %||% NA_real_)) message("UYARI: sabitlerde tufe_oran yok; Ekim-Aralık 2022 fiyat düzeyine taşınmış eşik duyarlılığı atlanıyor.")
SAB$cohd_tl <- SAB$cohd_ppp * SAB$ppp
SAB$T52 <- SAB$cohd_tl / 0.52
SAB$Tg <- SAB$cohd_tl + SAB$gida_disi * SAB$yoksulluk * SAB$ppp
cat(sprintf("  CoHD TL = %.3f; T52 = %.2f TL/gün (%.1f TL/ay); Tg = %.2f TL/gün (%.1f TL/ay)\n",
            SAB$cohd_tl, SAB$T52, SAB$T52 * GUN_AY, SAB$Tg, SAB$Tg * GUN_AY))
d[, olcut_alti := as.integer(kb_gelir / GUN_AY < SAB$T52)]
d[, olcut_alti_g := as.integer(kb_gelir / GUN_AY < SAB$Tg)]
if (is.finite(SAB$tufe_oran %||% NA_real_)) d[, olcut_alti_tufe := as.integer(kb_gelir / GUN_AY < SAB$T52 * SAB$tufe_oran)]
saveRDS(SAB, file.path(ONB, "sabitler_kullanilan.rds"))
for (nm in c("cohd_tl", "T52", "Tg")) sayi_ekle(paste0("p3_", nm), SAB[[nm]])
sayi_ekle("p3_T52_ay", SAB$T52 * GUN_AY); sayi_ekle("p3_Tg_ay", SAB$Tg * GUN_AY)

hm <- match(d$birimno, REP$hane)
pay_rep <- function(x, secim = rep(TRUE, nrow(d))) {
  w0 <- d$FAKTOR_FERT
  nokta <- 100 * sum(w0[secim] * x[secim]) / sum(w0[secim])
  r <- vapply(JA, function(j) { w <- w0 * REP$M[hm, j]; 100 * sum(w[secim] * x[secim]) / sum(w[secim]) }, numeric(1))
  ozet(nokta, r)
}
olcut_pay <- list()
for (v in intersect(c("olcut_alti", "olcut_alti_g", "olcut_alti_tufe"), names(d))) {
  olcut_pay[[paste(v, "hepsi")]] <- cbind(data.table(esik = v, grup = "hepsi", duzey = "hepsi", n = nrow(d)), pay_rep(d[[v]]))
  for (g in c("egitim2", "egitim3", "yas_katman")) for (l in sort(unique(d[[g]]))) {
    s <- d[[g]] == l
    olcut_pay[[paste(v, g, l)]] <- cbind(data.table(esik = v, grup = g, duzey = as.character(l), n = sum(s)), pay_rep(d[[v]], s))
  }
}
olcut_pay <- rbindlist(olcut_pay)
fwrite(olcut_pay, file.path(RES, "olcut_alti_paylari.csv"), bom = TRUE)
ventil <- rbindlist(lapply(c("olcut_alti", "olcut_alti_g"), function(v)
  d[, .(esik = v, pay = 100 * sum(FAKTOR_FERT * get(v)) / sum(FAKTOR_FERT), n = .N,
        r_alt = (gelir_v20 - 1) / 20, r_ust = gelir_v20 / 20), by = gelir_v20][order(gelir_v20)]))
ventil[, ilk_50_alti := gelir_v20 == min(gelir_v20[pay < 50]), by = esik]
ventil[, gecis_50 := {
  m <- (r_alt + r_ust) / 2
  i <- which(pay < 50)[1]
  stopifnot(!is.na(i), i > 1)
  m[i - 1] + (m[i] - m[i - 1]) * (pay[i - 1] - 50) / (pay[i - 1] - pay[i])
}, by = esik]
fwrite(ventil, file.path(FIGV, "fig1a_olcut_seridi.csv"))
gecis <- unique(ventil[, .(esik, gecis_50)])
for (i in seq_len(nrow(gecis))) sayi_ekle(paste0("p1_olcut_gecis_50_", gecis$esik[i]), gecis$gecis_50[i], agirlikli = TRUE,
                                          aciklama = "Income percentile at which the weighted share below the benchmark falls below 50%: linear interpolation between midpoints of adjacent income vingtiles")
cat(sprintf("  pay %%50 geçişi: %s\n", paste(sprintf("%s r = %.3f", gecis$esik, gecis$gecis_50), collapse = "; ")))
fwrite(ventil, file.path(RES, "olcut_alti_ventil.csv"), bom = TRUE)
hane <- readRDS(file.path(VERI, "tca2022_hane.rds")); setDT(hane)
hane[, olcut_alti := as.integer(GELIR_HANE / hb / GUN_AY < SAB$T52)]
hane_c <- hane[BIRIMNO %in% d$BIRIMNO]
sayi_ekle("p3_olcut_alti_hane_pay", 100 * sum(hane_c$FAKTOR_HANE * hane_c$olcut_alti) / sum(hane_c$FAKTOR_HANE), agirlikli = TRUE,
          aciklama = "Çocuklu analiz hanelerinde, FAKTOR_HANE ağırlıklı")
o <- olcut_pay[grup == "hepsi"]
for (i in seq_len(nrow(o))) sayi_ekle(paste0("p3_pay_", o$esik[i]), o$tahmin[i], c(o$alt[i], o$ust[i]), "bootstrap", TRUE)
v50 <- ventil[ilk_50_alti == TRUE]
for (i in seq_len(nrow(v50))) sayi_ekle(paste0("p1_ilk_50_alti_ventil_", v50$esik[i]), v50$gelir_v20[i], aciklama = "Payın %50'nin altına indiği ilk ventil (1-20)")
print(olcut_pay[grup == "hepsi" | grup == "egitim2"])
print(ventil[, .(esik, gelir_v20, pay = round(pay, 1))][gelir_v20 <= 12])
saveRDS(d[, .(birimno, FERTNO, olcut_alti, olcut_alti_g, olcut_alti_tufe = if ("olcut_alti_tufe" %in% names(d)) olcut_alti_tufe else NA_integer_)],
        file.path(VERI, "olcut_degiskenleri.rds"))
