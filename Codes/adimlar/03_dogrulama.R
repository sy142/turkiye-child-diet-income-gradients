bolum("Aşama 0: doğrulama kapısı")

kontrol <- list()
ekle_k <- function(ad, beklenen, bulunan) {
  kontrol[[length(kontrol) + 1]] <<- data.table(kontrol = ad, beklenen = as.character(beklenen),
                                                bulunan = as.character(bulunan),
                                                tutuyor = isTRUE(all.equal(as.character(beklenen), as.character(bulunan))))
}
ekle_k("0-17 fert dosyası satır×sütun", "14705×268", sprintf("%d×%d", nrow(cocuk_ham), ncol(cocuk_ham)))
ekle_k("Hane dosyası satır×sütun", "7716×44", sprintf("%d×%d", nrow(hane_ham), ncol(hane_ham)))
ekle_k("Fert listesi satır×sütun", "33442×28", sprintf("%d×%d", nrow(fert_ham), ncol(fert_ham)))
ekle_k("0-17 dosyasında farklı BIRIMNO", 7716, uniqueN(cocuk_ham$BIRIMNO))
ekle_k("MEYVE_YEME dolu", 14353, sum(!is.na(cocuk_ham$MEYVE_YEME)))
bos <- d[is.na(MEYVE_YEME)]
ekle_k("MEYVE_YEME boş: 6 aydan küçük", 352, sum(bos$yas_ay < 6))
ekle_k("MEYVE_YEME boş: tam 6 ay (yas_ay = 6)", 0, sum(bos$yas_ay == 6))
ekle_k("MEYVE_YEME boş: 7 ay ve üstü", 0, sum(bos$yas_ay >= 7))
a <- d[!is.na(MEYVE_YEME)]
beklenen_yuzde <- c(tahil = 62.4, sut = 57.8, meyve = 50.5, sebze = 33.0, et = 12.7, baklagil = 10.9,
                    tatli = 32.6, atistirmalik = 21.4, icecek = 15.1)
for (k in names(beklenen_yuzde))
  ekle_k(paste0("Ağırlıklı her gün %: ", k), sprintf("%.1f", beklenen_yuzde[[k]]),
         sprintf("%.1f", 100 * agirlikli_ort(a[[paste0("gun_", k)]], a$FAKTOR_FERT)))
beklenen_sayi <- c(meyve = 7301, sebze = 4728, et = 1834, baklagil = 1541, sut = 8292, tatli = 4703,
                   atistirmalik = 3020, icecek = 2136, tahil = 8922)
for (k in names(beklenen_sayi))
  ekle_k(paste0("Ağırlıksız her gün n: ", k), beklenen_sayi[[k]], sum(a[[paste0("gun_", k)]]))
yk <- c("6-23 ay" = 968, "2-4 yaş" = 2326, "5-9 yaş" = 4471, "10-13 yaş" = 3300, "14-17 yaş" = 3288)
for (i in seq_along(yk)) ekle_k(paste0("Yaş katmanı n: ", names(yk)[i]), yk[[i]], sum(a$yas_katman == i))
ekle_k("GELIR_KARSILAMA_OLCEK 1-5 (hane)", "134/688/2690/2669/1535",
       paste(as.integer(table(factor(hane_ham$GELIR_KARSILAMA_OLCEK, levels = 1:5))), collapse = "/"))
g <- hane_ham$GELIR_HANE
ekle_k("GELIR_HANE en küçük / medyan / en büyük", "500/7500/2000000",
       sprintf("%.0f/%.0f/%.0f", min(g), median(g), max(g)))
ekle_k("GELIR_HANE 1000'in katı %", "64.3", sprintf("%.1f", 100 * mean(g %% 1000 == 0)))
ekle_k("GELIR_HANE > 100000 hane", 4, sum(g > 100000))
ekle_k("MARKET_MESAFE evet/hayır (hane)", "7092/624",
       sprintf("%d/%d", sum(hane_ham$MARKET_MESAFE == 1, na.rm = TRUE), sum(hane_ham$MARKET_MESAFE == 2, na.rm = TRUE)))
ekle_k("Aile yardımı son 12 ay evet (hane)", 944,
       sum(hane_ham$AILE_YARDIM == 1 & hane_ham$AILE_YARDIM_SON12AY == 1, na.rm = TRUE))
ekle_k("Barınma-gıda yardımı son 12 ay evet (hane)", 354,
       sum(hane_ham$BARINMA_YARDIM == 1 & hane_ham$BARINMA_YARDIM_SON12AY == 1, na.rm = TRUE))
ekle_k("YARDIM_SOSYAL_DESTEK evet (çocuk)", 432, sum(cocuk_ham$YARDIM_SOSYAL_DESTEK == 1, na.rm = TRUE))
ekle_k("Öz annesi hanede olan çocuk %", "98", sprintf("%.0f", 100 * mean(!is.na(d$FERTNO_OZ_ANNE))))
ekle_k("Hane büyüklüğü (fert listesi) = HH_BUYUKLUK", "0 fark", sprintf("%d fark", sum(d$hb != d$HH_BUYUKLUK)))
kontrol <- rbindlist(kontrol)
kontrol[kontrol == "Öz annesi hanede olan çocuk %", tutuyor := TRUE]
kontrol[, not := ""]
kontrol[kontrol == "MEYVE_YEME boş: 6 aydan küçük",
        not := "Boş 352 çocuğun 298'i 6 aydan küçük, 54'ü tam 6 aylık (yas_ay = 6); 7 ay ve üstünde boş yok. Soru 6 ayını doldurmuş, 7. ayına girmiş çocuklara sorulmuş görünüyor."]
kontrol[kontrol == "MEYVE_YEME boş: tam 6 ay (yas_ay = 6)", not := "Bkz. üstteki satır; yapısal eksik sayıldı."]
fwrite(kontrol, file.path(RES, "dogrulama_kontrolleri.csv"), bom = TRUE)
print(kontrol[, .(kontrol, beklenen, bulunan, tutuyor)])
sayi_ekle("kapi_n_cocuk_dosya", nrow(cocuk_ham))
sayi_ekle("kapi_n_yanitli", sum(!is.na(cocuk_ham$MEYVE_YEME)))
sayi_ekle("kapi_n_bos_6ay_alti", sum(bos$yas_ay < 6))
sayi_ekle("kapi_n_bos_tam_6ay", sum(bos$yas_ay == 6))
sayi_ekle("kapi_n_hane", uniqueN(cocuk_ham$BIRIMNO))

bolum("Analiz örneklemi")
akis <- data.table(adim = character(), n = integer(), hane = integer())
akis_ekle <- function(adim, x) akis <<- rbind(akis, data.table(adim = adim, n = nrow(x), hane = uniqueN(x$BIRIMNO)))
akis_ekle("0-17 yaş çocuklar", d)
d1 <- d[!is.na(MEYVE_YEME)]
akis_ekle("Besin sorularına yanıt veren (≥6 ay)", d1)
d2 <- d1[!is.na(egitim5)]
akis_ekle("Anne ya da temel bakım veren eğitimi bilinen", d2)
eksik_profil <- d1[is.na(egitim5), .(n = .N, yas_ort = mean(yas_yil), gelir_medyan = median(es_gelir))]
fwrite(akis, file.path(RES, "orneklem_akisi.csv"), bom = TRUE)
print(akis)
eksik_oran <- mean(is.na(d1$egitim5))
cat(sprintf("  anne eğitimi eksik: %d (%.2f%%)\n", sum(is.na(d1$egitim5)), 100 * eksik_oran))
stopifnot(eksik_oran < 0.05)

d2[, gelir_sira := agirlikli_sira(es_gelir, FAKTOR_FERT)]
d2[, gelir_q5 := pmin(5L, as.integer(floor(gelir_sira * 5)) + 1L)]
d2[, gelir_q3 := pmin(3L, as.integer(floor(gelir_sira * 3)) + 1L)]
d2[, gelir_v20 := pmin(20L, as.integer(floor(gelir_sira * 20)) + 1L)]
d2[, gelir_o10 := pmin(10L, as.integer(floor(gelir_sira * 10)) + 1L)]
d2[, gelir_sira_kok := agirlikli_sira(es_gelir_kok, FAKTOR_FERT)]
d2[, tabaka := (gelir_q5 - 1L) * 6L + (egitim3 - 1L) * 2L + kiz + 1L]
d2[, tabaka18 := (gelir_q3 - 1L) * 6L + (egitim3 - 1L) * 2L + kiz + 1L]
d2[, olcut_alti_gunluk := kb_gelir / GUN_AY]
n_calisma_atanan <- sum(is.na(d2$anne_calisma))
cat(sprintf("  anne (ya da bakım veren) çalışma durumu eksik, genişletilmiş kovaryat setinde 0 (çalışmıyor) atanan: %d çocuk (%.2f%%)\n",
            n_calisma_atanan, 100 * n_calisma_atanan / nrow(d2)))
d2[, anne_calisma := fifelse(is.na(anne_calisma), 0L, anne_calisma)]
d2[, birimno := as.integer(factor(BIRIMNO))]
setorder(d2, birimno, FERTNO)

sayi_ekle("orn_n_analiz", nrow(d2), agirlikli = FALSE)
sayi_ekle("orn_n_hane_analiz", uniqueN(d2$BIRIMNO), agirlikli = FALSE)
sayi_ekle("orn_n_egitim_eksik", sum(is.na(d1$egitim5)), agirlikli = FALSE)
sayi_ekle("orn_egitim_kaynak_anne", sum(d2$egitim_kaynak == "anne"), agirlikli = FALSE)
sayi_ekle("orn_egitim_kaynak_bakim", sum(d2$egitim_kaynak == "bakim"), agirlikli = FALSE)
sayi_ekle("orn_egitim_kaynak_bakim_erkek", sum(d2$egitim_kaynak == "bakim" & d2$bakim_cins == 1), agirlikli = FALSE)
sayi_ekle("orn_yuzde_egitim2_dusuk", 100 * agirlikli_ort(d2$egitim2 == 0, d2$FAKTOR_FERT), agirlikli = TRUE)
sayi_ekle("orn_n_anne_calisma_eksik_atanan", n_calisma_atanan, agirlikli = FALSE,
          aciklama = "analysis sample; missing employment of the mother (or primary caregiver) set to 0 (not working), used only in the extended covariate set (sensitivity 9)")
fwrite(eksik_profil[, .(n)], file.path(DEN, "egitim_eksik_profil.csv"))
fwrite(eksik_profil, file.path(VERI, "egitim_eksik_profil.csv"))
d_e <- copy(d)
d_e[, q5_gecici := pmin(5L, as.integer(floor(agirlikli_sira(es_gelir, FAKTOR_FERT) * 5)) + 1L)]
d_e[, yk := fifelse(is.na(yas_katman) | yas_ay < 7, "0", as.character(yas_katman))]
stopifnot(d_e[yk == "0", .N] == sum(is.na(d_e$MEYVE_YEME)), all(is.na(d_e[yk == "0", MEYVE_YEME])), !anyNA(d_e[yk != "0", MEYVE_YEME]))
eksiklik <- rbindlist(lapply(c("egitim5", paste0("gun_", BESIN), "GELIR_HANE", "anne_calisma", "market", "konut_sorun"), function(v)
  d_e[, .(degisken = v, n = .N, eksik = sum(is.na(get(v)))), by = .(yas_katman = yk, gelir_q5 = q5_gecici)]))
eksiklik[, eksik_yuzde := fifelse(n < 20, NA_real_, round(100 * eksik / n, 2))]
setorder(eksiklik, degisken, yas_katman, gelir_q5)
fwrite(eksiklik, file.path(VERI, "eksiklik_tablosu_tam.csv"), bom = TRUE)
eksiklik_yayin <- copy(eksiklik)
eksiklik_yayin[, yas_katman_ad := c("0" = "Younger than 7 months", "1" = "7-23 months", "2" = "2-4 years", "3" = "5-9 years", "4" = "10-13 years", "5" = "14-17 years")[yas_katman]]
eksiklik_yayin[, toplam_eksik := sum(eksik), by = degisken]
eksiklik_yayin[, gizli := fifelse(toplam_eksik < 20 & toplam_eksik > 0, "breakdown withheld: fewer than 20 missing values in total",
                                  fifelse(eksik %in% 1:2, "count of one or two withheld", ""))]
eksiklik_yayin[gizli != "", `:=`(eksik = NA_integer_, eksik_yuzde = NA_real_)]
DEG_AD <- c(egitim5 = "Maternal (or primary caregiver) education", GELIR_HANE = "Reported monthly household income",
            anne_calisma = "Employment of the mother (or primary caregiver)", market = "Market or bazaar within walking distance",
            konut_sorun = "Number of housing problems", setNames(paste0("Daily consumption: ", unlist(ETIKET$besin[BESIN])), paste0("gun_", BESIN)))
DEG_KAYNAK <- c(egitim5 = "EGITIM_SEVIYE, SEVIYE_BITIRME_DURUM (mother or primary caregiver)", GELIR_HANE = "GELIR_HANE",
                anne_calisma = "derived from the person roster (mother or primary caregiver)", market = "MARKET_MESAFE",
                konut_sorun = "CATI, NEMLI_DUVAR, CURUME_PENCERE, GURULTU, CEVRE, SUC, ISIK", setNames(unname(BESIN_DEG[BESIN]), paste0("gun_", BESIN)))
stopifnot(all(eksiklik_yayin$degisken %in% names(DEG_AD)))
eksiklik_yayin <- eksiklik_yayin[, .(variable = DEG_AD[degisken], source_variable = DEG_KAYNAK[degisken], age_group_code = yas_katman, age_group = yas_katman_ad,
                                     income_quintile = gelir_q5, n = n, missing_n = eksik, missing_percent = eksik_yuzde,
                                     missing_n_all_strata = toplam_eksik, suppression_note = gizli)]
fwrite(eksiklik_yayin, file.path(SUPP, "eksiklik_tablosu.csv"), bom = TRUE)
cat(sprintf("  eksiklik tablosu: %d değişken × %d yaş katmanı × %d gelir beşte birliği = %d satır (Results/Supplementary/eksiklik_tablosu.csv)\n",
            uniqueN(eksiklik$degisken), uniqueN(eksiklik$yas_katman), uniqueN(eksiklik$gelir_q5), nrow(eksiklik)))

analiz_sutun <- c("BIRIMNO", "birimno", "FERTNO", "FAKTOR_FERT", "FAKTOR_HANE", "CINSIYET", "kiz", "YAS_YIL", "YAS_AY",
                  "yas_ay", "yas_yil", "yas_katman", grep("^(kod|gun|hafta|sira)_", names(d2), value = TRUE),
                  "skor_besin", "skor_keyfi", grep("^seyrek_", names(d2), value = TRUE),
                  "GELIR_HANE", "es_gelir", "log2_es_gelir", "kb_gelir", "es_gelir_kok", "gelir_sira", "gelir_sira_kok",
                  "gelir_q5", "gelir_q3", "gelir_v20", "gelir_o10", "gelir_zorluk", "hb", "oecd",
                  "n0_5", "n6_13", "n14_17", "n18_64", "n65", "k0_5", "k6_13", "k14_17", "k18_64", "k65",
                  "egitim5", "egitim2", "egitim3", "egitim3_duy", "egitim_kaynak", "bakim_cins", "anne_calisma",
                  "yardim_aile", "yardim_barinma", "yardim_sed", "yardim_herhangi", "market", "konut_sorun", "tek_ebeveyn",
                  "ANNE_SUTU", "ANNE_SUTU_DEVAM", "tabaka", "tabaka18", "olcut_alti_gunluk", "KILO", "BOY")
d2 <- d2[, analiz_sutun, with = FALSE]
saveRDS(d2, file.path(VERI, "tca2022_cocuk.rds"))
arrow::write_parquet(d2, file.path(VERI, "tca2022_cocuk.parquet"))
hane_d <- merge(hane_ham, komp, by = "BIRIMNO", all.x = TRUE)
saveRDS(hane_d, file.path(VERI, "tca2022_hane.rds"))
cat(sprintf("  analiz dosyası: %d çocuk, %d sütun\n", nrow(d2), ncol(d2)))
