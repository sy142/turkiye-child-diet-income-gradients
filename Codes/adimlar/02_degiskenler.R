bolum("Aşama 1: değişkenler")

fert <- copy(fert_ham)
fert[, yas := fcoalesce(YAS_YIL, YAS_BITIRILEN)]
komp <- fert[, .(hb = .N,
                 n0_5 = sum(yas <= 5), n6_13 = sum(yas >= 6 & yas <= 13), n14_17 = sum(yas >= 14 & yas <= 17),
                 n18_64 = sum(yas >= 18 & yas <= 64), n65 = sum(yas >= 65),
                 n14p = sum(yas >= 14), n_alt14 = sum(yas < 14)), by = BIRIMNO]
komp[, oecd := 1 + 0.5 * pmax(n14p - 1, 0) + 0.3 * n_alt14]
komp[n14p == 0, oecd := 1 + 0.3 * (n_alt14 - 1)]

egitim5_kur <- function(okul, sev, bit) {
  e <- rep(NA_integer_, length(okul))
  duzey <- fcase(sev == 0, 0L, sev == 2, 1L, sev == 3, 2L, sev == 4, 3L,
                 sev %in% c(511, 512, 521, 522, 53), 4L, default = NA_integer_)
  tamamlanmadi <- !is.na(bit) & bit == 2
  inis <- duzey
  inis[tamamlanmadi & !is.na(duzey) & duzey %in% 1:3] <- duzey[tamamlanmadi & !is.na(duzey) & duzey %in% 1:3] - 1L
  inis[tamamlanmadi & sev %in% c(511, 512, 521)] <- 3L
  inis[tamamlanmadi & sev %in% c(522, 53)] <- 4L
  inis[tamamlanmadi & sev == 0] <- 0L
  e <- inis
  e[!is.na(okul) & okul == 2] <- 0L
  e[!is.na(sev) & sev == 99] <- NA_integer_
  e
}
fert[, egitim5 := egitim5_kur(OKUL_DURUM, EGITIM_SEVIYE, SEVIYE_BITIRME_DURUM)]
fert[, calisiyor := as.integer(FAAL_DURUM == 1)]

n_cocuk_once <- nrow(cocuk_ham)
d <- merge(cocuk_ham, hane_ham, by = "BIRIMNO", all.x = TRUE, sort = FALSE)
stopifnot(nrow(d) == n_cocuk_once, !anyDuplicated(d[, .(BIRIMNO, FERTNO)]))
fl_cocuk <- fert[, .(BIRIMNO, FERTNO, FERTNO_OZ_ANNE, FERTNO_OZ_BABA, TEMEL_BAKIM, OZ_ANNE_BU_EVDE, OZ_BABA_BU_EVDE,
                     YAKINLIK_FL = YAKINLIK, CINSIYET_FL = CINSIYET, YAS_YIL_FL = YAS_YIL)]
d <- merge(d, fl_cocuk, by = c("BIRIMNO", "FERTNO"), all.x = TRUE, sort = FALSE)
stopifnot(nrow(d) == n_cocuk_once, !anyDuplicated(d[, .(BIRIMNO, FERTNO)]))
d <- merge(d, komp, by = "BIRIMNO", all.x = TRUE, sort = FALSE)
stopifnot(nrow(d) == n_cocuk_once)

kisi <- fert[, .(BIRIMNO, FERTNO, egitim5, calisiyor, CINSIYET, YAS_YIL)]
anne <- setnames(copy(kisi), c("FERTNO", "egitim5", "calisiyor", "CINSIYET", "YAS_YIL"),
                 c("FERTNO_OZ_ANNE", "anne_egitim5", "anne_calisiyor", "anne_cins", "anne_yas"))
bakim <- setnames(copy(kisi), c("FERTNO", "egitim5", "calisiyor", "CINSIYET", "YAS_YIL"),
                  c("TEMEL_BAKIM", "bakim_egitim5", "bakim_calisiyor", "bakim_cins", "bakim_yas"))
d <- merge(d, anne, by = c("BIRIMNO", "FERTNO_OZ_ANNE"), all.x = TRUE, sort = FALSE)
d <- merge(d, bakim, by = c("BIRIMNO", "TEMEL_BAKIM"), all.x = TRUE, sort = FALSE)
stopifnot(nrow(d) == n_cocuk_once, !anyDuplicated(d[, .(BIRIMNO, FERTNO)]))
d[!is.na(TEMEL_BAKIM) & TEMEL_BAKIM == FERTNO, c("bakim_egitim5", "bakim_calisiyor") := NA]

d[, egitim_kaynak := fcase(!is.na(FERTNO_OZ_ANNE) & !is.na(anne_egitim5), "anne",
                           !is.na(bakim_egitim5), "bakim", default = "eksik")]
d[, egitim5 := fcase(egitim_kaynak == "anne", anne_egitim5, egitim_kaynak == "bakim", bakim_egitim5,
                     default = NA_integer_)]
d[, anne_calisma := fcase(egitim_kaynak == "anne", anne_calisiyor, egitim_kaynak == "bakim", bakim_calisiyor,
                          default = NA_integer_)]
d[, egitim2 := fifelse(is.na(egitim5), NA_integer_, fifelse(egitim5 <= 2, 0L, 1L))]
d[, egitim3 := fcase(egitim5 <= 2, 1L, egitim5 == 3, 2L, egitim5 == 4, 3L, default = NA_integer_)]
d[, egitim3_duy := fcase(egitim5 <= 1, 1L, egitim5 %in% 2:3, 2L, egitim5 == 4, 3L, default = NA_integer_)]

d[, yas_ay := 12 * YAS_YIL + YAS_AY]
d[, yas_yil := yas_ay / 12]
d[, yas_katman := fcase(yas_ay >= 6 & yas_ay <= 23, 1L, yas_ay >= 24 & YAS_YIL <= 4, 2L,
                        YAS_YIL >= 5 & YAS_YIL <= 9, 3L, YAS_YIL >= 10 & YAS_YIL <= 13, 4L,
                        YAS_YIL >= 14 & YAS_YIL <= 17, 5L, default = NA_integer_)]
d[, kiz := as.integer(CINSIYET == 2)]

for (k in BESIN) {
  v <- d[[BESIN_DEG[[k]]]]
  set(d, j = paste0("kod_", k), value = as.integer(v))
  set(d, j = paste0("gun_", k), value = fifelse(is.na(v), NA_integer_, as.integer(v == 1)))
  set(d, j = paste0("hafta_", k), value = fifelse(is.na(v), NA_integer_, as.integer(v <= 2)))
  set(d, j = paste0("sira_", k), value = fcase(v == 1, 5L, v == 2, 4L, v == 3, 3L, v %in% 4:5, 2L,
                                               v %in% 6:9, 1L, default = NA_integer_))
}
d[, skor_besin := gun_et + gun_sut + gun_meyve + gun_sebze + gun_baklagil]
d[, skor_keyfi := gun_tatli + gun_atistirmalik + gun_icecek]
d[, seyrek_et := 1L - hafta_et]
d[, seyrek_baklagil := 1L - hafta_baklagil]
d[, seyrek_meyve := 1L - gun_meyve]
d[, seyrek_sebze := 1L - gun_sebze]
d[, seyrek_sut := 1L - gun_sut]
d[, seyrek_gun_et := 1L - gun_et]
d[, seyrek_gun_baklagil := 1L - gun_baklagil]

d[, es_gelir := GELIR_HANE / oecd]
d[, log2_es_gelir := log2(es_gelir)]
d[, kb_gelir := GELIR_HANE / hb]
d[, es_gelir_kok := GELIR_HANE / sqrt(hb)]


evet <- function(ana, son12) as.integer(!is.na(ana) & ana == 1 & !is.na(son12) & son12 == 1)
d[, yardim_aile := evet(AILE_YARDIM, AILE_YARDIM_SON12AY)]
d[, yardim_barinma := evet(BARINMA_YARDIM, BARINMA_YARDIM_SON12AY)]
d[, yardim_sed := as.integer(!is.na(YARDIM_SOSYAL_DESTEK) & YARDIM_SOSYAL_DESTEK == 1)]
d[, yardim_herhangi := as.integer(yardim_aile == 1 | yardim_barinma == 1 | yardim_sed == 1)]
d[, market := as.integer(MARKET_MESAFE == 1)]
konut <- c("CATI", "NEMLI_DUVAR", "CURUME_PENCERE", "GURULTU", "CEVRE", "SUC")
d[, konut_sorun := rowSums(sapply(.SD, function(x) as.integer(!is.na(x) & x == 1))) + as.integer(!is.na(ISIK) & ISIK == 2), .SDcols = konut]
es_bilgi <- fert[, .(BIRIMNO, FERTNO_E = FERTNO, es_var = !is.na(FERTNO_ES))]
d <- merge(d, setnames(copy(es_bilgi), c("FERTNO_E", "es_var"), c("FERTNO_OZ_ANNE", "anne_es_var")), by = c("BIRIMNO", "FERTNO_OZ_ANNE"), all.x = TRUE, sort = FALSE)
d <- merge(d, setnames(copy(es_bilgi), c("FERTNO_E", "es_var"), c("FERTNO_OZ_BABA", "baba_es_var")), by = c("BIRIMNO", "FERTNO_OZ_BABA"), all.x = TRUE, sort = FALSE)
stopifnot(nrow(d) == n_cocuk_once)
d[, tek_ebeveyn := as.integer((!is.na(FERTNO_OZ_ANNE) & is.na(FERTNO_OZ_BABA) & !fcoalesce(anne_es_var, FALSE)) |
                                (is.na(FERTNO_OZ_ANNE) & !is.na(FERTNO_OZ_BABA) & !fcoalesce(baba_es_var, FALSE)))]
d[, gelir_zorluk := as.integer(GELIR_KARSILAMA_OLCEK)]

d[, k0_5 := factor(pmin(n0_5, 3))]
d[, k6_13 := factor(pmin(n6_13, 3))]
d[, k14_17 := factor(pmin(n14_17, 2))]
d[, k18_64 := factor(pmin(pmax(n18_64, 1), 4))]
d[, k65 := factor(pmin(n65, 2))]
