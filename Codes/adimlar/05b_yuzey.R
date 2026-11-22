bolum("Perde I: yaş-gelir yüzeyleri (Figure 2)")

d <- readRDS(file.path(VERI, "tca2022_cocuk.rds")); setDT(d)
dg <- readRDS(file.path(ONB, "dugumler.rds")); yas_dugum <- dg$yas; DUGUM <- dg$gelir
YUZEY_BESIN <- c("et", "meyve", "tatli", "icecek")
YAS_IZ <- seq(0.5, 17.5, by = 0.125)
GEL_IZ <- IZGARA

yas_baz <- function(ay) { Y <- unclass(ns(ay, knots = yas_dugum$ic, Boundary.knots = yas_dugum$sinir))[, 1:4, drop = FALSE]; colnames(Y) <- paste0("yas", 1:4); Y }
tensor <- function(Br, Ya) do.call(cbind, lapply(seq_len(ncol(Br)), function(i) Br[, i] * Ya))

X0 <- temel_kovaryat(d, "egitim5")
Br <- gelir_bazi(d$gelir_sira, 3, DUGUM[["3"]])
Ya <- yas_baz(d$yas_ay)
X <- cbind(X0, Br, tensor(Br, Ya))
iy <- match(paste0("yas", 1:4), colnames(X0)); ir <- ncol(X0) + 1:3; it <- ncol(X0) + 3 + 1:12
Bg <- gelir_bazi(GEL_IZ, 3, DUGUM[["3"]]); Ag <- yas_baz(YAS_IZ * 12)
yuzey <- rbindlist(lapply(YUZEY_BESIN, function(k) {
  y <- d[[paste0("gun_", k)]]
  b <- hizli_logit(X, y, d$FAKTOR_FERT)$b
  bo <- b; bo[c(iy, ir, it)] <- 0
  eta0 <- as.numeric(X %*% bo)
  sy <- as.numeric(Ag %*% b[iy]); sr <- as.numeric(Bg %*% b[ir])
  Bint <- matrix(b[it], nrow = 4, ncol = 3)
  s <- outer(sy, sr, "+") + Ag %*% Bint %*% t(Bg)
  w <- d$FAKTOR_FERT / sum(d$FAKTOR_FERT)
  P <- matrix(NA_real_, length(YAS_IZ), length(GEL_IZ))
  for (i in seq_along(YAS_IZ)) P[i, ] <- as.numeric(crossprod(w, plogis(outer(eta0, s[i, ], "+"))))
  data.table(besin = k, yas = rep(YAS_IZ, times = length(GEL_IZ)), r = rep(GEL_IZ, each = length(YAS_IZ)), p = 100 * as.numeric(P))
}))
hucre <- d[, .(n = .N), by = .(yas_yili = pmin(17L, as.integer(floor(yas_ay / 12))), gelir_o10)]
tum <- CJ(yas_yili = 0:17, gelir_o10 = 1:10)
hucre <- merge(tum, hucre, all.x = TRUE); hucre[is.na(n), n := 0L]
hucre[, durum := fifelse(n < 20, "gizle", fifelse(n <= 50, "isaretle", "tam"))]
fwrite(yuzey, file.path(FIGV, "fig2_yuzey.csv"))
fwrite(hucre, file.path(FIGV, "fig2_hucre_n.csv"))
fwrite(hucre, file.path(DEN, "yuzey_hucre_n.csv"))
cat(sprintf("  yüzey hücreleri: n<20 %d, 20-50 %d (toplam %d)\n", sum(hucre$n < 20), sum(hucre$n >= 20 & hucre$n <= 50), nrow(hucre)))
