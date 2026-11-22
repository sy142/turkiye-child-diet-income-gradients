bolum("Replikat tasarımı ve model motoru")

replikat_kur <- function(veri, R, tohum) {
  des <- svydesign(ids = ~birimno, weights = ~FAKTOR_FERT, data = veri)
  set.seed(tohum)
  rdes <- as.svrepdesign(des, type = "bootstrap", replicates = R)
  carpan <- as.matrix(rdes$repweights)
  ilk <- which(!duplicated(veri$birimno))
  M <- carpan[ilk, , drop = FALSE]
  storage.mode(M) <- "double"
  list(M = M, hane = veri$birimno[ilk], scale = rdes$scale, rscales = rdes$rscales, mse = rdes$mse,
       tur = "bootstrap", R = R, tohum = tohum)
}

rep_agirlik <- function(rep, birimno, w, j) {
  w * rep$M[match(birimno, rep$hane), j]
}

yas_dugum <- NULL
temel_kovaryat <- function(veri, egitim = c("egitim5", "egitim2", "egitim3_duy", "yok"), ekstra = FALSE,
                           kategorik_zorluk = FALSE) {
  egitim <- match.arg(egitim)
  Y <- ns(veri$yas_ay, knots = yas_dugum$ic, Boundary.knots = yas_dugum$sinir)
  Y <- unclass(Y)[, seq_len(ncol(Y)), drop = FALSE]
  colnames(Y) <- paste0("yas", seq_len(ncol(Y)))
  K <- model.matrix(~ k0_5 + k6_13 + k14_17 + k18_64 + k65, data = veri)[, -1, drop = FALSE]
  X <- cbind("(Intercept)" = 1, Y, kiz = veri$kiz, K)
  if (egitim == "egitim5") X <- cbind(X, model.matrix(~ factor(egitim5, levels = 0:4), data = veri)[, -1, drop = FALSE])
  if (egitim == "egitim2") X <- cbind(X, egitim2 = veri$egitim2)
  if (egitim == "egitim3_duy") X <- cbind(X, model.matrix(~ factor(egitim3_duy, levels = 1:3), data = veri)[, -1, drop = FALSE])
  if (ekstra) X <- cbind(X, anne_calisma = veri$anne_calisma, market = veri$market,
                         konut_sorun = veri$konut_sorun, tek_ebeveyn = veri$tek_ebeveyn)
  colnames(X) <- make.names(colnames(X), unique = TRUE)
  X
}

model_tasarim <- function(veri, spec) {
  egitim <- spec$egitim %||% "egitim5"
  X <- temel_kovaryat(veri, egitim = egitim, ekstra = isTRUE(spec$ekstra))
  idx <- list()
  if (!is.null(spec$kategorik)) {
    Z <- model.matrix(as.formula(paste0("~ factor(", spec$kategorik, ")")), data = veri)[, -1, drop = FALSE]
    colnames(Z) <- paste0("kat", seq_len(ncol(Z)))
    idx$kat <- ncol(X) + seq_len(ncol(Z))
    X <- cbind(X, Z)
    if (spec$f == "yok") return(list(X = X, idx = idx))
  }
  if (spec$f == "log2lin") {
    idx$f <- ncol(X) + 1L
    X <- cbind(X, f1 = veri$log2_es_gelir)
    return(list(X = X, idx = idx))
  }
  r <- veri[[spec$sira %||% "gelir_sira"]]
  B <- gelir_bazi(r, spec$df, spec$dugum)
  if (!is.null(spec$etkilesim)) {
    z <- veri[[spec$etkilesim]]
    duzey <- spec$duzeyler
    Zm <- sapply(duzey[-1], function(l) as.numeric(z == l))
    Zm <- matrix(Zm, ncol = length(duzey) - 1)
    if (!(spec$etkilesim == "egitim2" && egitim == "egitim2") && !(spec$etkilesim == "egitim3_duy" && egitim == "egitim3_duy")) {
      colnames(Zm) <- paste0("z", duzey[-1])
      idx$zana <- ncol(X) + seq_len(ncol(Zm))
      X <- cbind(X, Zm)
    }
    idx$f <- ncol(X) + seq_len(ncol(B))
    X <- cbind(X, B)
    idx$int <- list()
    for (j in seq_len(ncol(Zm))) {
      I <- B * Zm[, j]
      colnames(I) <- paste0(colnames(B), ":z", duzey[j + 1])
      idx$int[[as.character(duzey[j + 1])]] <- ncol(X) + seq_len(ncol(I))
      X <- cbind(X, I)
    }
  } else {
    idx$f <- ncol(X) + seq_len(ncol(B))
    X <- cbind(X, B)
  }
  list(X = X, idx = idx)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

kaydir_vektor <- function(spec, b, idx, duzey = NULL, grid = IZGARA) {
  Bg <- gelir_bazi(grid, spec$df, spec$dugum)
  s <- as.numeric(Bg %*% b[idx$f])
  if (!is.null(duzey) && !is.null(idx$int[[as.character(duzey)]])) s <- s + as.numeric(Bg %*% b[idx$int[[as.character(duzey)]]])
  s
}

standart_egri <- function(spec, tas, b, w, secim = NULL, duzey = NULL, grid = IZGARA) {
  X <- tas$X
  if (!is.null(secim)) { X <- X[secim, , drop = FALSE]; w <- w[secim] }
  bf <- b
  bf[unlist(c(tas$idx$f, tas$idx$int))] <- 0
  eta0 <- as.numeric(X %*% bf)
  s <- kaydir_vektor(spec, b, tas$idx, duzey, grid)
  P <- plogis(outer(eta0, s, "+"))
  as.numeric(crossprod(w, P)) / sum(w)
}

egri_cikti <- function(gruplar = list(hepsi = NULL)) {
  force(gruplar)
  function(h, b, w) {
    unlist(lapply(names(gruplar), function(g) {
      gr <- gruplar[[g]]
      secim <- if (is.null(gr$secim)) NULL else h$v[[gr$secim]] == gr$deger
      standart_egri(h$sp, list(X = h$X, idx = h$idx), b, w, secim, gr$duzey)
    }))
  }
}

ame_cikti <- function(h, b, w) {
  p <- plogis(as.numeric(h$X %*% b))
  100 * sum(w * p * (1 - p)) / sum(w) * b[h$idx$f]
}

modelleri_uydur <- function(spesler, veri, rep, jler, isci = ISCI) {
  hazir <- lapply(spesler, function(sp) {
    secim <- if (is.null(sp$alt)) rep(TRUE, nrow(veri)) else sp$alt(veri)
    v <- veri[secim]
    tas <- model_tasarim(v, sp)
    y <- v[[sp$sonuc]]
    stopifnot(!anyNA(y), !anyNA(tas$X))
    w0 <- v$FAKTOR_FERT
    nokta <- if (sp$aile == "logit") hizli_logit(tas$X, y, w0) else list(b = hizli_dogrusal(tas$X, y, w0), yakinsadi = TRUE)
    h <- list(sp = sp, X = tas$X, idx = tas$idx, y = y, w0 = w0, birimno = v$birimno,
              v = v[, intersect(c("egitim2", "egitim3_duy", "yas_katman", "egitim5", "gelir_sira"), names(v)), with = FALSE],
              b0 = nokta$b, yak0 = nokta$yakinsadi, n = nrow(v), olay = sum(y))
    h$cikti0 <- if (is.null(sp$cikti)) numeric(0) else sp$cikti(h, h$b0, w0)
    h
  })
  names(hazir) <- names(spesler)
  parcalar <- split(jler, cut(seq_along(jler), min(isci, length(jler)), labels = FALSE))
  calis <- function(js) {
    lapply(hazir, function(h) {
      Bm <- matrix(NA_real_, length(js), length(h$b0))
      Cm <- matrix(NA_real_, length(js), length(h$cikti0))
      yak <- logical(length(js))
      hm <- match(h$birimno, rep$hane)
      for (i in seq_along(js)) {
        wr <- h$w0 * rep$M[hm, js[i]]
        if (h$sp$aile == "logit") {
          f <- hizli_logit(h$X, h$y, wr, baslangic = h$b0)
          Bm[i, ] <- f$b; yak[i] <- f$yakinsadi
        } else {
          Bm[i, ] <- hizli_dogrusal(h$X, h$y, wr); yak[i] <- TRUE
        }
        if (length(h$cikti0)) Cm[i, ] <- h$sp$cikti(h, Bm[i, ], wr)
      }
      list(B = Bm, C = Cm, yak = yak)
    })
  }
  if (length(parcalar) > 1) {
    future::plan(future::multisession, workers = length(parcalar))
    on.exit(future::plan(future::sequential), add = TRUE)
    sonuc <- future.apply::future_lapply(parcalar, calis, future.seed = NULL,
                                         future.globals = list(hazir = hazir, rep = rep, hizli_logit = hizli_logit,
                                                               hizli_dogrusal = hizli_dogrusal, standart_egri = standart_egri,
                                                               kaydir_vektor = kaydir_vektor, gelir_bazi = gelir_bazi,
                                                               IZGARA = IZGARA, `%||%` = `%||%`),
                                         future.packages = c("stats", "splines", "data.table"))
  } else sonuc <- list(calis(parcalar[[1]]))
  for (nm in names(hazir)) {
    hazir[[nm]]$Brep <- do.call(rbind, lapply(sonuc, function(s) s[[nm]]$B))
    hazir[[nm]]$Crep <- do.call(rbind, lapply(sonuc, function(s) s[[nm]]$C))
    hazir[[nm]]$yakrep <- unlist(lapply(sonuc, function(s) s[[nm]]$yak))
    hazir[[nm]]$jler <- jler
    hazir[[nm]]$X <- NULL
  }
  hazir
}

olcek_al <- function(rep, jler) list(scale = rep$scale * (rep$R - 1) / (length(jler) - 1), rscales = rep$rscales[jler])
