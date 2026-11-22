bolum("Ortam, paket atıfları, renv.lock")

dogrudan <- c("survey", "splines", "brms", "cmdstanr", "posterior", "lme4", "WeightedROC", "MASS")
yardimci <- c(data.table = "Data handling", readr = "Reading CSV files", arrow = "Parquet output", jsonlite = "Labels and numbers file",
              future = "Parallel processing", future.apply = "Parallel processing", flextable = "Word tables", officer = "Word tables",
              openxlsx = "Excel tables", readxl = "Reading the Excel record layouts", renv = "Package lockfile")
atif <- function(p) paste(format(citation(p), style = "text"), collapse = "\n")
satir <- c("DIRECT ROLE IN THE ANALYSIS", "")
for (p in dogrudan) satir <- c(satir, sprintf("[%s %s]", p, as.character(packageVersion(p))), atif(p), "")
satir <- c(satir, sprintf("[CmdStan %s]", tryCatch(as.character(cmdstanr::cmdstan_version()), error = function(e) "not installed")),
           "Stan Development Team. CmdStan: the command-line interface to Stan. https://mc-stan.org", "",
           "AUXILIARY PACKAGES (role)", "")
for (p in names(yardimci)) satir <- c(satir, sprintf("[%s %s] %s", p, as.character(packageVersion(p)), yardimci[[p]]), atif(p), "")
satir <- c(satir, "[R]", atif("base"), "",
           "PYTHON LIBRARIES (figures)", "",
           "Hunter JD. Matplotlib: A 2D graphics environment. Computing in Science & Engineering 2007;9:90-95.",
           "Harris CR, et al. Array programming with NumPy. Nature 2020;585:357-362.",
           "The pandas development team. pandas-dev/pandas: Pandas. Zenodo. https://doi.org/10.5281/zenodo.3509134",
           "Clark A, et al. Pillow (PIL Fork). https://python-pillow.org")
writeLines(satir, file.path(RES, "paket_atiflari.txt"), useBytes = TRUE)

yol_gizle <- function(x) {
  ev <- unique(c(Sys.getenv("USERPROFILE"), Sys.getenv("HOME"), path.expand("~")))
  ev <- ev[nzchar(ev) & ev != "~"]
  kalip <- list(c(kok, "<proje>"), c(normalizePath(R.home(), winslash = "/", mustWork = FALSE), "<R_HOME>"), c(R.home(), "<R_HOME>"))
  for (e in ev) kalip <- c(kalip, list(c(normalizePath(e, winslash = "/", mustWork = FALSE), "<HOME>")))
  for (k_ in kalip) for (v in unique(c(k_[1], chartr("/", "\\", k_[1])))) if (nzchar(v)) x <- gsub(v, k_[2], x, fixed = TRUE, useBytes = TRUE)
  gsub("[A-Za-z]:[/\\\\]Users[/\\\\][^/\\\\ )\"]+", "<HOME>", x, useBytes = TRUE)
}
iz_var <- function(x) grepl("[A-Za-z]:[/\\\\]Users[/\\\\]", x, useBytes = TRUE)
KULLANICI <- unique(c(Sys.info()[["user"]], Sys.getenv("USERNAME"), basename(Sys.getenv("USERPROFILE"))))
KULLANICI <- KULLANICI[nzchar(KULLANICI) & nchar(KULLANICI) >= 3]
iz_temizle <- function(x) {
  x <- yol_gizle(x)
  x <- gsub("/[A-Za-z]/Users/[^/ )\"]+", "<HOME>", x, useBytes = TRUE)
  x <- gsub("^([-dlcbps][-rwxsStT]{9}[@+.]?\\s+[0-9]+\\s+)\\S+\\s+\\S+", "\\1<kullanici> <grup>", x, perl = TRUE)
  for (k in KULLANICI) x <- gsub(paste0("\\b", k, "\\b"), "<kullanici>", x, perl = TRUE)
  x
}
iz_var_genis <- function(x) iz_var(x) | grepl("/[A-Za-z]/Users/", x, useBytes = TRUE) |
  Reduce(`|`, lapply(KULLANICI, function(k) grepl(paste0("\\b", k, "\\b"), x, perl = TRUE)), FALSE)
si <- capture.output(sessionInfo())
cs <- tryCatch(c(paste("CmdStan:", cmdstanr::cmdstan_version()), paste("CmdStan yolu:", cmdstanr::cmdstan_path())), error = function(e) "CmdStan: yok")
md5 <- tools::md5sum(file.path(HAM, c("TCA_Fert_0-17_Mikroveri.csv", "TCA_Hane_Mikroveri.csv", "TCA_Fertliste_Mikroveri.csv")))
writeLines(yol_gizle(c(si, "", cs, "", "Ham veri md5:", paste(basename(names(md5)), md5))), file.path(RES, "sessionInfo.txt"), useBytes = TRUE)

py <- Sys.getenv("PY_YORUMLAYICI", unname(Sys.which(if (.Platform$OS.type == "windows") "python" else "python3")))
if (!nzchar(py)) py <- if (.Platform$OS.type == "windows") "python" else "python3"
po <- tryCatch(system2(py, c("-I", shQuote(normalizePath("Codes/python_ortam.py"))), stdout = TRUE), error = function(e) "python bulunamadı")
writeLines(yol_gizle(po), file.path(RES, "python_ortam.txt"), useBytes = TRUE)

kod_paketleri <- function(klasor = "Codes") {
  x <- unlist(lapply(list.files(klasor, pattern = "[.][Rr]$", full.names = TRUE, recursive = TRUE), readLines, encoding = "UTF-8", warn = FALSE))
  ad <- "[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]"
  al <- function(desen, y = x) unlist(regmatches(y, gregexpr(desen, y, perl = TRUE)))
  p1 <- al(paste0("(?<![A-Za-z0-9._:$])", ad, "(?=:::?[A-Za-z.])"))
  p2 <- al(paste0("(?<=\\blibrary\\(|\\brequire\\(|\\brequireNamespace\\()\\s*[\"']?", ad))
  fp <- al("future[.]packages\\s*=\\s*c\\([^)]*\\)")
  p3 <- al(paste0("(?<=[\"'])", ad, "(?=[\"'])"), fp)
  taban <- rownames(installed.packages(priority = "base"))
  sort(setdiff(unique(gsub("[\"'[:space:]]", "", c(p1, p2, p3))), c(taban, "R")))
}
KOD_PAKET <- kod_paketleri("Codes")
eksik_kurulu <- setdiff(KOD_PAKET, rownames(installed.packages()))
cat(sprintf("  koddan taranan paketler (library, require, requireNamespace, ::, future.packages; taban paketler hariç): %d: %s\n", length(KOD_PAKET), paste(KOD_PAKET, collapse = ", ")))
if (length(eksik_kurulu)) stop("Kodda geçen ama kurulu olmayan paket: ", paste(eksik_kurulu, collapse = ", "))
paketler <- unique(c(KOD_PAKET, dogrudan[dogrudan != "splines"], names(yardimci), "rlang", "matrixStats", "Rcpp", "StanHeaders", "rstan"))
paketler <- paketler[paketler %in% rownames(installed.packages())]
options(repos = c(CRAN = "https://cloud.r-project.org", stan = "https://stan-dev.r-universe.dev"))
kilit <- tryCatch(renv::lockfile_create(type = "custom", packages = paketler, project = getwd(), prompt = FALSE), error = function(e) NULL)
if (!is.null(kilit)) {
  kilit$Packages <- lapply(kilit$Packages, function(p) p[setdiff(names(p), c("Author", "Authors@R", "Maintainer"))])
  renv::lockfile_write(kilit, file = "Codes/renv.lock")
  writeLines(yol_gizle(readLines("Codes/renv.lock", encoding = "UTF-8", warn = FALSE)), "Codes/renv.lock", useBytes = TRUE)
  kilitte <- names(jsonlite::fromJSON("Codes/renv.lock", simplifyVector = FALSE)$Packages)
  kilitte_yok <- setdiff(KOD_PAKET, kilitte)
  cat(sprintf("  renv.lock: %d paket; koddan taranan %d paketin kilitte olmayanı: %d%s\n", length(kilitte), length(KOD_PAKET), length(kilitte_yok),
              if (length(kilitte_yok)) paste0(" (", paste(kilitte_yok, collapse = ", "), ")") else ""))
  if (length(kilitte_yok)) stop("renv.lock kodda geçen paketleri kapsamıyor: ", paste(kilitte_yok, collapse = ", "))
} else stop("renv.lock yazılamadı")

bolum("Model özetleri (Results/model_ozetleri.txt)")
mt_etiket <- function(p) fcase(p == "Intercept", "(Intercept)", grepl("^ya[0-9]$", p), paste("Age natural spline, term", sub("^ya", "", p)),
                               grepl("^gq5[0-9]$", p), paste0("Income quintile ", sub("^gq5", "", p), " (vs 1)"),
                               grepl("^e3[0-9]$", p), paste0("Maternal education, 3 levels: ", sub("^e3", "", p), " (vs 1)"),
                               p == "kiz_f", "Girl (vs boy)", default = p)
bicim <- function(x, b = 3) formatC(x, format = "f", digits = b)
satir_yaz <- function(etiket, ...) sprintf("  %-62s %s", etiket, paste(sprintf("%12s", c(...)), collapse = ""))
cikti <- c("MODEL SUMMARIES", "Household income, maternal education and children's daily food-group consumption (TÇA 2022)",
           sprintf("Generated by Codes/adimlar/11_ortam.R on %s from cached model objects; coefficients only, no individual records.", format(Sys.time(), "%Y-%m-%d %H:%M")), "")

ana_dosya <- file.path(ONB, "bootstrap", "ana_modeller.rds")
if (file.exists(ana_dosya)) {
  ANA_ <- readRDS(ana_dosya); REP_ <- readRDS(file.path(ONB, "bootstrap", "replikat_ana.rds"))
  cikti <- c(cikti, "1. G1 MODELS (survey-weighted logistic regression; Perde I)",
             "   logit P(daily consumption) = age natural spline (df 4) + sex + household composition + maternal (or primary caregiver)",
             "   education (5 levels) + natural spline of the weighted equivalized household income percentile (df 4).",
             "   Weights: FAKTOR_FERT. Uncertainty: household-cluster bootstrap (replicate weights). SE, bootstrap standard error;",
             "   95% CI, percentile 95% bootstrap confidence interval. Spline coefficients are not interpretable one by one.", "")
  for (k in BESIN) {
    h <- ANA_[[paste0("G1_", k)]]
    js <- h$jler
    olc <- REP_$scale * (REP_$R - 1) / (length(js) - 1); rs <- REP_$rscales[js]
    se <- sqrt(olc * colSums(rs * sweep(h$Brep, 2, colMeans(h$Brep))^2))
    ci <- apply(h$Brep, 2, quantile, c(0.025, 0.975), names = FALSE)
    cikti <- c(cikti, sprintf("1.%d %s (gun_%s): n = %s children, %s with daily consumption; point fit converged: %s; replicates converged: %.1f%% of %d",
                              match(k, BESIN), ETIKET$besin[[k]], k, format(h$n, big.mark = ","), format(h$olay, big.mark = ","),
                              h$yak0, 100 * mean(h$yakrep), length(js)),
               satir_yaz("Term", "Estimate", "SE", "95% CI low", "95% CI up"))
    for (i in seq_along(h$b0)) cikti <- c(cikti, satir_yaz(terim_etiket(names(h$b0)[i]), bicim(h$b0[i]), bicim(se[i]), bicim(ci[1, i]), bicim(ci[2, i])))
    cikti <- c(cikti, "")
  }
  rm(ANA_); invisible(gc(verbose = FALSE))
} else cikti <- c(cikti, "1. G1 MODELS: ana_modeller.rds not found; run Rscript Codes/analiz.R", "")

tani_dir <- file.path(ONB, "maihda", "tani")
vk_ <- if (file.exists(file.path(RES, "maihda_varyans.csv"))) fread(file.path(RES, "maihda_varyans.csv")) else NULL
cikti <- c(cikti, "2. MAIHDA MODELS (brms, Bernoulli-logit; unweighted fit; Perde III)",
           "   Model 1: age natural spline (df 4) + (1 | stratum) + (1 | household). Model 2: Model 1 + income quintile + maternal education (3 levels) + sex.",
           "   Strata (30) and households are crossed random intercepts. Fixed effects: posterior mean, posterior SD and 95% credible interval",
           "   (conditional on the household effect; logit scale). Random effects: posterior summaries of the standard deviations.",
           "   Variance partition: posterior median (95% credible interval) of sigma2 on the latent scale; VPC with pi^2/3 as level-1 variance.", "")
for (k in BESIN) {
  cikti <- c(cikti, sprintf("2.%d %s (gun_%s)", match(k, BESIN), ETIKET$besin[[k]], k))
  for (m in 1:2) {
    tf <- file.path(tani_dir, sprintf("tani_ana_%s_M%d.rds", k, m))
    if (!file.exists(tf)) { cikti <- c(cikti, sprintf("  Model %d: diagnostics cache not found; run Rscript Codes/maihda.R tani", m)); next }
    x <- readRDS(tf)
    st <- x$satir
    cikti <- c(cikti, sprintf("  Model %d: 4 chains x %d iterations (half warm-up), adapt_delta %.2f; max R-hat %.4f; min bulk/tail ESS (b, sd) %.0f/%.0f; min bulk/tail ESS (stratum effects) %.0f/%.0f; divergent %d",
                              m, st$iter, st$adapt_delta, st$max_rhat, st$min_ess_bulk, st$min_ess_tail, st$min_ess_bulk_tabaka, st$min_ess_tail_tabaka, st$iraksak),
               satir_yaz("Fixed effect", "Mean", "SD", "95% CrI low", "95% CrI up"))
    for (i in seq_len(nrow(x$fixef))) cikti <- c(cikti, satir_yaz(mt_etiket(x$fixef$parametre[i]), bicim(x$fixef$Estimate[i]), bicim(x$fixef$Est.Error[i]), bicim(x$fixef$Q2.5[i]), bicim(x$fixef$Q97.5[i])))
    vc <- x$varcorr
    for (i in seq_len(nrow(vc))) cikti <- c(cikti, satir_yaz(sprintf("SD of %s intercepts", fifelse(vc$grup[i] == "tabaka_f", "stratum", "household")),
                                                             bicim(vc$Estimate[i]), bicim(vc$Est.Error[i]), bicim(vc$Q2.5[i]), bicim(vc$Q97.5[i])))
    if (!is.null(vk_)) {
      v_ <- vk_[besin == k & olcu %in% paste0(c("sigma2_u_M", "sigma2_v_M", "VPC_u_M", "VPC_v_M"), m)]
      for (i in seq_len(nrow(v_))) cikti <- c(cikti, satir_yaz(sprintf("%s (posterior median)", sub("_M[12]$", "", v_$olcu[i])), bicim(v_$tahmin[i], 4), "", bicim(v_$alt[i], 4), bicim(v_$ust[i], 4)))
    }
  }
  if (!is.null(vk_)) { p_ <- vk_[besin == k & olcu == "PCV"]; cikti <- c(cikti, satir_yaz("PCV (approximate interval, random pairing)", bicim(p_$tahmin, 4), "", bicim(p_$alt, 4), bicim(p_$ust, 4))) }
  cikti <- c(cikti, "")
}
writeLines(yol_gizle(cikti), file.path(RES, "model_ozetleri.txt"), useBytes = TRUE)
bolum("Kişisel iz: Results/log temizliği ve Results/ taraması")
temizlenen <- 0L
for (f_ in list.files(LOG, pattern = "[.](txt|log|csv)$", full.names = TRUE, recursive = TRUE)) {
  x <- readLines(f_, encoding = "UTF-8", warn = FALSE)
  if (!any(iz_var_genis(x))) next
  writeLines(iz_temizle(x), f_, useBytes = TRUE)
  temizlenen <- temizlenen + 1L
  cat("  temizlendi: Results/log/", basename(f_), "\n", sep = "")
}
tara <- c(list.files(RES, pattern = "[.](txt|log|csv|json|md)$", full.names = TRUE, recursive = TRUE), "Codes/renv.lock")
iz_kalan <- vapply(tara, function(f_) sum(iz_var_genis(readLines(f_, encoding = "UTF-8", warn = FALSE))), numeric(1))
for (f_ in names(iz_kalan)[iz_kalan > 0]) message("UYARI: ", sub(kok, "<proje>", f_, fixed = TRUE), " içinde kullanıcı adı ya da kullanıcı klasörü yolu kaldı: ", iz_kalan[[f_]], " satır")
cat(sprintf("  Results/log: %d dosya temizlendi; Results/ ve renv.lock taraması: %d dosya, iz kalan dosya %d\n", temizlenen, length(tara), sum(iz_kalan > 0)))
cat(sprintf("  model_ozetleri.txt: %d satır\n", length(cikti)))
