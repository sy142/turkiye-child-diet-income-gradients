bolum("Figür verileri: diyet uzayı yörüngeleri")

P1 <- readRDS(file.path(ONB, "perde1_ozet.rds"))
NG <- length(IZGARA); Ei <- NG + 2
ondalik <- round(seq(0.05, 0.95, by = 0.10), 2)
yorunge <- rbindlist(lapply(c("dusuk", "yuksek"), function(g) {
  off <- if (g == "dusuk") 0 else Ei
  sn <- P1$e2_sinir[egitim2 == (g == "yuksek")]
  rbindlist(lapply(ondalik, function(r) {
    i <- off + which(abs(IZGARA - r) < 1e-9)
    x <- P1$SKE$b0[i]; y <- P1$SKE$k0[i]
    xr <- P1$SKE$B[, i]; yr <- P1$SKE$K[, i]
    V <- cov(cbind(xr, yr))
    data.table(grup = g, r = r, ondalik = round(r * 10 + 0.5), x = x, y = y, vxx = V[1, 1], vyy = V[2, 2], vxy = V[1, 2],
               x_alt = quantile(xr, 0.025), x_ust = quantile(xr, 0.975), y_alt = quantile(yr, 0.025), y_ust = quantile(yr, 0.975),
               destek = r >= sn$p05 - 1e-9 & r <= sn$p95 + 1e-9)
  }))
}))
fwrite(yorunge, file.path(FIGV, "fig3c_diyet_uzayi.csv"))
print(yorunge[, .(grup, ondalik, x = round(x, 2), y = round(y, 2), destek)])

bolum("Figür verileri: Figure 4")
vk <- fread(file.path(RES, "maihda_varyans.csv"))
f4a <- dcast(vk[olcu %in% c("VPC_u_M1", "VPC_v_M1", "PCV")], besin ~ olcu, value.var = "tahmin")
f4a[, pcv_kirpik := pmin(pmax(PCV, 0), 1)]
f4a[, `:=`(toplamsal = 100 * VPC_u_M1 * pcv_kirpik, toplamsal_degil = 100 * VPC_u_M1 * (1 - pcv_kirpik), hane = 100 * VPC_v_M1,
           hane_ici = 100 * (1 - VPC_u_M1 - VPC_v_M1))]
fwrite(f4a, file.path(FIGV, "fig4a_varyans.csv"))
fwrite(fread(file.path(RES, "maihda_auc.csv")), file.path(FIGV, "fig4a_auc.csv"))
tb <- fread(file.path(RES, "maihda_tabaka_tablosu.csv"))
tb[, fark := p1 - ulusal]
tb[, durum := fifelse(n < 20, "gizle", fifelse(n <= 50, "isaretle", "tam"))]
fwrite(tb[, .(besin, tabaka, gelir_q5, egitim3, kiz, n, nufus_payi, fark, bayrak, durum)], file.path(FIGV, "fig4b_tabaka.csv"))
