import sys
from pathlib import Path

sys.dont_write_bytecode = True
sys.stdout.reconfigure(encoding="utf-8")
sys.path.insert(0, str(Path(__file__).resolve().parent))
import matplotlib

matplotlib.use("Agg")
import csv
import os
import warnings

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib import patheffects as pe
from matplotlib.colors import BoundaryNorm, ListedColormap, to_rgb
from matplotlib.lines import Line2D
from matplotlib.patches import Ellipse, Patch, Rectangle
from matplotlib.ticker import FixedLocator, MaxNLocator, MultipleLocator, NullLocator

import figur_stili as fs

warnings.filterwarnings("error", message=".*findfont.*")
E = fs.ETIKET
V = fs.VERI
FIG2_RENK = os.environ.get("TCA2022_FIG2", "tek")


def oku(ad, **kw):
    return pd.read_csv(V / ad, **kw)


def ad_kisa(k):
    return E["besin_kisa"][k]


def etiket_renk(k):
    return fs.IKINCIL if k == "tahil" else fs.AILE_KOYU[fs.SINIF[k]]


def ad_panel(k):
    a = E["besin_kisa"][k]
    return a.replace("Sugar-sweetened ", "Sugar-sweetened" + chr(10)) if len(a) > 18 else a


def x_yuzdelik(ax, etiket=True):
    ax.set_xlim(0.03, 0.97)
    ax.xaxis.set_major_locator(FixedLocator([0.1, 0.3, 0.5, 0.7, 0.9]))
    ax.set_xticklabels(["10", "30", "50", "70", "90"])
    if etiket:
        ax.set_xlabel(E["eksen"]["gelir_sira_kisa"])


def olcut_gecis():
    s = oku("fig1a_olcut_seridi.csv")
    out = {}
    sutun = next((c for c in ("gecis_r", "gecis_50") if c in s.columns), None)
    if sutun is None:
        raise ValueError("fig1a_olcut_seridi.csv içinde gecis_50 sütunu yok; %50 geçişi R'de (06_esitsizlik.R) hesaplanmalı, figür çizilmedi")
    for esik, g in s.groupby("esik"):
        out[esik] = float(g[sutun].dropna().iloc[0])
    return out, s, "R"


def figur1():
    eg = oku("fig1a_egriler.csv")
    eg = eg[eg["model"] == "G1"]
    ham = oku("fig1a_ham_ondalik.csv")
    hi = oku("fig1b_hiyerarsi.csv")
    h5 = oku("fig1c_h5.csv")
    hf = oku("figS_duyarlilik_orman.csv", dtype={"analiz": str})
    hf = hf[(hf["analiz"] == "01") & (hf["olcu"] == "PD")].set_index("besin")
    gecis, serit, _ = olcut_gecis()
    fig = plt.figure(figsize=(fs.TAM, 15.6 * fs.CM))
    sol = fig.add_gridspec(3, 3, left=0.075, right=0.555, top=0.915, bottom=0.175, hspace=0.42, wspace=0.30)
    eksenler = []
    for i, k in enumerate(fs.SIRA):
        ax = fig.add_subplot(sol[i // 3, i % 3])
        eksenler.append(ax)
        renk = fs.GIDA[k]
        g = eg[eg["besin"] == k]
        ax.axvspan(gecis["olcut_alti"], gecis["olcut_alti_g"], color=fs.acik(fs.VURGU, 0.35), lw=0, zorder=0)
        ax.axvline(gecis["olcut_alti"], color=fs.VURGU_RAMPA[3], lw=0.7, ls=(0, (2.2, 1.6)), zorder=1)
        ax.fill_between(g["r"], g["alt"], g["ust"], color=fs.acik(renk, 0.72), lw=0, zorder=2)
        ax.plot(g["r"], g["p"], color=renk, lw=1.5, zorder=3)
        h = ham[ham["besin"] == k]
        ax.scatter(h["r"], h["p"], s=7, facecolor="white", edgecolor=renk, linewidth=0.7, zorder=4)
        ymax = max(g["ust"].max(), h["p"].max())
        ax.set_ylim(0, 10 * np.ceil(ymax * 1.03 / 10))
        ax.yaxis.set_major_locator(MaxNLocator(3, integer=True))
        x_yuzdelik(ax, etiket=False)
        if i < 6:
            ax.set_xticklabels([])
        ax.spines["left"].set_color(fs.SOLUK)
        fs.bant_etiketi(ax, k, ad_kisa(k), etiket_renk(k), en_cok=16)
    fig.text(0.018, 0.545, E["eksen"]["gunluk_std"], rotation=90, ha="center", va="center", fontsize=8)
    cmap = ListedColormap([fs.VURGU_RAMPA[i] for i in (0, 1, 2, 4, 5)])
    norm = BoundaryNorm([0, 20, 40, 60, 80, 100.01], cmap.N)
    for j in range(3):
        sx = eksenler[6 + j].inset_axes([0, -0.17, 1, 0.085], sharex=eksenler[6 + j])
        ss = serit[serit["esik"] == "olcut_alti"]
        for _, r_ in ss.iterrows():
            sx.add_patch(Rectangle((r_["r_alt"], 0), 0.05, 1, color=cmap(norm(r_["pay"])), lw=0))
        sx.axvline(gecis["olcut_alti"], color=fs.MUREKKEP, lw=0.7, ls=(0, (2.2, 1.6)))
        sx.plot([gecis["olcut_alti"]], [1.45], ls="", marker=fs.VURGU_ISARET, ms=6.5, color=fs.VURGU, markeredgecolor=fs.MUREKKEP,
                markeredgewidth=0.5, clip_on=False, zorder=6)
        sx.set_ylim(0, 1)
        sx.set_yticks([])
        sx.spines["left"].set_visible(False)
        x_yuzdelik(sx, etiket=(j == 1))
        sx.tick_params(axis="x", length=2)
    for j in range(3):
        eksenler[6 + j].tick_params(labelbottom=False)
    kx = fig.add_axes([0.075, 0.035, 0.16, 0.011])
    kb = fig.colorbar(plt.cm.ScalarMappable(norm=norm, cmap=cmap), cax=kx, orientation="horizontal")
    kb.set_ticks([0, 20, 40, 60, 80, 100])
    kb.outline.set_linewidth(0.4)
    kx.tick_params(labelsize=7, length=1.5, pad=1)
    fig.text(0.245, 0.040, E["eksen"]["olcut_payi"], fontsize=7, va="center", ha="left", color=fs.IKINCIL)

    ust_y, yuk = 0.615, 0.30
    axb = fig.add_axes([0.705, ust_y, 0.14, yuk])
    hi = hi.sort_values("tahmin_PD", ascending=True).reset_index(drop=True)
    y = np.arange(len(hi))
    axb.axvline(0, color=fs.MUREKKEP, lw=0.7)
    for i, r_ in hi.iterrows():
        renk = fs.GIDA[r_["besin"]]
        axb.plot([r_["alt_PD"], r_["ust_PD"]], [i, i], color=renk, lw=1.6, solid_capstyle="round")
        axb.scatter(r_["tahmin_PD"], i, s=16, color=renk, edgecolor="white", linewidth=0.6, zorder=3)
        if r_["besin"] in hf.index:
            axb.scatter(hf.loc[r_["besin"], "tahmin"], i, s=15, facecolor="white", edgecolor=renk, linewidth=0.9, zorder=4)
    axb.set_yticks(y)
    axb.set_yticklabels([ad_panel(k) for k in hi["besin"]], linespacing=0.95)
    axb.set_ylim(-0.6, len(hi) - 0.4)
    ust = max(hi["ust_PD"].max(), hf["tahmin"].max())
    axb.set_xlim(-2, ust * 1.06)
    axb.xaxis.set_major_locator(MultipleLocator(10))
    axb.set_xlabel(E["eksen"]["pd_iki_satir"], fontsize=7.5, linespacing=1.0)
    axb.tick_params(axis="y", length=0, pad=10)
    for i, k in enumerate(hi["besin"]):
        fs.aile_isareti(axb, -0.06, i, k, transform=axb.get_yaxis_transform())
    axr = fig.add_axes([0.87, ust_y, 0.055, yuk], sharey=axb)
    axr.set_xscale("log")
    axr.axvline(1, color=fs.MUREKKEP, lw=0.7)
    for i, r_ in hi.iterrows():
        renk = fs.GIDA[r_["besin"]]
        axr.plot([r_["alt_PR"], r_["ust_PR"]], [i, i], color=renk, lw=1.6, solid_capstyle="round")
        axr.scatter(r_["tahmin_PR"], i, s=16, color=renk, edgecolor="white", linewidth=0.6, zorder=3)
        v = r_["en_dik_PD"]
        axr.text(1.10, i, fs.sira_siklik_bicim(v), va="center", ha="left", fontsize=7, color=fs.IKINCIL,
                 transform=axr.get_yaxis_transform())
    axr.text(1.10, len(hi) - 0.4, E["eksen"]["sira_siklik_kisa"], transform=axr.get_yaxis_transform(), fontsize=7, ha="left", va="bottom",
             color=fs.IKINCIL, fontweight="bold")
    axr.set_xlim(0.9, 5.0)
    axr.xaxis.set_major_locator(FixedLocator([1, 2, 4]))
    axr.xaxis.set_minor_locator(NullLocator())
    axr.set_xticklabels(["1", "2", "4"])
    axr.set_xlabel(E["eksen"]["pr_iki_satir"], fontsize=7.5, linespacing=1.0)
    axr.tick_params(axis="y", left=False, labelleft=False)
    axr.spines["left"].set_visible(False)
    tut = [Line2D([], [], ls="", marker="o", ms=4.2, color=fs.IKINCIL, markeredgecolor="white", markeredgewidth=0.6, label=E["lejant"]["gunluk_ana"]),
           Line2D([], [], ls="", marker="o", ms=4.0, markerfacecolor="white", markeredgecolor=fs.IKINCIL, markeredgewidth=0.9,
                  label=E["lejant"]["haftalik"])]
    fig.legend(handles=tut, loc="upper left", bbox_to_anchor=(0.60, 0.525), ncol=1, fontsize=7, handlelength=1.0, handletextpad=0.5,
               borderaxespad=0.0, frameon=False)

    axc = fig.add_axes([0.715, 0.115, 0.27, 0.285])
    cizgi = {"seyrek": "-", "sik": (0, (5, 1.5, 1.2, 1.5))}
    renk = fs.GIDA["baklagil"]
    for g in ("seyrek", "sik"):
        h = h5[h5["grup"] == g]
        axc.fill_between(h["r"], h["alt"], h["ust"], color=fs.acik(renk, 0.72 if g == "seyrek" else 0.86), lw=0)
        axc.plot(h["r"], h["p"], color=renk, lw=1.5, ls=cizgi[g], label=E["h5"][g].replace("or fish ", "or fish" + chr(10)))
    sy = h5[h5["grup"] == "seyrek"]
    p10 = sy[np.isclose(sy["r"], 0.10)]["p"].iloc[0]
    p90 = sy[np.isclose(sy["r"], 0.90)]["p"].iloc[0]
    axc.plot([0.10, 0.90], [p10, p90], ls="", marker="o", ms=4.0, markerfacecolor="white", markeredgecolor=fs.MUREKKEP, markeredgewidth=0.8,
             zorder=5)
    axc.plot([0.045, 0.155], [p90 + 5, p90 + 5], color=fs.MUREKKEP, lw=0.9, ls=(0, (2.0, 1.0)), solid_capstyle="butt", zorder=4)
    axc.set_ylim(0, None)
    x_yuzdelik(axc)
    axc.set_ylabel(E["eksen"]["baklagil_haftalik"])
    axc.yaxis.set_major_locator(MaxNLocator(4))
    axc.legend(loc="center left", fontsize=7, handlelength=2.6, bbox_to_anchor=(0.02, 0.665), labelspacing=0.3)
    fs.panel_etiketi_fig(fig, "a", 0.008, 0.995)
    fs.panel_etiketi_fig(fig, "b", 0.585, 0.995)
    fs.panel_etiketi_fig(fig, "c", 0.585, 0.445)
    return fig


def kontur_etiket_yeri(cl, seviyeler, x_ar=(3.6, 16.4), y_ar=(0.12, 0.88)):
    konum = []
    for s_ in seviyeler:
        i = int(np.argmin(np.abs(np.asarray(cl.levels) - s_)))
        en_iyi = None
        for seg in cl.allsegs[i]:
            ic = (seg[:, 0] >= x_ar[0]) & (seg[:, 0] <= x_ar[1]) & (seg[:, 1] >= y_ar[0]) & (seg[:, 1] <= y_ar[1])
            if not ic.any():
                continue
            sinir = np.flatnonzero(np.diff(np.concatenate([[0], ic.astype(int), [0]])))
            for a, b in zip(sinir[::2], sinir[1::2]):
                if en_iyi is None or b - a > en_iyi[0]:
                    en_iyi = (b - a, seg[(a + b - 1) // 2])
        if en_iyi is not None and en_iyi[0] >= 5:
            konum.append((s_, (float(en_iyi[1][0]), float(en_iyi[1][1]))))
    return konum


def yuvarlak_adim(aralik):
    for a in (2, 5, 10, 20):
        if aralik / a <= 7:
            return a
    return 20


def figur2():
    yz = oku("fig2_yuzey.csv")
    hc = oku("fig2_hucre_n.csv")
    fig = plt.figure(figsize=(fs.TAM, 12.6 * fs.CM))
    gs = fig.add_gridspec(2, 2, left=0.075, right=0.915, top=0.95, bottom=0.09, hspace=0.30, wspace=0.42)
    for i, k in enumerate(fs.sirala(["et", "meyve", "tatli", "icecek"])):
        ax = fig.add_subplot(gs[i // 2, i % 2])
        d = yz[yz["besin"] == k]
        yas = np.sort(d["yas"].unique())
        r = np.sort(d["r"].unique())
        Z = d.pivot(index="r", columns="yas", values="p").loc[r, yas].values
        adim = yuvarlak_adim(Z.max() - Z.min())
        lo, hi = float(Z.min()), float(Z.max())
        cmap = fs.sirali_harita() if FIG2_RENK == "tek" else fs.aile_rampasi(k)
        m = ax.pcolormesh(yas, r, Z, shading="gouraud", cmap=cmap, vmin=lo, vmax=hi, rasterized=True, zorder=0)
        seviye = np.arange(np.floor(lo / adim) * adim + adim, hi, adim)
        seviye = seviye[(seviye > lo) & (seviye < hi)]
        cl = ax.contour(yas, r, Z, levels=seviye, colors=fs.MUREKKEP, linewidths=0.5, alpha=0.8, zorder=1)
        cl.set_path_effects([pe.withStroke(linewidth=1.5, foreground="white", alpha=0.55)])
        konum = kontur_etiket_yeri(cl, seviye)
        if konum:
            etiketler = ax.clabel(cl, levels=cl.levels, fontsize=7, fmt="%d", inline=True, inline_spacing=2, colors=fs.MUREKKEP,
                                  manual=[xy for _, xy in konum])
            for t in etiketler:
                t.set_path_effects(fs.HALE)
        for _, c in hc.iterrows():
            x0, x1 = max(0.5, c["yas_yili"]), c["yas_yili"] + 1
            y0, y1 = (c["gelir_o10"] - 1) / 10, c["gelir_o10"] / 10
            y0, y1 = max(y0, 0.05), min(y1, 0.95)
            if c["durum"] == "gizle":
                ax.add_patch(Rectangle((x0, y0), x1 - x0, y1 - y0, facecolor="white", edgecolor=fs.TARAMA, hatch="//////", lw=0, zorder=3))
            elif c["durum"] == "isaretle":
                ax.add_patch(Rectangle((x0, y0), x1 - x0, y1 - y0, facecolor="none", edgecolor=fs.MUREKKEP, hatch="..", lw=0, zorder=3, alpha=0.55))
        ax.axvspan(0.5, 2.0, ymin=0, ymax=1, facecolor="white", alpha=0.14, lw=0, zorder=2)
        ax.plot([0.58, 1.92], [1.012, 1.012], transform=ax.get_xaxis_transform(), color=fs.MUREKKEP, lw=1.2, clip_on=False, solid_capstyle="butt")
        ax.set_xlim(0.5, 17.5)
        ax.set_ylim(0.05, 0.95)
        ax.xaxis.set_major_locator(FixedLocator([1, 3, 5, 7, 9, 11, 13, 15, 17]))
        ax.yaxis.set_major_locator(FixedLocator([0.1, 0.3, 0.5, 0.7, 0.9]))
        ax.set_yticklabels(["10", "30", "50", "70", "90"])
        for s in ("top", "right"):
            ax.spines[s].set_visible(False)
        if i // 2 == 1:
            ax.set_xlabel(E["eksen"]["yas"])
        if i % 2 == 0:
            ax.set_ylabel(E["eksen"]["gelir_sira_kisa"])
        ax.text(0.975, 0.035, ad_kisa(k), transform=ax.transAxes, ha="right", va="bottom", fontsize=7, color=etiket_renk(k),
                fontweight="bold", path_effects=fs.HALE, zorder=5)
        kx = ax.inset_axes([1.03, 0.0, 0.035, 1.0])
        kb = fig.colorbar(m, cax=kx)
        kb.outline.set_linewidth(0.4)
        kb.set_ticks(seviye)
        kb.ax.yaxis.set_minor_locator(NullLocator())
        for s_ in seviye:
            kx.axhline(s_, color=fs.MUREKKEP, lw=0.5, alpha=0.8)
        kx.tick_params(labelsize=7, length=1.5, pad=1)
        kx.set_ylabel(E["eksen"]["gunluk_std"], fontsize=7, labelpad=2)
        fs.panel_etiketi(ax, "abcd"[i], x=-0.16, y=1.02, ha="left")
    return fig


def figur3():
    mk = oku("fig3b_makas.csv")
    yo = oku("fig3c_diyet_uzayi.csv")
    fig = plt.figure(figsize=(fs.TAM, 15.4 * fs.CM))

    besler = fs.sirala(["icecek", "tatli", "et", "meyve"])
    x0s, gen, yuk, y_alt = (0.083, 0.317, 0.551, 0.785), 0.195, 0.240, 0.705
    for i, k in enumerate(besler):
        ax = fig.add_axes([x0s[i], y_alt, gen, yuk])
        d = mk[mk["besin"] == k]
        dl = d[d["grup"] == "dusuk"].set_index("r"); dh = d[d["grup"] == "yuksek"].set_index("r")
        ortak = dl.index[(dl["destek"].values) & (dh.loc[dl.index, "destek"].values)]
        ust = np.where(dl.loc[ortak, "p"] >= dh.loc[ortak, "p"], "dusuk", "yuksek")
        for g, dd in (("dusuk", dl), ("yuksek", dh)):
            dd = dd[dd["destek"]]
            ax.fill_between(dd.index, dd["alt"], dd["ust"], color=fs.acik(fs.EGITIM[g], 0.88), lw=0, alpha=0.7, zorder=1)
        for g in ("dusuk", "yuksek"):
            maske = ust == g
            ax.fill_between(ortak, dl.loc[ortak, "p"], dh.loc[ortak, "p"], where=maske, facecolor="none", edgecolor=fs.acik(fs.EGITIM[g], 0.25),
                            hatch="//////", lw=0, interpolate=True, zorder=2)
        for g, dd in (("dusuk", dl), ("yuksek", dh)):
            dd = dd[dd["destek"]]
            ax.plot(dd.index, dd["p"], color=fs.EGITIM[g], lw=1.4, ls=fs.CIZGI_EGITIM[g], zorder=3)
            ax.plot([dd.index.min(), dd.index.max()], [0.035 if g == "dusuk" else 0.012] * 2, transform=ax.get_xaxis_transform(),
                    color=fs.EGITIM[g], lw=1.4, clip_on=False, solid_capstyle="butt", zorder=4)
        fark = dl.loc[ortak, "p"].values - dh.loc[ortak, "p"].values
        kes = np.where(np.diff(np.sign(fark)) != 0)[0]
        for j in kes:
            x0 = ortak[j] + (ortak[j + 1] - ortak[j]) * fark[j] / (fark[j] - fark[j + 1])
            y0 = np.interp(x0, ortak, dl.loc[ortak, "p"].values)
            ax.scatter(x0, y0, s=16, facecolor="white", edgecolor=fs.MUREKKEP, linewidth=0.7, zorder=5)
        ax.set_ylim(0, None)
        ax.set_ylim(0, ax.get_ylim()[1] * 1.03)
        ax.yaxis.set_major_locator(MaxNLocator(4, integer=True))
        x_yuzdelik(ax, etiket=False)
        fs.bant_etiketi(ax, k, ad_kisa(k), etiket_renk(k), en_cok=30)
    fig.text(0.020, y_alt + yuk / 2, E["eksen"]["gunluk_std"].replace(" daily", chr(10) + "daily"), rotation=90, ha="center", va="center", fontsize=8, linespacing=1.0)
    fig.text((x0s[0] + x0s[-1] + gen) / 2, 0.651, E["eksen"]["gelir_sira_kisa"], ha="center", va="center", fontsize=8)

    axc = fig.add_axes([0.083, 0.072, 0.897, 0.505])
    for g in ("dusuk", "yuksek"):
        d = yo[yo["grup"] == g].sort_values("r")
        lam = fs.LAMBDA[g]
        x, y = d["x"].values, d["y"].values
        des = d["destek"].values.astype(bool)
        ond = d["ondalik"].values.astype(int)
        for j in range(len(d)):
            cov = np.array([[d["vxx"].iloc[j], d["vxy"].iloc[j]], [d["vxy"].iloc[j], d["vyy"].iloc[j]]])
            val, vec = np.linalg.eigh(cov)
            ang = np.degrees(np.arctan2(vec[1, -1], vec[0, -1]))
            w, h = 2 * np.sqrt(5.991 * val[-1]), 2 * np.sqrt(5.991 * val[0])
            if des[j]:
                axc.add_patch(Ellipse((x[j], y[j]), w, h, angle=ang, facecolor=fs.acik(fs.EGITIM[g], 0.90), edgecolor=fs.acik(fs.EGITIM[g], 0.40),
                                      lw=0.4, alpha=0.75, zorder=1))
        renkler = [np.array(to_rgb(c)) for c in (lam[2], lam[1], lam[0])]
        tt = np.linspace(0, 1, len(x) - 1)
        seg_renk = [renkler[0] + (renkler[1] - renkler[0]) * min(1, 2 * t) if t < 0.5 else renkler[1] + (renkler[2] - renkler[1]) * (2 * t - 1) for t in tt]
        for j in range(len(x) - 1):
            ic = des[j] and des[j + 1]
            axc.plot([x[j], x[j + 1]], [y[j], y[j + 1]], color=seg_renk[j], lw=2.0 if ic else 1.0, ls="-" if ic else (0, (1.2, 1.4)),
                     solid_capstyle="round", zorder=3)
        destekli = np.flatnonzero(des)
        for j in destekli:
            c_ = seg_renk[min(j, len(seg_renk) - 1)] if j > 0 else renkler[0]
            axc.scatter(x[j], y[j], s=14, marker=fs.ISARET_EGITIM[g], facecolor=c_, edgecolor=fs.EGITIM[g], linewidth=0.6, zorder=4)
        uclar = [j for j in (0, len(x) - 1) if not des[j]]
        for j in uclar:
            axc.scatter(x[j], y[j], s=9, marker=fs.ISARET_EGITIM[g], facecolor="white", edgecolor=fs.EGITIM[g], linewidth=0.6, zorder=4)
        for j in (2, 5, 8):
            if j + 1 < len(x) and des[j] and des[j + 1]:
                axc.annotate("", xy=(x[j + 1], y[j + 1]), xytext=(x[j], y[j]),
                             arrowprops=dict(arrowstyle="-|>", color=fs.EGITIM[g], lw=0, mutation_scale=7, shrinkA=3, shrinkB=3), zorder=5)
        dx, dy = (-7, 2) if g == "dusuk" else (7, -5)
        etiketli = sorted({destekli.min(), destekli.max()} | ({4} if des[4] else set()))
        for j in etiketli:
            axc.annotate(f"D{ond[j]}", (x[j], y[j]), xytext=(dx, dy), textcoords="offset points", fontsize=7, color=fs.EGITIM[g],
                         ha="right" if g == "dusuk" else "left", va="center", path_effects=fs.HALE, zorder=6, fontweight="bold")
        uzak = axc.transData.transform(np.column_stack([x, y]))
        for j in uclar:
            en_yakin = min(np.hypot(*(uzak[j] - uzak[e])) for e in etiketli) * 72 / fig.dpi
            if en_yakin > 24:
                axc.annotate(f"D{ond[j]}", (x[j], y[j]), xytext=(dx, dy + 3), textcoords="offset points", fontsize=7, color=fs.EGITIM[g],
                             ha="right" if g == "dusuk" else "left", va="center", path_effects=fs.HALE, zorder=6, alpha=0.85)
    for o in range(1, 11):
        a = yo[(yo["grup"] == "dusuk") & (yo["ondalik"] == o)].iloc[0]
        b = yo[(yo["grup"] == "yuksek") & (yo["ondalik"] == o)].iloc[0]
        if a["destek"] and b["destek"]:
            axc.plot([a["x"], b["x"]], [a["y"], b["y"]], color=fs.SOLUK, lw=0.5, ls=(0, (1, 1.6)), zorder=2)
    axc.set_xlabel(E["eksen"]["skor_besin"])
    axc.set_ylabel(E["eksen"]["skor_keyfi"])
    axc.xaxis.set_major_locator(MultipleLocator(0.2))
    axc.yaxis.set_major_locator(MultipleLocator(0.1))
    axc.margins(0.06)
    tut = [Line2D([], [], color=fs.EGITIM[g], marker=fs.ISARET_EGITIM[g], markersize=4, lw=1.6, label=E["egitim2"][g]) for g in ("dusuk", "yuksek")]
    axc.legend(handles=tut, title=E["egitim2_baslik"], title_fontsize=7, loc="lower right", fontsize=7)
    fs.panel_etiketi_fig(fig, "a", 0.008, 0.995)
    fs.panel_etiketi_fig(fig, "b", 0.008, 0.622)
    return fig


NOTR_ORTA = "#ECEBE9"
TABAKA = fs.VARYANS["toplamsal"]


def hedefleme_paneli(ax, k, yk, nk, lw=1.4, yildiz=55):
    ax.plot([0, 100], [0, 100], color=fs.SOLUK, lw=0.7, ls=(0, (1, 1.6)))
    for kural, renk, cz, kal in (("gelir", fs.AYRISTIRMA["gelir"], "-", 2.4), ("tabaka", TABAKA, (0, (3, 2)), 1.0)):
        d = yk[(yk["besin"] == k) & (yk["kural"] == kural)]
        ax.fill_between(d["secilen"], d["alt"], d["ust"], color=fs.acik(renk, 0.8), lw=0, alpha=0.8)
        ax.plot(d["secilen"], d["ulasilan"], color=renk, lw=lw * kal / 1.4, ls=cz, zorder=3 if kural == "tabaka" else 2)
    ax.plot([40], [0], ls="", marker="^", ms=5, markerfacecolor="white", markeredgecolor=fs.MUREKKEP, markeredgewidth=0.7,
            clip_on=False, zorder=6)
    n_ = nk[nk["besin"] == k].pivot(index="kural", columns="olcu", values="tahmin")
    ax.scatter(n_.loc["olcut", "secilen"], n_.loc["olcut", "ulasilan"], marker=fs.VURGU_ISARET, s=yildiz, color=fs.VURGU, edgecolor=fs.MUREKKEP,
               linewidth=0.6, zorder=5)
    ax.plot([n_.loc["olcut_g", "secilen"]], [n_.loc["olcut_g", "ulasilan"]], ls="", marker="|", ms=11, markeredgecolor=fs.VURGU_RAMPA[4],
            markeredgewidth=1.3, zorder=4)
    ax.scatter(n_.loc["yardim", "secilen"], n_.loc["yardim", "ulasilan"], marker="D", s=18, facecolor="white", edgecolor=fs.MUREKKEP,
               linewidth=0.8, zorder=5)
    ax.set_xlim(0, 100)
    ax.set_ylim(0, 100)
    ax.xaxis.set_major_locator(MultipleLocator(50))
    ax.yaxis.set_major_locator(MultipleLocator(50))
    ax.text(0.97, 0.06, E["besin_cok_kisa"][k], transform=ax.transAxes, ha="right", va="bottom", fontsize=7, fontweight="bold",
            color=etiket_renk(k), path_effects=fs.HALE)


def hedefleme_tutamaclari():
    return [Line2D([], [], color=fs.AYRISTIRMA["gelir"], lw=2.4, label=E["hedefleme"]["gelir"]),
            Line2D([], [], color=TABAKA, lw=1.0, ls=(0, (3, 2)), label=E["hedefleme"]["tabaka"]),
            Line2D([], [], color=fs.SOLUK, lw=0.7, ls=(0, (1, 1.6)), label=E["hedefleme"]["kosegen"]),
            Line2D([], [], marker="D", ls="", markersize=4, markerfacecolor="white", markeredgecolor=fs.MUREKKEP, label=E["hedefleme"]["yardim"].replace("in the previous", "in the" + chr(10) + "previous")),
            Line2D([], [], marker=fs.VURGU_ISARET, ls="", markersize=8, color=fs.VURGU, markeredgecolor=fs.MUREKKEP, label=E["hedefleme"]["olcut"]),
            Line2D([], [], marker="|", ls="", markersize=11, markeredgecolor=fs.VURGU_RAMPA[4], markeredgewidth=1.3, label=E["hedefleme"]["olcut_g"]),
            Line2D([], [], marker="^", ls="", markersize=5, markerfacecolor="white", markeredgecolor=fs.MUREKKEP, markeredgewidth=0.7,
                   label=E["hedefleme"]["alt40"])]


def iki_uclu_basamak(enbuyuk, n=11):
    for w in (1, 2, 2.5, 5, 10, 20):
        if enbuyuk <= w * n / 2:
            break
    seviye = (np.arange(n + 1) - n / 2) * w
    renk = fs.iki_uclu_harita()(np.linspace(0.04, 0.96, n))
    renk[n // 2] = to_rgb(NOTR_ORTA) + (1.0,)
    return seviye, ListedColormap(renk), w * np.arange(-(n // 2) + 1, n // 2, 2)


def varyans_cubugu(ax, y, w, left, ad, h=0.62):
    if ad in fs.VARYANS_TARAMA:
        ax.barh(y, w, left=left, height=h, facecolor=fs.acik(fs.VARYANS[ad], 0.82), edgecolor=fs.VARYANS[ad], hatch=fs.VARYANS_TARAMA[ad], lw=0)
    else:
        ax.barh(y, w, left=left, height=h, color=fs.VARYANS[ad], lw=0)


def varyans_tutamaci(ad, etiket):
    if ad in fs.VARYANS_TARAMA:
        return Patch(facecolor=fs.acik(fs.VARYANS[ad], 0.82), edgecolor=fs.VARYANS[ad], hatch=fs.VARYANS_TARAMA[ad], lw=0, label=etiket)
    return Patch(color=fs.VARYANS[ad], label=etiket)


def figur4():
    va = oku("fig4a_varyans.csv").set_index("besin")
    au = oku("fig4a_auc.csv")
    tb = oku("fig4b_tabaka.csv")
    yk = oku("fig4c_yakalama.csv")
    nk = oku("fig4c_noktalar.csv")
    fig = plt.figure(figsize=(fs.TAM, 18.0 * fs.CM))
    sira = fs.SIRA

    bx0, bw = 0.205, 0.265
    axb = fig.add_axes([bx0, 0.09, bw, 0.425])
    tabakalar = tb[["tabaka", "gelir_q5", "egitim3", "kiz", "n", "nufus_payi", "durum"]].drop_duplicates().sort_values(["gelir_q5", "egitim3", "kiz"])
    M = np.full((len(tabakalar), len(sira)), np.nan)
    B = np.zeros_like(M, dtype=bool)
    for i, t in enumerate(tabakalar["tabaka"]):
        for j, k in enumerate(sira):
            r_ = tb[(tb["tabaka"] == t) & (tb["besin"] == k)]
            if len(r_):
                M[i, j] = r_["fark"].iloc[0]
                B[i, j] = bool(r_["bayrak"].iloc[0]) if not pd.isna(r_["bayrak"].iloc[0]) else False
    seviye, cmap, isaretler = iki_uclu_basamak(np.nanmax(np.abs(M[tabakalar["durum"].values != "gizle"])))
    norm = BoundaryNorm(seviye, cmap.N)
    yb = np.arange(len(tabakalar))
    for i in yb:
        kucuk = tabakalar["n"].iloc[i] < 20
        for j in range(len(sira)):
            if kucuk:
                axb.add_patch(Rectangle((j, i), 1, 1, facecolor="white", edgecolor=fs.TARAMA, hatch="//////", lw=0))
            else:
                axb.add_patch(Rectangle((j, i), 1, 1, facecolor=cmap(norm(M[i, j])), edgecolor="white", lw=0.5))
                if tabakalar["durum"].iloc[i] == "isaretle":
                    axb.add_patch(Rectangle((j, i), 1, 1, facecolor="none", edgecolor=fs.MUREKKEP, hatch="....", lw=0, alpha=0.45))
                if B[i, j]:
                    axb.scatter(j + 0.5, i + 0.5, s=5, color=fs.MUREKKEP, zorder=4, lw=0)
    for q in range(1, 5):
        axb.axhline(q * 6, color="white", lw=2.2)
    axb.set_xlim(0, len(sira))
    axb.set_ylim(len(tabakalar), 0)
    axb.set_xticks(np.arange(len(sira)) + 0.5)
    axb.set_xticklabels([E["besin_cok_kisa"][k] for k in sira], rotation=55, ha="left", rotation_mode="anchor")
    axb.xaxis.tick_top()
    axb.tick_params(axis="x", length=0, pad=9)
    for j, k in enumerate(sira):
        fs.aile_isareti(axb, j + 0.5, -0.5, k)
    etiket = [f"{E['egitim3_kisa'][str(int(e))]} {E['cinsiyet_kisa'][str(int(c) + 1)]}" for e, c in zip(tabakalar["egitim3"], tabakalar["kiz"])]
    axb.set_yticks(yb + 0.5)
    axb.set_yticklabels(etiket)
    axb.tick_params(axis="y", length=0, pad=2, labelsize=7)
    qx, cx = (0.030 - bx0) / bw, (0.058 - bx0) / bw
    for q in range(5):
        axb.text(qx, 1 - (q * 6 + 3) / len(tabakalar), E["gelir_q5"][str(q + 1)].split(" ")[0], transform=axb.transAxes, rotation=90,
                 ha="center", va="center", fontsize=7.5, fontweight="bold", color=fs.MUREKKEP)
        axb.add_line(Line2D([cx, cx], [1 - (q * 6 + 0.3) / 30, 1 - (q * 6 + 5.7) / 30], transform=axb.transAxes, color=fs.SOLUK, lw=0.8, clip_on=False))
    for s_ in ("top", "right", "bottom", "left"):
        axb.spines[s_].set_visible(False)
    axp = fig.add_axes([bx0 + bw + 0.007, 0.09, 0.042, 0.425], sharey=axb)
    axp.barh(yb + 0.5, tabakalar["nufus_payi"], height=0.55, color=fs.SOLUK, lw=0)
    axp.set_xlim(0, max(tabakalar["nufus_payi"]) * 1.15)
    axp.tick_params(axis="y", left=False, labelleft=False)
    axp.spines["left"].set_visible(False)
    axp.xaxis.set_major_locator(MaxNLocator(2, integer=True))
    axp.set_xlabel(E["eksen"]["nufus_payi_kisa"], fontsize=7, labelpad=1)
    kx = fig.add_axes([bx0, 0.030, 0.20, 0.010])
    kb = fig.colorbar(plt.cm.ScalarMappable(norm=norm, cmap=cmap), cax=kx, orientation="horizontal")
    kb.set_ticks(isaretler)
    kb.set_ticklabels([f"{v:g}".replace("-", "−") for v in isaretler])
    kb.outline.set_linewidth(0.4)
    kx.tick_params(labelsize=7, length=1.5, pad=1)
    fig.text(bx0 + 0.21, 0.035, E["eksen"]["sapma"], fontsize=7, va="center", ha="left", color=fs.IKINCIL)
    fs.panel_etiketi_fig(fig, "b", 0.008, 0.665)

    axa = fig.add_axes([0.165, 0.775, 0.33, 0.20])
    zoom = []
    yorumsuz = {k: va.loc[k, "VPC_u_M1"] < 0.01 for k in sira}
    for i, k in enumerate(sira[::-1]):
        bas = 0
        if yorumsuz[k]:
            w = va.loc[k, "toplamsal"] + va.loc[k, "toplamsal_degil"]
            varyans_cubugu(axa, i, w, bas, "bolunmemis")
            bas += w
            adlar = ("hane", "hane_ici")
        else:
            adlar = ("toplamsal", "toplamsal_degil", "hane", "hane_ici")
        for ad in adlar:
            w = va.loc[k, ad]
            varyans_cubugu(axa, i, w, bas, ad)
            bas += w
        zoom.append(va.loc[k, "VPC_u_M1"])
    axa.set_yticks(range(len(sira)))
    axa.set_yticklabels([E["besin_cok_kisa"][k] + (" †" if yorumsuz[k] else "") for k in sira[::-1]])
    axa.tick_params(axis="y", length=0)
    axa.set_xlim(0, 100)
    axa.xaxis.set_major_locator(MultipleLocator(50))
    axa.set_xlabel(E["eksen"]["varyans"])
    axz = fig.add_axes([0.525, 0.775, 0.05, 0.20], sharey=axa)
    zmax = max(1.0, np.ceil(100 * max(zoom) * 1.1))
    for i, k in enumerate(sira[::-1]):
        if yorumsuz[k]:
            varyans_cubugu(axz, i, va.loc[k, "toplamsal"] + va.loc[k, "toplamsal_degil"], 0, "bolunmemis")
        else:
            varyans_cubugu(axz, i, va.loc[k, "toplamsal"], 0, "toplamsal")
            varyans_cubugu(axz, i, va.loc[k, "toplamsal_degil"], va.loc[k, "toplamsal"], "toplamsal_degil")
    axz.set_xlim(0, zmax)
    axz.set_xticks([0, zmax])
    axz.set_xticklabels(["0", f"{zmax:g}"])
    axz.set_xlabel(E["eksen"]["tabaka_payi_kisa"], fontsize=7)
    axz.tick_params(axis="y", left=False, labelleft=False)
    axz.spines["left"].set_color(fs.MUREKKEP)
    axz.spines["left"].set_linestyle((0, (1, 1)))
    axu = fig.add_axes([0.61, 0.775, 0.075, 0.20], sharey=axa)
    aup = au.set_index(["besin", "olcu"])
    for i, k in enumerate(sira[::-1]):
        t = aup.loc[(k, "AUC_yas_tabaka")]; y_ = aup.loc[(k, "AUC_yas")]
        axu.plot([t["alt"], t["ust"]], [i, i], color=TABAKA, lw=1.2)
        axu.scatter(t["tahmin"], i, s=12, color=TABAKA, zorder=3, lw=0)
        axu.scatter(y_["tahmin"], i, s=12, facecolor="white", edgecolor=fs.IKINCIL, linewidth=0.7, zorder=3)
    axu.axvline(0.5, color=fs.SOLUK, lw=0.6, ls=(0, (1.5, 1.5)))
    ust = max(0.7, np.ceil(au["ust"].max() * 20) / 20)
    axu.set_xlim(0.45, ust)
    axu.set_xticks([0.5, ust])
    axu.set_xticklabels(["0.5", f"{ust:g}"])
    axu.tick_params(axis="y", left=False, labelleft=False)
    axu.spines["left"].set_visible(False)
    axu.set_xlabel(E["eksen"]["auc"], fontsize=7)
    tut = [varyans_tutamaci(a, E["varyans_bilesen"][a]) for a in ("toplamsal", "toplamsal_degil")]
    if any(yorumsuz.values()):
        tut.append(varyans_tutamaci("bolunmemis", E["varyans_bilesen"]["bolunmemis"]))
    tut += [varyans_tutamaci(a, E["varyans_bilesen"][a]) for a in ("hane", "hane_ici")]
    tut += [Line2D([], [], marker="o", ls="", color=TABAKA, markersize=4, label=E["lejant"]["auc_tabaka"]),
            Line2D([], [], marker="o", ls="", markerfacecolor="white", markeredgecolor=fs.IKINCIL, markersize=4, label=E["lejant"]["auc_yas"])]
    axu.legend(handles=tut, loc="upper left", bbox_to_anchor=(1.12, 1.04), ncol=1, fontsize=7, handlelength=1.2)
    fs.panel_etiketi_fig(fig, "a", 0.008, 0.997)

    cx0, cw = 0.665, 0.215
    ch = cw * fs.TAM / (18.0 * fs.CM)
    for i, k in enumerate(fs.sirala(["et", "meyve"])):
        ax = fig.add_axes([cx0, 0.105 + (1 - i) * (ch + 0.035), cw, ch])
        hedefleme_paneli(ax, k, yk, nk)
        if i == 0:
            ax.tick_params(labelbottom=False)
            fs.panel_etiketi(ax, "c", x=-0.42, y=1.04, ha="left")
        else:
            ax.set_xlabel(E["eksen"]["secilen"])
    fig.text(cx0 - 0.075, 0.105 + ch + 0.0175, E["eksen"]["ulasilan"], rotation=90, ha="center", va="center", fontsize=8)
    fig.legend(handles=hedefleme_tutamaclari(), loc="upper left", bbox_to_anchor=(0.575, 0.682), ncol=2, fontsize=7, handlelength=1.8,
               columnspacing=1.0, frameon=False)
    return fig


FIGS2_VERI = ("fig5a_s2.csv", "fig5b_s1.csv")


def figur_s2():
    eksik = [a for a in FIGS2_VERI if not (V / a).exists()]
    if eksik:
        print(f"NOT: Figure S2 atlandı; figür verisi yok: {', '.join(eksik)}")
        return None
    s2 = oku("fig5a_s2.csv")
    s1 = oku("fig5b_s1.csv")
    fig = plt.figure(figsize=(fs.TAM, 13.5 * fs.CM))
    figur_s2a(fig, s2)
    figur_s2b(fig, s1)
    return fig


def figur_s2a(fig, s2):
    sira = fs.SIRA
    satir = {k: i for i, k in enumerate(sira)}
    ofs = {"dusuk": -0.19, "yuksek": 0.19}
    eksenler = []
    for p, sen in enumerate(["olcut_taban", "ondalik_kayip"]):
        ax = fig.add_axes([0.17 + p * 0.205, 0.30, 0.18, 0.555])
        eksenler.append(ax)
        d = s2[(s2["senaryo"] == sen) & (s2["grup"].isin(["dusuk", "yuksek"])) & (s2["besin"].isin(sira))]
        ax.axvline(0, color=fs.MUREKKEP, lw=0.7)
        for i in range(0, len(sira), 2):
            ax.axhspan(i - 0.5, i + 0.5, color=fs.IZGARA, alpha=0.45, lw=0, zorder=0)
        for _, r_ in d.iterrows():
            y = satir[r_["besin"]] + ofs[r_["grup"]]
            lam = fs.LAMBDA[r_["grup"]]
            if np.isclose(r_["lambda"], 1):
                ax.plot([r_["alt"], r_["ust"]], [y, y], color=lam[0], lw=1.2, zorder=2)
                ax.scatter(r_["tahmin"], y, s=13, marker=fs.ISARET_EGITIM[r_["grup"]], color=lam[0], zorder=4, lw=0)
            else:
                renk = lam[1] if np.isclose(r_["lambda"], 0.5) else lam[2]
                ax.scatter(r_["tahmin"], y, s=11, marker=fs.ISARET_EGITIM[r_["grup"]], facecolor=renk, edgecolor=lam[0], linewidth=0.5, zorder=3)
        ax.set_ylim(len(sira) - 0.5, -0.5)
        ax.set_yticks(range(len(sira)))
        if p == 0:
            ax.set_yticklabels([ad_panel(k) for k in sira], linespacing=0.95)
            ax.tick_params(axis="y", length=0, pad=8)
            for i, k in enumerate(sira):
                fs.aile_isareti(ax, -0.035, i, k, transform=ax.get_yaxis_transform())
        else:
            ax.tick_params(axis="y", left=False, labelleft=False)
        ax.xaxis.set_major_locator(MaxNLocator(4))
        ax.set_xlabel(E["senaryo"][sen], fontsize=7.5)
        if sen == "olcut_taban":
            ax.scatter([0.03], [-0.075], transform=ax.transAxes, marker=fs.VURGU_ISARET, s=60, color=fs.VURGU, edgecolor=fs.MUREKKEP, linewidth=0.5,
                       clip_on=False, zorder=6)
    lo = min(a.get_xlim()[0] for a in eksenler); hi = max(a.get_xlim()[1] for a in eksenler)
    for a in eksenler:
        a.set_xlim(lo, hi)
    fig.text(0.37, 0.205, E["eksen"]["degisim"], ha="center", fontsize=8)
    sk = s2[(s2["besin"].isin(["skor_besin", "skor_keyfi"])) & (s2["grup"].isin(["dusuk", "yuksek"])) & (np.isclose(s2["lambda"], 1))]
    skor_y = {"skor_besin": 0, "skor_keyfi": 1}
    skor_eksen = []
    for p, sen in enumerate(["olcut_taban", "ondalik_kayip"]):
        axs = fig.add_axes([0.17 + p * 0.205, 0.075, 0.18, 0.075])
        skor_eksen.append(axs)
        for _, r_ in sk[sk["senaryo"] == sen].iterrows():
            y = skor_y[r_["besin"]] + ofs[r_["grup"]] * 1.4
            axs.plot([r_["alt"], r_["ust"]], [y, y], color=fs.EGITIM[r_["grup"]], lw=1.1)
            axs.scatter(r_["tahmin"], y, s=12, marker=fs.ISARET_EGITIM[r_["grup"]], color=fs.EGITIM[r_["grup"]], lw=0, zorder=3)
        axs.axvline(0, color=fs.MUREKKEP, lw=0.7)
        axs.set_yticks([0, 1])
        if p == 0:
            axs.set_yticklabels([E["skor_kisa"]["skor_besin"], E["skor_kisa"]["skor_keyfi"]], fontsize=7)
        else:
            axs.tick_params(axis="y", left=False, labelleft=False)
        axs.set_ylim(1.6, -0.6)
        axs.tick_params(axis="y", length=0)
        axs.xaxis.set_major_locator(MaxNLocator(4))
    lo = min(a.get_xlim()[0] for a in skor_eksen); hi = max(a.get_xlim()[1] for a in skor_eksen)
    for a in skor_eksen:
        a.set_xlim(lo, hi)
    fig.text(0.37, 0.012, E["eksen"]["skor_degisim"], ha="center", fontsize=7.5)
    for gi, g in enumerate(("dusuk", "yuksek")):
        tut = [Line2D([], [], marker=fs.ISARET_EGITIM[g], ls="", markersize=4, markerfacecolor=fs.LAMBDA[g][j], markeredgecolor=fs.LAMBDA[g][0],
                      label=E["lambda"][l]) for j, l in enumerate(("1", "0.5", "0.25"))]
        fig.legend(handles=tut, loc="upper left", bbox_to_anchor=(0.14, 0.995 - gi * 0.065), ncol=3, fontsize=7, title=E["egitim2"][g], title_fontsize=7,
                   alignment="left", handlelength=1.0, handletextpad=0.4, columnspacing=0.9, frameon=False, borderaxespad=0.0, borderpad=0.1)
    fs.panel_etiketi_fig(fig, "a", 0.008, 0.995)


S1_ACIK_SERI = {"tatli"}


def s1_seri_stili(k):
    if k == "hepsi":
        return dict(color=fs.MUREKKEP, lw=1.2, marker="o", ms=2.6, markerfacecolor=fs.MUREKKEP, markeredgecolor=fs.MUREKKEP, markeredgewidth=0)
    m = fs.AILE_ISARET[fs.SINIF[k]]
    acik_ = k in S1_ACIK_SERI
    return dict(color=fs.GIDA[k], lw=1.2, ls=(0, (3.2, 1.6)) if acik_ else "-", marker=m, ms=3.4 * fs.AILE_BOY[m],
                markerfacecolor="white" if acik_ else fs.GIDA[k], markeredgecolor=fs.GIDA[k] if acik_ else "white",
                markeredgewidth=0.9 if acik_ else 0.5)


def figur_s2b(fig, s1):
    olcutler = [("gercek_en_dik_kalir", ["hepsi"], None, (0, 1.05)), ("pd_goreli_yanlilik", fs.sirala(["et", "meyve", "icecek"]), 0, None),
                ("e_goreli_yanlilik", fs.sirala(["et", "meyve", "icecek"]), 0, None), ("h3_yanlis", fs.sirala(["icecek", "tatli"]), 0.05, (0, None)),
                ("h3_guc", fs.sirala(["icecek", "tatli"]), None, (0, 1)), ("vpc_zayiflama", fs.sirala(["et", "meyve", "icecek"]), 1, (0, None))]
    senaryolar = ["i", "ii", "iii", "iv", "v"]
    yuk = 0.86 / len(olcutler)
    for m, (olc, besler, ref, ylim) in enumerate(olcutler):
        ax = fig.add_axes([0.70, 0.085 + (len(olcutler) - 1 - m) * yuk + 0.012, 0.285, yuk - 0.035])
        ust_deger = 0.0
        for k in besler:
            d = s1[(s1["olcut"] == olc) & (s1["besin"] == k)].set_index("senaryo").reindex(senaryolar)
            ust_deger = max(ust_deger, float(d["deger"].max()))
            ax.plot(range(5), d["deger"], **s1_seri_stili(k))
        if ref is not None:
            ax.axhline(ref, color=fs.SOLUK, lw=0.7, ls=(0, (1.5, 1.5)))
        if ylim:
            ust = ylim[1]
            ax.set_ylim(ylim[0], ust if ust is not None else ust_deger * 1.15)
        ax.set_xlim(-0.3, 4.3)
        ax.set_xticks(range(5))
        ax.set_xticklabels([E["olcum_senaryo"][s_] for s_ in senaryolar] if m == len(olcutler) - 1 else [], rotation=30, ha="right", rotation_mode="anchor")
        ax.yaxis.set_major_locator(MaxNLocator(3))
        ax.tick_params(axis="x", length=2)
        ax.set_ylabel(E["s1_olcut"][olc], fontsize=7, rotation=0, ha="right", va="center", labelpad=4)
    tut = [Line2D([], [], label=ad_panel(k), **s1_seri_stili(k)) for k in fs.sirala(["et", "meyve", "tatli", "icecek"])]
    fig.legend(handles=tut, loc="upper left", bbox_to_anchor=(0.62, 0.995), ncol=2, fontsize=7, handlelength=2.6, handletextpad=0.4,
               columnspacing=0.9, frameon=False, borderaxespad=0.0, borderpad=0.1)
    fs.panel_etiketi_fig(fig, "b", 0.585, 0.995)


EK_TAM = 16.0 * fs.CM


def figur_s1():
    ay = oku("fig3a_ayristirma.csv").set_index("besin")
    fig = plt.figure(figsize=(EK_TAM, 9.6 * fs.CM))
    axa = fig.add_axes([0.235, 0.215, 0.735, 0.765])
    sira = fs.SIRA[::-1]
    bilesen = ["gelir", "egitim", "yas_cins_komp", "artik"]
    for i, k in enumerate(sira):
        r_ = ay.loc[k]
        poz, neg = 0.0, 0.0
        for b in bilesen:
            v = r_[b]
            if abs(v) < 1e-12:
                continue
            bas = poz if v > 0 else neg
            axa.barh(i, v, left=bas, height=0.62, color=fs.AYRISTIRMA[b], lw=0.4, edgecolor="white",
                     hatch="////" if b == "artik" else None)
            if v > 0:
                poz += v
            else:
                neg += v
        axa.plot([r_["E_alt"], r_["E_ust"]], [i, i], color=fs.MUREKKEP, lw=0.9, zorder=4)
        axa.scatter(r_["E"], i, marker="D", s=16, facecolor="white", edgecolor=fs.MUREKKEP, linewidth=0.8, zorder=5)
    axa.axvline(0, color=fs.MUREKKEP, lw=0.9)
    axa.set_yticks(range(len(sira)))
    axa.set_yticklabels([ad_kisa(k) for k in sira])
    axa.tick_params(axis="y", length=0, pad=9)
    axa.set_ylim(-0.6, len(sira) - 0.4)
    for i, k in enumerate(sira):
        fs.aile_isareti(axa, -0.014, i, k, transform=axa.get_yaxis_transform())
    axa.set_xlabel(E["eksen"]["e_katki"])
    axa.xaxis.set_major_locator(MultipleLocator(0.1))
    tut = [Patch(facecolor=fs.AYRISTIRMA[b], edgecolor="white", label=E["ayristirma"][b]) for b in bilesen[:3]]
    tut.append(Line2D([], [], marker="D", ls="-", color=fs.MUREKKEP, markerfacecolor="white", markersize=4, lw=0.9, label=E["lejant"]["e_aralik"]))
    fig.legend(handles=tut, loc="upper left", bbox_to_anchor=(0.10, 0.070), ncol=4, fontsize=7, handlelength=1.3,
               columnspacing=1.0, borderaxespad=0.1, frameon=False)
    return fig


DUY_SONUCA_BAGLI = {"15", "16"}
DUY_BLOK_ARALIK = 1.5
DUY_IKI_SATIR = 1.65


def duy_sira_anahtari(a_):
    return (int(a_.split("_")[0]), a_)


def _s_duyarlilik(sf):
    d = oku("figS_duyarlilik_orman.csv", dtype={"analiz": str})
    kodlar = list(d["analiz"].drop_duplicates())
    sonuca_bagli = [a_ for a_ in kodlar if a_ in DUY_SONUCA_BAGLI]
    sirali = sorted([a_ for a_ in kodlar if a_ not in DUY_SONUCA_BAGLI], key=duy_sira_anahtari) + sorted(sonuca_bagli, key=duy_sira_anahtari)
    ypos, y_ = [], 0.0
    for i, a_ in enumerate(sirali):
        if i and a_ in DUY_SONUCA_BAGLI:
            y_ += DUY_BLOK_ARALIK if sirali[i - 1] not in DUY_SONUCA_BAGLI else DUY_IKI_SATIR
        elif i:
            y_ += 1.0
        ypos.append(y_)
    an = pd.DataFrame({"analiz": sirali, "y": ypos})
    gs = sf.add_gridspec(3, 3, left=0.27, right=0.985, top=0.93, bottom=0.075, wspace=0.12, hspace=0.36)
    ilk = None
    for j, k in enumerate(fs.SIRA):
        ax = sf.add_subplot(gs[j // 3, j % 3], sharey=ilk)
        ilk = ilk or ax
        g = d[d["besin"] == k].set_index("analiz").reindex(an["analiz"])
        ana_bant = None
        if "00" in g.index and not pd.isna(g.loc["00", "tahmin"]):
            ana_bant = g.loc["00", ["alt", "tahmin", "ust"]].astype(float).values
        y_ayrac = an.loc[an["analiz"].isin(DUY_SONUCA_BAGLI), "y"].min() - DUY_BLOK_ARALIK / 2 if sonuca_bagli else None
        if ana_bant is not None:
            y_bant_ust = y_ayrac if y_ayrac is not None else an["y"].max() + 0.5
            ax.fill_betweenx([-0.5, y_bant_ust], ana_bant[0], ana_bant[2], color=fs.acik(fs.GIDA[k], 0.85), lw=0, zorder=0)
            ax.plot([ana_bant[1]] * 2, [-0.5, y_bant_ust], color=fs.GIDA[k], lw=0.8, zorder=1)
        if y_ayrac is not None:
            ax.axhline(y_ayrac, color=fs.SOLUK, lw=0.5, ls=(0, (1, 1.5)), zorder=1)
        ax.axvline(0, color=fs.MUREKKEP, lw=0.6)
        for (a_, r_), y_ in zip(g.iterrows(), an["y"]):
            if pd.isna(r_["tahmin"]):
                continue
            ax.plot([r_["alt"], r_["ust"]], [y_, y_], color=fs.MUREKKEP, lw=0.9)
            if a_ in DUY_SONUCA_BAGLI:
                ax.scatter(r_["tahmin"], y_, s=10, facecolor="white", edgecolor=fs.GIDA[k], linewidth=0.9, zorder=3)
            else:
                ax.scatter(r_["tahmin"], y_, s=9, color=fs.GIDA[k], edgecolor=fs.MUREKKEP, linewidth=0.4, zorder=3)
        ax.set_ylim(an["y"].max() + 0.8, -0.5)
        fs.bant_etiketi(ax, k, ad_kisa(k), etiket_renk(k), en_cok=30)
        ax.xaxis.set_major_locator(MaxNLocator(3))
        ax.set_yticks(an["y"].values)
        if j % 3 == 0:
            ax.set_yticklabels([E["duyarlilik_kisa"][a_] for a_ in an["analiz"]], fontsize=7, linespacing=0.95)
        else:
            ax.tick_params(labelleft=False)
        ax.tick_params(axis="y", length=0)
        if j == 0:
            fs.panel_etiketi(ax, "a", x=-1.05, y=1.10, ha="left")
    sf.text(0.67, 0.012, E["eksen"]["pd"], ha="center", fontsize=8)


def _s_uzlastirma(sf):
    d = oku("figS_uzlastirma.csv")
    secim = E["uzlastirma_secim"]
    sira_ses, sira_esik, sira_duz = ["es_gelir_sira", "ham_gelir", "anne_egitimi"], ["gun", "hafta"], ["yas_cinsiyet", "karsilikli"]
    satirlar = [(s, e, z) for s in sira_ses for e in sira_esik for z in sira_duz]
    sat = {t: i for i, t in enumerate(satirlar)}
    kolon = [("ses", s) for s in sira_ses] + [("esik", e) for e in sira_esik] + [("duzeltme", z) for z in sira_duz]
    kx = np.array([0, 1, 2, 3.5, 4.5, 6.0, 7.0])
    gs = sf.add_gridspec(1, 4, left=0.07, right=0.985, top=0.79, bottom=0.13, wspace=0.12, width_ratios=[0.78, 1, 1, 1])
    axm = sf.add_subplot(gs[0, 0])
    for i, t in enumerate(satirlar):
        for c, (alan, deger) in enumerate(kolon):
            secili = t[["ses", "esik", "duzeltme"].index(alan)] == deger
            axm.scatter(kx[c], i, s=16 if secili else 7, color=fs.MUREKKEP if secili else fs.IZGARA, lw=0, zorder=3)
    for i in range(0, len(satirlar), 2):
        axm.axhspan(i - 0.5, i + 0.5, color=fs.IZGARA, alpha=0.35, lw=0, zorder=0)
    axm.set_xlim(-0.6, kx[-1] + 0.6)
    axm.set_ylim(len(satirlar) - 0.5, -0.5)
    axm.set_yticks([])
    axm.set_xticks(kx)
    axm.set_xticklabels([secim[v] for _, v in kolon], rotation=90, ha="center", va="bottom", fontsize=7)
    axm.xaxis.tick_top()
    axm.tick_params(axis="x", length=0, pad=3)
    for s_ in ("top", "right", "bottom", "left"):
        axm.spines[s_].set_visible(False)
    fs.panel_etiketi_fig(sf, "b", 0.005, 0.995)
    ilk = None
    for j, k in enumerate(fs.sirala(["icecek", "tatli", "atistirmalik"])):
        ax = sf.add_subplot(gs[0, j + 1], sharey=axm if ilk is None else ilk)
        ilk = ilk or ax
        g = d[d["besin"] == k]
        for i in range(0, len(satirlar), 2):
            ax.axhspan(i - 0.5, i + 0.5, color=fs.IZGARA, alpha=0.35, lw=0, zorder=0)
        ax.axvline(0, color=fs.MUREKKEP, lw=0.7)
        for _, r_ in g.iterrows():
            i = sat[(r_["ses"], r_["esik"], r_["duzeltme"])]
            if r_["agirlik"] == "agirlikli":
                y = i - 0.17
                ax.plot([r_["alt"], r_["ust"]], [y, y], color=fs.GIDA[k], lw=1.0, zorder=2)
                ax.scatter(r_["tahmin"], y, s=10, color=fs.GIDA[k], marker="o", lw=0, zorder=3)
            else:
                y = i + 0.17
                ax.plot([r_["alt"], r_["ust"]], [y, y], color=fs.acik(fs.GIDA[k], 0.45), lw=1.0, zorder=2)
                ax.scatter(r_["tahmin"], y, s=10, facecolor="white", edgecolor=fs.GIDA[k], marker="D", linewidth=0.7, zorder=3)
        ax.set_ylim(len(satirlar) - 0.5, -0.5)
        ax.xaxis.set_major_locator(MaxNLocator(4))
        ax.tick_params(axis="y", left=False, labelleft=False)
        fs.bant_etiketi(ax, k, ad_kisa(k), etiket_renk(k), en_cok=30)
    tut = [Line2D([], [], color=fs.IKINCIL, lw=1.0, marker="o", ms=3.4, markeredgewidth=0, label=E["lejant"]["agirlikli"]),
           Line2D([], [], color=fs.acik(fs.IKINCIL, 0.45), lw=1.0, marker="D", ms=3.2, markerfacecolor="white", markeredgecolor=fs.IKINCIL,
                  markeredgewidth=0.7, label=E["lejant"]["agirliksiz"])]
    sf.legend(handles=tut, loc="upper right", bbox_to_anchor=(0.985, 0.995), ncol=2, fontsize=7, handlelength=1.6, columnspacing=1.2, frameon=False)
    sf.text(0.655, 0.015, E["eksen"]["uzlastirma"], ha="center", fontsize=8)


def figur_s3():
    fig = plt.figure(figsize=(EK_TAM, 24.5 * fs.CM))
    ust, alt = fig.subfigures(2, 1, height_ratios=[1.15, 0.62], hspace=0.0)
    _s_duyarlilik(ust)
    _s_uzlastirma(alt)
    return fig


def figur_s4():
    yk = oku("fig4c_yakalama.csv")
    nk = oku("fig4c_noktalar.csv")
    kal = pd.read_csv(fs.SONUC / "denetim" / "kalibrasyon_ondalik.csv")
    tm = pd.read_csv(fs.SONUC / "denetim" / "maihda_ulusal_temsil.csv")
    fig = plt.figure(figsize=(EK_TAM, 15.0 * fs.CM))
    gs = fig.add_gridspec(2, 3, left=0.105, right=0.985, top=0.875, bottom=0.085, wspace=0.28, hspace=0.45)
    for j, k in enumerate(fs.sirala(["baklagil", "sebze", "sut"])):
        ax = fig.add_subplot(gs[0, j])
        hedefleme_paneli(ax, k, yk, nk, lw=1.3, yildiz=50)
        ax.set_xlabel(E["eksen"]["secilen"])
        if j == 0:
            ax.set_ylabel(E["eksen"]["ulasilan"])
            fs.panel_etiketi(ax, "a", x=-0.33, y=1.03, ha="left")
    fig.legend(handles=hedefleme_tutamaclari(), loc="upper left", bbox_to_anchor=(0.09, 0.995), ncol=4, fontsize=7, handlelength=1.8,
               columnspacing=1.2, frameon=False)
    ax = fig.add_subplot(gs[1, 0:2])
    for k in fs.SIRA:
        g = kal[kal["besin"] == k].sort_values("gelir_o10")
        ax.plot(100 * g["tahmin"], 100 * g["gozlenen"], marker=fs.AILE_ISARET[fs.SINIF[k]], ms=2.8, lw=0.8, color=fs.GIDA[k],
                markeredgecolor="white", markeredgewidth=0.3, label=E["besin_cok_kisa"][k])
    ax.plot([0, 80], [0, 80], color=fs.SOLUK, lw=0.6, ls=(0, (1.5, 1.5)))
    ax.set_xlabel(E["eksen"]["kalibrasyon_x"])
    ax.set_ylabel(E["eksen"]["kalibrasyon_y"])
    ax.set_ylim(-3, 100)
    ax.yaxis.set_major_locator(MultipleLocator(20))
    ax.legend(loc="upper left", fontsize=7, ncol=3, handlelength=1.6, columnspacing=0.8, markerscale=1.4)
    fs.panel_etiketi(ax, "b", x=-0.155, y=1.03, ha="left")
    ax2 = fig.add_subplot(gs[1, 2])
    for k in fs.SIRA:
        g = tm[(tm["besin"] == k) & (tm["n"] >= 20)]
        ax2.scatter(g["dogrudan"], g["model"], s=7, marker=fs.AILE_ISARET[fs.SINIF[k]], color=fs.GIDA[k], lw=0)
    ax2.plot([0, 90], [0, 90], color=fs.SOLUK, lw=0.6, ls=(0, (1.5, 1.5)))
    ax2.set_xlabel(E["eksen"]["temsil_x"])
    ax2.set_ylabel(E["eksen"]["temsil_y"])
    fs.panel_etiketi(ax2, "c", x=-0.38, y=1.03, ha="left")
    return fig


FIGURLER = {"1": figur1, "2": figur2, "3": figur3, "4": figur4,
            "S1": figur_s1, "S2": figur_s2, "S3": figur_s3, "S4": figur_s4}


def denetim_yaz():
    yol = fs.SONUC / "denetim" / "figur_font_denetimi.csv"
    satirlar = {}
    if yol.exists():
        with open(yol, newline="", encoding="utf-8") as f:
            for r_ in csv.DictReader(f):
                satirlar[r_["figur"]] = r_
    for r_ in fs.DENETIM:
        satirlar[r_["figur"]] = {k: str(v) for k, v in r_.items()}
    satirlar = {a: r_ for a, r_ in satirlar.items() if a.replace("Figure", "") in FIGURLER}
    alanlar = list(fs.DENETIM[0])
    sira = sorted(satirlar, key=lambda a: (a.startswith("FigureS"), len(a), a))
    with open(yol, "w", newline="", encoding="utf-8") as f:
        w = csv.DictWriter(f, fieldnames=alanlar)
        w.writeheader()
        for a in sira:
            w.writerow({k: satirlar[a].get(k, "") for k in alanlar})


def ciz(secim=None, klasor=None, ek_ad=""):
    fs.stil_kur()
    secim = secim or list(FIGURLER)
    for s in secim:
        fig = FIGURLER[s]()
        if fig is None:
            continue
        ek = s.startswith("S")
        ad = f"Figure{s}{ek_ad}" if klasor is not None else f"Figure{s}"
        fs.kaydet(fig, ad, ek=ek, klasor=klasor, yalniz_png=klasor is not None)
    if klasor is None and fs.DENETIM:
        denetim_yaz()


if __name__ == "__main__":
    arg = [a for a in sys.argv[1:] if not a.startswith("--")]
    if "--aday" in sys.argv:
        ek = f"_aday{fs.TASARIM}" + ("" if FIG2_RENK == "tek" else f"_fig2{FIG2_RENK}")
        ciz(arg or None, klasor=fs.FIG_ADAY, ek_ad=ek)
    else:
        ciz(arg or None)
