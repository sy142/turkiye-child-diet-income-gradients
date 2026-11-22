import io
import json
import math
import os
import re
from pathlib import Path

import matplotlib as mpl
import matplotlib.pyplot as plt
import numpy as np
from matplotlib import font_manager
from matplotlib import patheffects as pe
from matplotlib.colors import LinearSegmentedColormap, ListedColormap, to_rgb
from PIL import Image

KOK = Path(__file__).resolve().parents[1]
VERI = KOK / "R_Data ve Python Data" / "figur_verileri"
SONUC = KOK / "Results"
FIG = KOK / "Figures"
FIG_EK = FIG / "Supplementary"
FIG_ADAY = FIG / "tasarim_adaylari"
ETIKET = json.loads((KOK / "Codes" / "etiketler.json").read_text(encoding="utf-8"))
FONT_KLASORU = KOK / "Codes" / "fonts"
HARITA_KLASORU = KOK / "Codes" / "renk_haritalari"

CM = 1 / 2.54
TAM = 17.0 * CM
YARIM = 8.5 * CM
EN_KUCUK_PUNTO = 7.0

TASARIM = os.environ.get("TCA2022_TASARIM", "A")

ADAYLAR = {
    "A": {
        "ad": "Kilim",
        "font": ("Sofia Sans Fig", "SofiaSansFig"),
        "font_dar": "Sofia Sans Fig SemiCond",
        "gida": {"et": "#851208", "sut": "#B44E0B", "meyve": "#1A5B2E", "sebze": "#449546", "baklagil": "#82C46A",
                 "tahil": "#97918A", "icecek": "#3B3E9C", "tatli": "#5C79D9", "atistirmalik": "#96B8F5"},
        "egitim": {"dusuk": "#005261", "yuksek": "#AB61A5"},
        "lambda": {"dusuk": ["#005261", "#6F969E", "#BDCED2"], "yuksek": ["#AB61A5", "#CBA0C6", "#E4D0E2"]},
        "vurgu": "#F1C623",
        "vurgu_rampa": ["#FFF27F", "#F7CD37", "#D0AA19", "#AC8700", "#8B6600", "#6A4600"],
        "ayristirma": {"gelir": "#5A422F", "egitim": "#8E735A", "yas_cins_komp": "#C0AA8F", "artik": "#E6E2DD"},
        "varyans": {"toplamsal": "#2B2622", "toplamsal_degil": "#2B2622", "bolunmemis": "#8A837E", "hane": "#C6C4C0", "hane_ici": "#EDEBE8"},
        "varyans_tarama": {"toplamsal_degil": "//////"},
        "notr": {"murekkep": "#1E1A16", "ikincil": "#5A5450", "soluk": "#96918D", "izgara": "#E7E4E2", "tarama": "#76706C"},
        "sirali": ("acton", 0.04, 1.0, True),
        "iki_uclu": ("broc", 0.0, 1.0, False),
    },
    "B": {
        "ad": "Murekkep",
        "font": ("Radio Canada Fig", "RadioCanadaFig"),
        "font_dar": "Radio Canada Fig Cond",
        "gida": {"et": "#5A358C", "sut": "#B6ACF5", "meyve": "#00533B", "sebze": "#328D5F", "baklagil": "#7CCD8E",
                 "tahil": "#878E94", "icecek": "#623003", "tatli": "#A36719", "atistirmalik": "#DDA537"},
        "egitim": {"dusuk": "#0A4475", "yuksek": "#0D9298"},
        "lambda": {"dusuk": ["#0A4475", "#728EAC", "#BDCBD9"], "yuksek": ["#0D9298", "#87BBBE", "#C5DDDE"]},
        "vurgu": "#C227BB",
        "vurgu_rampa": ["#FFD6FF", "#FFA9FF", "#EF7BE6", "#D24ACA", "#AB24A5", "#860082"],
        "ayristirma": {"gelir": "#374A5D", "egitim": "#637C92", "yas_cins_komp": "#98B2C5", "artik": "#DFE3E8"},
        "varyans": {"toplamsal": "#4E5D0E", "toplamsal_degil": "#99A357", "hane": "#C2C4C7", "hane_ici": "#E9EBEE"},
        "notr": {"murekkep": "#141B24", "ikincil": "#50565E", "soluk": "#8E9398", "izgara": "#E2E5E8", "tarama": "#6E7277"},
        "sirali": ("turku", 0.08, 0.98, True),
        "iki_uclu": ("vik", 0.0, 1.0, False),
    },
    "C": {
        "ad": "Editoryal",
        "font": ("Roboto Flex Fig", "RobotoFlexFig"),
        "font_dar": "Roboto Flex Fig Cond",
        "gida": {"et": "#122BAA", "sut": "#6DB5FD", "meyve": "#034D2E", "sebze": "#378249", "baklagil": "#66B953",
                 "tahil": "#96918D", "icecek": "#6A125D", "tatli": "#B74598", "atistirmalik": "#E982BE"},
        "egitim": {"dusuk": "#533088", "yuksek": "#1C989E"},
        "lambda": {"dusuk": ["#533088", "#9484B8", "#CDC6DF"], "yuksek": ["#1C989E", "#8ABFC2", "#C7DEDF"]},
        "vurgu": "#EA491D",
        "vurgu_rampa": ["#FFD8BD", "#FFAC8D", "#FF7F5C", "#ED4E24", "#BE3102", "#980000"],
        "ayristirma": {"gelir": "#354B58", "egitim": "#617D8D", "yas_cins_komp": "#98B3C0", "artik": "#DFE4E6"},
        "varyans": {"toplamsal": "#575A13", "toplamsal_degil": "#A0A05C", "hane": "#C4C4C4", "hane_ici": "#EBEBEB"},
        "notr": {"murekkep": "#121212", "ikincil": "#4D4D4D", "soluk": "#8C8C8C", "izgara": "#E4E4E4", "tarama": "#696969"},
        "sirali": ("devon", 0.0, 0.94, True),
        "iki_uclu": ("bam", 0.0, 1.0, False),
    },
}
T = ADAYLAR[TASARIM]
YAZI_TIPI, FONT_DOSYA = T["font"]
YAZI_DAR = T["font_dar"]
GIDA = T["gida"]
EGITIM = T["egitim"]
LAMBDA = T["lambda"]
VURGU = T["vurgu"]
VURGU_RAMPA = T["vurgu_rampa"]
AYRISTIRMA = T["ayristirma"]
VARYANS = T["varyans"]
VARYANS_TARAMA = T.get("varyans_tarama", {})
N = T["notr"]
MUREKKEP, IKINCIL, SOLUK, IZGARA, TARAMA = N["murekkep"], N["ikincil"], N["soluk"], N["izgara"], N["tarama"]
ZEMIN = "#FFFFFF"
HALE = [pe.withStroke(linewidth=2.2, foreground="white")]
CIZGI_EGITIM = {"dusuk": "-", "yuksek": (0, (4, 1.6))}
ISARET_EGITIM = {"dusuk": "o", "yuksek": "s"}
VURGU_ISARET = "*"

SIRA = ["et", "sut", "meyve", "sebze", "baklagil", "tahil", "tatli", "atistirmalik", "icecek"]


def sirala(besinler):
    return [k for k in SIRA if k in set(besinler)]


def r_yuvarla(v, d):
    p = 10.0 ** d
    a, b = math.floor(v * p), math.ceil(v * p)
    alt, ust = a / p, b / p
    if v - alt < ust - v:
        return alt
    if ust - v < v - alt:
        return ust
    return alt if a % 2 == 0 else ust


def sira_siklik_bicim(v):
    x = r_yuvarla(float(v), 3)
    if x == 0:
        return "<0.001"
    if x == 1 and v < 1:
        return ">0.999"
    return f"{x:.3f}"
SINIF = {"et": "hayvansal", "sut": "hayvansal", "meyve": "bitkisel", "sebze": "bitkisel", "baklagil": "bitkisel",
         "tahil": "tahil", "icecek": "keyfi", "tatli": "keyfi", "atistirmalik": "keyfi"}
SINIF_SIRA = ["hayvansal", "bitkisel", "tahil", "keyfi"]
AILE_KOYU = {"hayvansal": GIDA["et"], "bitkisel": GIDA["meyve"], "tahil": GIDA["tahil"], "keyfi": GIDA["icecek"]}
AILE_ISARET = {"hayvansal": "s", "bitkisel": "o", "tahil": "D", "keyfi": "^"}
AILE_BOY = {"s": 1.0, "o": 1.15, "D": 0.95, "^": 1.3}


def aile_isareti(ax, x, y, besin, transform=None, ms=4.0, kenar="white", zorder=6):
    sinif = SINIF[besin]
    m = AILE_ISARET[sinif]
    cizgi = ax.plot([x], [y], ls="", marker=m, ms=ms * AILE_BOY[m], color=AILE_KOYU[sinif], markeredgecolor=kenar, markeredgewidth=0.5,
                    transform=transform or ax.transData, clip_on=False, zorder=zorder, scalex=False, scaley=False)[0]
    return cizgi


def satir_bol(metin, en_cok):
    if len(metin) <= en_cok:
        return metin
    adaylar = [i for i, c in enumerate(metin) if c in " -" and 0 < i <= en_cok]
    if not adaylar:
        return metin
    i = adaylar[-1]
    bas, son = (metin[:i + 1], metin[i + 1:]) if metin[i] == "-" else (metin[:i], metin[i + 1:])
    return bas.rstrip() + "\n" + son.lstrip()


def bant_etiketi(ax, besin, metin, renk, en_cok=40, kalinlik=2.2, aralik=3.0):
    from matplotlib.lines import Line2D
    from matplotlib.transforms import offset_copy
    ax.add_line(Line2D([0, 1], [1.0, 1.0], transform=ax.transAxes, color=AILE_KOYU[SINIF[besin]], lw=kalinlik, solid_capstyle="butt",
                       clip_on=False))
    aile_isareti(ax, 1.0, 1.0, besin, transform=ax.transAxes)
    tr = offset_copy(ax.transAxes, fig=ax.figure, x=0, y=kalinlik / 2 + aralik, units="points")
    return ax.text(0.0, 1.0, satir_bol(metin, en_cok), transform=tr, ha="left", va="bottom", fontsize=7, fontweight="bold", color=renk,
                   linespacing=1.0)


def aile_tutamaci(sinif, etiket, ms=4.0):
    from matplotlib.lines import Line2D
    m = AILE_ISARET[sinif]
    return Line2D([], [], ls="", marker=m, ms=ms * AILE_BOY[m], color=AILE_KOYU[sinif], markeredgecolor="white", markeredgewidth=0.5, label=etiket)


def harita(ad, a=0.0, b=1.0, ters=False, n=256):
    veri = np.loadtxt(HARITA_KLASORU / f"{ad}.txt")
    if ters:
        veri = veri[::-1]
    i0, i1 = int(round(a * (len(veri) - 1))), int(round(b * (len(veri) - 1)))
    veri = veri[i0:i1 + 1]
    return LinearSegmentedColormap.from_list(f"{ad}_{TASARIM}", veri, N=n)


def sirali_harita(n=256):
    ad, a, b, ters = T["sirali"]
    if ad == "bilbao":
        return harita(ad, a, b, False, n)
    return harita(ad, a, b, ters, n)


def aile_rampasi(besin, n=256):
    koyu = np.array(to_rgb(AILE_KOYU[SINIF[besin]]))
    renkler = [acik(koyu, 0.94), acik(koyu, 0.55), tuple(koyu), tuple(koyu * 0.55)]
    return LinearSegmentedColormap.from_list(f"aile_{SINIF[besin]}", renkler, N=n)


def iki_uclu_harita(n=256):
    ad, a, b, ters = T["iki_uclu"]
    return harita(ad, a, b, ters, n)


def acik(renk, oran):
    r = np.array(to_rgb(renk))
    return tuple(r + (1 - r) * oran)


def yazi_tipi():
    dosyalar = sorted(FONT_KLASORU.glob(f"{FONT_DOSYA}*.ttf"))
    if not dosyalar:
        raise FileNotFoundError(f"Yazı tipi dosyaları bulunamadı: {FONT_KLASORU}/{FONT_DOSYA}*")
    adlar = {YAZI_TIPI, YAZI_DAR}
    font_manager.fontManager.ttflist = [f for f in font_manager.fontManager.ttflist if f.name not in adlar]
    for yol in dosyalar:
        font_manager.fontManager.addfont(str(yol))
    if hasattr(font_manager.fontManager, "_findfont_cached"):
        font_manager.fontManager._findfont_cached.cache_clear()
    for agirlik, dosya in (("normal", f"{FONT_DOSYA}-Regular.ttf"), ("bold", f"{FONT_DOSYA}-Bold.ttf")):
        bulunan = Path(font_manager.findfont(font_manager.FontProperties(family=YAZI_TIPI, weight=agirlik), fallback_to_default=False))
        if bulunan != FONT_KLASORU / dosya:
            raise RuntimeError(f"{YAZI_TIPI} {agirlik} için {FONT_KLASORU / dosya} beklenirken {bulunan} yüklendi")
    return YAZI_TIPI


def stil_kur():
    ad = yazi_tipi()
    mpl.rcParams.update({
        "font.family": ad,
        "mathtext.fontset": "custom",
        "mathtext.rm": ad,
        "mathtext.sf": ad,
        "mathtext.it": ad,
        "mathtext.bf": f"{ad}:bold",
        "mathtext.cal": ad,
        "mathtext.fallback": None,
        "axes.unicode_minus": True,
        "font.size": 7.5,
        "axes.titlesize": 8,
        "axes.labelsize": 8,
        "xtick.labelsize": 7,
        "ytick.labelsize": 7,
        "legend.fontsize": 7,
        "axes.edgecolor": SOLUK,
        "axes.labelcolor": MUREKKEP,
        "axes.linewidth": 0.6,
        "axes.spines.top": False,
        "axes.spines.right": False,
        "axes.grid": False,
        "axes.axisbelow": True,
        "grid.color": IZGARA,
        "grid.linewidth": 0.45,
        "xtick.color": IKINCIL,
        "ytick.color": IKINCIL,
        "xtick.major.width": 0.6,
        "ytick.major.width": 0.6,
        "xtick.major.size": 2.5,
        "ytick.major.size": 2.5,
        "xtick.major.pad": 2,
        "ytick.major.pad": 2,
        "text.color": MUREKKEP,
        "legend.frameon": False,
        "legend.handlelength": 2.0,
        "legend.borderaxespad": 0.2,
        "figure.facecolor": ZEMIN,
        "axes.facecolor": ZEMIN,
        "savefig.facecolor": ZEMIN,
        "pdf.fonttype": 42,
        "ps.fonttype": 42,
        "lines.solid_capstyle": "round",
        "lines.dash_capstyle": "round",
        "hatch.linewidth": 0.5,
        "hatch.color": TARAMA,
    })


def panel_etiketi(ax, harf, x=-0.02, y=1.02, ha="right"):
    ax.text(x, y, f"({harf})", transform=ax.transAxes, fontsize=10.5, fontweight="bold", ha=ha, va="bottom", color=MUREKKEP)


def panel_etiketi_fig(fig, harf, x, y):
    fig.text(x, y, f"({harf})", fontsize=10.5, fontweight="bold", ha="left", va="top", color=MUREKKEP)


def aile_cipi(ax, y, renk, x=-0.012, boy=0.018, donusum=None):
    from matplotlib.patches import Rectangle
    tr = donusum or ax.get_yaxis_transform()
    ax.add_patch(Rectangle((x - boy, y - 0.18), boy, 0.36, transform=tr, color=renk, clip_on=False, lw=0))


def cakisma_denetle(fig, ad, pay=1.0):
    fig.set_dpi(300)
    fig.canvas.draw()
    rnd = fig.canvas.get_renderer()
    tick_yazi, gorunur = set(), set()
    for ax in fig.axes:
        for eksen, sinir in ((ax.xaxis, sorted(ax.get_xlim())), (ax.yaxis, sorted(ax.get_ylim()))):
            for tk in eksen.get_major_ticks() + eksen.get_minor_ticks():
                for lb in (tk.label1, tk.label2):
                    tick_yazi.add(id(lb))
                    if tk.get_visible() and lb.get_visible() and sinir[0] - 1e-9 <= tk.get_loc() <= sinir[1] + 1e-9:
                        gorunur.add(id(lb))
    yazilar = [t for t in fig.findobj(mpl.text.Text) if t.get_visible() and t.get_text().strip() and t.get_alpha() != 0 and (id(t) not in tick_yazi or id(t) in gorunur)]
    kutular, cokgen = [], {}
    for t in yazilar:
        try:
            kt = t.get_window_extent(rnd)
        except Exception:
            continue
        kutular.append((t, kt))
        cokgen[id(t)] = _yazi_cokgeni(t, kt, rnd, pay)
    bulunan = []
    for i in range(len(kutular)):
        for j in range(i + 1, len(kutular)):
            a, b = kutular[i][1], kutular[j][1]
            if a.width <= 0 or b.width <= 0:
                continue
            gx = min(a.x1, b.x1) - max(a.x0, b.x0)
            gy = min(a.y1, b.y1) - max(a.y0, b.y0)
            if gx > pay and gy > pay and _cokgen_kesisir(cokgen[id(kutular[i][0])], cokgen[id(kutular[j][0])]):
                bulunan.append((kutular[i][0].get_text()[:40], kutular[j][0].get_text()[:40]))
    gw, gh = fig.bbox.width, fig.bbox.height
    tasan = [tt.get_text()[:40] for tt, kt in kutular if kt.x0 < -1 or kt.y0 < -1 or kt.x1 > gw + 1 or kt.y1 > gh + 1]
    if tasan:
        raise ValueError(f"{ad}: figür sınırından taşan yazı: {tasan}")
    lejant_yazi = set()
    lejantlar = []
    for lg in fig.findobj(mpl.legend.Legend):
        for t in lg.get_texts():
            lejant_yazi.add(id(t))
        if lg.get_visible() and isinstance(lg.parent, mpl.axes.Axes):
            lejantlar.append((lg.parent, lg._legend_box.get_window_extent(rnd)))
    veri = _veri_noktalari(fig, rnd)
    veri_cakisma = []
    for t, kt in kutular:
        if id(t) in lejant_yazi or t.get_gid() == "cakisma_muaf":
            continue
        ad_t = t.get_text()[:40]
        for sahibi, nokta, yaricap in veri:
            if _kutuda(nokta, yaricap, kt, pay) and _cokgende(nokta, yaricap, cokgen[id(t)]):
                veri_cakisma.append((ad_t, sahibi))
                break
    for eksen, kt in lejantlar:
        for sahibi, nokta, yaricap in veri:
            if sahibi.startswith(f"{id(eksen)}:") and _kutuda(nokta, yaricap, kt, pay):
                veri_cakisma.append(("legend", sahibi))
                break
    hatalar = [f"yazı ~ yazı: {x!r} ~ {y!r}" for x, y in bulunan] + [f"yazı ~ veri: {x!r} ~ {y.split(':', 1)[1]}" for x, y in veri_cakisma]
    if hatalar:
        raise ValueError(f"{ad}: çakışma:\n  " + "\n  ".join(hatalar))
    return bulunan


def _yazi_cokgeni(t, kt, rnd, pay):
    aci = t.get_rotation() % 360
    if min(aci % 90, 90 - aci % 90) < 1e-6:
        return np.array([[kt.x0 + pay, kt.y0 + pay], [kt.x1 - pay, kt.y0 + pay], [kt.x1 - pay, kt.y1 - pay], [kt.x0 + pay, kt.y1 - pay]])
    t.set_rotation(0)
    try:
        duz = t.get_window_extent(rnd)
    finally:
        t.set_rotation(aci)
    if t.get_rotation_mode() == "anchor":
        merkez = np.array(t.get_transform().transform(t.get_unitless_position()), float)
        kose = np.array([[duz.x0, duz.y0], [duz.x1, duz.y0], [duz.x1, duz.y1], [duz.x0, duz.y1]]) - merkez
    else:
        merkez = np.array([(kt.x0 + kt.x1) / 2, (kt.y0 + kt.y1) / 2])
        kose = np.array([[-duz.width / 2, -duz.height / 2], [duz.width / 2, -duz.height / 2], [duz.width / 2, duz.height / 2], [-duz.width / 2, duz.height / 2]])
    kose = kose - np.sign(kose - kose.mean(axis=0)) * pay
    c, s = np.cos(np.radians(aci)), np.sin(np.radians(aci))
    return kose @ np.array([[c, s], [-s, c]]) + merkez


def _cokgen_kesisir(a, b):
    for p in (a, b):
        for i in range(len(p)):
            kenar = p[(i + 1) % len(p)] - p[i]
            n = np.array([-kenar[1], kenar[0]])
            pa, pb = a @ n, b @ n
            if pa.max() <= pb.min() or pb.max() <= pa.min():
                return False
    return True


def _cokgende(nokta, yaricap, p):
    if not len(nokta):
        return False
    ic = np.ones(len(nokta), dtype=bool)
    for i in range(len(p)):
        a, b = p[i], p[(i + 1) % len(p)]
        kenar = b - a
        n = np.array([kenar[1], -kenar[0]])
        n = n / (np.hypot(*n) or 1.0)
        ic_yon = np.sign((p.mean(axis=0) - a) @ n) or 1.0
        ic &= ((nokta - a) @ n) * ic_yon > -yaricap
    return bool(ic.any())


def _kutuda(nokta, yaricap, kt, pay):
    if not len(nokta):
        return False
    x0, x1, y0, y1 = kt.x0 + pay, kt.x1 - pay, kt.y0 + pay, kt.y1 - pay
    r = yaricap
    return bool(np.any((nokta[:, 0] > x0 - r) & (nokta[:, 0] < x1 + r) & (nokta[:, 1] > y0 - r) & (nokta[:, 1] < y1 + r)))


def _ornekle(xy, adim=1.0):
    xy = xy[np.all(np.isfinite(xy), axis=1)]
    if len(xy) < 2:
        return xy
    parca = [xy[:1]]
    for a, b in zip(xy[:-1], xy[1:]):
        n = max(1, int(np.ceil(np.hypot(*(b - a)) / adim)))
        t = np.linspace(0, 1, n + 1)[1:, None]
        parca.append(a + (b - a) * t)
    return np.vstack(parca)


def _veri_noktalari(fig, rnd):
    olcek = fig.dpi / 72.0
    out = []
    for ax in fig.axes:
        kutu = ax.bbox
        for ln in ax.lines:
            if not ln.get_visible() or ln.get_gid() == "cakisma_muaf" or ln.get_alpha() == 0:
                continue
            xy = ln.get_transform().transform(np.column_stack([np.asarray(ln.get_xdata(), float), np.asarray(ln.get_ydata(), float)]))
            ad = f"{id(ax)}:{ln.get_label() if not str(ln.get_label()).startswith('_') else 'line'}@{ax.get_label() or 'ax'}"
            if ln.get_linestyle() not in ("None", "", " ") and ln.get_linewidth() > 0:
                p = _ornekle(xy)
                if ln.get_clip_on():
                    p = p[(p[:, 0] >= kutu.x0) & (p[:, 0] <= kutu.x1) & (p[:, 1] >= kutu.y0) & (p[:, 1] <= kutu.y1)]
                out.append((ad, p, ln.get_linewidth() * olcek / 2))
            if ln.get_marker() not in (None, "None", "", " ") and ln.get_markersize() > 0:
                p = xy[np.all(np.isfinite(xy), axis=1)]
                if ln.get_clip_on():
                    p = p[(p[:, 0] >= kutu.x0) & (p[:, 0] <= kutu.x1) & (p[:, 1] >= kutu.y0) & (p[:, 1] <= kutu.y1)]
                out.append((ad, p, ln.get_markersize() * olcek / 2))
        for c in ax.collections:
            if not isinstance(c, mpl.collections.PathCollection) or not c.get_visible() or c.get_gid() == "cakisma_muaf":
                continue
            ofs = c.get_offsets()
            if not len(ofs):
                continue
            p = c.get_offset_transform().transform(np.asarray(ofs, float))
            boy = c.get_sizes()
            r = float(np.sqrt(np.max(boy)) * olcek / 2) if len(boy) else 0.0
            if c.get_clip_on():
                p = p[(p[:, 0] >= kutu.x0) & (p[:, 0] <= kutu.x1) & (p[:, 1] >= kutu.y0) & (p[:, 1] <= kutu.y1)]
            out.append((f"{id(ax)}:scatter@{ax.get_label() or 'ax'}", p, r))
    return out


DENETIM = []


def punto_denetle(fig, ad):
    puntolar = [t.get_fontsize() for t in fig.findobj(mpl.text.Text) if t.get_visible() and t.get_text().strip()]
    kucuk = sorted({round(p, 2) for p in puntolar if p < EN_KUCUK_PUNTO - 1e-9})
    if kucuk:
        raise ValueError(f"{ad}: {EN_KUCUK_PUNTO} pt altında yazı var: {kucuk}")
    return min(puntolar)


def pdf_fontlari(yol):
    ham = Path(yol).read_bytes()
    return sorted({re.sub(rb"^[A-Z]{6}\+", b"", m).decode("latin-1") for m in re.findall(rb"/BaseFont\s*/([^\s/<>\[\]()]+)", ham)})


def kaydet(fig, ad, ek=False, klasor=None, yalniz_png=False):
    cakisma_denetle(fig, ad)
    en_kucuk = punto_denetle(fig, ad)
    klasor = klasor or (FIG_EK if ek else FIG)
    klasor.mkdir(parents=True, exist_ok=True)
    meta_png = {"Software": None}
    fig.savefig(klasor / f"{ad}.png", dpi=600, metadata=meta_png)
    if yalniz_png:
        plt.close(fig)
        return [klasor / f"{ad}.png"]
    fig.savefig(klasor / f"{ad}.pdf", dpi=600, metadata={"Creator": None, "Producer": None, "CreationDate": None})
    fontlar = pdf_fontlari(klasor / f"{ad}.pdf")
    yabanci = [f for f in fontlar if not f.startswith(FONT_DOSYA)]
    if yabanci:
        raise RuntimeError(f"{ad}.pdf içinde {YAZI_TIPI} dışı gömülü font: {yabanci}")
    DENETIM.append({"figur": ad, "pdf_gomulu_fontlar": "; ".join(fontlar), "en_kucuk_punto": round(en_kucuk, 2),
                    "genislik_cm": round(fig.get_figwidth() * 2.54, 2), "yukseklik_cm": round(fig.get_figheight() * 2.54, 2)})
    tampon = io.BytesIO()
    fig.savefig(tampon, format="png", dpi=600, metadata=meta_png)
    tampon.seek(0)
    Image.open(tampon).convert("RGB").save(klasor / f"{ad}.tiff", compression="tiff_lzw", dpi=(600, 600))
    plt.close(fig)
    return [klasor / f"{ad}.{u}" for u in ("png", "pdf", "tiff")]
