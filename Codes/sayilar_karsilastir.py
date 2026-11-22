import argparse
import json
import math
import re
import sys
from collections import defaultdict

HARIC = ("sure", "dakika", "olusturma", "model_sureleri", "adim_sureleri")
MAIHDA_ONEK = re.compile(r"^(p3_maihda|duy_13)")


def duzlestir(nesne, yol="", cikti=None):
    if cikti is None:
        cikti = {}
    if isinstance(nesne, dict):
        for k, v in nesne.items():
            duzlestir(v, f"{yol}/{k}" if yol else k, cikti)
    elif isinstance(nesne, list):
        for i, v in enumerate(nesne):
            duzlestir(v, f"{yol}[{i}]", cikti)
    else:
        cikti[yol] = nesne
    return cikti


def anahtar(alan):
    return alan.split("/")[0]


def mutlak_tolerans(alan, eski, args):
    k = anahtar(alan)
    if not args.maihda or not MAIHDA_ONEK.search(k):
        return None
    if "auc" in k.lower():
        return 0.002
    return 0.005 if abs(eski) <= 1.5 else 0.5


def sayi(x):
    return isinstance(x, (int, float)) and not isinstance(x, bool)


def main():
    ap = argparse.ArgumentParser(description="sayilar.json karsilastirma: anahtar bazinda deger farki ve tolerans")
    ap.add_argument("eski")
    ap.add_argument("yeni")
    ap.add_argument("--goreli", type=float, default=1e-9, help="goreli tolerans (varsayilan 1e-9: birebir ayni beklenir)")
    ap.add_argument("--mutlak", type=float, default=1e-12, help="sifira yakin degerler icin mutlak tolerans")
    ap.add_argument("--maihda", action="store_true", help="farkli CmdStan ya da is parcacigi duzeni: p3_maihda_ ve duy_13_ anahtarlarinda Monte Carlo toleransi (VPC/PCV kesirlerde 0,005, yuzdelerde 0,5 puan; AUC 0,002)")
    ap.add_argument("--cikti", help="ayrintili raporun yazilacagi metin dosyasi")
    ap.add_argument("--en-cok", type=int, default=200, help="ekrana basilacak en cok satir (dosyada hepsi)")
    args = ap.parse_args()

    eski_j = json.load(open(args.eski, encoding="utf-8"))
    yeni_j = json.load(open(args.yeni, encoding="utf-8"))
    eski_a = {k for k in eski_j if not any(h in k for h in HARIC)}
    yeni_a = {k for k in yeni_j if not any(h in k for h in HARIC)}
    yalniz_eski = sorted(eski_a - yeni_a)
    yalniz_yeni = sorted(yeni_a - eski_a)
    eski = duzlestir({k: eski_j[k] for k in eski_a & yeni_a})
    yeni = duzlestir({k: yeni_j[k] for k in eski_a & yeni_a})

    farklar = []
    ozet = defaultdict(lambda: {"alan": 0, "ayni": 0, "tolerans_ici": 0, "disarida": 0})
    for alan in sorted(set(eski) | set(yeni)):
        onek = anahtar(alan).split("_")[0]
        o = ozet[onek]
        o["alan"] += 1
        a, b = eski.get(alan), yeni.get(alan)
        if a == b:
            o["ayni"] += 1
            continue
        if sayi(a) and sayi(b) and math.isfinite(a) and math.isfinite(b):
            fark = abs(a - b)
            goreli = fark / max(abs(a), abs(b))
            mt = mutlak_tolerans(alan, a, args)
            if (mt is not None and fark <= mt) or goreli <= args.goreli or fark <= args.mutlak:
                o["tolerans_ici"] += 1
                continue
            farklar.append((alan, a, b, fark, goreli, mt))
        else:
            farklar.append((alan, a, b, None, None, None))
        o["disarida"] += 1

    satirlar = [
        f"Eski: {args.eski}",
        f"Yeni: {args.yeni}",
        f"Anahtar: eski {len(eski_a)}, yeni {len(yeni_a)}, ortak {len(eski_a & yeni_a)}; yalniz eskide {len(yalniz_eski)}; yalniz yenide {len(yalniz_yeni)}",
        f"Tolerans: goreli {args.goreli:g}, mutlak {args.mutlak:g}" + ("; MAIHDA Monte Carlo toleransi acik" if args.maihda else ""),
        f"Tolerans disi alan: {len(farklar)}",
        "",
        "ONEK OZETI (alan = deger, aralik ucu, aralik turu, agirlik etiketi, aciklama)",
    ]
    for g, o in sorted(ozet.items()):
        satirlar.append(f"  {g:10s} alan {o['alan']:6d}  ayni {o['ayni']:6d}  tolerans ici {o['tolerans_ici']:5d}  disarida {o['disarida']:5d}")
    satirlar += ["", f"YALNIZ ESKIDE ({len(yalniz_eski)})"] + [f"  {k}" for k in yalniz_eski]
    satirlar += ["", f"YALNIZ YENIDE ({len(yalniz_yeni)})"] + [f"  {k}" for k in yalniz_yeni]
    satirlar += ["", f"TOLERANS DISI FARKLAR ({len(farklar)})"]
    for alan, a, b, fark, goreli, mt in sorted(farklar, key=lambda x: -(x[4] or math.inf)):
        if fark is None:
            satirlar.append(f"  {alan}: {a!r} -> {b!r}")
        else:
            satirlar.append(f"  {alan}: {a!r} -> {b!r}  |fark| {fark:.6g}  goreli {goreli:.3g}" + (f"  (mutlak tolerans {mt:g})" if mt is not None else ""))

    if args.cikti:
        with open(args.cikti, "w", encoding="utf-8") as f:
            f.write("\n".join(satirlar) + "\n")
    ekran = satirlar if len(satirlar) <= args.en_cok else satirlar[: args.en_cok] + [f"... ({len(satirlar) - args.en_cok} satir daha; --cikti ile tamami)"]
    sys.stdout.reconfigure(encoding="utf-8")
    print("\n".join(ekran))
    sys.exit(1 if (yalniz_eski or yalniz_yeni or farklar) else 0)


if __name__ == "__main__":
    main()
