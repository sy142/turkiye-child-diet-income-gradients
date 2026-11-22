#!/usr/bin/env bash
# Temiz yeniden calistirma (Rapor K30). Proje kokunden calisir; turetilmis dosyalari arsive tasir, butun hatti bastan kosar.
# Sira: (0) arsiv, (1) Asama 0-1 ve Perde I-III (01-06), (2) MAIHDA paralel (4 surec), (3) analiz.R (geri kalan her sey, S1 dahil),
# (4) figurler, (5) sayilar.json karsilastirmasi. Her adim kendi log dosyasina yazar; bir adim hata verirse betik durur.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
[ -f README.md ] || { echo "Proje koku bulunamadi: $(pwd)" >&2; exit 1; }
R="${R:-C:/Program Files/R/R-4.6.1/bin/Rscript.exe}"
PY="${PY:-python}"
ETIKET="${ETIKET:-20261117}"
ARS="R_Data ve Python Data/arsiv_temiz_oncesi_${ETIKET}"
LOGD="Results/log"
BASLANGIC="${BASLANGIC:-0}"
adim() { echo "[$(date '+%Y-%m-%d %H:%M:%S')] $*"; }

# BASLANGIC=3: adim 0-2 atlanir (arsiv, 01-06 ve MAIHDA onceki koşudan gecerli); analiz.R'den surdurulur.
if [ "$BASLANGIC" -lt 3 ]; then
# ---- (0) Arsiv: onbellek, turetilmis veri, Results ve Figures ciktilari. Elle tutulan uc dosya yerinde kalir.
adim "(0) arsiv: $ARS"
if [ -f "$ARS/TASINDI" ]; then
  echo "arsiv daha once tamamlandi; tasima atlandi"
else
  mkdir -p "$ARS/veri" "$ARS/Results/denetim" "$ARS/Figures/Supplementary"
  for f in onbellek figur_verileri tca2022_cocuk.rds tca2022_cocuk.parquet tca2022_hane.rds kodlar.csv olcut_degiskenleri.rds egitim_eksik_profil.csv eksiklik_tablosu_tam.csv; do
    if [ -e "R_Data ve Python Data/$f" ]; then mv "R_Data ve Python Data/$f" "$ARS/veri/"; fi
  done
  for f in Results/* Results/denetim/*; do
    case "$f" in
      Results/denetim|Results/strobe_akis.md|Results/degisken_tanimlari.csv|Results/denetim/figur_gorsel_denetim.csv) continue ;;
    esac
    if [ -e "$f" ]; then mv "$f" "$ARS/$f"; fi
  done
  for f in Figures/Figure*.png Figures/Figure*.pdf Figures/Figure*.tiff Figures/Supplementary/*; do
    if [ -e "$f" ]; then mv "$f" "$ARS/$f"; fi
  done
  if [ -e "R_Data ve Python Data/onbellek" ] || [ -e Results/sayilar.json ] || [ -e Results/Supplementary ]; then
    echo "HATA: tasimadan sonra eski cikti kaldi" >&2; exit 1
  fi
  date '+%Y-%m-%d %H:%M:%S' > "$ARS/TASINDI"
fi
mkdir -p "$LOGD" "Results/Supplementary" "Results/denetim"

# ---- (1) 01-06: okuma, degiskenler, kapi, Perde I bootstrap, yuzeyler, TUFE orani, esitsizlik ve karsilanabilirlik
adim "(1) 01-06"
{ "$R" -e 'source("Codes/adimlar/00_ortak.R"); sure_olc("okuma", source("Codes/adimlar/01_okuma.R")); sure_olc("değişkenler", source("Codes/adimlar/02_degiskenler.R")); sure_olc("doğrulama", source("Codes/adimlar/03_dogrulama.R")); sayilari_yaz(); source("Codes/adimlar/04_motor.R"); sure_olc("perde I gradyanlar", source("Codes/adimlar/05_gradyan.R")); sayilari_yaz(); sure_olc("yaş-gelir yüzeyleri", source("Codes/adimlar/05b_yuzey.R")); sure_olc("TÜFE oranı", source("Codes/adimlar/tufe_orani.R")); sure_olc("eşitsizlik ve karşılanabilirlik", source("Codes/adimlar/06_esitsizlik.R")); sayilari_yaz()'; } > "$LOGD/temiz_01_06.log" 2>&1

# ---- (2) MAIHDA: raporlanan duzen (TCA2022_ISPARCACIGI=1; 4 surec x 4 zincir)
export TCA2022_ISPARCACIGI=1
paralel() {
  local ad="$1"; shift
  local pids=() i=0
  for satir in "$@"; do
    i=$((i + 1))
    # shellcheck disable=SC2086
    "$R" Codes/maihda.R $satir > "$LOGD/temiz_maihda_${ad}_$i.txt" 2>&1 &
    pids+=("$!")
  done
  local hata=0
  for p in "${pids[@]}"; do wait "$p" || hata=1; done
  if [ "$hata" -ne 0 ]; then echo "MAIHDA $ad adimlarindan biri hata verdi; $LOGD/temiz_maihda_${ad}_*.txt" >&2; exit 1; fi
}
adim "(2a) MAIHDA derle ve onsel ongoru"
{ "$R" Codes/maihda.R derle; "$R" Codes/maihda.R oncel; } > "$LOGD/temiz_maihda_derle_oncel.txt" 2>&1
adim "(2b) MAIHDA ana, 4 paralel surec"
paralel ana "ana et,sebze,atistirmalik" "ana meyve,baklagil" "ana sut,tahil" "ana icecek,tatli"
adim "(2c) MAIHDA topla"
{ "$R" Codes/maihda.R topla; } > "$LOGD/temiz_maihda_topla.txt" 2>&1
adim "(2d) MAIHDA duyarlilik uyumlari ve genis onsel, 4 paralel surec"
paralel duy "duyarlilik_uydur et" "duyarlilik_uydur meyve" "duyarlilik_uydur icecek" "duyarlilik_onsel_b tatli,et"
adim "(2e) MAIHDA duyarlilik ozeti ve lme4"
{ "$R" Codes/maihda.R duyarlilik; "$R" Codes/maihda.R lme4; } > "$LOGD/temiz_maihda_duyarlilik_lme4.txt" 2>&1
adim "(2f) MAIHDA posterior predictive, 4 paralel surec"
paralel ppc "ppc et,sebze,atistirmalik 200" "ppc meyve,baklagil 200" "ppc sut,tahil 200" "ppc icecek,tatli 200"
{ "$R" Codes/maihda.R ppc_topla hepsi 200; } > "$LOGD/temiz_maihda_ppc_topla.txt" 2>&1
unset TCA2022_ISPARCACIGI
else
  adim "adim 0-2 atlandi (BASLANGIC=$BASLANGIC)"
fi

# Uyku onleyici: koşu surerken sistemin bosta uykuya gecmesini engeller (kullanicinin kapatma komutunu engellemez).
powershell.exe -NoProfile -Command "\$t = Add-Type -MemberDefinition '[DllImport(\"kernel32.dll\")] public static extern uint SetThreadExecutionState(uint esFlags);' -Name Uyanik -Namespace Tca2022Temiz -PassThru; while (\$true) { [void]\$t::SetThreadExecutionState([uint32]'0x80000001'); Start-Sleep -Seconds 50 }" > /dev/null 2>&1 &
UYANIK_PID=$!
trap 'kill "$UYANIK_PID" 2> /dev/null || true' EXIT

# ---- (3) analiz.R: 05-06 onbellekten, MAIHDA tani ve onsel_catisma, 07, 07b, 08, S1 (pilot ve ana), 09, 07b ozgulluk, 10a, 10, 10b, 10c, 11
adim "(3) analiz.R"
{ "$R" Codes/analiz.R; } > "$LOGD/temiz_analiz.log" 2>&1

# ---- (4) Figurler
adim "(4) figurler"
{ "$PY" -I Codes/figurler.py; } > "$LOGD/temiz_figurler.log" 2>&1

# ---- (5) sayilar.json karsilastirmasi (cikis kodu 1 beklenebilir: S1'in yeni D anahtarlari yalniz yenide)
adim "(5) sayilar.json karsilastirmasi"
set +e
"$PY" -I Codes/sayilar_karsilastir.py "$ARS/Results/sayilar.json" Results/sayilar.json --cikti "$LOGD/sayilar_karsilastirma.txt" > "$LOGD/temiz_karsilastirma_ozet.txt" 2>&1
echo "karsilastirma cikis kodu: $?" >> "$LOGD/temiz_karsilastirma_ozet.txt"
set -e
adim "temiz kosu bitti"
