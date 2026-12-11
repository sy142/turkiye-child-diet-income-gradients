# Household income, maternal education and food-group consumption among children in Türkiye

Archived on Zenodo: https://doi.org/10.5281/zenodo.24437290

Analysis code and aggregated outputs for a secondary analysis of the Türkiye Child Survey 2022 (Turkish Statistical Institute, TurkStat). The study estimates income gradients in caregiver-reported daily consumption of nine food groups among 14,347 children aged 7 months to 17 years, examines how the gradients differ by maternal education and age, and asks how well household income identifies individual children with infrequent consumption.

This repository contains no microdata and no row-level data.

## Authors

- Salim Yılmaz, Acibadem Mehmet Ali Aydinlar University, Istanbul, Türkiye
- Ahmet Murat Günal, Haliç University, Istanbul, Türkiye

## Data

The microdata of the Türkiye Child Survey 2022 are not publicly available because of the confidentiality provisions of Statistical Law No. 5429. Researchers may apply for access through TurkStat's official microdata procedures.

To rerun the analysis, place the files received from TurkStat as follows (the `data_raw` folder is not part of this repository):

```
data_raw/TCA_veriler/TCA_Fert_0-17_Mikroveri.csv
data_raw/TCA_veriler/TCA_Hane_Mikroveri.csv
data_raw/TCA_veriler/TCA_Fertliste_Mikroveri.csv
data_raw/kayitdeseni/        record layout spreadsheets
```

Source of the data: Turkish Statistical Institute, Türkiye Child Survey 2022 microdata set.

## Contents

```
Codes/
  analiz.R            single entry script (R): data preparation, models, tables, numbers
  adimlar/            numbered steps sourced by analiz.R (00 to 11)
  maihda.R            Bayesian multilevel models (brms, CmdStan); called by analiz.R
  simulasyon.R        plasmode simulation of income measurement; called by analiz.R
  figurler.py         figures (Python, Matplotlib)
  figur_stili.py      figure style: fonts, colors, sizes
  etiketler.json      labels used in figures
  fonts/              fonts used in the figures, with their licenses
  renk_haritalari/    color maps used in the figures, with their license
  renv.lock           R package versions
  temiz_kosu.sh       full clean rerun: archives caches, runs every stage, compares numbers
Results/
  Table1, Table2 (csv and docx)
  Supplementary/TableS1 ... TableS17 (csv and docx)
  Supplementary/ek_veri_yayin/   supplementary data files; index.csv describes each file
  tablolar_tumu.xlsx  all tables in one workbook
  sayilar.json        every reported number, machine readable
  sessionInfo.txt, python_ortam.txt, paket_atiflari.txt   software environment and package citations
Figures/
  Figure1 ... Figure4 (png at 600 dpi, pdf)
  Supplementary/FigureS1 ... FigureS4 (png, pdf)
  figur_altyazilari.md   figure captions
```

## How to run

1. Install R 4.6.1 and restore the package versions: `renv::restore(lockfile = "Codes/renv.lock")`. The multilevel models need CmdStan 2.40.0, installed through `cmdstanr`.
2. Place the microdata under `data_raw/` as described above.
3. From the repository root, run `Rscript Codes/analiz.R`. The script reads the microdata, builds the variables, fits every model and writes the tables and `Results/sayilar.json`. Derived data and caches are written to `R_Data ve Python Data/`, which is created on the first run and is not part of this repository.
4. Run `python Codes/figurler.py` (Python 3.13, Matplotlib 3.10) to draw the figures from the aggregated figure data written in step 3.

The full run is long: it includes a household-cluster bootstrap with 2000 replicates, Bayesian multilevel models and a simulation. Intermediate results are cached, so completed heavy stages are not repeated when the script is run again. `Codes/temiz_kosu.sh` repeats the whole analysis from an empty cache.

Random seeds are fixed in the code.

## Machine-readable results

Each key in `Results/sayilar.json` holds one reported quantity:

| Field | Meaning |
|---|---|
| `deger` | value |
| `aralik` | interval, lower and upper limit |
| `aralik_turu` | interval type: `bootstrap` (95% percentile confidence interval) or `credible` (95% credible interval) |
| `agirlikli` | `true` if the quantity uses the survey weights |
| `aciklama` | description, source file and units |

Key prefixes follow the stages of the analysis: `orn` sample, `p1` to `p4` main analyses, `duy` sensitivity analyses, `kapi` data checks, `r2_desen` daily consumption patterns of fruit or vegetables and discretionary foods (Table S17).

## Names used in the code

File, variable and key names are in Turkish.

| Name | Meaning | Name | Meaning |
|---|---|---|---|
| adimlar | steps | et | meat, poultry or fish |
| okuma | reading the data | sut | dairy |
| degiskenler | variables | meyve | fruit |
| dogrulama | validation | sebze | vegetables |
| gradyan | gradient | baklagil | legumes |
| esitsizlik | inequality | tahil | grain staples |
| hedefleme | targeting | tatli | sweets |
| senaryo | scenario | atistirmalik | salty snacks |
| duyarlilik | sensitivity | icecek | sugar-sweetened beverages |
| tablolar | tables | gelir | income |
| sayilar | numbers | egitim | education |
| figurler | figures | hane | household |
| ortam | environment | cocuk | child |
| tabaka | stratum | temiz kosu | clean run |
| desen | pattern | keyfi | discretionary |

## Release notes, v1.1.0

- Labels are uniform in all tables and figures: `once a week or less`, `less than daily`, `7–23 months` and `assistance in the previous 12 months`.
- New Table 2 summarizes the five hypotheses, their primary tests and their outcomes (`Codes/adimlar/10d_tablo2.R`).
- New Table S17 reports daily consumption patterns of fruit or vegetables and discretionary foods by income quintile (`Codes/adimlar/06b_desen.R`). This analysis is post hoc.
- Panel C of Table S1 shows children younger than 7 months in a separate column.
- Figures are renumbered: the former Figure 3a is Figure S1, the former Figure 5 is Figure S2, and the former Figures S1 and S2 are Figures S3 and S4. Figure 3 has two panels.
- Table 2 shows confidence intervals for the H2 percentiles; Table S17 shows the count for a cell with a share of zero.
- No estimate published in v1.0.0 changed.

## Release notes, v1.0.0

The code is the code that produced the archived outputs. Three changes that do not affect any computation were made for the public release: the prefix of the optional environment variables is `TCA2022_`, the script checks for `README.md` to confirm that it is run from the repository root, and the microdata are read from `data_raw/`.

## Disclosure control

All outputs are aggregated. Estimates for cells with fewer than 20 children are withheld.

## Licenses

- Code: MIT License (see `LICENSE`).
- Tables, figures and other outputs: Creative Commons Attribution 4.0 International (CC BY 4.0).
- Fonts in `Codes/fonts/`: SIL Open Font License 1.1 (license files in the same folder).
- Color maps in `Codes/renk_haritalari/`: Scientific colour maps by Fabio Crameri, MIT License (license file in the same folder).
