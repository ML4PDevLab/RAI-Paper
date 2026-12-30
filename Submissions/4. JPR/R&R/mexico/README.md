# Mexico's domestic news coverage

## Reconciliation with the paper

The zero shown for Mexico in the submitted supplementary source roster was a documentation error. We identified seven Mexican outlets that supplied positive article counts in the source files underlying the Mexico series. Each outlet was the only contributor to at least one event-category month for which its count exactly reproduces the published total. The outlets were Caribe Peninsular, El Sureste, Excélsior, El Heraldo de México, Milenio, Norte Digital and Proceso. Their archived files contain positive RAI counts in 157 of the 164 months from January 2012 through August 2025. We also replicated the country-level regressions after excluding Mexico. The two Diplomacy coefficients retained their signs and changed by less than 0.003.

## How the source files match the release

We compared dated Mexico exports with the paper's `data/rai_latest.csv` through its August 2025 analysis cutoff. The November 15, 2025 archive reproduced all 21 category counts and all 21 normalized rates in every month for each of the China, Russia and Combined series. All 492 actor-month denominators also match. This numerical reconciliation establishes the match to the Mexico series used in the paper. The nearest later archives we checked differ in one or more actor-months.

The corresponding Combined raw folder holds 33 outlet files. Seven match the Mexican domains in the frozen investigator source registry. In 595 positive category-months, only Mexican outlets supplied a positive raw count and those counts exactly reproduced the release. These cells account for 1,060 assignments over 151 months. All seven domains appear as the sole contributor to an exact matching cell. For example, Proceso alone supplied the one diplomatic-mediation item in February 2012, and Norte Digital alone supplied the one trade-agreement/exchange item in November 2022. These examples establish local participation early and late in the series.

| Domestic domain | Combined raw positive counts | Months with positive counts | Sole-source cells that match the release |
|---|---:|---:|---:|
| caribepeninsular.mx | 31 | 21 | 4 |
| elsureste.com.mx | 40 | 25 | 3 |
| excelsior.com.mx | 562 | 135 | 127 |
| heraldodemexico.com.mx | 438 | 86 | 69 |
| milenio.com | 823 | 100 | 110 |
| nortedigital.mx | 9 | 9 | 1 |
| proceso.com.mx | 469 | 136 | 115 |

The seven raw files contain 2,372 positive assignments. Summing all 33 raw files gives 4,417 assignments. The national release contains 4,441. Direct raw-source sums agree in 3,385 of the 3,444 Combined category-month cells. The other 59 cells differ, so these files cannot give an exact full-period domestic share of the release. During August 2021–January 2022, immediately before the invasion month, the Mexican outlets already recorded 74 positive assignments. The national Combined release contained 108. The absence of a qualifying Mexican theme surge in the country-level regressions is compatible with these positive article counts.

## Scope of the roster correction

The submitted `code/local_sources.R` helper had no entries for Mexico, Costa Rica, Panama or Solomon Islands. Both the domestic-source figure and the main-text source count call that helper. Across the 66 paper countries it supplied 326 country–source entries, comprising 325 distinct domains, with a median of five per country. Restoring the four country rosters adds 18 entries, giving 343 distinct domains and a median of five. The separate statement about the percentage of *all* articles from domestic outlets requires a corpus denominator by source type. The seven Mexican raw positive counts and the roster lengths do not supply it.

## Reproduction

Download the three November 15, 2025 `Mexico_{China,Russia,Combined}.csv` country files and the contents of the same date's `Raw_By_Source/Mexico/2025_11_15/Combined` directory. The investigator package dated November 17, 2026 contains `analyst/local_source_frame.json`, used to identify home outlets. The archived raw filenames and exact matching cells provide the independent check that these domains contributed. The script does not query the database.

```sh
python3 source_counts.py --national "/path/to/national/files" \
  --raw "/path/to/raw/Combined" --registry "/path/to/analyst/local_source_frame.json" \
  --out .
```

The script produces per-actor release checks, monthly Combined comparisons, the seven outlet totals and first sole-source examples, and SHA-256 hashes of the 36 archived input files. It only uses Python's standard library. The `--country`, `--iso3`, and `--out` options permit a separate check of another country with the same file formats.
