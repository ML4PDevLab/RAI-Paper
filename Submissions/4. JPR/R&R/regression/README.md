# Country-level regressions and the influence of individual countries

## Reproduction of the submitted Table 2 (revised Table 3)

We reproduced all six reported linear probability models and re-estimated each model after omitting each country in its estimation sample. The two diplomacy associations retained their signs across all 51 or 52 deletions. For distance from Western powers, the coefficient ranged from −0.392 to −0.157 (full sample −0.229). For distance from China, it ranged from 0.227 to 0.468 (full sample 0.324). Removing Mexico gave −0.227 and 0.325, respectively. The size and statistical precision of the associations depend on the countries included. The Western-distance coefficient crossed the 5% significance threshold in 16 of 51 deletions and the China-distance coefficient crossed it in 4 of 52. No importer or exporter coefficient was significant at 5% in any single-country deletion.

## How to read the table

The dependent variable is one when a country's pre-invasion reporting surge in the indicated theme received a substantive signal code in the same-corpus review. The comparison category includes country–themes with no qualifying row or a review coded `Nothing`. The 52-country trade file provides the model frame. Mexico appears in that file and has no surge-review row, so its three outcomes are zero. Zero here does not establish an absence of actual activity.

| Table column | Binary dependent variable | Predictors | Countries | Positive outcomes |
|---|---|---|---:|---:|
| 1 | Diplomacy reporting surge | West distance, Russia distance, Importer, Exporter | 51 | 9 |
| 2 | Diplomacy reporting surge | China distance | 52 | 9 |
| 3 | Hard Power reporting surge | West distance, Russia distance, Importer, Exporter | 51 | 5 |
| 4 | Hard Power reporting surge | China distance | 52 | 5 |
| 5 | Economic Power reporting surge | West distance, Russia distance, Importer, Exporter | 51 | 7 |
| 6 | Economic Power reporting surge | China distance | 52 | 7 |

All models include an intercept and use the original OLS standard errors. South Sudan is missing the Exporter indicator and therefore drops from the four-predictor models. The West distance averages distances to the USA, United Kingdom and France. The archived annual ideal-point file covers 2017–2020. The upstream script implements that interval with `year > 2016 & year < 2021`. The pre-invasion outcome pools August 2021 through January 2022 plus February 2022 rows marked `before invasion`. Among the five themes in the signal file, 29 rows come from August–January and 23 from February before the invasion. The three focal themes account for 45 of the 52 pre-invasion rows before merging to the model frame.

## Country sensitivity in the three focal associations

| Model and predictor | All countries, estimate (p) | Without Mexico, estimate (p) | Smallest to largest deletion estimate | Deletions with p < .05 |
|---|---|---|---|---:|
| Diplomacy, West distance | −0.229 (.045) | −0.227 (.049) | −0.392 without Hungary to −0.157 without Ukraine | 35/51 |
| Diplomacy, China distance | 0.324 (.024) | 0.325 (.025) | 0.227 without Ukraine to 0.468 without Hungary | 48/52 |
| Hard Power, Russia distance | −0.246 (.076) | −0.265 (.063) | −0.268 without Honduras to −0.178 without Colombia | 1/51 |

Removing Hungary strengthens the two diplomacy associations and removing Ukraine weakens them. Across single-country deletions, the Western-distance diplomacy p-value ranges from .004 to .225 and the China-distance diplomacy p-value ranges from .004 to .149. The deletion counts describe sensitivity to sample composition in these data. The refits share nearly all observations, and their significance decisions are highly dependent. The exercise evaluates the influence of individual estimation countries and does not resolve how coverage or the selection of 52 countries affects generalizability.

## Replication

From this directory run `Rscript table2_sensitivity.R`. It reads `code/validation/changepoint_gpt/event_summaries_gpt_summary.csv`, `data/strategic_countries.csv` and `data/un_ideal_points_avg.csv`. The included country-to-COW crosswalk uses the countrycode package's country-name mapping (version 1.9.0), with the original script's explicit Serbia code 345. Geographic distance enters none of the six printed models, so the distance package used for other specifications is unnecessary. [Countrycode source distribution](https://cran.r-project.org/src/contrib/countrycode_1.9.0.tar.gz)

The script checks all 21 printed coefficient/standard-error/significance cells, the six model Ns and the six adjusted R² values against `writing/figures/tp_full.tex` at the displayed precision. It produces `table2_sensitivity.csv` with the Mexico result and extrema for each term and `table2_all_refits.csv` with full-precision results for all six original models and 309 leave-one-country-out refits. Country-deletion p-values use the same conventional standard errors as the original table.
