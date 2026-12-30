# R1’s winsorization question

## Where the adjustment enters

The project calculates ordinary reporting rates from event counts and all-news denominators. The RAI surge detector uses a separate transformation to decide which country–actor–event months to flag. For each complete input series it calculates ordinary z-scores. If any absolute z-score exceeds two, the program passes 0.10 to SciPy’s winsorization routine for **each tail**, otherwise it passes zero. The ceiling operation in the formula makes these the only two possibilities. Tied values at a boundary need not change. A missing input anywhere in a series propagates through the historical z-score calculation and switches the adjustment off.

For each focal month the detector uses up to 12 observations on either side. It computes the comparison statistics using the transformed series, retains the original focal value in its comparison and combines a conservative rule with the archived neural-network prediction (cutoff 0.5). The statistical parameters are 0.88 for the standard-deviation multiplier, 0.05 for the right-side linear decay, and 0.20 for the left-side exponential decay. The code then forces the three largest absolute original monthly values to be candidate peaks and applies a sequential neighbor rule. Finally, the paper’s minimum of three articles can be applied to the event count. Altering this minimum tests a different decision. The plotted reporting rates retain their original values, and the main paper’s pre-invasion `cpt.mean(..., method="BinSeg", Q=1)` calculation uses those rates without winsorization. [Archived detector](https://github.com/ML4PDevLab/MLP-data-intro/blob/5a8ed7df347b40adf5ab381faad51aa1ce807426/build_data/shock_detection/peak_detector.py) · [Archived RAI runner and flag merge](https://github.com/ML4PDevLab/MLP-data-intro/blob/5a8ed7df347b40adf5ab381faad51aa1ce807426/build_data/shock_detection/shock_detection.py)

## How many observations and flags change?

We matched all 681,912 normalized category rates through August 2025 to the frozen paper panel: 66 countries, 164 months, three actor series (China, Russia and their union) and 21 event categories. We used the archived detector’s entire available input for each series, including later months through November or December 2025, and scored only the paper’s dates. Re-fitting on an August-truncated input changes both the tail rule and the right-hand comparison window.

**The saved final event flags reproduce exactly in 65 countries.** Across these 65 countries, 662 of 4,095 series used the 10%-per-tail adjustment. It changed 8,446 of 671,580 inputs within the paper period (1.26%). The rest of the values were unchanged because the adjustment was disabled or the value already equaled or lay within the bounds. Most series contain a missing value after the paper’s period, which prevents the historical z-score trigger from firing.

| Actor series, 65 countries | Monthly inputs changed | Archived surge flags, ≥3 articles | Without winsorization, ≥3 articles | Flags lost | Flags gained | Archived surge flags, ≥4 articles |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| China | 2,956 | 5,040 | 4,576 | 464 (9.21%) | 0 | 3,596 |
| Russia | 2,223 | 4,465 | 4,164 | 301 (6.74%) | 0 | 3,417 |
| Combined | 3,267 | 7,650 | 7,038 | 612 (8.00%) | 0 | 5,909 |

Counts refer to flagged country–actor–event months. The union is a separate series with its own detection procedure. Its count cannot be added to the two actor-specific counts. Omitting winsorization retained 92.0% of Combined flags. Raising the article floor from three to four with the original transformation removed 1,741 of 7,650 Combined flags (22.76%). The effects on rare events and low-volume cases warrant explicit reporting. The 86 human-adjudicated surges are a different unit and selection. These totals do not estimate their validity.

## What happened to Mexico?

The upstream intermediate stores Mexico’s actor names as `China`, `Russia` and `Combined`. For the 65 other countries it stores lowercase names, which agree with the counts file. The original merge matched the actor keys case-sensitively, then filled unmatched flags with zero. In the final archive all 63 Mexican event series therefore show zero flags. Mexico’s monthly event counts and normalized rates still exist. Its event flags are recoverable by matching the intermediate with case-normalized keys. There are 355 China, 355 Russia and 403 Combined positive flags before the three-article floor through August 2025. With that floor the intermediate contains 118, 110 and 193 respectively. This identifies a specific error in the archived surge-flag product. It has no mechanical effect on the released reporting rates used for the map or the separate changepoint model. A rerun should preserve the original archive and label a corrected series.

After case-normalizing the upstream keys, the standard detector reproduces all 681,912 pre-merge event flags exactly. The corrected 66-country comparison with the three-article floor gives 5,158 China flags with winsorization and 4,661 without (497 lost, 9.64%). The corresponding Russia counts are 4,575 and 4,251 (324 lost, 7.08%). The Combined counts are 7,843 and 7,178 (665 lost, 8.48%). The uncapped detector adds zero flags in each of these comparisons. These counts include the recovered Mexican flags and differ from the final public archive.

Across all 66 countries, the documented transformation changes 9,394 of 681,912 event-series inputs in the paper window (1.38%). It is activated for 725 of 4,158 series. Of the other 3,433 series, 3,402 contain a missing normalized observation in the longer input history. An additional 31 never pass the absolute-z-score threshold. The six intermediate theme-surge columns are all missing and are filled with zeros in the final file. Restrict the archived ensemble comparison to the 21 event categories. Study theme reporting rates and the main paper’s theme-level changepoints use a separate computation.

## Reconstructing Mexican event flags

The export program produces a CSV containing one row per positive pre-merge detector flag for Mexico across the 21 event categories, January 2012 through August 2025. Each row supplies the actor series, month, release category, original count of articles classified into that category, and a 1/0 indicator for a count of at least three. The 9,219 omitted Mexican actor–month–event combinations had detector flag zero. No inference is made for months outside the stated period. China, Russia and Combined are separate series, so rows from different series can refer to overlapping articles. The export leaves the original archive intact.

To rebuild without a model runtime, place the two pinned archive CSVs in the same directory and run the following command from the R&R evidence directory. The [export helper](export_mexico_flags.py) verifies the archive fingerprints, the zeroed final flags, and the two sets of actor totals.

```sh
python3 surge-audits/export_mexico_flags.py --source /path/to/frozen_inputs --output /path/to/mexico_recovered_event_flags.csv
```

## Reproduction

The source is the frozen MLP-data-intro commit `5a8ed7df347b40adf5ab381faad51aa1ce807426`. The script checks the SHA-256 of every input, matches the 21 rates to the paper data, uses the published detector functions and original SavedModel, compares raw and screened flags to both archived stages, and outputs one compact row per country, actor and category. Only the winsorization selector is switched between the standard and uncapped runs. We used Python 3.11, NumPy 1.26.4, pandas 2.3.3, SciPy 1.17.1 and TensorFlow 2.16.2. [Released count panel and flags](https://github.com/ML4PDevLab/MLP-data-intro/blob/5a8ed7df347b40adf5ab381faad51aa1ce807426/data/final-counts/full-rai-data.csv) · [Pre-merge flags](https://github.com/ML4PDevLab/MLP-data-intro/blob/5a8ed7df347b40adf5ab381faad51aa1ce807426/data/final-counts/shock-rai-data.csv) · [Frozen SavedModel](https://github.com/ML4PDevLab/MLP-data-intro/tree/5a8ed7df347b40adf5ab381faad51aa1ce807426/build_data/shock_detection/content/model_version1)

Place `data/final-counts/full-rai-data.csv` and `shock-rai-data.csv` in the input directory alongside `peak_detector.py`, `shock_detection.py` and the `content/model_version1/` folder from `build_data/shock_detection/` at that commit. Run this from the R&R evidence directory, using a separate output path for a new replay.

```sh
python surge-audits/winsorization.py --source /path/to/frozen_inputs --output /path/to/replay.csv
```
