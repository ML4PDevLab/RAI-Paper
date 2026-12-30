# Domestic outlets in three additional appendix rows

The dated national exports reproduce every released raw count and rate for Costa Rica (December 7, 2025), Panama (December 16, 2025), and the Solomon Islands (December 16, 2025). Each check covers all 164 months, all 21 substantive categories, and the China, Russia, and combined series. Each country also matches on all 492 available national denominator checks. The November 15 date applies specifically to Mexico.

We ran the accompanying `source_counts.py` for each country with all combined source files from the same run. A domestic outlet appears in the evidence CSV when the frozen November 2026 local-source registry identifies its home country and its same-run count is the sole positive contribution to at least one exact published category-month count. The CSV records how often each outlet meets that criterion, one concrete example, and file checksums. The underlying source counts are unweighted. These facts establish outlet participation without assuming that all raw totals equal the weighted national series.

| Country | Domestic domains verified in the release |
|---|---|
| Costa Rica | diarioextra.com, larepublica.net, news.co.cr, ticotimes.net |
| Panama | critica.com.pa, elsiglo.com.pa, newsroompanama.com, panamaamerica.com.pa |
| Solomon Islands | sibconline.com.sb, solomonstarnews.com, solomontimes.com |

The later registry also lists delfino.cr and semanariouniversidad.com for Costa Rica, and theislandsun.com.sb for the Solomon Islands. These domains lack combined source files in the corresponding matched run and are excluded from this historical roster.

The archived inputs are under `ML for Peace/Counts_RAI_New/Final_Aggregated/[country]/[run]` and `ML for Peace/Counts_RAI_New/Raw_By_Source/[country]/[run]/Combined`. Use the run strings in `other_release_domestic_outlets.csv` and the ISO codes CRI, PAN and SLB with the Mexico comparison script. The checked-in manuscript panel and its rendered-source copy have the same SHA-256 digest.
