# JPR revision materials

[Manuscript reader](../../../writing/reader/manuscript.md) · [Supplement reader](../../../writing/reader/supplement.md)

[Current manuscript](../../../writing/full_paper_short_submission_JPR_R-R.pdf) · [Current supplement](../../../writing/appendix_short.pdf) · [Original manuscript](../full_paper_short_submission_jpr.pdf) · [Original supplement](../appendix_short.pdf)

| Question | Evidence | Scope |
| --- | --- | --- |
| Which actor appears in the article? | [Keyword checks](keywords/README.md) and [dual matches](allocation/actor_overlap_sensitivity.csv) | Actor flags can overlap. A name alone cannot identify who initiated an action. |
| Which country receives the assignment? | [Methods](allocation/Methods%20and%20evidence.md), [monthly figure](allocation/outlet_home_sensitivity.png) and [counts](allocation/outlet_home_monthly_counts.csv) | Domestic-source reconstruction. The monthly counts test the outlet fallback before normalization. |
| How well does the classifier perform? | [Evaluation design](classifier/Classifier%20methods%20and%20evidence.md) and [subgroup results](classifier/language_performance.csv) | The same evaluation set informed model selection. |
| Which sources contributed in Mexico? | [Outlet checks](mexico/README.md) and [monthly comparisons](mexico/monthly_source_checks.csv) | Distinguishes coverage from event surge flags. |
| How sensitive are the country results? | [Submitted Table 2, now Table 3](regression/README.md) and [estimates](regression/table2_sensitivity.csv) | Each country is omitted in turn. |
| How were surges checked? | [Flag reconstruction](surge-audits/Winsorization.md), [article judgments](surge-audits/march_review.csv) and [summary audit](../../../code/validation/changepoint_gpt/preinvasion_audit.R) | The historical surge and GPT checks use different samples and units. |

[Geographic scoring instructions](allocation/Scoring%20the%20blind%20location%20audit.md) explain how to process completed judgments. Blank responses do not count as either correct or incorrect.
