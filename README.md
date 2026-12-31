# Foreign Influence by Authoritarian Governments
### Introducing New Data and Evidence

The Resurgent Authoritarian Influence (RAI) dataset measures news coverage associated with China and Russia across 66 countries, January 2012 through August 2025. Several stories can describe the same action. A story can also mention an actor as the recipient of an action.

## Current JPR revision

**[Read the manuscript on GitHub](writing/reader/manuscript.md)** · **[Read the supplement on GitHub](writing/reader/supplement.md)**

These readers display each page as an image with a linked contents list. Use the PDFs below to search, copy text or print. This is the full working draft for coauthor review.

| Document | Preview | Download | Edit |
| --- | --- | --- | --- |
| Manuscript | [View PDF](writing/full_paper_short_submission_JPR_R-R.pdf) | [Full paper](https://raw.githubusercontent.com/ML4PDevLab/RAI-Paper/main/writing/full_paper_short_submission_JPR_R-R.pdf) | [Quarto source](writing/full_paper_short_submission_JPR_R%26R.qmd) |
| Supplement | [View PDF](writing/appendix_short.pdf) | [Full supplement](https://raw.githubusercontent.com/ML4PDevLab/RAI-Paper/main/writing/appendix_short.pdf) | [Quarto source](writing/appendix_short.qmd) |

[Methods and validation checks](Submissions/4.%20JPR/R%26R/README.md) · [Data](data/rai_latest.csv) · [Variable definitions](data/rai_vars.csv) · [Writing guide](writing/README.md)

## August 2026 submission

Use this pair when comparing the revision to the submitted paper. These files preserve the submitted versions.

[Submitted manuscript](Submissions/4.%20JPR/full_paper_short_submission_jpr.pdf) · [Submitted supplement](Submissions/4.%20JPR/appendix_short.pdf)

## Replication materials

- [Country and actor assignment](Submissions/4.%20JPR/R%26R/allocation/Methods%20and%20evidence.md) explains how location and actor filters overlap. The outlet-only sensitivity check uses a later reconstruction of domestic sources.
- [Category classifier](Submissions/4.%20JPR/R%26R/classifier/Classifier%20methods%20and%20evidence.md) documents the internal evaluation and the language comparisons.
- [Historical qualitative checks](code/validation/changepoint_gpt/) include the original prompts, summaries and human signal codes. The qualitative exercise and the current change-point analysis use different sets of cases.
- [Country regressions](Submissions/4.%20JPR/R%26R/regression/README.md) reproduce submitted Table 2 (now Table 3) and examine the effect of omitting one country at a time.
- [Trade and alignment inputs](code/push_factors/) include earlier scripts. Some require the external [UN voting data](https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/LEJUQZ).
