# Working papers

[Read the manuscript](reader/manuscript.md) · [Read the supplement](reader/supplement.md)

| Current JPR document | Read | Source |
| --- | --- | --- |
| Manuscript | [PDF](full_paper_short_submission_JPR_R-R.pdf) | [R&R manuscript](full_paper_short_submission_JPR_R%26R.qmd) |
| Supplement | [PDF](appendix_short.pdf) | [Short supplement](appendix_short.qmd) |

The [title page](titlepage_jpr.qmd) and its [PDF](titlepage_jpr.pdf) are separate from the anonymized paper. The other manuscript variants in this directory are earlier drafts. The [August submission](../Submissions/4.%20JPR/) is the comparison copy. The current revision uses [references.bib](references.bib) and the [shared change-point models](../code/change_point_models.R).

## Build the current pair

Use Quarto, R with the packages loaded in both setup chunks, and a LaTeX installation with LuaLaTeX. From the repository root, run each render in sequence. They share a local output directory.

```sh
export RAI_LATEST_CSV="$PWD/data/rai_latest.csv"
quarto render 'writing/full_paper_short_submission_JPR_R&R.qmd' --to pdf
quarto render writing/appendix_short.qmd --to pdf
```

Quarto writes the manuscript PDF with `R-R` in its filename. The source uses `R&R`. Setting the data path above prevents an older local file in `writing/output/` from taking precedence. The generated intermediate figures and data stay in that directory. The [data refresh script](../code/refresh_rai_from_mlp_intro.R) requires separate pipeline inputs and is unnecessary for this build.

PDFs and images on the current branch are regular Git files. Earlier commits may require Git LFS. Use the [current download links](../README.md) if a browser preview stalls.


## Update the page readers

After rendering the papers, run `python3 code/build_github_reader.py` from the repository root with pypdf, pypdfium2 and Pillow installed. The script replaces generated page images and indexes under `writing/reader/`. Commit them with the PDFs. To rebuild the separate author page, run `quarto render writing/titlepage_jpr.qmd --to pdf`.
