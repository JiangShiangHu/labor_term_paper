# Flexible Work, Happier Families? The Effects of Work Flexibility on Family Conflict and Well-Being

Jiang-Shiang Hu, Po-Hsun Lai, Seng-Tong Sio, and Kuang-Lin Tung

This repository contains the manuscript and R code for a study of working from home, subjective well-being, and work–family conflict in Taiwan. We compare home workers with matched commuters in 2024 and examine changes within individuals across five survey waves from 2016 to 2024.

## Data access

The analysis uses the Panel Study of Family Dynamics (PSFD). The survey microdata are excluded from this repository. Visit Academia Sinica's [Survey Research Data Archive (SRDA)](https://srda.sinica.edu.tw/), search for 家庭動態調查 and each follow-up wave (RR2016, RR2018, RR2020, RR2022, RR2024), and follow the access instructions for each release. See the [2024 release notice](https://srda.sinica.edu.tw/news/5ab26ec4-4c56-45f0-9c1d-e85541c9de41). Use the files under the terms of your own authorization.

Place the SPSS files in the following locations relative to the repository root. The cross-sectional analyses need only the 2024 file. If a release has changed, check the variable definitions and update the input paths in the scripts.

```text
data/
  RR2016/RR2016_v201801_spss.sav
  RR2018/RR2018_v201907_spss.sav
  RR2020/psfd_rr2020_v202208_spss.sav
  RR2022/psfd_rr2022_v202403_spss.sav
  2024_data/psfd_rr2024_v202603_spss.sav
```

## Running the analysis

Use R 4.1 or later with Pandoc available to R Markdown. Open R in the repository root and install the dependencies once.

```r
install.packages(c("rmarkdown", "knitr", "haven", "dplyr", "tidyr", "fixest", "Hmisc"))
```

Render each notebook in a fresh R session from the repository root. The notebooks read the survey files directly, so you can run them independently.

```r
# 1. Descriptive statistics and correlations for 2024
rmarkdown::render("First_round/code/PSFD2024_descriptive.Rmd")

# 2. Cross-sectional regression and propensity score matching for 2024
rmarkdown::render("Second_round/second_round.Rmd")

# 3. Individual fixed effects and potential mechanisms, 2016–2024
rmarkdown::render("Second_round/fe_channel.Rmd")
```

The HTML reports appear beside the notebooks. The second-round notebooks also write tables and figures to `Second_round/table/`. Keep generated files local and check disclosure requirements before sharing results. For the earlier standalone analysis, run `Rscript First_round/code/psfd2024_descriptive.R` from the repository root.

## Manuscript and figures

[paper.tex](paper.tex) uses [references.bib](references.bib), [Table](Table/), and [Figure](Figure/). The manuscript includes prepared tables and figures. Rendering the notebooks does not automatically rebuild the LaTeX inputs.

[compare_figure.R](Second_round/compare_figure.R) is an optional plotting script. It expects `table/compare_all_methods.csv` relative to the `Second_round` working directory. The combined CSV and a script to assemble it are not included, so this plot cannot be regenerated directly from the repository alone.
