# Forecasting Firm-Level Credit Demand

Can survey and text-based sentiment improve one-year-ahead forecasts of firms' borrowing? This project tests that question on **1,745,766 firm-year observations from 285,321 German firms (2010–2023)**, using R, LightGBM, random forest and a sentiment index built from Bundesbank Monthly Reports.

The setting is NRW.BANK, which needs an early indicator of credit demand to plan its financing programmes. It was my project for *Machine Learning for Economists* (Prof. Zimmermann), M.Sc. Economics, University of Cologne, August 2026.

**Read more:** [executive summary](EXECUTIVE_SUMMARY.md) · [original two-page PDF](docs/Executive%20Summary_Makhmudov_M.pdf) · [slides](docs/Deep_dive_Makhmudov_M.pdf)

## Key findings

1. **Firm data carries the signal.** The best model, a random forest on balance-sheet and survey data, reaches an out-of-time R² of 5.41%. Survey data alone reaches 0.72% and text alone 0.68%.
2. **Text can stand in for survey data, but adds nothing to it.** December report tone correlates 0.813 with the ifo business climate. Adding text to firm and survey data lowers R² from 4.98% to 4.76% (LightGBM).
3. **Survey data matters most for indebted firms.** It adds 2.13 percentage points of R² for the most indebted fifth of firms, and slightly hurts the three least indebted fifths.
4. **The model is useful for ranking, not for point forecasts.** Debt shrank by 21.1% in the bottom predicted decile and grew by 7.4% in the top one.

![Out-of-time R² by model and feature set](figures/model_comparison.svg)

## Why the R² is low

Only **0.89%** of the variation in credit growth is between years. The other 99.11% is between firms within the same year. A survey index or a text score has one value per year for every firm, so on its own it cannot explain more than that 0.89%, whichever algorithm is used. It can only do more by interacting with firm characteristics, which is why the project tests sector confidence × leverage.

The test years, 2020–2023, also cover the pandemic and the energy shock. On the calmer validation years, 2017–2019, the same models reach 8.5–9.9%.

![Realised debt growth by predicted decile](figures/decile_ranking.svg)

Much of the ranking reflects mean reversion: median debt-to-assets falls from 73% in the bottom decile to 16% in the top one. Heavily indebted firms pay down debt, and firms with room to borrow do so.

## Data

| Source | Content | Coverage |
|---|---|---|
| BvD Amadeus | Unconsolidated December balance sheets of German firms | 1,745,766 firm-years |
| Business and consumer surveys (ifo, European Commission) | Monthly confidence indicators | Monthly, December value used |
| Bundesbank Monthly Reports | Text scored with the Loughran-McDonald financial dictionary | 176 of 180 reports, 2009–2023 |

The target is next-year growth in non-current liabilities, a proxy for credit demand, trimmed to |growth| < 1.

**The firm and survey data are not in this repository.** The firm panel comes from a licensed database. The Bundesbank reports are public, and script 00 downloads them.

## Method

- **Time-based split:** trained on 2010–2019 (1.1 million observations), tested on 2020–2023 (632,000 observations).
- **Tuning:** LightGBM uses three rolling-origin folds, so it is always validated on a later year than it was trained on. The random forest runs with fixed settings.
- **Feature blocks:** firm, survey and text data are tested separately and in combination, so each source's contribution is visible.
- **Scaling error:** 29.7% of firms report implausibly large assets per employee. The error is constant within a firm, so ratios cancel it out and no rows had to be dropped.
- **No look-ahead:** lagged features are used only when the previous filing is exactly one year older, and a variable that revealed future firm survival was removed.
- **Text cleaning:** statistical tables, about two-thirds of each report, are filtered out by digit density.

## Repository structure

| File | Purpose |
|---|---|
| [`R/00_get_bundesbank_reports.R`](R/00_get_bundesbank_reports.R) | Scrapes the Bundesbank Monthly Report archive |
| [`R/01_prepare_data.R`](R/01_prepare_data.R) | Cleans the firm data, builds features, merges the survey data |
| [`R/02_sentiment.R`](R/02_sentiment.R) | Turns the reports into sentiment indicators and compares them with ifo |
| [`R/03A_lightgbm.R`](R/03A_lightgbm.R) | Tunes and trains LightGBM, plus Ridge and Lasso benchmarks |
| [`R/03B_random_forest.R`](R/03B_random_forest.R) | Trains the random forest, with results by decile, leverage and size |
| [`R/04_results_figures.R`](R/04_results_figures.R) | Compares all models and identifies the best one |
| [`R/05_industry_specific.R`](R/05_industry_specific.R) | Tests separate models per sector against one general model |

The neural network, the firm-age interaction and other exploratory runs are reported in the results, but their scripts are not included.

## How to run

1. Put `A_FirmData.csv` and `B_MacroConfidenceData.csv` in the project root.
2. Install the packages:

```r
install.packages(c("data.table", "lightgbm", "glmnet", "ranger", "rvest", "stringr",
                   "pdftools", "tidytext", "textdata", "dplyr"))
```

3. From the project root, run the scripts in order:

```bash
Rscript R/00_get_bundesbank_reports.R
Rscript R/01_prepare_data.R
Rscript R/02_sentiment.R          # 3-4 minutes
Rscript R/03A_lightgbm.R          # 6-8 minutes
Rscript R/03B_random_forest.R     # 25-30 minutes
Rscript R/04_results_figures.R
Rscript R/05_industry_specific.R
```

The order matters: each script builds on files saved by the earlier ones. On first use, `textdata` asks you to accept the download of the Loughran-McDonald dictionary, so run `tidytext::get_sentiments("loughran")` once in an interactive R session before script 02.

## Limitations

- Growth in long-term debt measures completed borrowing, not demand. A firm that was refused credit looks the same as one that never applied.
- The data has no firm location, ownership structure or loan application records, so NRW cannot be analysed separately.
- The test window is a crisis period, so the model should be retrained every year.

## Author

**Muzaffarbek Makhmudov**, M.Sc. Economics (Data Analytics), University of Cologne
