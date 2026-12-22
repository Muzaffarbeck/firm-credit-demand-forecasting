# Executive Summary

**Forecasting Firm-Level Credit Demand** · Muzaffarbek Makhmudov · August 2026

NRW.BANK needs an early indicator of credit demand to plan its financing programmes. This study forecasts one-year-ahead growth in non-current liabilities for 285,321 German firms, combining balance-sheet data, business surveys and a sentiment index built from Bundesbank Monthly Reports.

**Conclusion:** use firm data to decide which firms to approach, and survey indicators to judge the overall level of demand. Text sentiment is a workable substitute where survey data is missing, not an additional source of information.

## 1. Can text-based sentiment improve forecasts?

Barely, and not once survey data is available.

| Features (LightGBM) | R² (%) |
|---|---:|
| Text only | 0.68 |
| Survey only | 0.72 |
| Firm | 4.85 |
| Firm + text | 4.97 |
| Firm + survey | 4.98 |
| Firm + survey + text | 4.76 |

Text adds 0.12 percentage points to firm data alone, but costs 0.22 points once survey data is included. The two sources overlap: December report tone correlates 0.813 with the ifo business climate.

## 2. Does predictive value vary across firms?

Yes, mainly by how indebted the firm already is.

![Gain from survey data by leverage quintile](figures/leverage_gain.svg)

- **Leverage:** survey data adds 2.13 points of R² for the most indebted fifth of firms and 0.48 for the next fifth. For the other three it lowers accuracy. This fits the economics, since firms with little debt have less reason to react to credit conditions.
- **Size:** there is no comparable pattern. Gains are between 0.1 and 0.7 points for four of the five size groups, and the largest firms lose 0.44. The leverage effect is therefore unlikely to be a size effect in disguise.
- **Age:** interacting sentiment with firm age lowers R² from 5.30% to 4.92%.
- **Sector:** R² ranges from 8.1% in utilities to 0.1% in retail, which was hit hard by the pandemic. A separate model per sector clearly helps only utilities (+3.1 points).

## 3. All models

Test years 2020–2023. The benchmark predicts the historical average for every firm.

| Features | Model | RMSE | R² (%) |
|---|---|---:|---:|
| **Firm + survey** | **Random forest** | **0.3675** | **5.41** |
| Firm + sector confidence × leverage | LightGBM | 0.3677 | 5.30 |
| Firm + sector confidence × leverage | Random forest | 0.3677 | 5.26 |
| Firm + survey | LightGBM | 0.3683 | 4.98 |
| Firm | LightGBM | 0.3686 | 4.85 |
| Firm + survey + text | LightGBM | 0.3688 | 4.76 |
| All | Ridge | 0.3717 | 3.21 |
| All | Lasso | 0.3751 | 1.45 |
| – | Neural network | – | 1.07 |
| Survey | LightGBM | 0.3765 | 0.72 |
| Text | LightGBM | 0.3766 | 0.68 |
| None | Historical average | 0.3779 | 0.00 |

The two tree-based methods end up within about 0.1 points of each other, which suggests the limit lies in the data rather than in the choice of model.

## 4. What the bank can use

The model does not predict exact amounts, but it ranks firms consistently. Sorted into ten groups by predicted growth, the bottom group reduced its debt by 21.1% and the top group increased it by 7.4%, a spread of 28.6 points before rounding.

![Realised debt growth by predicted decile](figures/decile_ranking.svg)

## Recommendations

1. **Target with firm data.** Use the ranking to decide which firms to approach.
2. **Watch survey indicators most closely for highly indebted firms**, where they carry predictive content.
3. **Trust the ranking more in some sectors than others.** It is stronger for utilities, health, holdings and manufacturing, and weak for retail and hospitality.
4. **Invest in richer firm-level data**, such as location, loan applications and rejections. Another national indicator would face the same 0.89% limit.
5. **Retrain every year** to account for shocks such as the pandemic and the energy crisis.

Data preparation, validation and limitations are covered in the [README](README.md) and the [original PDF](docs/Executive%20Summary_Makhmudov_M.pdf).
