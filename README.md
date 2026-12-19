# Beating the EURO STOXX 50 without taking more market risk

**A model that turns views on 50 stocks into risk-controlled portfolio weights, tested out of sample and challenged with statistical tests.**

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![Excel](https://img.shields.io/badge/Excel-217346?logo=microsoftexcel&logoColor=white)
![ANOVA](https://img.shields.io/badge/ANOVA-permutation%20test-555)
![Bootstrap](https://img.shields.io/badge/block%20bootstrap-VaR%20backtest-555)
![Risk](https://img.shields.io/badge/risk%20budgeting-tracking%20error%20%C2%B7%20CVaR-555)

| | |
|---|---|
| **Question** | Can a portfolio beat the index over one month without getting its edge from a higher beta, i.e. from betting on market direction? |
| **Method** | ANOVA to find where the edge lies → 5-step rule from views to weights → risk budget → out-of-sample test → tests of the model's assumptions |
| **Result** | **+1.04 points over the index** in 19 trading days (+0.04% vs −1.00%), Jensen's alpha **+0.98**, beta 0.96. Stock selection accounts for +0.99 points, beta for only +0.03. |
| **How robust** | A block bootstrap gives p = 0.07: the result is encouraging, but one month is not enough to rule out luck. |

![November 2026: portfolio vs index](output/grafici/novembre.png)

## What the project answers

### 1. Where is the edge? In the individual company, not in sector or country

An ANOVA repeated over **616 weeks** (2015-2026) regresses each stock's return minus the index on sector and country. Sector explains 26% of the differences between stocks and country 7%; together they reach 31%. The remaining **69% is explained by neither sector nor country**: it comes from the individual company and from style factors (size, value, momentum) that this analysis does not separate. This is why I looked for the edge in single-stock analysis rather than in sector allocation.

A permutation test rules out an artefact: with sector labels assigned at random, the mean R² never exceeds 10% in 500 shuffles, against the 26% observed (p = 0.002).

![ANOVA by sector and country](output/grafici/anova_settore_paese.png)

### 2. How does a view become a weight? Through one rule applied to every stock

Each stock has a conviction from −2 to +2, based on fundamental and technical analysis. A five-step rule turns it into a weight, so no weight is set by hand:

1. negative views and isolated neutral views are dropped, freeing 42.39 points of weight;
2. neutral stocks that move together with others (banks, aerospace, …) stay at index weight;
3. the freed weight goes to the positive views: `weight = index_weight × (1 + conviction × L/Σ)`;
4. no stock exceeds 10% of the portfolio;
5. a stock generating more than 15% of the active risk, or a group generating more than 20%, is moved back toward the index in small steps.

The R implementation reproduces steps 1–4 of the Excel model exactly. Step 5, originally applied by hand, is rewritten as an algorithm and lands within **0.19 points** of the actual weights.

![Active weights](output/grafici/pesi_attivi.png)

### 3. Is risk under control? Yes, every limit is checked by the code

| Limit | Portfolio value |
|---|---|
| Tracking error ≤ 5% | 2.34% ex ante (2.56% with Ledoit-Wolf covariance); 2.53% over 3 years; never above 5% in 702 rolling 3-month windows |
| Single-stock weight ≤ 10% | 8.86% (Allianz) |
| Single-stock share of active risk ≤ 15% | 14.4% (ASML); 11.5% with Ledoit-Wolf covariance |
| Correlated-group share of active risk ≤ 20% | 19.8% (banks) |
| Weighted MSCI ESG rating ≥ index | 6.17 vs 6.10 |

If a limit is breached, the script stops with an error (`stopifnot`). With 50 stocks and 106 trading days the sample covariance is noisy and tends to understate risk, so I also compute the tracking error with the Ledoit-Wolf shrinkage estimator: it rises by 0.2 points and stays far from the limit. Over 3 years beta explains only 6.5% of the variance of the active return: **the active return comes from stock selection, not from the market**.

![Shares of active risk](output/grafici/quote_rischio.png)

### 4. Was November skill or luck?

- **Against chance:** in 20,000 months simulated with no selection skill (block bootstrap on 3 years of active returns), an excess return of +1.04 points or more occurs in 6.8% of cases.
- **Beta or selection:** splitting each day into `(β − 1) × index` plus the rest, stock selection is positive both on down days (+0.44) and on up days (+0.55).
- **Attribution by stock:** the largest contributions come from Sanofi (+0.32), Allianz (+0.31) and the ASML underweight (+0.28); the largest costs from Siemens (−0.19), Santander (−0.18) and SAP (−0.17).

![Bootstrap](output/grafici/novembre_bootstrap.png)

<details>
<summary><b>Tests of the risk model's assumptions</b></summary>

| Test on the daily active return (3 years) | Result | Consequence |
|---|---|---|
| Jarque-Bera | p < 0.001, kurtosis 4.1 | fatter tails than the normal: tracking error alone is not enough, so I add historical CVaR (1.33 points per month) |
| Ljung-Box, 10 lags | p = 0.55 | no autocorrelation: scaling tracking error by √t is valid |
| Kupiec, rolling 95% historical VaR | 26 breaches in 514 days (5.1%), p = 0.95 | the VaR is well calibrated |

In the tail windows the index was rising 34 times out of 38: the portfolio's real risk is not a market crash but a sudden rally in the underweight stocks.

![VaR backtest](output/grafici/backtest_var.png)
</details>

## Limitations

- The 3-year measures apply **today's weights and constituents** to the past: they describe the portfolio, not a track record, and ignore stocks that left the index.
- The test covers 19 trading days, and p ≈ 0.07 does not rule out luck.
- A monitoring rule triggered on 20 Nov (Infineon) used data from the first half of the month. It is worth 0.13 points, so November is a consistency check rather than a fully independent test.
- The −2…+2 convictions come from qualitative fundamental analysis that the code cannot reproduce.
- The portfolio exceeds the UCITS 5/10/40 limit by 1.4 points; this was not a mandate constraint.
- The comparison with the index ignores transaction costs.

## Skills

Statistical inference (ANOVA, permutation tests, block bootstrap, Jarque-Bera, Ljung-Box, Kupiec) · risk modelling (tracking error, active risk decomposition, Ledoit-Wolf covariance, historical VaR and CVaR, backtesting) · CAPM and Jensen's alpha · performance attribution · constrained portfolio construction · R (ggplot2) · Excel models with visible formulas · reproducibility (single pipeline, versioned data and outputs)

## Structure and reproduction

```
data/          input data as CSV (extracted with data-raw/estrai_da_excel.R)
R/             01 ANOVA · 02 weighting rule · 03 risk · 04 November test · 05 risk-model tests
output/        tables (tabelle/) and charts (grafici/) produced by the scripts
docs/          Excel model with visible formulas
```

```bash
Rscript esegui_tutto.R      # about one minute; requires R ≥ 4.1 with ggplot2 and scales
```

Every number on this page is produced by the scripts and matches the Excel model. Code comments, output tables and the Excel model are in Italian.

**Excel and R.** The model was built in Excel ([`docs/modello_portafoglio.xlsx`](docs/modello_portafoglio.xlsx)) with visible formulas, so that anyone can check every weight cell by cell. R reproduces it from the data and adds what a spreadsheet cannot do: the week-by-week ANOVA, permutation tests, bootstrap and backtest.

**Data.** Adjusted daily prices from Yahoo Finance (9 Nov 2023 – 27 Nov 2026), index composition and weights from STOXX (November 2026), MSCI ESG ratings from MarketScreener (23 Nov 2026). The data are included only to make the analysis reproducible. The stock-by-stock analysis of the 50 constituents, from which the convictions come, is available on request.

**Use of AI.** I used Claude (Anthropic) as an assistant to speed up writing and reviewing code and text, and for advice. The project design, methodological choices, verification of results and conclusions are mine.
