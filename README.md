# Did PJM's Capacity Price Spike Reach Household Electricity Bills?

PJM's July 2024 capacity auction cleared at **$269.92/MW-day**, up from $28.92 the year before. Much of that roughly 9× jump has been attributed to data-center load growth, and customers started paying for it when retail rates reset on **June 1, 2025**. This project tests two things:

1. Did residential electricity prices grow faster after the rate reset in **PJM states** or in states adding more **data-center load**?
2. Did households bear more of the increase than **commercial customers** (the EIA class that includes data centers)?

*Dartmouth ENGS 93 (Statistics) team project, Fall 2026*
*Portfolio write-up: [journeys.dartmouth.edu/aldenblackman](https://journeys.dartmouth.edu/aldenblackman/portfolio/data-centers-pjm-and-residential-electricity-prices/)*

## Findings

- **None of the results were statistically significant** at α = 0.05 with a Bonferroni correction for two hypotheses. Every confidence interval for PJM membership and data-center growth includes zero.
- **The direction is worth noting.** PJM membership is associated with about **+4 log points** of extra residential price growth. The estimate stays stable across every control set and robustness check. Data-center load growth on its own shows no relationship.
- **Residential prices didn't outpace commercial prices** in PJM states or in high data-center states.
- **No single state drives the result.** Leave-one-state-out refits keep the PJM estimate positive. New Hampshire (non-PJM, unusual price jump) and West Virginia (PJM, low growth) change its size.
- **Interpretation:** with limited post-reset data, the evidence points more toward a market-wide PJM effect than a local effect from nearby data centers. It isn't conclusive yet.

## Method

**Unit of analysis:** 49 states (lower 48 + DC). Prices are aggregated by PJM *delivery year* (June–May), so each year lines up with the capacity price change.

**Main outcome, "extra growth":** a state's 2025/26 residential price change minus the average of its own previous two years' changes, in log points. This removes each state's existing trend, which matters because PJM prices were already rising before the reset.

**Predictors:**
| Variable | Role | Measure |
|---|---|---|
| PJM share | Predictor (H1) | Share of the state's residential sales in the PJM balancing authority (EIA-861) |
| Data-center growth | Predictor (H2) | MW of data-center capacity added in 2024, as % of the state's average load (EPRI) |
| Heating and cooling degree days | Controls | Change in weather relative to the same baseline (NOAA) |
| Gas share of generation | Control | Regional market's gas share, or the state's own share outside RTOs (EIA) |

**Tests, building from simple to full:**
1. Welch two-sample t tests: 8 core PJM states vs 35 non-PJM states (unequal sizes and variances)
2. Simple linear regressions on each predictor
3. Multiple regression with weather and gas controls; a reduced-vs-full F test confirms the controls improve fit
4. The same models on the residential-minus-commercial gap

**Checking assumptions and robustness:** residual and normal probability plots, standardized-residual outliers, a placebo test (the same model one year earlier, when there was no capacity price jump), year-by-year PJM gaps, leave-one-state-out refits, and alternative judgment calls (a 3-year baseline, PJM as a yes/no variable, EPRI's low and high estimates, and dropping partly-PJM states).

## Repository layout

```
R/pjm_prices_analysis.R   Full analysis: cleaning, descriptives, inference, diagnostics, robustness
data/README.md            Where to download each input file
output/                   Created when the script runs: results.txt, CSV tables, figures
```

## How to run

1. Install R packages: `install.packages(c("readxl", "dplyr", "tidyr"))`
2. Download the input files into `data/` (see [`data/README.md`](data/README.md))
3. From the repository root: `Rscript R/pjm_prices_analysis.R`

The script stops early if a file is missing or the cleaned table doesn't have exactly 49 states with no missing values.

## Data sources

- U.S. EIA, Form EIA-861M monthly sales and revenue by state and sector (June 2021 – May 2026)
- U.S. EIA, Form EIA-861 annual 2024 sales to ultimate customers (balancing authority codes)
- U.S. EIA, net generation by state and energy source, 2021–2024
- EPRI (2026), *Updated Scenarios of U.S. Data Center Electricity Use*, state-level data-center load
- NOAA NCEI, nClimDiv statewide heating and cooling degree days
- PJM, 2025/2026 Base Residual Auction Report (July 30, 2024)

## Notes

- Team project by the "Stellar Statisticians" in ENGS 93. I framed the study around the 2024 capacity auction and wrote the R models and figures.
- Code was developed with AI-assisted programming (Claude). I directed the methodology, used methods from the course so the team could audit the code, and validated outputs against the source data.
