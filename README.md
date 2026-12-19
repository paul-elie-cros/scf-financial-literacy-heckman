# scf-financial-literacy-heckman

**Brain vs. Portfolio: Beyond Income.** How the gap between what households think they know about finance and what they actually know shapes their risky portfolios. Data from the 2022 Survey of Consumer Finances (SCF), two-step Heckman model with a Tobit robustness check. Written in R.

This is our applied econometrics project for the Master 1 in Economics (March 2026, Group 13), by Paul Cros, Lucas Loubet and Gustave Dignac. The paper is [`report/scf_knowledge_gap_paper.pdf`](report/scf_knowledge_gap_paper.pdf) (15 pages); every estimate comes from one script, `scf_heckman.R`.

## Question

63% of US households hold no stocks, directly or through funds: the "participation puzzle" (Campbell, 2006). Classical portfolio theory (Merton, 1969) puts wealth and income at the centre of risk-taking; the financial literacy literature (Lusardi and Mitchell, 2014) points to what people know. We look at what people *think* they know: the **Knowledge Gap**, the standardised self-assessed financial knowledge (0-10 scale) minus the standardised score on the three-question financial literacy quiz. A positive gap means overconfidence.

![Distribution of the Knowledge Gap](results/Figure_1_Knowledge_Gap.png)

## Method

- **Data.** SCF 2022: the summary extract (`SCFP2022.csv`) merged with the full public dataset (`SCF2022.parquet`) on the case identifier, 22,975 rows = 4,595 households × 5 implicates. Survey weights are used throughout, and estimates are pooled across the 5 implicates with Rubin's rules. Wage income and debt enter through the inverse hyperbolic sine.
- **Selection (step 1).** Weighted probit for holding any stocks or stock mutual funds (36.6% of households).
- **Allocation (step 2).** Weighted OLS of the risky share (stocks and stock funds over financial assets) on participating households (1,681), with the inverse Mills ratio from step 1.
- **Exclusion restriction.** Fear of being denied credit, which enters the selection equation only.
- **Comparisons.** Naive OLS on participants, and a Tobit censored at 0 and 1 on all households.
- **Controls.** Age and age squared, siblings, family structure, sex of the head, health, smoking household (a proxy for time preference), financial learning, planning horizon, 5-year economic expectations, subjective life expectancy, plus interactions of the gap with learning and smoking and the squared gap.

## Results

Selected coefficients (full table in [`results/regression_table.md`](results/regression_table.md)):

| | Selection (probit) | Heckman allocation | Naive OLS | Tobit |
|---|---|---|---|---|
| Knowledge Gap | 0.082* | -0.030* | -0.040** | -0.042** |
| Knowledge Gap squared | 0.055*** | 0.003 | -0.005 | -0.024*** |
| Log wage income | -0.018*** | -0.004** | -0.001 | 0.006*** |
| Fear of credit denial (instrument) | 0.452*** | | 0.004 | -0.167*** |
| Inverse Mills ratio | | 0.318** | | |
| Observations | 4,595 | 1,681 | 1,681 | 4,595 |

Average marginal effects ([`results/ame_table.md`](results/ame_table.md)), which include the squared gap and the interactions:

| | Participation (probit) | Intensity (Heckman) | Global effect (Tobit) |
|---|---|---|---|
| Knowledge Gap | 0.013** | 0.020*** | -0.013* |
| Log wage income | -0.005*** | -0.004** | 0.006*** |

What we found:

- **Selection matters.** The instrument is strongly significant in the selection equation and the inverse Mills ratio is positive and significant (0.318), so a naive OLS on participants is biased.
- **Overconfidence pushes households into the market.** The gap raises the probability of participating, and the effect is convex (positive squared term): strongly overconfident households are much more likely to hold stocks.
- **The gap outweighs income.** Comparing average marginal effects, a one-standard-deviation increase in the gap has the same effect on participation as a 92% fall in wage income, and the same effect on the risky share as a 99% fall: `1 - exp(AME_gap / AME_log wage)`.
- **Two margins, one Tobit.** A very short planning horizon raises participation but has no significant effect on the risky share; the Tobit, which merges both decisions, gives it a negative sign. This is why we separate participation from allocation.

## Repository

```
├── scf_heckman.R                   the full analysis
├── data/
│   ├── SCFP2022.csv                SCF 2022 summary extract
│   └── SCF2022.parquet             SCF 2022 full public dataset
├── results/
│   ├── Log_file_Group13.txt        pooled probit, Heckman, OLS and Tobit estimates
│   ├── regression_table.md         main regression table
│   ├── ame_table.md                average marginal effects
│   └── Figure_1_Knowledge_Gap.png
└── report/
    ├── scf_knowledge_gap_paper.tex
    └── scf_knowledge_gap_paper.pdf
```

The SCF is public data from the Federal Reserve Board (https://www.federalreserve.gov/econres/scfindex.htm); both files are included so the results can be reproduced without any download.

## Running it

From the repository folder:

```bash
Rscript scf_heckman.R
```

The script installs any missing package (`tidyverse`, `haven`, `modelsummary`, `knitr`, `mitools`, `AER`, `mice`, `broom`, `arrow`, `marginaleffects`), reads `data/` and writes the log, both tables and the figure to `results/`. It runs in about 20 seconds with R 4.6.2 (the latest release) and reproduces the estimates in the log exactly. To compile the paper, run `pdflatex` twice in `report/`; the figure is read from `results/`.

## Limits

- Cross-section: the SCF 2022 gives one snapshot, so the estimates are associations, not causal effects, and the post-Covid context may have shifted saving and investment behaviour.
- Fear of credit denial could also affect how much households put into risky assets, which would violate the exclusion restriction.
- A low risky share can reflect fewer risky assets or more safe ones.
- Average marginal effects are computed on the first implicate only, not pooled across the five.

## Authors

Paul Cros, Lucas Loubet, Gustave Dignac.

MIT licence.
