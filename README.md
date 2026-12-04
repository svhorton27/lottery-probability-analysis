# Can Past Lottery Results Predict the Future?

**Sierra Horton | R · Power BI · Deneb · Statistical analysis**

A data storytelling project examining whether historical number frequencies persist across time and how recognizable patterns arise in random drawings. The purpose is statistical literacy, not betting advice.


**[Read the full case study](https://svhorton27.github.io/github-portfolio/lumo-test/lumo/lottery-probability.html)**

## Key findings

- 17,472 historical drawings across three games (1987–April 2024).
- 3,843 drawings in the consistent-rule comparison (October 2017–April 2024).
- Earlier-to-later Pearson correlations: Mega Millions −0.0475, Pick 10 −0.0259, Powerball 0.0732. These provide little evidence of persistent frequency differences.
- Approximately 35% of Mega Millions and Powerball drawings share a regular number with the preceding drawing in the full historical data.

![Original Power BI infographic](deliverables/infographic.png)

## Analytical approach

1. Standardize draw dates and parse regular and bonus balls separately.
2. Check draw identifiers, number counts and historical regular-number pools.
3. Create draw-level and number-level tables for Power BI.
4. Restrict frequency comparisons to a stable rules period and compare observed rates with the theoretical rate k/N.
5. Split the comparison at March 1, 2021 and calculate earlier-to-later Pearson correlations.
6. Communicate findings through a six-visual Power BI infographic, including a Deneb custom visual.

## Explore the source code and deliverables

- [Quarto case study](analysis/lottery-probability.qmd)
- [R Markdown analysis](analysis/lottery-analysis.Rmd)
- [Power BI preparation script](analysis/CreatePBIfiles.R)
- [Exploratory R script](analysis/Descriptive.R)
- [Original Power BI report](power-bi/lottery-report.pbix)
- [Infographic PDF](deliverables/infographic.pdf)
- [Data documentation](data/README.md)
- [Validation and limitations](REVIEW-NOTES.md)

## Implementation notes

The R scripts produce overlapping exports with different schemas. The original Power BI report may reference local source paths; its refresh has not been independently verified. The Quarto article presents saved figures rather than executing R.

## Responsible interpretation

Historical frequency, parity, overlap and range describe observed outcomes; they do not establish a betting advantage. Near-zero correlations are not proof of independence. Results reflect historical snapshots, not current game rules.

## Author

Sierra Horton · [Professional portfolio](https://svhorton27.github.io/github-portfolio/) · [LinkedIn](https://www.linkedin.com/in/sierravhorton)
