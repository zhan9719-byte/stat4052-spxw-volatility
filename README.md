# Do neighboring option quotes improve forecasts of next-day implied volatility?

STAT 4052, Fall 2026 · Xuanrui Zhang, Shiyu Kang, Davis Scheskie, David Kim

[Read the report (PDF)](report/SPXW_Report.pdf) · [R analysis scripts](R/) · [Held-out results](results/test_ranking.csv) · [LaTeX source](report/main.tex)

At the close of each trading day, do quotes on the two neighboring strikes improve a forecast of the middle option's implied volatility at the next close? We compared persistence and interpolation with ridge regression, a generalized additive model (GAM), and random forest. Each fitted model used either five own-contract inputs or those inputs plus three neighboring-strike features.

## Primary results

The test set contains 84,362 contract-days on 42 target dates in November and December 2022. Each session receives equal weight. Errors are in annualized IV percentage points.

| Forecast | Mean daily absolute error |
| --- | ---: |
| Carry today's own IV forward | 0.465533 |
| Interpolate between today's neighboring strikes | 0.466084 |
| Random forest, own-contract predictors | 0.466703 |
| Ridge with neighboring strikes | 0.469352 |

The own-contract forest had the smallest observed test error among fitted models. Ridge with neighbors led that group in forward validation. The [paired comparisons](results/neighbor_contrasts.csv) show that the GAM's error increased when it received neighboring features. The ridge and forest intervals for the change include zero. The report appendix follows the original three contracts across closes to distinguish the movement of the local gap from the movement of the whole contract. That follow-up was developed after the primary test ranking was examined.

## Reproduce the study

Run the following commands from the repository root. The analysis used R 4.5.0 with digest 0.6.37, ggplot2 3.5.1, mgcv 1.9-3 and ranger 0.17.0. The report uses Python 3, NumPy, pandas and pdfLaTeX (Latin Modern and standard LaTeX packages). The input cleaner requires Python 3.11 or newer. The tested rebuild used Python 3.12 with the NumPy and pandas versions below.

```sh
python3 -m pip install numpy==2.3.5 pandas==2.2.3
Rscript -e 'install.packages(c("digest", "ggplot2", "mgcv", "ranger"), repos="https://cloud.r-project.org")'
python3 tools/upstream/clean_data.py
Rscript --vanilla run.R
```

The cleaner obtains the **HistoricalData.net 2022 H2 free sample** and verifies its checksum. If you already have the original archive, set `SPXW_RAW_ZIP` to its absolute path before running both commands. This avoids downloading the same source again when the pipeline builds the eligibility extract. The single-user local coursework archive already includes both prepared inputs. In a fresh checkout, quote-level files and fitted-model objects are generated locally. [Vendor sample and field definitions](https://historicaldata.net/options.html) · [Reconstruction details and hashes](tools/upstream/README.md)

To regenerate the paper from the committed aggregate results without fitting models, run `python3 report/prepare.py --compile`. This refreshes the tables and numerical summaries, copies the six original color figures from the R analysis into the Overleaf assets, and writes `report/SPXW_Report.pdf`. To compile the archived paper directly in Overleaf, use `report/main.tex` and `report/assets/` together, with `main.tex` as the main document. The renderer also accepts `SPXW_AUTHORS` (comma-separated) and `SPXW_REPO_URL` when a different authorized byline or project URL is needed.

## Where to find the code

| Location | Purpose |
| --- | --- |
| [run.R](run.R) | Run the analysis and build the report. |
| [01_panel.R](R/01_panel.R) | Verify the input, select neighbors using information at the origin, and form next-session outcomes. |
| [02_models.R](R/02_models.R) | Tune ridge, GAM and random forest in expanding windows, refit and score the two specifications on the common test set. |
| [03_results.R](R/03_results.R) | Compare the eight forecasts using daily errors and paired block-bootstrap intervals. |
| [05_triplets.R](R/05_triplets.R), [06_extension_figures.R](R/06_extension_figures.R), [07_interpret.R](R/07_interpret.R), [08_eligibility.R](R/08_eligibility.R) | Follow fixed neighbor contracts, study spread-dependent gap shrinkage, and check sensitivity to next-day quote eligibility. |
| [09_explanations.R](R/09_explanations.R), [10_paper_tables.R](R/10_paper_tables.R) | Export ridge coefficients, GAM effects, forest importance, the variable dictionary and paired model contrasts. |
| [04_report.R](R/04_report.R), [report/](report/) | Render the paper after the numerical stages finish. The Overleaf source is self-contained with its assets. |
| [results/](results/), [figures/](figures/) | Aggregate metrics, daily comparisons, diagnostics and analysis figures. |
