# Do neighboring option quotes improve forecasts of next-day implied volatility?

STAT 4052 · Fall 2026 · Xuanrui Zhang, Shiyu Kang, Davis Scheskie, David Kim

[Read the research paper](report/SPXW_Report.pdf). At the close of each trading day, do options at nearby strikes tell us more about tomorrow's implied volatility than the contract's own quote? The main study compares ridge regression, a generalized additive model (GAM), and random forest against two simple benchmarks. Each fitted method is trained with and without neighboring quotes.

## Primary comparison

All eight forecasts use the same 84,362 contract-day pairs on 42 target dates in November and December 2022. Within each date we average the absolute errors, then weight dates equally. One IV point is a change from, for example, 20% to 21% implied volatility.

| Forecast | Mean daily absolute error (IV points) |
| --- | ---: |
| Carry the contract's current IV forward | 0.465533 |
| Carry today's interpolated neighbor IV forward | 0.466084 |
| Random forest, own-contract predictors (lowest observed fitted-model error) | 0.466703 |
| Ridge, with neighbors (lowest development-validation error among fitted models) | 0.469352 |

The paired difference between the forest and the ridge model was small relative to variation across dates. The paper distinguishes their test ranking from the model choice that was available before November. It presents both ridge specifications, smooth effects for the GAM, and permutation importance for the forests. The predictor dictionary and diagnostic summaries use only July–October development data.

The appendix returns to the same evaluation dates for an explicitly exploratory question about three fixed contracts. The follow-up was designed after seeing the primary ranking. Its main comparison uses 79,706 matching triplets. Another sensitivity check recovers 10,919 next-day observations from the source quotes. These calculations are included for reproducibility.

## Reproduce

From the extracted project directory, run:

```sh
Rscript --vanilla run.R
```

Dependencies are R with `digest`, `ggplot2`, `mgcv`, and `ranger`, and a local Chrome or Chromium for the searchable PDF. Install missing R packages with `install.packages(c("digest", "ggplot2", "mgcv", "ranger"))`. If the browser is outside the default paths, set `CHROME_BIN` to its executable. The release was run with R 4.5.0, digest 0.6.37, ggplot2 3.5.1, mgcv 1.9-3, and ranger 0.17.0. The original macOS project used a different ranger version. Small changes in the fitted forest errors are possible across builds. Installed versions are recorded in `results/session_info.txt`.

The full project package includes both local analysis inputs under `data/processed/`. The driver starts from these inputs, checks the cleaned panel SHA-256, fits every tuning candidate and final model, regenerates the tables and figures, and writes `report/SPXW_Report.pdf`. It also creates `build/` for contract-level intermediate data and the HTML preview. The full local archive includes the released aggregate outputs, fitted GAM and forest objects, the primary cohort, and held-out predictions. These can be inspected without refitting. The driver reconstructs all of them from the supplied inputs.

## Code and outputs

| Script | Role and principal outputs |
| --- | --- |
| `R/01_panel.R` | Verify the cleaned panel and trading calendar, form dated same-expiry/same-type brackets and next-day pairs. Write cohort flow and monthly counts. |
| `R/02_models.R` | Tune and fit ridge, GAM and random forest with own-only and augmented features. Save date-level errors, final predictions, tuning candidates and coefficients. |
| `R/03_results.R` | Produce the eight-forecast ranking, paired within-method gains, comparisons with persistence, and the primary comparison figures. |
| `R/05_triplets.R` | Hold identities and strike weights fixed, reconstruct local and common moves, learn global and spread-dependent shrinkage, and score four forecasts on both outcomes. Save `results/triplet_*.csv`. |
| `R/06_extension_figures.R` | Plot spread-shrinkage gains for both targets with paired five-session block intervals. |
| `R/07_interpret.R` | Apply the same development spread thresholds to all six frozen regression forecasts. Measure revisions and test wide-minus-narrow incremental gains. Save `results/model_spread_*.csv`. |
| `R/08_eligibility.R` | Match origin-eligible contracts to official source quotes even when they exited the next day’s cleaned panel. Score persistence and interpolation on original, recovered and combined cases. Save `results/eligibility_*.csv`. |
| `R/09_explanations.R` | Export both standardized ridge coefficient vectors and the ridge penalty-validation curves, all seven smooth terms of the augmented GAM, and out-of-bag permutation importance for both forests. Outputs include `ridge_standardized.csv`, `gam_smooth_grid.csv`, `forest_importance.csv` and three model-specific plots. |
| `R/10_paper_tables.R` | Build the response and predictor dictionary, response sign counts, and paired daily comparisons between the fitted models and benchmarks. |
| `R/04_report.R` | Bind computed outputs to `report/report.html.in` and `report/style.css`, and print the PDF. Run last. |

## Data provenance and scope

The forecasting panel is the same 303,205-row, 127-session input used by the first project. Its source is Xuanrui Zhang’s earlier SPXW project. The upstream cleaning audit is in `data/processed/cleaning_audit.json`. The earlier within-date calibration split is unused here. The SHA-256 of the supplied cleaned gzip is `7a5538aa65d229a2c224e8a590c40ab56c7d3a0dd3f1bb4b3d292338c4ba337b`.

A code-only checkout can rebuild the primary input from the official vendor sample. Run `python tools/upstream/clean_data.py` before `Rscript --vanilla run.R`. The Python reconstruction uses the original project’s daily quote filters and forward calculation. Set `SPXW_RAW_ZIP` to an existing source archive for both steps. The R pipeline will also create the second input when it is missing. See [upstream reconstruction](tools/upstream/README.md) for tested versions and verification.

The second input, `data/processed/eligibility_next_quotes.csv.gz`, is an extract of the 42 official daily files covering evaluation targets. It keeps contract, date, bid, ask, IV and IV quality flag only for contracts that were eligible at the forecast origin. To regenerate it after the primary panel has been built, run `Rscript --vanilla R/08_eligibility.R --rebuild-from-raw`. Set `SPXW_RAW_ZIP` to an existing source ZIP or allow the script to download it. Source ZIP SHA-256: `8517b069f4d41e44f950dc79a3cdab694359b0fae91664190011e39dd8e48b76`. [Field definitions](https://historicaldata.net/options.html) · [2022 H2 source archive](https://historicaldata.net/file/options_sample_2022H2.zip).

## Course handoff

The archive contains licensed quote data and is for the author’s local use. Use the R scripts, report source, attribution and aggregate results for the coursework repository. The included `.gitignore` excludes `data/`, `assignment/`, `build/`, and ZIP/RDS artifacts. The source license is included in `data/raw/LICENSE.txt`.

The course requires an accessible GitHub repository URL in the appendix. Once the repository exists and course staff have access, set `SPXW_REPO_URL` to the real HTTPS repository URL and run `Rscript --vanilla R/04_report.R` to include it. The appendix also identifies the AI tools used and their contributions. The default byline lists Xuanrui Zhang, Shiyu Kang, Davis Scheskie, and David Kim in the agreed order. A future authorized byline change can use `SPXW_AUTHORS`. Both settings are read when rendering the paper. The full local package contains the data needed to run offline once dependencies are installed. For collaborators using the code-only repository, use the vendor reconstruction instructions above.
