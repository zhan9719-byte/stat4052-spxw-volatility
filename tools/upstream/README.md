# Rebuild the cleaned SPXW panel

Run these commands from the coursework repository root. The rebuild uses Python 3.11 or newer. The upstream environment used Python 3.12.14, NumPy 2.3.5 and pandas 2.2.3.

```sh
python -m pip install numpy==2.3.5 pandas==2.2.3
python tools/upstream/clean_data.py
```

The command downloads the [HistoricalData.net H2 2022 sample archive](https://historicaldata.net/file/options_sample_2022H2.zip) into a temporary directory, verifies its SHA-256, and builds `data/processed/spxw_quotes.csv.gz`. To use a previously downloaded archive, give its path with `--archive /absolute/path/options_sample_2022H2.zip` or set `SPXW_RAW_ZIP`. An explicitly supplied path takes precedence. The vendor ZIP supplies both the option quotes and Treasury rates for this step.

For an independent check, pass `--output /tmp/spxw-check/spxw_quotes.csv.gz` to write to a separate directory. To regenerate an existing destination, add `--replace`. The destination is written after all of the checks below pass.

| Check | Expected value |
|---|---|
| Source archive SHA-256 | `8517b069f4d41e44f950dc79a3cdab694359b0fae91664190011e39dd8e48b76` |
| Cleaned quotes | 303,205 |
| Trading sessions | 127 |
| Uncompressed CSV SHA-256 | `5f6ad8a168875aea98018fb03087372e553c994d887a793a626529ecf505987e` |

The uncompressed checksum covers the header, row ordering and all 23 columns. The gzip timestamp varies across rebuilds.

## Provenance

The author's earlier barrier-pricing project supplied `quant_barrier/scripts/download_data.py` and `quant_barrier/scripts/clean_data.py` in `Barrier_Quant_Code.zip`. The `clean_day` function here is copied verbatim from that cleaner (original script SHA-256 `026ce37da57b5cdbb06dfa94ede7e7d59bb84cde29d636f80a9f940b8cf699cf`). The surrounding code selects the same 23 output columns, applies the original sort order and writes the full quote panel used in the forecasting project. The uploader's separate 24-date calibration panel belongs to the earlier study.

The download helper uses the original vendor URL and verifies the entire source ZIP against the upstream download audit. Quote-level files created by these commands belong in the ignored local data directory. After rebuilding the panel, follow the repository README to run the R analysis and generate the next-day eligibility extract.
