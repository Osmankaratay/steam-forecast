# Forecasting monthly Steam launches

**R · Python · Time series**  |  Five-month test MAPE **16.48%**. October accounted for 46% of the total shortfall.

![Actual Steam launches exceeded forecasts in every test month. October peaked at 4,279 against 2,936 forecast.](results.png)

How well does seasonal forecasting capture rapid growth? I compared ETS and SARIMA on 138 months and evaluated the selected ETS(M,A,M) on July–November 2026.

| Forecast | Five-month MAPE | Mean shortfall (games) |
|---|---:|---:|
| ETS | 16.48% | 580 |
| Last observation | 27.81% | 963 |
| Same month last year | 51.51% | 1,723 |

All five months exceeded the point forecast. October alone contributed 1,343 of the 2,899 missing launches. Recheck at multiple forecast origins before relying on this short window.

Run `python evaluate.py` with Python 3.10+ for the offline benchmark. Monthly counts and rounded forecasts come from Tables 15–16 of my IST489 report (Steam Spy). The raw SPSS and Excel inputs are represented here by a single monthly CSV. For a fresh fit, run `Rscript requirements.R` to install the forecast package and run `Rscript refit.R`. This extension compares rolling five-month errors on training data before the final holdout. Automatic model choices may differ from the original study.

## Source guide
[Final report in Turkish](report-138.pdf) · [Earlier transformed SARIMA experiment](transformed-132.pdf)

| File | Training cutoff | Purpose |
|---|---|---|
| Zaman_serileri_analiz.R | June 2026 | Original exploratory workflow, run section by section |
| Zaman_serileri_export.R | December 2025 | Earlier chart and summary export |
| Donusumlu_SARIMA_Analiz.R | December 2025 | Log and Box–Cox study over an 11-month holdout |
| results-132.json | December 2025 | Archived output from the earlier study |

Compare models only on a common holdout. The archived output and transformed SARIMA study use a different window from the final five-month benchmark. The three coursework scripts were adapted to read monthly.csv instead of local SPSS and Excel paths. Install packages in their library declarations and start each in a fresh R session in this directory. R execution is pending verification. The Python benchmark was checked independently. The benchmark and refit extension were prepared with AI assistance.
