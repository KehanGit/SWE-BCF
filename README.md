# SWE-BCF: SWE bias correction framework

Code for:

> Yang, K., Painter, T. H., Deems, J. S., & Molotch, N. P. (2025). Bias correction for near-real-time estimation of
> snow water equivalent using machine learning algorithms: A case study in the Tuolumne River basin, California.
> *Remote Sensing of Environment*, 323, 114693. https://doi.org/10.1016/j.rse.2025.114693

Data (500 m SWE maps for all evaluation dates, predictor layers, evaluation tables): https://doi.org/10.5281/zenodo.24756358

## How the framework works

For each target date (leave-one-out over 33 ASO dates, 2013–2019, Upper Tuolumne River Basin):

1. **Analogue selection.** Compare the near-real-time LRM SWE map on the target date with the LRM maps on all
   earlier ASO dates; the date with the highest R² is the analogue (`f_pattern_match`, `is_TU = 3`).
2. **Residuals.** On the analogue date, residual = LRM SWE − ASO SWE.
3. **Model.** Fit the residual separately for three land-cover classes (alpine, forest, other) with physiographic
   predictors (scaled to mean 0, SD 1), tree cover and LRM SWE, using `caret` with 10-fold cross-validation:
   linear scaling, GPR, BRNN, SVM, RF, GBM.
4. **Correct.** Predict the residual on the target date and subtract it from the LRM SWE.
5. **Evaluate** against the target date's ASO SWE (held out).

## Contents

| Path | What |
|---|---|
| `R/run/004_main_model_run_dissertation.R` | the model run used for the paper (2021-05-29): analogue selection, residual models, bias-corrected maps |
| `R/lib/lib_project_post_processing.R` | functions: `bias_correction`, `f_pattern_match`, `validation_by_ASO_V2`, station download |
| `R/lib/lib_project_post_processing_files_paths_settings.R` | paths and settings for the run |
| `R/lib/validation_by_ASO_V4.R` | evaluation metrics used in the paper |
| `R/evaluation/300_swe_evaluation_20210612_dissertation.R` | evaluation of all methods against ASO, overall and by land cover |
| `R/figures/` | figure and summary scripts (similarity, boxplots, maps, Table 1) |
| `R/inputs/` | preparation of predictor variables, land cover and station data |
| `python/statistical_tests.ipynb` | Wilcoxon rank-sum and Kruskal-Wallis tests (Table 2, Table A1) |
| `checks/` | reproduce Table 2 and the analogue statistics from the Zenodo tables |
| `data_release/` | scripts that built the Zenodo dataset |

The R scripts are as run in 2021; paths point to the original machine (`D:/`, `E:/`) and need to be set in
`lib_project_post_processing_files_paths_settings.R`. Main R packages: `raster`, `caret` (with `brnn`, `kernlab`,
`randomForest`, `gbm`), `hydroGOF`, `openair`, `sjstats`, `pracma`, `foreach`, `doParallel`, `tidyverse`, and
`StationSWERegressionV2` (the LRM package). The predictor scripts in `R/inputs/` also use `geosphere`, `rgeos`, `rgdal` and `RSAGA`.

Pixel-scale metrics compare each modelled pixel with ASO using the closest value in its 3 × 3 neighbourhood, to allow
for resampling and geolocation mismatch (`validation_by_ASO_V4.R`). NRMSE is RMSE divided by the standard deviation
of ASO SWE.

## Reproduce Table 2

```sh
python checks/reproduce_table2.py   /path/to/zenodo/tables/accuracy_per_date.csv
python checks/analogue_summary.py   /path/to/zenodo/tables/analogue_similarity.csv
```

## Related

The LRM near-real-time SWE model: Yang et al. (2022), *Advances in Water Resources*,
https://github.com/KehanGit/StationSWERegressionV2

## License

MIT (code). The data on Zenodo are CC BY 4.0.
