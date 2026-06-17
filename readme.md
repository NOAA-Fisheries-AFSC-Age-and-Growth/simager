# SimAger

SimAger is an R package for simulating and analysing age-reading errors in fisheries age-reading studies. It provides tools to simulate reader behaviour, introduce realistic error structures, run scenario-based simulations, and summarise diagnostics and statistics used to evaluate ageing bias and precision.

**Features**
- Simulate age-reading errors under configurable scenarios.
- Generate synthetic reader data and apply reader-specific error models.
- Run end-to-end simulation experiments and produce summary statistics and diagnostic plots.
- Utilities to import and format SS3-style reader CSVs and related study data.

**Installation**
Install from source in a project directory (requires `devtools` or `remotes`):

```r
# from the local project root
remotes::install_local('.')
```

**Quick start**
Load the package and run a small simulation example:

```r
library(SimAger)

# simulate a simple reader scenario and plot results
res <- run_age_error(example = TRUE)
sim_plot(res)
```

**Key functions**
- `run_age_error()` — orchestrates full simulations given a scenario specification.
- `sim_reader()` — simulates reader-specific ageing behaviour and error matrices.
- `sim_age()` — generates age-structured data used as true ages in simulations.
- `sim_scenario()` — defines and expands simulation scenarios (replicates, readers, parameters).
- `sim_stats()` — computes summary statistics (bias, RMSE, agreement metrics).
- `sim_plot()` — produces diagnostic plots for simulation outputs.
- `get_reader_errors()` — helpers to load/format observed reader error CSVs.
- `age_error_diagnostics()` — diagnostic analyses and visual summaries.

**Data**
The repository includes example data in `data/` and pre-built scenario results under `age_error_results/`. Example datasets: `pollock_study_data.rda`, `pollock_study_errors.rda`.

**Development**
- Tests and development utilities are in `dev/` (see `age_error_test.R`, `error_test_data.R`).
- Use `R CMD check` or RStudio's package build tools to validate changes.

**License & Contact**
This project does not include an explicit license file in the repository root. Contact the maintainer for reuse permissions or questions.

If you'd like, I can add examples, a CONTRIBUTING guide, or a short vignette showing a complete simulation workflow.

