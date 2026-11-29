# Stat Studio

**A local, general-purpose data analytics workspace powered by R, React and DuckDB.**

![R](https://img.shields.io/badge/R-Statistical%20Engine-276DC3?logo=r&logoColor=white)
![React](https://img.shields.io/badge/React-Frontend-61DAFB?logo=react&logoColor=black)
![DuckDB](https://img.shields.io/badge/DuckDB-Local%20Storage-FFF000?logo=duckdb&logoColor=black)
![TypeScript](https://img.shields.io/badge/TypeScript-Frontend-3178C6?logo=typescript&logoColor=white)
![Status](https://img.shields.io/badge/Status-V5%20Development-blue)

Stat Studio provides an integrated workflow for importing, profiling, cleaning, transforming, analysing and visualising structured datasets. It is designed to make statistical analysis accessible through an interactive browser interface while retaining R as the statistical engine.

The project was developed as a personal data analytics workspace, including an anomaly detection use case for the MySTEP assessment. It has evolved from an Excel-based profiling tool into a disk-backed analytics application intended to accommodate larger datasets.

> **Current milestone:** DuckDB V5 — large-dataset storage, high-cardinality profiling, memory-efficient cleaning and progressive quality scans. The project is under active development, not a production-certified analytics platform.

## Contents

- [Features](#features)
- [Statistical methods](#statistical-methods)
- [Architecture](#architecture)
- [Installation](#installation)
- [How to use](#how-to-use)
- [Performance and validation](#performance-and-validation)
- [Configuration](#configuration)
- [Limitations](#limitations)
- [Project structure](#project-structure)
- [Troubleshooting](#troubleshooting)
- [Roadmap](#roadmap)

## Features

| Module | Capabilities |
| --- | --- |
| **Import data** | Import XLSX, XLS, XLSM, CSV, TSV and Parquet files; select an Excel worksheet; chunked file upload. |
| **Overview** | Record and variable counts, data types, missing values, unique values, searchable and paginated dataset preview. |
| **Statistics** | Numerical and categorical descriptive statistics, distribution summaries, frequency tables and high-cardinality category pagination. |
| **Data cleaning** | Missing values, exact duplicates, Smart Validation, inconsistent text, IQR outliers, column issues and custom rules. Review findings before applying corrections. |
| **Transform data** | Rename, filter, sort, calculate, recode, extract date components, aggregate, reshape, append and join datasets. |
| **Statistical analysis** | Hypothesis tests, correlation, regression, classification, PCA, clustering and exploratory time trends. |
| **History & preview** | Review preparation steps, undo/redo, compare working and original data, and export cleaned datasets and preparation reports. |
| **Dashboard Builder** | Interactive charts, KPI cards, slicers, custom HTML visuals and configurable dashboard layouts. |

### Anomaly detection and cleaning

Stat Studio flags potential problems rather than automatically deleting observations. Users can inspect affected records, accept valid exceptions or preview and apply corrections. The original source file is preserved, and changes are made to separate working dataset revisions.

The cleaning overview uses progressive results and cached counts for unchanged datasets. High-cardinality columns, such as record identifiers, are no longer rejected by disk-backed profiling simply because they contain more than 100,000 categories.

## Statistical methods

| Category | Available methods |
| --- | --- |
| Descriptive analysis | Numerical summaries, categorical frequencies and percentages |
| Normality | Shapiro–Wilk test and Q–Q plot |
| Correlation | Pearson, Spearman and Kendall |
| Parametric tests | Independent Welch t-test and paired t-test |
| Analysis of variance | One-way, Welch, two-way and factorial ANOVA, ANCOVA and MANOVA |
| Non-parametric tests | Mann–Whitney/Wilcoxon rank-sum, paired Wilcoxon signed-rank and Kruskal–Wallis |
| Categorical association | Chi-square and Fisher's exact test |
| Regression | Multiple linear regression and binary logistic regression |
| Classification | Logistic regression, decision tree, random forest and XGBoost |
| Multivariate analysis | Principal component analysis (PCA) and K-means clustering |
| Time analysis | Exploratory time trends |

Applicable methods include readiness checks, diagnostics, significance testing, model evaluation and predictions. Results provide **Simple** and **Detailed** interpretations to help users understand statistical findings and their assumptions.

Classification supports validation approaches such as stratified holdout, cross-validation, chronological splits and grouped splits. Optional model comparisons and predictions are available where supported. Some algorithms require additional R packages.

## Architecture

```mermaid
flowchart TD
    A[User / Browser] --> B[React + TypeScript / Vite]
    B <-->|Local HTTP API| C[R + Plumber]
    C <-->|DBI / DuckDB R package| D[(DuckDB)]
    D <--> E[Local disk: source files, revisions, caches and exports]
    C --> F[R statistical and cleaning routines]
    F --> C
```

| Layer | Responsibility |
| --- | --- |
| React + TypeScript | User interface, result presentation and interactions |
| Vite | Local frontend development server, API proxy and streaming CSV downloads |
| R + Plumber | Statistical calculations, model fitting, validation, cleaning logic and API endpoints |
| DuckDB + DBI | Disk-backed ingestion, storage, grouping, sorting, pagination, caching and dataset retrieval |
| Local disk | Original uploads, working revisions, temporary spill files and exports |

**DuckDB is an embedded database.** It does not require a separate database server or port. Statistical methods remain implemented in R; DuckDB assists with data management and structural operations such as duplicate grouping and exact distinct counts.

| Local service | Address |
| --- | --- |
| Stat Studio frontend | `http://localhost:5173` |
| R API | `http://127.0.0.1:8000` |
| DuckDB | Embedded in the R process; no separate port |

## Installation

### Prerequisites

- Windows and PowerShell (the supplied launcher targets Windows).
- Git, R and Node.js with npm installed and available on `PATH`.
- Internet access for the initial dependency installation.
- Sufficient RAM and free disk space, preferably on an SSD for large datasets.

The V5 development environment used R 4.6.2, Node.js 26.13.0 and npm 12.2.3. These are the observed versions, not formally established minimum requirements. VS Code is recommended but not required.

### 1. Get the project

Use GitHub's **Code → HTTPS** option to copy the repository URL, then run the following commands, replacing the example URL with the actual repository URL:

```powershell
git clone https://github.com/OWNER/REPOSITORY.git
cd REPOSITORY
```

Alternatively, download the repository ZIP and extract it. Open the project root (the folder containing `backend`, `frontend` and `start.ps1`). A fresh clone of the V5 source does not require installing the individual V1–V5 upgrade ZIPs.

### 2. Verify the required tools

```powershell
git --version
Rscript --version
node --version
npm.cmd --version
```

If R or Node.js is not recognised, add their actual installation folders to the current terminal's `PATH`. For example:

```powershell
$env:Path = "D:\R\bin;C:\Program Files\nodejs;$env:Path"
```

Adjust the paths to match your own computer.

### 3. Install dependencies

From the project root:

```powershell
Rscript backend/setup.R

Push-Location frontend
npm.cmd ci
Pop-Location
```

The R setup installs the core packages: `readxl`, `readr`, `dplyr`, `tidyr`, `writexl`, `jsonlite`, `plumber`, `DBI` and `duckdb`.

For the optional tree-based classification models, install the relevant packages in R:

```r
install.packages(c("rpart", "ranger", "xgboost"), repos = "https://cloud.r-project.org")
```

Logistic regression uses R's built-in statistical functions. Optional package installation may require additional platform-specific dependencies.

### 4. Start Stat Studio

From the project root:

```powershell
powershell -ExecutionPolicy Bypass -File .\start.ps1
```

The script launches the R backend and React frontend. Keep both server windows open and visit **[http://localhost:5173](http://localhost:5173)**.

Alternatively, run the services manually in two terminals:

```powershell
# Terminal 1: project root
Rscript backend/server.R
```

```powershell
# Terminal 2: project root
cd frontend
npm.cmd run dev -- --strictPort
```

Check the backend at [http://127.0.0.1:8000/health](http://127.0.0.1:8000/health). To stop the application, stop both processes with `Ctrl+C` or close their server windows.

## How to use

1. **Import data:** Choose a supported file. Select the worksheet for Excel, or the `Data` worksheet for CSV, TSV or Parquet. Click **Analyze worksheet**.
2. **Review the overview:** Check record counts, inferred variable types, missing values and duplicate records. Use the dataset preview to search, filter and sort records. Verify that identifiers, dates and numeric fields have been imported correctly.
3. **Explore statistics:** Review descriptive summaries and frequency tables. High-cardinality categories can be searched and viewed in pages rather than loading the entire list at once.
4. **Clean the data:** Open **Data cleaning → Find & Fix**. Review issue counts, select a category, inspect affected records and preview a treatment. Apply only corrections that are justified. A statistical outlier is not necessarily an error.
5. **Transform the data:** Use **Transform data** to prepare variables, filter records, reshape tables or combine compatible datasets. Preview the changes before applying them.
6. **Run statistical analysis:** Select a method, outcome and predictors or grouping variables as required. Review readiness checks, assumptions, results and interpretations. For predictive models, choose an appropriate validation strategy and avoid data leakage.
7. **Build a dashboard (optional):** Add visuals, select variables, configure aggregations and add slicers or KPIs to explore results.
8. **Export the results:** Open **History & preview → History & export**. Review the preparation history and download the current working dataset in CSV or Excel format. Export before refreshing or closing the application if you need to preserve the session's work.

## Performance and validation

### Observed development benchmark

A synthetic household-style CSV containing **1,000,000 records and 16 variables** (approximately 115 MB, decimal) was used to test profiling and the cleaning overview. The dataset included repeated records, missing values, invalid values and outliers.

| Measurement | V4 | V5 |
| --- | ---: | ---: |
| Complete cleaning overview scan | ~60 seconds | ~20 seconds |

The observed improvement was approximately **3× faster**, or a 67% reduction in elapsed time. These are informal, user-reported timings on the development computer, not controlled benchmarks. They do not establish throughput on different hardware or guarantee the same speed for all datasets.

The high-cardinality profiling test also included a record identifier with 999,500 distinct values. The V5 upgrade installer completed on the development machine, and the one-million-row cleaning overview was successfully exercised. Full end-to-end testing of all statistical models, exports and multi-gigabyte operations is still pending.

### Run the included checks

From the project root, with dependencies installed:

```powershell
Rscript backend/test_storage.R
Rscript backend/test_cleaning_disk.R

Push-Location frontend
npm.cmd run build
Pop-Location
```

The R tests use temporary synthetic datasets to check storage round trips, profiling parity, high-cardinality frequencies, cleaning calculations and revision preservation. The frontend build checks TypeScript and Vite compilation. These are regression/smoke tests, not exhaustive statistical validation.

### Generate a large dummy dataset

No confidential or real personal data is required for performance testing. The included generator writes synthetic CSV files incrementally:

```powershell
# Generate approximately 0.1 GiB
Rscript backend/generate_large_test.R 0.1

# Generate approximately 1 GiB
Rscript backend/generate_large_test.R 1
```

The files are created in the current directory. Start with a smaller file, monitor RAM, CPU and disk usage, and increase the size gradually. Do not commit generated datasets to GitHub.

## Configuration

The default memory settings can be adjusted in the terminal before launching the application:

| Environment variable | Default | Purpose |
| --- | --- | --- |
| `STATSTUDIO_R_MEMORY_MB` | `512` | Estimated R operation memory budget, in MiB |
| `STATSTUDIO_DUCKDB_MEMORY` | `512MB` | DuckDB memory limit setting |

For a computer with sufficient RAM, an example configuration is:

```powershell
$env:STATSTUDIO_R_MEMORY_MB = "2048"
$env:STATSTUDIO_DUCKDB_MEMORY = "1GB"
powershell -ExecutionPolicy Bypass -File .\start.ps1
```

Restart the servers after changing these settings. The R budget is an estimation guard, not a hard memory cap. DuckDB can also use memory outside its configured buffer limit. Keep sufficient RAM for the operating system and other applications.

## Limitations

| Area | Current limitation |
| --- | --- |
| Upload size | The transport protocol accepts files up to **50 GiB**. This is a configured limit, not a verified processing capacity. GB-scale and 50 GiB end-to-end benchmarks remain pending. |
| R memory | Some statistics, models, transformations, legacy cleaning actions and dashboard operations still materialise data in memory. Even an individual very large column may exceed the budget. DuckDB does not make every R algorithm out-of-core. |
| Excel | Imports are limited by workbook complexity, RAM and format constraints. XLSX worksheets have a maximum of 1,048,576 rows. Excel exports retain a 50 MB response limit and worksheet-size constraints. Use CSV or Parquet input for large data and CSV for large output. |
| Import types | Automatic inference may differ between small and large file parsers. Verify identifiers, dates, leading zeros and numerical values. Unsupported nested/binary Parquet fields and unsafe large integer values can be rejected. |
| Export formats | CSV and Excel exports are supported for the selected worksheet, not the entire original workbook. Parquet export is not currently implemented. CSV does not preserve Excel data types; when opening it in a spreadsheet, import untrusted text as text to avoid formula interpretation. |
| High cardinality | Disk-backed profiling supports paginated frequencies, but individual model, chart and filter operations may still have category or output limits. Potential identifier detection is a heuristic, not a semantic classification. |
| Statistical validity | Statistical methods have their own input and sample-size restrictions (e.g., Shapiro–Wilk requires 3–5,000 values). Users must verify study design, independence, assumptions and interpretation. Correlation does not establish causation. |
| Sampling and validation | Full-data quality counts and IQR thresholds are not silently estimated from a sampled subset. Visualisations may display limited points, while model validation intentionally uses training/test partitions or folds. |
| History and persistence | Preparation history supports up to 30 actions per session, subject to existing safeguards. Database files persist locally, but full cross-session project reopening is not implemented. Refreshing or closing the interface clears the current preparation history; export important work first. |
| Storage | Source copies, working revisions, cache indexes, spill files and exports can accumulate. Disk usage can exceed the original upload size. Stop the app and back up important outputs before manually removing unused storage. |
| Deployment | The current local setup uses loopback addresses and a development server. Public hosting, authentication, role-based permissions and multi-user isolation have not been implemented or production-tested. Do not expose the current development setup directly to the internet. |

## Project structure

```text
analytics-workspace/
├── backend/
│   ├── server.R                 # Plumber API entry point
│   ├── setup.R                  # Core R dependency installation
│   ├── import.R                 # File import and validation
│   ├── storage.R                # DuckDB storage and retrieval
│   ├── quality.R                # Data quality checks
│   ├── cleaning.R               # R cleaning operations
│   ├── cleaning_disk.R          # Disk-backed cleaning workflow
│   ├── transformation.R        # Data preparation operations
│   ├── statistics.R            # Statistical methods
│   ├── statistics_v2.R         # Extended statistical methods
│   ├── classification.R        # Classification and evaluation
│   ├── prediction.R             # Prediction routines
│   ├── test_storage.R           # Storage regression tests
│   ├── test_cleaning_disk.R     # Cleaning regression tests
│   └── generate_large_test.R    # Synthetic CSV generator
├── frontend/
│   ├── src/                     # React and TypeScript components
│   ├── package.json             # Frontend dependencies and scripts
│   └── vite.config.ts           # Local API proxy and CSV streaming
├── Data/statstudio/             # Generated locally; excluded from Git
├── .gitignore
├── README.md
└── start.ps1                    # Windows application launcher
```

Additional R modules and UI components are omitted from this overview for brevity. The application writes local data to `Data/statstudio/`. It does not require a cloud database or send uploaded datasets to a cloud analytics service as part of the documented local workflow.

**Repository hygiene:** Keep datasets, local DuckDB databases, credentials, logs, backup folders, `node_modules` and compiled outputs out of version control. Review staged changes before committing. If necessary, add `*.duckdb`, `*.duckdb.wal`, `statstudio_synthetic_*.csv` and `StatStudio_Dummy_*.csv` to `.gitignore`; already tracked files need separate handling.

## Troubleshooting

| Problem | Suggested action |
| --- | --- |
| `Rscript.exe not found` | Check `Get-Command Rscript.exe` and add the actual R `bin` folder to `PATH`. |
| `node is not recognized` | Add the folder containing `node.exe` to `PATH` and verify `node --version`. |
| PowerShell blocks `start.ps1` | After reviewing and trusting the script, run `powershell -ExecutionPolicy Bypass -File .\start.ps1`. This applies to the launched process, not a permanent machine-wide policy. |
| Port 8000 or 5173 in use | Stop the previous Stat Studio process before restarting. |
| Memory budget exceeded | Use fewer required variables or a deliberately selected smaller dataset, or increase the budget only if sufficient RAM is available. No failed scan should be interpreted as zero findings. |
| DuckDB temporary home notice | Informational message about temporary extension and secret storage; it does not by itself indicate failure or imply that the dataset database is temporary. |
| Frontend build fails | Run `npm.cmd ci` and `npm.cmd run build` in `frontend`; inspect the first reported compilation error. |
| Missing or stale results | Verify the backend health endpoint, inspect its console, and check that the expected dataset revision is selected. Export unsaved work before refreshing. |

## Roadmap

- [x] Integrate persistent local DuckDB storage and chunked uploads.
- [x] Add disk-backed profiling and high-cardinality frequency pagination.
- [x] Optimise data quality scans and progressive issue counts (V5).
- [ ] Validate all cleaning, transformation, modelling, prediction and export workflows on large datasets.
- [ ] Benchmark 500 MB, 1 GB and 5 GB inputs with documented hardware and memory measurements.
- [ ] Expand memory-efficient R processing for advanced statistical methods.
- [ ] Implement cross-session project reopening and storage lifecycle management.
- [ ] Evaluate secure deployment and multi-user support.

---

**Stat Studio** — From raw data to statistical insight, with R for analysis and DuckDB for scalable local data management.
