# Growth, Profitability, and Firm Valuation

## Overview
This package contains the R programs intended to reproduce the tables, figures and empirical results in my ECON 899 paper. The consolidated package must be tested from raw data before submission.

## Data and code availability
I use Compustat North America Fundamentals Quarterly through [WRDS](https://wrds-www.wharton.upenn.edu/), 2010–2025. The original extract contains 627,637 observations and 21,193 firms. The data require institutional access. Raw and derived firm-level data are excluded from the public repository. Local copies may be present in the private working folder; do not commit or publish them.

Place the original, unmodified CSV in `data/raw_data/original_data.csv` (or a ZIP containing that CSV at `data/raw_data/original_data.csv.zip`). The original CSV has MD5 `d17661a78662f6b1ca54882043b9890d`. The extraction date and exact WRDS query settings were not recorded in the supplied scripts; an exact replication requires the original data vintage. See `data/raw_data/README.md` for the field list.

## Computational requirements
R 4.5.2 was used for the original analysis, with fixest 0.14.0, dplyr 1.2.1, readr 2.1.6, lubridate 1.9.4 and ggplot2 4.0.1. The setup script installs missing packages. `results/session_info.txt` records the versions actually used.

## Instructions for replicators
Open RStudio in the repository root. Run `source("programs/00_setup.R")` once, then `source("programs/01_main.R")` to reproduce the analysis. The main program runs data preparation, regressions, tables, figures and the appendix. Results are saved in `results/` and LaTeX exhibits in `results/paper_exhibits/`. No manual editing of results is intended. The master rebuilds the intermediate CSVs from the raw input. The numbered scripts in each subfolder run in the order specified in its main.R. The root configuration is programs/config.R; run from the repository root.

## Programs and results
- `programs/01_dataprep`: cleaning and variable construction.
- `programs/02_analysis`: Tables 1–5, Figures 1–3, and results discussed in the text.
- `programs/03_appendix`: sample selection (Table A1).
- `results`: generated numerical results and exhibits.

The earlier interest-rate models and exploratory specifications are not part of this package. The attempted wild bootstrap did not return valid inference and is not used to produce the reported results.

## List of tables and figures

| Exhibit | Program in `programs/02_analysis` | Output in `results/paper_exhibits` |
|---|---|---|
| Table 1 | `05_Table01.R`, `14_Tables.R` | `table1.tex` |
| Table 2 | `02_Table02_03.R`, `14_Tables.R` | `table2.tex` |
| Table 3 | `02_Table02_03.R`, `14_Tables.R` | `table3.tex` |
| Table 4 | `03_Table04.R`, `05_Table01.R`, `14_Tables.R` | `table4.tex` |
| Table 5 | `04_Table05.R`, `14_Tables.R` | `table5.tex` |
| Figure 1 | `02_Table02_03.R`, `10_Figure01.R` | `figure1.pdf` |
| Figure 2 | `03_Table04.R`, `07_Figure02_data.R`, `11_Figure02.R` | `figure2.pdf` |
| Figure 3 | `06_Figure03.R`, `12_Figure03_plot.R` | `figure3.pdf` |
| Table A1 | `programs/03_appendix/01_TableA1.R`, `main.R` | `tableA1.tex` |

The CSV exports contain the full-precision estimates and results discussed in the text. All outputs require the original Compustat extract.

## Verification
The scripts check the original and cleaned sample sizes, the common estimation sample, and 17 main interaction estimates and standard errors against the original exports. The consolidated scripts require an end-to-end test in R before submission. Figure formatting is reproduced in R using the same estimated curves and intervals; layout may differ slightly from the submitted PDFs.

README organization follows the [Social Science Data Editors template](https://social-science-data-editors.github.io/template_README/).

## Data access and citation
Use WRDS > Compustat > North America > Fundamentals Quarterly, with fiscal accounting dates covering 2010–2025 and the fields listed in `data/raw_data/README.md`. Include active and inactive records, and retain the format, currency and incorporation identifiers for the cleaning program. These are reconstruction instructions based on the supplied extract, not a verified copy of the original WRDS query. Exact reproduction requires the original extract or an identical data vintage; an authorized replicator may need to obtain it from the author subject to the data provider's terms.

S&P Global Market Intelligence. Compustat North America Fundamentals Quarterly [dataset]. Accessed via Wharton Research Data Services (WRDS). https://wrds-www.wharton.upenn.edu/

## Disclosure
AI assistance was used in consolidating, reviewing and formatting the R replication code and documentation. The author should review this disclosure and separately disclose the actual extent of AI assistance with the manuscript in accordance with the course rules.
