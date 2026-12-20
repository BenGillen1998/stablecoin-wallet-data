# Software

Use Python 3.12 and R 4.5.1 for the documented commands. Python display and
reporting code uses NumPy, SciPy, pandas, matplotlib and PyMuPDF.
`python-observed.txt` records versions used for local validation; it is not a
complete transitive lock.

R analysis dependencies include glmmTMB/TMB, Rcpp, Matrix, survival, data.table,
duckdb, DBI, jsonlite, arrow, curl and the tidyverse packages imported by the
data-construction scripts. Synthetic boundary/linear-programming checks also
use lpSolve. A working C++ toolchain is needed for fine-grid endpoint fitting.
Run `Rscript --vanilla tools/check_environment.R` to inspect installed packages.
Missing dependencies are not installed automatically.

`renv.observed.lock` is the retained October cluster inventory. It was not
recreated from a clean environment and is not proof of the package versions
used for every later fit. The numerical production workflow has not been
revalidated after restoring this lock.

Local December checks used glmmTMB 1.1.11, survival 3.8.3, data.table 1.18.4,
duckdb 1.3.2, DBI 1.2.3, jsonlite 2.0.0 and arrow 21.0.0.1. Some holding tests
used an existing separate lpSolve library. Supply `--r-library` to
`tools/run_checks.py` if that dependency is installed outside the default
library. Do not confuse the local validation environment with the original
full-population fitting environment.
