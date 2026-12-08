source("programs/config.R")
load_packages()
source("programs/01_dataprep/main.R")
source("programs/02_analysis/main.R")
source("programs/03_appendix/main.R")
capture.output(sessionInfo(),file=file.path(results_dir,"session_info.txt"))

# Check that every manuscript exhibit was produced.
expected_exhibits <- c(paste0("table", 1:5, ".tex"), "tableA1.tex", paste0("figure", 1:3, ".pdf"))
stopifnot(all(file.exists(file.path(exhibit_dir, expected_exhibits))))
message("Replication finished. Check results/verification.csv and the paper exhibits.")
