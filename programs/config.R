# Run from the repository root.
root <- normalizePath(".",mustWork=TRUE)
raw_dir <- file.path(root,"data","raw_data")
data_dir <- file.path(root,"data","data_for_analysis")
results_dir <- file.path(root,"results")
exhibit_dir <- file.path(results_dir,"paper_exhibits")
for (d in c(raw_dir,data_dir,results_dir,exhibit_dir)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
packages <- c("dplyr","readr","lubridate","fixest","ggplot2","scales")

load_packages <- function() {
  stopifnot(all(vapply(packages,requireNamespace,logical(1),quietly=TRUE)))
  invisible(lapply(packages,library,character.only=TRUE))
  options(dplyr.summarise.inform=FALSE)
}
