# Import Compustat
zip_path <- file.path(raw_dir, "original_data.csv.zip")
csv_path <- file.path(raw_dir, "original_data.csv")

# Verify the original data vintage when the uncompressed CSV is supplied.
if (file.exists(csv_path) && !file.exists(zip_path)) {
  stopifnot(unname(tools::md5sum(csv_path)) == "d17661a78662f6b1ca54882043b9890d")
}
# Accept either original WRDS ZIP or its unmodified extracted CSV.
if (file.exists(zip_path)) {
  zip_contents <- unzip(zip_path, list = TRUE)$Name
  csv_files <- zip_contents[grepl("\\.csv$", zip_contents, ignore.case = TRUE)]
  stopifnot(length(csv_files) == 1L)
  input_connection <- unz(zip_path, csv_files)
} else if (file.exists(csv_path)) {
  input_connection <- csv_path
} else {
  stop("Original WRDS input is missing. Place ", zip_path,
       " or ", csv_path, " next to this Rmd file.")
}

raw <- read_csv(
  input_connection,
  col_types = cols(
    gvkey = col_character(),
    cik = col_character(),
    tic = col_character(),
    fic = col_character(),
    datadate = col_date(),
    rdq = col_date(),
    ipodate = col_date(),
    pdateq = col_date(),
    .default = col_guess()
  ),
  show_col_types = FALSE,
  progress = FALSE
)

required_columns <- c(
  "gvkey", "datadate", "fic", "sic", "indfmt", "datafmt",
  "consol", "curcdq", "saleq", "fyearq", "fqtr", "fyr", "xrdq"
)
stopifnot(all(required_columns %in% names(raw)))

# Sample restrictions
count_sample <- function(data, stage) {
  tibble(stage = stage, observations = nrow(data),
         companies = n_distinct(data$gvkey))
}

selection <- count_sample(raw, "Original WRDS extraction")

us <- raw %>%
  filter(fic == "USA")
selection <- bind_rows(selection, count_sample(us, "U.S. incorporation"))

standard <- us %>%
  filter(indfmt == "INDL", datafmt == "STD",
         consol == "C", curcdq == "USD")
selection <- bind_rows(
  selection, count_sample(standard, "Standard consolidated industrial / USD")
)

nonfinancial <- standard %>%
  mutate(sic_num = suppressWarnings(as.integer(sic))) %>%
  filter(!is.na(sic_num), !(sic_num >= 6000 & sic_num <= 6999))
selection <- bind_rows(
  selection, count_sample(nonfinancial, "Exclude financial SIC 6000–6999")
)

eligible <- nonfinancial %>%
  filter(!is.na(saleq), saleq > 0)
selection <- bind_rows(
  selection, count_sample(eligible, "Require positive quarterly sales")
)

# Duplicate firm-date records
# 4A. Exact-row duplicates: safe to remove.
exact_rows_removed <- nrow(eligible) - nrow(distinct(eligible))
deduplicated <- distinct(eligible)

# 4B. Identify unresolved company-date groups after exact-row removal.
duplicate_groups <- deduplicated %>%
  count(gvkey, datadate, name = "n_records") %>%
  filter(n_records > 1L)

# Retain *all* excluded records in memory for the report (no separate export).
excluded_records <- deduplicated %>%
  semi_join(duplicate_groups, by = c("gvkey", "datadate")) %>%
  arrange(gvkey, datadate, fyearq, fqtr, fyr)

# 4C. Remove all records for unresolved company-date groups.
clean <- deduplicated %>%
  anti_join(duplicate_groups, by = c("gvkey", "datadate")) %>%
  arrange(gvkey, datadate)

# Assert uniqueness: never silently proceed with duplicate company-dates.
stopifnot(
  nrow(clean) == nrow(deduplicated) - nrow(excluded_records),
  !anyDuplicated(clean[c("gvkey", "datadate")])
)

clean <- clean %>% mutate(has_excluded_fiscal_date = gvkey %in% unique(duplicate_groups$gvkey), calendar_year = year(datadate))
selection <- bind_rows(selection, count_sample(deduplicated, "Remove exact duplicates"), count_sample(clean, "Remove ambiguous firm-date records"))
stopifnot(nrow(raw)==627637L, n_distinct(raw$gvkey)==21193L, nrow(clean)==239361L, n_distinct(clean$gvkey)==7905L, nrow(duplicate_groups)==69L)
write_csv(selection, file.path(data_dir,"cleaning_counts.csv"))
write_csv(clean, file.path(data_dir,"clean_data.csv"))
