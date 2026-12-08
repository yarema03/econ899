input_file <- file.path(data_dir,"clean_data.csv")
if (!file.exists(input_file)) stop("Missing clean_data.csv. Run programs/01_dataprep/main.R first.")

clean <- readr::read_csv(
  input_file,
  col_types = readr::cols(
    gvkey = readr::col_character(),
    datadate = readr::col_date(),
    rdq = readr::col_date(),
    ipodate = readr::col_date(),
    .default = readr::col_guess()
  ),
  show_col_types = FALSE
)

required_columns <- c(
  "gvkey", "datadate", "fyearq", "fqtr", "saleq", "oibdpq", "oiadpq",
  "oancfy", "capxy", "prccq", "cshoq", "dlcq", "dlttq",
  "pstkq", "cheq", "atq", "rdq"
)
missing_columns <- setdiff(required_columns, names(clean))
if (length(missing_columns)) stop("Missing required columns: ", paste(missing_columns, collapse = ", "))

stopifnot(
  !anyNA(clean$gvkey),
  !anyNA(clean$datadate),
  !anyDuplicated(clean[c("gvkey", "datadate")]),
  all(clean$saleq > 0, na.rm = TRUE)
)

original_n <- nrow(clean)
df <- clean %>% arrange(gvkey, datadate)

# Quarterly cash flow
# Check fiscal-quarter sequencing, not merely adjacent rows.
# The date constraint catches irregular transitions within the same fiscal year.
df <- df %>%
  group_by(gvkey, fyearq) %>%
  arrange(datadate, .by_group = TRUE) %>%
  mutate(
    has_prior_fiscal_quarter = !is.na(lag(fqtr)) &
      !is.na(fqtr) & fqtr %in% 2:4 &
      lag(fqtr) == fqtr - 1L &
      as.numeric(datadate - lag(datadate)) >= 60 &
      as.numeric(datadate - lag(datadate)) <= 120,
    cfo_q = case_when(
      fqtr == 1L ~ oancfy,
      has_prior_fiscal_quarter ~ oancfy - lag(oancfy),
      TRUE ~ NA_real_
    ),
    capex_q = case_when(
      fqtr == 1L ~ capxy,
      has_prior_fiscal_quarter ~ capxy - lag(capxy),
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup() %>%
  mutate(fcf_q = cfo_q - capex_q)

# Trailing sales, earnings and revenue growth
df <- df %>%
  group_by(gvkey) %>%
  arrange(datadate, .by_group = TRUE) %>%
  mutate(
    quarter_gap_days = as.numeric(datadate - lag(datadate)),
    adjacent_quarter = !is.na(quarter_gap_days) &
      quarter_gap_days >= 60 & quarter_gap_days <= 120 &
      !is.na(fqtr) & !is.na(lag(fqtr)) &
      fqtr == (lag(fqtr) %% 4L) + 1L,
    valid_ttm = !is.na(lag(adjacent_quarter, 2)) &
      adjacent_quarter & lag(adjacent_quarter, 1) &
      lag(adjacent_quarter, 2),
    valid_yoy = !is.na(lag(adjacent_quarter, 3)) &
      valid_ttm & lag(adjacent_quarter, 3) &
      as.numeric(datadate - lag(datadate, 4)) >= 330 &
      as.numeric(datadate - lag(datadate, 4)) <= 400,
    sales_ttm = if_else(
      valid_ttm,
      saleq + lag(saleq, 1) + lag(saleq, 2) + lag(saleq, 3),
      NA_real_
    ),
    ebitda_ttm = if_else(
      valid_ttm,
      oibdpq + lag(oibdpq, 1) + lag(oibdpq, 2) + lag(oibdpq, 3),
      NA_real_
    ),
    operating_income_ttm = if_else(
      valid_ttm,
      oiadpq + lag(oiadpq, 1) + lag(oiadpq, 2) + lag(oiadpq, 3),
      NA_real_
    ),
    fcf_ttm = if_else(
      valid_ttm,
      fcf_q + lag(fcf_q, 1) + lag(fcf_q, 2) + lag(fcf_q, 3),
      NA_real_
    ),
    revenue_growth_yoy = if_else(
      valid_yoy & !is.na(lag(saleq, 4)) & lag(saleq, 4) > 0,
      saleq / lag(saleq, 4) - 1,
      NA_real_
    )
  ) %>%
  ungroup()

# Operating profitability
df <- df %>%
  mutate(
    ebitda_margin = if_else(sales_ttm > 0, ebitda_ttm / sales_ttm, NA_real_),
    operating_margin = if_else(sales_ttm > 0,
                               operating_income_ttm / sales_ttm, NA_real_),
    fcf_margin = if_else(sales_ttm > 0, fcf_ttm / sales_ttm, NA_real_)
  )

# Enterprise value
df <- df %>%
  mutate(
    market_cap = if_else(
      !is.na(prccq) & prccq > 0 & !is.na(cshoq) & cshoq > 0,
      prccq * cshoq, NA_real_
    ),
    preferred_stock_missing = is.na(pstkq),
    ev_components_complete = !is.na(market_cap) &
      !is.na(dlcq) & !is.na(dlttq) & !is.na(cheq),
    enterprise_value = if_else(
      ev_components_complete,
      market_cap + dlcq + dlttq + coalesce(pstkq, 0) - cheq,
      NA_real_
    ),
    ev_sales = if_else(
      !is.na(enterprise_value) & enterprise_value > 0 &
        !is.na(sales_ttm) & sales_ttm > 0,
      enterprise_value / sales_ttm,
      NA_real_
    ),
    log_ev_sales = if_else(!is.na(ev_sales) & ev_sales > 0,
                           log(ev_sales), NA_real_)
  )

# Calendar year and comparison period
df <- df %>% mutate(calendar_year=year(datadate),post_2022=as.integer(datadate>=as.Date("2022-01-01")))
stopifnot(
  nrow(df) == original_n,
  !anyDuplicated(df[c("gvkey", "datadate")]),
  all(df$ev_sales[!is.na(df$ev_sales)] > 0),
  all(df$sales_ttm[!is.na(df$sales_ttm)] > 0)
)

write_csv(df,file.path(data_dir,"transformed_data.csv"),na="")
