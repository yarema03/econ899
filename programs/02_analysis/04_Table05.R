run_scale("sales_and_assets",scale_data,extra=asset_controls)
run_scale("profitability_w5",scale_data,margin="add_ebitda_assets_w5")
run_scale("raw_profitability",scale_data,margin="add_ebitda_assets")
run_scale("raw_growth",scale_data,gvar="revenue_growth_yoy")
run_scale("sales_floor_5m",filter(scale_data,sales_ttm>=5))
run_scale("common_firms",scale_data %>% group_by(gvkey) %>% filter(n_distinct(post_2022)==2) %>% ungroup())
run_scale("stable_coverage",scale_data %>% group_by(gvkey) %>% filter(n_distinct(calendar_quarter[post_2022==0])>=4,n_distinct(calendar_quarter[post_2022==1])>=8) %>% ungroup())
for(id in c("full_recent","equal_length","short_equal")) {
 yrs <- switch(id,full_recent=2018:2025,equal_length=c(2016:2019,2022:2025),short_equal=c(2018:2019,2022:2023))
 run_scale(id,matched(filter(analysis_data,calendar_year%in%yrs),scale_vars))
}
# Alternative profitability: matched EBITDA and operating income/assets.
stopifnot("operating_income_ttm" %in% names(analysis_data))
analysis_data <- analysis_data %>% mutate(add_operating_assets=if_else(is.finite(atq)&atq>0,operating_income_ttm/atq,NA_real_),add_operating_assets_w1=winsorize(add_operating_assets))
alt <- matched(filter(analysis_data,calendar_year%in%c(2018:2019,2022:2025)),c(scale_vars,"add_operating_assets_w1"))
run_scale("operating_matched_EBITDA",alt)
run_scale("operating_assets",alt,margin="add_operating_assets_w1")
# Information timing: build lags before selecting the comparison window.
analysis_data <- analysis_data %>% group_by(gvkey) %>% arrange(datadate,.by_group=TRUE) %>% mutate(
 add_assets_margin_public=if_else(add_prior_public,lag(add_ebitda_assets_w1),NA_real_),
 add_sales_public=if_else(add_prior_public,lag(add_log_sales),NA_real_),
 add_log_ev_public=positive_log(add_ev_public)) %>% ungroup()
timing2 <- matched(filter(analysis_data,calendar_year%in%c(2018:2019,2022:2025)),c(scale_vars,"add_assets_margin_public","add_sales_public","add_growth_public","add_log_ev_public"))
run_scale("timing_current_matched",timing2,group="timing")
# Prior sales and prior profitability; current EV includes contemporaneous book components.
run_scale("timing_prior_predictors",timing2,margin="add_assets_margin_public",gvar="add_growth_public",extra="+ add_sales_public + add_sales_public:post_2022",group="timing")
# Prior accounting EV proxy; RDQ is not proof that every item was disclosed.
run_scale("timing_prior_book_proxy",timing2,y="add_log_ev_public",margin="add_assets_margin_public",gvar="add_growth_public",extra="+ add_sales_public + add_sales_public:post_2022",group="timing")

# Leave one calendar quarter out
for(q in sort(unique(scale_data$calendar_quarter))) run_scale(paste0("LOO_",q),filter(scale_data,calendar_quarter!=q),group="LOO")
