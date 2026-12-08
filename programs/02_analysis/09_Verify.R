# Check the main estimates against the original analysis.
expected <- tibble::tribble(
 ~model, ~contrast, ~expected_estimate, ~expected_se,
 "scale_A_ratio", "revenue_growth_w1 change", -0.0361674759506, 0.0166073851251,
 "scale_A_ratio", "ebitda_margin_w5 change", 0.119550065453, 0.0279915866462,
 "scale_B_free_sales", "revenue_growth_w1 change", 0.000152729021111, 0.0141949758714,
 "scale_B_free_sales", "ebitda_margin_w5 change", 0.123118399209, 0.0250476084679,
 "scale_B2_sales_post", "revenue_growth_w1 change", 0.00357208643378, 0.0140676131318,
 "scale_B2_sales_post", "ebitda_margin_w5 change", 0.0732150708446, 0.0258883441301,
 "scale_C_assets_margin_w5", "revenue_growth_w1 change", 0.0128210556062, 0.0149842566077,
 "scale_C_assets_margin_w5", "add_ebitda_assets_w5 change", 0.766030162434, 0.110694957647,
 "scale_C2_assets_margin_w1", "revenue_growth_w1 change", 0.00678857505769, 0.0150586147603,
 "scale_C2_assets_margin_w1", "add_ebitda_assets_w1 change", 0.226265821456, 0.0581844018754,
 "scale_D_EV_assets", "revenue_growth_w1 change", -0.0244588132319, 0.0149165498637,
 "scale_D_EV_assets", "ebitda_margin_w5 change", 0.147671824833, 0.020184537877,
 "scale_E_sales_assets", "revenue_growth_w1 change", -0.00258442878262, 0.0133257932263,
 "scale_E_sales_assets", "add_ebitda_assets_w5 change", 0.643330552343, 0.10888672641,
 "preferred", "revenue_growth_w1 change", 0.0078545248061, 0.0149914675036,
 "preferred", "add_margin_neg change", 0.171855957568, 0.060621177273,
 "preferred", "add_margin_pos change", 1.02651584454, 0.214629397069
)
verified <- left_join(expected, select(ct,model,contrast,estimate,se),by=c("model","contrast"))
verified$pass <- with(verified, abs(estimate-expected_estimate)<1e-6 & abs(se-expected_se)<1e-5)
write_csv(verified,file.path(results_dir,"verification.csv"))
stopifnot(nrow(verified)==nrow(expected),all(verified$pass))
