z_benchmark <- run_period("scale_A_ratio",scale_data,group="denominator")
stopifnot(abs(coef(z_benchmark)[interaction_term(z_benchmark,g,"post_2022")]+.036167)<.000001)
run_period("scale_B_free_sales",scale_data,y="add_log_ev",extra="+ add_log_sales",group="denominator")
scale_b2 <- run_period("scale_B2_sales_post",scale_data,y="add_log_ev",
 extra="+ add_log_sales + add_log_sales:post_2022",group="denominator")
# Testing the implicit unit sales elasticity and no period change:
# a one-unit shift in the coefficient vector for the Wald null.
for(kind in "two_way"){
 cv <- if(kind=="firm") ~gvkey else ~gvkey+calendar_quarter
 terms <- c("add_log_sales",interaction_term(scale_b2,"add_log_sales","post_2022"))
 b <- coef(scale_b2)[terms]-c(1,0)
 S <- vcov(scale_b2,vcov=cv)[terms,terms]
 df <- degrees_freedom(scale_b2,type="t",vcov=cv)
 stat <- tryCatch(sum(backsolve(chol(S),b,transpose=TRUE)^2)/2,error=function(e) NA_real_)
 joint_tests[[length(joint_tests)+1L]] <- tibble(model="scale_B2_sales_post",cluster=kind,
  test="unit sales elasticity and no period change",F=stat,df1=2,df2=df,p=pf(stat,2,df,lower.tail=FALSE))
}
run_period("scale_C_assets_margin_w5",scale_data,y="add_log_ev",mvar="add_ebitda_assets_w5",
 extra="+ add_log_sales + add_log_sales:post_2022",group="denominator")
run_period("scale_C2_assets_margin_w1",scale_data,y="add_log_ev",mvar="add_ebitda_assets_w1",
 extra="+ add_log_sales + add_log_sales:post_2022",group="denominator")
run_period("scale_D_EV_assets",scale_data,y="add_log_ev_assets",group="denominator")
# Asset scale as another conditioning variable, not a causal control.
run_period("scale_E_sales_assets",scale_data,y="add_log_ev",mvar="add_ebitda_assets_w5",
 extra="+ add_log_sales + add_log_sales:post_2022 + add_log_assets + add_log_assets:post_2022",
 group="denominator")


# Individual sales restrictions
sales_terms <- c("add_log_sales", interaction_term(scale_b2,"add_log_sales","post_2022"))
sales_b <- coef(scale_b2)[sales_terms]
sales_se <- sqrt(diag(vcov(scale_b2,vcov=~gvkey+calendar_quarter)[sales_terms,sales_terms]))
sales_df <- degrees_freedom(scale_b2,type="t",vcov=~gvkey+calendar_quarter)
sales_t <- (sales_b-c(1,0))/sales_se
sales_tests <- tibble(restriction=c("Earlier elasticity equals one","Constant elasticity"),estimate=unname(sales_b),se=unname(sales_se),t=unname(sales_t),df=sales_df,p=2*pt(-abs(sales_t),sales_df))
write_csv(sales_tests,file.path(results_dir,"sales_restrictions.csv"))
