# Table 1
v <- c("ev_sales","log_ev_sales","revenue_growth_yoy",g,"ebitda_margin",m,"operating_margin","fcf_margin","sales_ttm","atq","enterprise_value","add_log_ev","add_log_sales","add_log_assets","add_ebitda_assets","add_ebitda_assets_w1")
l <- c("EV/Sales","Log(EV/Sales)","Growth (raw)","Growth (1/99)","EBITDA margin (raw)","EBITDA margin (5/95)","Operating margin","FCF margin","TTM sales (\\$M)","Assets (\\$M)","Enterprise value (\\$M)","Log(EV)","Log(TTM sales)","Log(assets)","EBITDA/assets (raw)","EBITDA/assets (1/99)")
rows <- lapply(seq_along(v),function(i){d<-filter(summary_new,variable==v[i]);a<-filter(d,period=="all");c(l[i],fmt_int(a$N),vapply(unlist(a[c("mean","sd","P1","median","P99")]),function(x)formatC(x,format="f",digits=2,big.mark=","),character(1)),sprintf("%.2f",d$median[d$period=="pre"]),sprintf("%.2f",d$median[d$period=="post"]))})
write_table("table1",c("Variable","N","Mean","SD","P1","Median","P99","2018--19","2022--25"),rows,"Common sample; period columns report medians. Ratios are decimals. Monetary amounts are USD millions.")
write_csv(summary_new,file.path(results_dir,"Table01.csv"))
# Table 2 and Table 4: pre, post and change
slope_rows <- function(id,vars,labels) unlist(lapply(seq_along(vars),function(i){z<-lapply(c("pre","post","change"),function(k)get_slope(id,paste(vars[i],k)));list(c(labels[i],vapply(z,function(a)paste0(fmt(a$estimate),star(a$p)),character(1))),c("",vapply(z,function(a)paste0("(",fmt(a$se),")"),character(1))))}),recursive=FALSE)
heads <- c("Fundamental","2018--19","2022--25","Difference")
write_table("table2",heads,slope_rows(ids[1],c(g,m),c("Revenue growth","EBITDA margin")),paste("Outcome: log(EV/Sales). 65,798 observations; 4,325 firms; 24 quarters. Growth capped 1/99; margin 5/95.",paste0("Equation~\\ref{eq:benchmark}. Within $R^2=",sprintf("%.2f",reg$within_R2[reg$model==ids[1]]),"$ ."),notes))
write_csv(filter(ct,model==ids[1]),file.path(results_dir,"Table02.csv"))
# Table 3
mvars <- c(m,m,m,"add_ebitda_assets_w5","add_ebitda_assets_w1",m,"add_ebitda_assets_w5")
rows <- lapply(seq_along(ids),function(i)c(labels[i],cell(get_slope(ids[i],paste(g,"change"))),cell(get_slope(ids[i],paste(mvars[i],"change")))))
f_test <- filter(jt,model==ids[3],test=="unit sales elasticity and no period change");stopifnot(nrow(f_test)==1L)
pfmt <- function(x) if(x<.001) "$<0.001$" else sprintf("%.3f",x)
rows <- c(list("Panel A. Period interactions"),rows,list("Panel B. Sales proportionality tests: model (3)",c("Restriction","Statistic","$p$"),c("Earlier elasticity $\\theta=1$",sprintf("$t=%.1f$",sales_tests$t[1]),pfmt(sales_tests$p[1])),c("Constant elasticity $\\kappa=0$",sprintf("$t=%.1f$",sales_tests$t[2]),pfmt(sales_tests$p[2])),c("Joint restriction",sprintf("$F(2,%d)=%.0f$",f_test$df2,f_test$F),pfmt(f_test$p))))
write_table("table3",c("Specification","Growth change","Profitability change"),rows,paste("Common sample: 65,798 observations, 4,325 firms, 24 quarters. Model (1) is the Table 2 benchmark. Earlier sales elasticity:",cell(get_coef(ids[3],"add_log_sales")),"; change:",cell(get_coef(ids[3],interaction_term(scale_b2,"add_log_sales","post_2022"))),".",notes))
write_csv(filter(ct,model %in% ids),file.path(results_dir,"Table03.csv"))
# Table 4
rows <- slope_rows("preferred",c(g,"add_margin_neg","add_margin_pos"),c("Revenue growth","Negative EBITDA/assets","Positive EBITDA/assets"))
for(term in c("add_log_sales",interaction_term(z0,"add_log_sales","post_2022"))){x<-get_coef("preferred",term);rows<-c(rows,list(c(if(term=="add_log_sales")"Earlier sales elasticity" else "Change in sales elasticity","","",cell(x))))}
for(test in c("joint linearity across both periods","joint change in profitability slopes")){x<-filter(jt,model=="preferred",.data$test==.env$test);stopifnot(nrow(x)==1L);rows<-c(rows,list(c(if(test=="joint linearity across both periods")"Joint linearity test" else "Joint test of unchanged profitability slopes","","",sprintf("$F=%.1f$",x$F))))}
rows<-c(rows,list(c("Profit-side minus loss-side change","","",cell(get_slope("preferred","difference in slope changes")))))
write_table("table4",heads,rows,paste("Outcome: log(EV). 65,798 observations; 4,325 firms; 24 quarters. Growth and EBITDA/assets capped 1/99.",paste0("Equation~\\ref{eq:preferred}. Within $R^2=",sprintf("%.2f",reg$within_R2[reg$model=="preferred"]),"$ ."),notes))
write_csv(filter(ct,model=="preferred"),file.path(results_dir,"Table04.csv"))
# Table 5
rob_ids <- c("preferred","sales_and_assets","profitability_w5","raw_profitability","raw_growth","sales_floor_5m","common_firms","stable_coverage","full_recent","equal_length","short_equal","operating_matched_EBITDA","operating_assets","timing_current_matched","timing_prior_predictors","timing_prior_book_proxy")
rob_labels <- c("Preferred","Add log assets and interaction","Profitability capped 5/95","Raw EBITDA/assets","Raw growth","Sales at least \\$5M","Common firms","Stable coverage","Full 2018--2025","2016--19 vs. 2022--25","2018--19 vs. 2022--23","Matched EBITDA","Operating income/assets","Current, matched","Prior predictors","Prior book proxy")
sections <- c("A. Model specification","B. Variable construction","C. Sample composition","D. Alternative periods","E. Alternative profitability","F. Information timing")
rows <- list()
for(i in seq_along(rob_ids)){
 j<-match(i,c(1,3,7,9,12,14));if(!is.na(j))rows<-c(rows,list(sections[j]))
 id<-rob_ids[i]; gv<-if(id=="raw_growth")"revenue_growth_yoy" else if(id %in% c("timing_prior_predictors","timing_prior_book_proxy"))"add_growth_public" else g
 z<-lapply(c(gv,"add_margin_neg","add_margin_pos"),function(x)get_slope(id,paste(x,"change")))
 rows<-c(rows,list(c(rob_labels[i],fmt_int(z[[1]]$N),fmt_int(z[[1]]$firms),vapply(z,cell,character(1)))))
}
write_table("table5",c("Specification","N","Firms","Growth change","Loss-side change","Profit-side change"),rows,paste("Default caps 1/99. All models retain period-specific sales controls. Stable coverage: at least four earlier and eight later quarters.",notes))
write_csv(rob,file.path(results_dir,"Table05.csv"))
