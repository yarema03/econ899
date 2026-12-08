vars <- c("ev_sales","log_ev_sales","operating_margin","fcf_margin","enterprise_value","add_log_ev","sales_ttm","add_log_sales","atq","add_log_assets","revenue_growth_yoy",g,"ebitda_margin","ebitda_margin_w5","add_ebitda_assets","add_ebitda_assets_w1")
summary_new <- bind_rows(lapply(c("all","pre","post"),function(period){
 d <- if(period=="all") scale_data else filter(scale_data,post_2022==as.integer(period=="post"))
 bind_rows(lapply(vars,function(x){v<-d[[x]];v<-v[is.finite(v)];q<-quantile(v,c(.01,.25,.5,.75,.99),names=FALSE);tibble(period=period,variable=x,N=length(v),mean=mean(v),sd=sd(v),P1=q[1],P25=q[2],median=q[3],P75=q[4],P99=q[5])}))
}))
write_csv(summary_new,file.path(results_dir,"table_summary_scale.csv"))
seg <- scale_data %>% mutate(segment=case_when(add_ebitda_assets<0~"negative",add_ebitda_assets>0~"positive",TRUE~"zero")) %>% group_by(post_2022,segment) %>% summarise(N=n(),firms=n_distinct(gvkey),P10=quantile(add_ebitda_assets_w1,.1),P25=quantile(add_ebitda_assets_w1,.25),median=median(add_ebitda_assets_w1),P75=quantile(add_ebitda_assets_w1,.75),P90=quantile(add_ebitda_assets_w1,.9),.groups="drop") %>% group_by(post_2022) %>% mutate(share=N/sum(N)) %>% ungroup()
write_csv(seg,file.path(results_dir,"table_profitability_segments.csv"))
cuts2 <- bind_rows(lapply(c("add_ebitda_assets","revenue_growth_yoy"),function(x){
 lim<-quantile(analysis_data[[x]][is.finite(analysis_data[[x]])],c(.01,.99),names=FALSE)
 scale_data %>% group_by(post_2022) %>% summarise(variable=x,lower=lim[1],upper=lim[2],N=n(),below=sum(.data[[x]]<lim[1]),above=sum(.data[[x]]>lim[2]),share_capped=(below+above)/N,.groups="drop")
}))
write_csv(cuts2,file.path(results_dir,"table_scale_cutoffs.csv"))
# Common within-segment interquartile range (intersection of period-specific IQRs).
iqr_ranges <- list()
for(s in c("negative","positive")){
 dd<-filter(seg,segment==s); low<-max(dd$P25); high<-min(dd$P75)
 if(nrow(dd)!=2||high<=low) next
 iqr_ranges[[s]] <- tibble(segment=s,lower=low,upper=high,difference=high-low)
 x<-if(s=="negative") "add_margin_neg" else "add_margin_pos"; j<-interaction_term(z0,x,"post_2022")
 for(p in 0:1){w<-setNames(high-low,x);if(p==1)w<-c(w,setNames(high-low,j));contrast("preferred",z0,scale_data,paste("economic IQR",s,p),w)}
 contrast("preferred",z0,scale_data,paste("economic IQR",s,"change"),setNames(high-low,j))
}
write_csv(bind_rows(iqr_ranges),file.path(results_dir,"table_economic_ranges.csv"))
