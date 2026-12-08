zr<-piece("ratio_matched",scale_data,group="figure")
plot_grid <- function(z,margin,model_label){
 # Common central support separately on each side of zero, avoiding a tail-dominated plot.
 d<-scale_data %>% mutate(x=.data[[margin]])
 neg<-d %>% filter(x<0) %>% group_by(post_2022) %>% summarise(lo=quantile(x,.25),hi=quantile(x,.95),.groups="drop")
 pos<-d %>% filter(x>0) %>% group_by(post_2022) %>% summarise(lo=quantile(x,.05),hi=quantile(x,.75),.groups="drop")
 stopifnot(nrow(neg)==2,nrow(pos)==2)
 bounds<-c(max(neg$lo),min(pos$hi));stopifnot(bounds[1]<0,bounds[2]>0)
 grid<-expand.grid(x=sort(unique(c(seq(bounds[1],0,length.out=101),seq(0,bounds[2],length.out=101)))),post_2022=0:1)
 b<-coef(z);V<-vcov(z,vcov=~gvkey+calendar_quarter);df<-degrees_freedom(z,type="t",vcov=~gvkey+calendar_quarter)
 pred<-t(vapply(seq_len(nrow(grid)),function(i){x<-grid$x[i];p<-grid$post_2022[i];L<-setNames(rep(0,length(b)),names(b)); for(nm in c("add_margin_neg","add_margin_pos")){v<-if(nm=="add_margin_neg")min(x,0)else max(x,0);L[nm]<-v;L[interaction_term(z,nm,"post_2022")]<-p*v};est<-sum(L*b);vv<-drop(t(L)%*%V[names(b),names(b)]%*%L);se<-if(vv>=0)sqrt(vv)else NA_real_;c(estimate=est,lo=est-qt(.975,df)*se,hi=est+qt(.975,df)*se)},numeric(3)))
 bind_cols(as_tibble(grid),as_tibble(pred)) %>% mutate(model=model_label,period=if_else(post_2022==0,"2018–2019","2022–2025"))
}
pg<-bind_rows(plot_grid(zr,"ebitda_margin_w5","A. Log(EV/Sales): EBITDA/Sales (%)"),plot_grid(z0,"add_ebitda_assets_w1","B. Log(EV): EBITDA/Assets (%)"))
write_csv(pg,file.path(results_dir,"figure_piecewise_comparison_data.csv"))
