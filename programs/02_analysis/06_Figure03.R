annual <- matched(filter(analysis_data,calendar_year%in%2018:2025),scale_vars) %>% mutate(add_margin_neg=pmin(add_ebitda_assets_w1,0),add_margin_pos=pmax(add_ebitda_assets_w1,0))
annual_vars <- c(g,"add_margin_neg","add_margin_pos","add_log_sales")
terms <- annual_vars
for(x in annual_vars) for(yr in 2019:2025){
 nm <- paste0("add_",x,"_Y",yr); annual[[nm]] <- annual[[x]]*as.integer(annual$calendar_year==yr); terms <- c(terms,nm)
}
za <- fit(annual,y="add_log_ev",r=paste(terms,collapse=" + "))
register("annual_scale_piecewise",za,annual,"annual")
aw <- function(x,yr) if(yr==2018) setNames(1,x) else setNames(c(1,1),c(x,paste0("add_",x,"_Y",yr)))
combine <- function(...) {w<-unlist(list(...)); a<-tapply(w,names(w),sum); setNames(as.numeric(a),dimnames(a)[[1]])}
for(x in annual_vars){
 for(yr in 2018:2025){
  contrast("annual_scale_piecewise",za,annual,paste(x,yr,"slope"),aw(x,yr))
  if(yr>2018) contrast("annual_scale_piecewise",za,annual,paste(x,yr,"minus",yr-1),combine(aw(x,yr),-aw(x,yr-1)))
 }
 pre <- combine(aw(x,2018)/2,aw(x,2019)/2)
 post <- do.call(combine,lapply(2022:2025,function(yr) aw(x,yr)/4))
 contrast("annual_scale_piecewise",za,annual,paste(x,"equal-year post minus pre"),combine(post,-pre))
}
