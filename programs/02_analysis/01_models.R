data <- read_csv(file.path(data_dir,"transformed_data.csv"), col_types=cols(
  gvkey=col_character(), datadate=col_date(), rdq=col_date(), .default=col_guess()),
  show_col_types=FALSE)
needed <- c("gvkey","datadate","rdq","sic_num","calendar_year","post_2022",
 "log_ev_sales","ev_sales","enterprise_value","market_cap","sales_ttm","ebitda_ttm",
 "atq","revenue_growth_yoy","ebitda_margin","operating_margin","fcf_margin",
 "adjacent_quarter","dlcq","dlttq","pstkq","cheq")
stopifnot(all(needed %in% names(data)), !anyDuplicated(data[c("gvkey","datadate")]))
stopifnot(all(!is.na(data$datadate)), all(!is.na(data$gvkey)))
stopifnot(all(data$post_2022 == as.integer(data$datadate >= as.Date("2022-01-01"))))
stopifnot(all(data$calendar_year == year(data$datadate)))

# Winsorization and panel identifiers
winsorize <- function(x, lower=.01, upper=.99) {
  z <- x[is.finite(x)]
  if(!length(z)) stop("No finite values for winsorization.")
  limits <- quantile(z,c(lower,upper),names=FALSE)
  x[!is.finite(x)] <- NA_real_
  pmin(pmax(x,limits[1]),limits[2])
}
positive_log <- function(x) {x[!is.finite(x)|x<=0] <- NA_real_; log(x)}
analysis_data <- data %>% filter(calendar_year %in% 2011:2025) %>%
 mutate(
  revenue_growth_w1=winsorize(revenue_growth_yoy,.01,.99),
  ebitda_margin_w5=winsorize(ebitda_margin,.05,.95),
  calendar_quarter=paste0(year(datadate),"-Q",quarter(datadate)),
  industry=case_when(
    sic_num>=100 & sic_num<=999 ~ "Agriculture",
    sic_num>=1000 & sic_num<=1499 ~ "Mining",
    sic_num>=1500 & sic_num<=1799 ~ "Construction",
    sic_num>=2000 & sic_num<=3999 ~ "Manufacturing",
    sic_num>=4000 & sic_num<=4999 ~ "Transportation & Utilities",
    sic_num>=5000 & sic_num<=5199 ~ "Wholesale Trade",
    sic_num>=5200 & sic_num<=5999 ~ "Retail Trade",
    sic_num>=7000 & sic_num<=8999 ~ "Services",
    TRUE ~ "Other"),
  industry_quarter=interaction(industry,calendar_quarter,drop=TRUE),
  add_log_ev=positive_log(enterprise_value),
  add_log_sales=positive_log(sales_ttm),
  add_log_assets=positive_log(atq),
  add_log_ev_assets=add_log_ev-add_log_assets,
  add_ebitda_assets=if_else(is.finite(atq)&atq>0,ebitda_ttm/atq,NA_real_),
  add_ebitda_assets_w1=winsorize(add_ebitda_assets,.01,.99),
  add_ebitda_assets_w5=winsorize(add_ebitda_assets,.05,.95)
 )
# Lags must be built BEFORE filtering away pandemic years.
analysis_data <- analysis_data %>% group_by(gvkey) %>% arrange(datadate,.by_group=TRUE) %>%
 mutate(
  add_prior_public=!is.na(adjacent_quarter)&adjacent_quarter&
    !is.na(lag(rdq)) & !is.na(lag(datadate)) &
    lag(rdq)>=lag(datadate) & lag(rdq)<=datadate,
  add_growth_public=if_else(add_prior_public,lag(revenue_growth_w1),NA_real_),
  # Proxy EV uses current observed market capitalization, prior reported book items.
  # Not exact announcement-aligned EV: RDQ does not prove all book items were released.
  add_ev_public=if_else(add_prior_public,
    market_cap+lag(dlcq)+lag(dlttq)+coalesce(lag(pstkq),0)-lag(cheq),NA_real_)
 ) %>% ungroup()
preferred_data <- analysis_data %>% filter(calendar_year %in% c(2018:2019,2022:2025))

# Explicitly remove recursive FE singletons so matching is exact.
complete <- function(d,vars) {
  stopifnot(all(vars %in% names(d)))
  d %>% filter(if_all(all_of(vars),~is.finite(.x)))
}
prune <- function(d, fes=c("gvkey","industry_quarter")) {
  repeat {
    n <- nrow(d)
    for(f in fes) d <- d %>% group_by(.data[[f]]) %>% filter(n()>1L) %>% ungroup()
    if(nrow(d)==n) break
  }
  if(!nrow(d)) stop("Empty estimation sample.")
  d
}
base_vars <- c("log_ev_sales","revenue_growth_w1","ebitda_margin_w5")
matched <- function(d,vars=base_vars) prune(complete(d,vars))

g <- "revenue_growth_w1"; m <- "ebitda_margin_w5"
rhs <- function(g,m,p="post_2022") paste(g,m,paste0(g,":",p),paste0(m,":",p),sep=" + ")
fit <- function(d,y="log_ev_sales",r=rhs(g,m),fe="gvkey + industry_quarter") {
  f <- as.formula(paste(y,"~",r,if(nzchar(fe)) paste("|",fe) else ""))

  keep <- unique(c(all.vars(f),"gvkey","calendar_quarter"))
  fit_data <- as.data.frame(d[,keep,drop=FALSE])
  z <- feols(f,data=fit_data,vcov=~gvkey+calendar_quarter,fixef.rm="none",data.save=TRUE)
  if(nobs(z)!=nrow(d)) stop("Unexpected estimation-row deletion; check model inputs.")
  z
}
# Model estimates and contrasts
registry <- list(); coefficients <- list(); contrasts <- list(); joint_tests <- list()
register <- function(id,z,d,group) {
 
 registry[[id]] <<- tibble(model=id,group=group,N=nrow(d),firms=n_distinct(d$gvkey),
   quarters=n_distinct(d$calendar_quarter),pre_N=sum(d$post_2022==0),post_N=sum(d$post_2022==1),
   within_R2=tryCatch(as.numeric(fitstat(z,"wr2")[[1]]),error=function(e) NA_real_),
   formula=paste(deparse(formula(z)),collapse=" "))
 for(kind in "two_way") {
   cv <- if(kind=="firm") ~gvkey else ~gvkey+calendar_quarter
   ct <- coeftable(z,vcov=cv)
   ci <- confint(z,vcov=cv)
   coefficients[[paste(id,kind)]] <<- tibble(model=id,cluster=kind,term=rownames(ct),
     estimate=ct[,1],se=ct[,2],statistic=ct[,3],p=ct[,4],lo=ci[rownames(ct),1],hi=ci[rownames(ct),2])
 }
 invisible(z)
}
# Named weights; interaction names can appear in either order.
interaction_term <- function(z,a,b) {
  choices <- c(paste(a,b,sep=":"),paste(b,a,sep=":"))
  hit <- intersect(choices,names(coef(z)))
  if(length(hit)!=1) stop("Missing/ambiguous interaction: ",a," × ",b)
  hit
}
contrast <- function(id,z,d,label,w,kind="two_way") {
  cv <- if(kind=="firm") ~gvkey else ~gvkey+calendar_quarter
  b <- coef(z); V <- vcov(z,vcov=cv)
  if(!all(names(w)%in%names(b))) stop("Missing contrast term: ",label)
  L <- setNames(rep(0,length(b)),names(b)); L[names(w)] <- w
  est <- sum(L*b); variance <- drop(t(L)%*%V[names(b),names(b)]%*%L)
  df <- fixest::degrees_freedom(z,type="t",vcov=cv)
  se <- if(is.finite(variance)&&variance>0) sqrt(variance) else NA_real_
  crit <- qt(.975,df)
  contrasts[[length(contrasts)+1L]] <<- tibble(model=id,cluster=kind,contrast=label,
   estimate=est,se=se,df=df,p=2*pt(-abs(est/se),df),lo=est-crit*se,hi=est+crit*se,
   N=nrow(d),firms=n_distinct(d$gvkey),quarters=n_distinct(d$calendar_quarter))
}
# Joint Wald tests with a finite-cluster t/F reference, approximate rather than exact.
# If the covariance matrix is singular/non-positive, report NA rather than a false p-value.
joint_test <- function(id,z,label,weights,kind="two_way") {
 cv <- if(kind=="firm") ~gvkey else ~gvkey+calendar_quarter
 b <- coef(z); V <- vcov(z,vcov=cv)
 L <- matrix(0,nrow=length(weights),ncol=length(b),dimnames=list(NULL,names(b)))
 for(i in seq_along(weights)){
   stopifnot(all(names(weights[[i]])%in%names(b)))
   L[i,names(weights[[i]])] <- weights[[i]]
 }
 q <- nrow(L); a <- drop(L%*%b); S <- L%*%V[names(b),names(b)]%*%t(L)
 df <- fixest::degrees_freedom(z,type="t",vcov=cv)
 stat <- tryCatch({
   R <- chol(S); sum(backsolve(R,a,transpose=TRUE)^2)/q
 },error=function(e) NA_real_)
 joint_tests[[length(joint_tests)+1L]] <<- tibble(model=id,cluster=kind,test=label,
  F=stat,df1=q,df2=df,p=pf(stat,q,df,lower.tail=FALSE))
}
period_slopes <- function(id,z,d,vars,p="post_2022") {
 for(kind in "two_way") for(x in vars) {
   j <- interaction_term(z,x,p)
   contrast(id,z,d,paste(x,"pre"),setNames(1,x),kind)
   contrast(id,z,d,paste(x,"post"),setNames(c(1,1),c(x,j)),kind)
   contrast(id,z,d,paste(x,"change"),setNames(1,j),kind)
 }
}
run_period <- function(id,d,y="log_ev_sales",gvar=g,mvar=m,extra="",group="benchmark",
                       fe="gvkey + industry_quarter",p="post_2022") {
  z <- fit(d,y,paste(rhs(gvar,mvar,p),extra),fe)
  register(id,z,d,group); period_slopes(id,z,d,c(gvar,mvar),p); invisible(z)
}

piece <- function(id,d,y="log_ev_sales",margin=m,extra="",group="nonlinear",gvar=g) {
 d <- d %>% mutate(add_margin_neg=pmin(.data[[margin]],0),add_margin_pos=pmax(.data[[margin]],0))
 r <- paste(rhs(gvar,"add_margin_neg"),"+ add_margin_pos + add_margin_pos:post_2022",extra)
 z <- fit(d,y,r); register(id,z,d,group)
 period_slopes(id,z,d,c(gvar,"add_margin_neg","add_margin_pos"))
 for(kind in "two_way"){
   n <- "add_margin_neg"; p <- "add_margin_pos"
   jn <- interaction_term(z,n,"post_2022"); jp <- interaction_term(z,p,"post_2022")
   contrast(id,z,d,"profit minus loss slope pre",setNames(c(1,-1),c(p,n)),kind)
   contrast(id,z,d,"profit minus loss slope post",setNames(c(1,-1,1,-1),c(p,n,jp,jn)),kind)
   contrast(id,z,d,"difference in slope changes",setNames(c(1,-1),c(jp,jn)),kind)
   joint_test(id,z,"joint linearity across both periods",
      list(setNames(c(1,-1),c(p,n)),setNames(c(1,-1),c(jp,jn))),kind)
   joint_test(id,z,"joint change in profitability slopes",
      list(setNames(1,jn),setNames(1,jp)),kind)
 }
 invisible(z)
}

scale_vars <- c(base_vars,"add_log_ev","add_log_sales","add_log_ev_assets",
                "add_ebitda_assets_w1","add_ebitda_assets_w5")
scale_data <- matched(preferred_data,scale_vars)
sales_controls <- "+ add_log_sales + add_log_sales:post_2022"
asset_controls <- paste(sales_controls,"+ add_log_assets + add_log_assets:post_2022")
run_scale <- function(id,d,margin="add_ebitda_assets_w1",gvar=g,extra=sales_controls,group="robustness",y="add_log_ev") {
 d <- matched(d,unique(c(y,gvar,margin,"add_log_sales",if(grepl("add_log_assets",extra,fixed=TRUE)) "add_log_assets")))
 piece(id,d,y=y,margin=margin,extra=extra,group=group,gvar=gvar)
}

stopifnot(nrow(scale_data)==65798L,n_distinct(scale_data$gvkey)==4325L,n_distinct(scale_data$calendar_quarter)==24L)
