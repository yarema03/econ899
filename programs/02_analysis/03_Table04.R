z0 <- run_scale("preferred",scale_data,group="anchor")
stopifnot(nobs(z0)==65798L,n_distinct(scale_data$gvkey)==4325L)
expected2 <- c(revenue_growth_w1=.0258762069,add_margin_neg=-.0739936490,add_margin_pos=.5655504417)
stopifnot(max(abs(coef(z0)[names(expected2)]-expected2))<1e-6)
for(x in c(g,"add_margin_neg","add_margin_pos")) {
 target <- c(.0078545248,.1718559576,1.0265158445)[match(x,c(g,"add_margin_neg","add_margin_pos"))]
 stopifnot(abs(coef(z0)[interaction_term(z0,x,"post_2022")]-target)<1e-6)
}
