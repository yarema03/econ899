# Figure 1. Changes across valuation models
ids <- c("scale_A_ratio","scale_B_free_sales","scale_B2_sales_post","scale_C_assets_margin_w5","scale_C2_assets_margin_w1","scale_D_EV_assets","scale_E_sales_assets")
labels <- c("(1) EV/Sales, benchmark","(2) Log EV, common sales slope","(3) Log EV, period sales slopes","(4) EBITDA/assets, 5/95","(5) EBITDA/assets, 1/99","(6) EV/Assets","(7) Sales and assets")
f1 <- ct %>% filter(model %in% ids,grepl(" change$",contrast)) %>% mutate(panel=if_else(contrast==paste(g,"change"),"A. Revenue growth","B. Operating profitability"),spec=factor(labels[match(model,ids)],levels=rev(labels)),benchmark=model==ids[1])
write_csv(f1,file.path(results_dir,"Figure01.csv"))
integer_axis <- function(x) { b <- pretty(x,n=4); unique(round(b)) }
base_theme <- theme_minimal(base_size=11)+theme(panel.grid.minor=element_blank(),strip.text=element_text(face="bold"),legend.position="bottom",legend.key.width=grid::unit(2.2,"cm"))
p1 <- ggplot(f1,aes(estimate*100,spec,colour=benchmark,shape=benchmark))+geom_vline(xintercept=0,linetype=2,colour="grey55")+geom_errorbar(aes(xmin=lo*100,xmax=hi*100),orientation="y",width=.16)+geom_point(size=2.3)+facet_wrap(~panel,scales="free_x",nrow=1)+scale_colour_manual(values=c("FALSE"="#245675","TRUE"="#b45309"))+scale_shape_manual(values=c("FALSE"=16,"TRUE"=17))+scale_x_continuous(breaks=integer_axis,labels=scales::label_number(accuracy=1))+labs(x="Change in slope x 100",y=NULL)+base_theme+theme(legend.position="none",panel.grid.major.y=element_blank())
ggsave(file.path(exhibit_dir,"figure1.pdf"),p1,width=8.5,height=3.4,bg="white")
