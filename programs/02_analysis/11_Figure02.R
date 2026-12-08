# Figure 2. Piecewise profitability relationships
# Central view; both panels remain within the original fitted support.
pg2 <- pg %>% mutate(panel=if_else(grepl("^A",model),"A. Sales-multiple model","B. Asset-based model")) %>% filter(abs(x)<=if_else(panel=="A. Sales-multiple model",.16,.12))
write_csv(pg2,file.path(results_dir,"Figure02.csv"))
p2 <- ggplot(pg2,aes(x*100,estimate*100,colour=period,fill=period,linetype=period))+geom_ribbon(aes(ymin=lo*100,ymax=hi*100),alpha=.13,colour=NA)+geom_line(linewidth=.75)+geom_vline(xintercept=0,linetype=3,colour="grey55")+facet_wrap(~panel,scales="free",nrow=1)+scale_colour_manual(values=c("#245675","#b45309"))+scale_fill_manual(values=c("#245675","#b45309"))+scale_linetype_manual(values=c("solid","dashed"))+scale_x_continuous(breaks=integer_axis,labels=scales::label_number(accuracy=1))+scale_y_continuous(breaks=integer_axis,labels=scales::label_number(accuracy=1))+labs(x="EBITDA / sales (%) [A]; EBITDA / assets (%) [B]",y="Relative fitted log valuation x 100",colour=NULL,fill=NULL,linetype=NULL)+base_theme
ggsave(file.path(exhibit_dir,"figure2.pdf"),p2,width=8.6,height=3.5,bg="white")
