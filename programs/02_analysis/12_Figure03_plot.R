# Figure 3. Annual slopes
ap$fundamental <- factor(ap$fundamental,levels=c("Revenue growth","Positive EBITDA/assets","Negative EBITDA/assets"))
write_csv(ap,file.path(results_dir,"Figure03.csv"))
p3 <- ggplot(ap,aes(year,estimate*1000))+annotate("rect",xmin=2019.5,xmax=2021.5,ymin=-Inf,ymax=Inf,alpha=.10,fill="grey50")+geom_hline(yintercept=0,colour="grey55")+geom_vline(xintercept=2021.5,linetype=2,colour="grey55")+geom_line(colour="#245675",linewidth=.5)+geom_errorbar(aes(ymin=lo*1000,ymax=hi*1000),width=.13,colour="#245675")+geom_point(colour="#245675",size=1.9)+facet_wrap(~fundamental,scales="free_y",ncol=1)+scale_x_continuous(breaks=2018:2025)+scale_y_continuous(breaks=integer_axis,labels=scales::label_number(accuracy=1,big.mark=","))+labs(x=NULL,y="Fitted log EV difference (basis points) per +10 pp")+base_theme
ggsave(file.path(exhibit_dir,"figure3.pdf"),p3,width=7.5,height=5.7,bg="white")
