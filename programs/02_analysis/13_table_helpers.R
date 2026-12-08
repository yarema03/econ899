fmt_int <- function(x) formatC(x,format="f",digits=0,big.mark=",")
fmt <- function(x) {
 if(!is.finite(x)) return("--")
 k <- if(x==0 || abs(x)>=.01) 2 else max(3,ceiling(-log10(abs(x))))
 formatC(x,format="f",digits=k)
}
star <- function(p) if(is.na(p)) "" else if(p<.01) "$^{***}$" else if(p<.05) "$^{**}$" else if(p<.1) "$^{*}$" else ""
get_slope <- function(id,label){x<-filter(ct,model==id,contrast==label,cluster=="two_way");stopifnot(nrow(x)==1L);x}
get_coef <- function(id,label){x<-filter(co,model==id,term==label,cluster=="two_way");stopifnot(nrow(x)==1L);x}
cell <- function(x) paste0(fmt(x$estimate),star(x$p)," (",fmt(x$se),")")
# Write native LaTeX fragments and matching CSV tables.
write_table <- function(name,headers,rows,note){
 n <- length(headers)
 row <- function(x) paste0(paste(x,collapse=" & ")," \\\\")
 tex <- c("\\begin{adjustbox}{max width=\\linewidth}",paste0("\\begin{tabular}{l",paste(rep("r",n-1),collapse=""),"}"),"\\toprule",row(headers),"\\midrule",vapply(rows,function(x) if(length(x)==1L) paste0("\\multicolumn{",n,"}{l}{\\textit{",x,"}} \\\\") else row(x),character(1)),"\\bottomrule","\\end{tabular}","\\end{adjustbox}",paste0("\\par\\smallskip\\begin{minipage}{\\linewidth}\\footnotesize Notes: ",note,"\\end{minipage}"))
 writeLines(tex,file.path(exhibit_dir,paste0(name,".tex")))
}
notes <- "Firm and industry-quarter fixed effects. Two-way clustered standard errors in parentheses. $^{*}p<0.10$, $^{**}p<0.05$, $^{***}p<0.01$. Differences and significance tests use unrounded estimates."
