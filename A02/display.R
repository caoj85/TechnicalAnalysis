plot_stock <- function(d,s){
  png(file.path("output",paste0(s,".png")),width=1200,height=570,res=135)
  on.exit(dev.off())
  par(mar=c(3,4,5,1),las=1,fg="#203650",col.axis="#203650")
  plot(d$Date,d$Price,type="n",main=NULL,xlab="",ylab="USD",bty="l")
  grid(nx=NA,ny=NULL,col="#DEE7EC",lty=1)
  lines(d$Date,d$Price,col="#174875",lwd=1.6)
  lines(d$Date,d$SMA20,col="#E36B30",lwd=2.4)
  abline(h=mean(d$Price),lty=2,col="#098475",lwd=2)
  title(main=paste(s," /  2015"),line=3)
  legend("top",inset=c(0,-.12),xpd=NA,horiz=TRUE,bty="n",cex=.72,
    legend=c("Daily price","20-session SMA","Annual mean"),col=c("#174875","#E36B30","#098475"),lty=c(1,1,2),lwd=2)
}
display_results <- function(results){
  dir.create("output",showWarnings=FALSE)
  for(s in names(results)){
    d <- results[[s]]$series
    cat("\n",s," | last five sessions\n")
    print(tail(d,5))
    write.csv(d,file.path("output",paste0(s,".csv")),row.names=FALSE)
    plot_stock(d,s)
  }
  summary_table <- do.call(rbind,lapply(results,function(x)x$summary))
  summary_table <- data.frame(Symbol=rownames(summary_table),summary_table,row.names=NULL)
  print(summary_table,digits=6)
  write.csv(summary_table,"output/statistics.csv",row.names=FALSE)
  invisible(summary_table)
}
