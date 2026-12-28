# Open the A02 project and source this file.
needed <- c("quantmod","TTR")
missing_pkgs <- setdiff(needed,rownames(installed.packages()))
if(length(missing_pkgs)) install.packages(missing_pkgs,repos="https://cloud.r-project.org")
suppressPackageStartupMessages(library(quantmod))
load_stock_data <- function(file="portfolio.txt", online=FALSE) {
  symbols <- unique(toupper(trimws(readLines(file))))
  symbols <- symbols[nzchar(symbols)]
  stopifnot(length(symbols)>0)
  setNames(lapply(symbols,function(s){
    if(online) {
      x <- Ad(getSymbols(s,src="yahoo",from="2015-01-01",to="2016-01-01",auto.assign=FALSE))
    } else {
      x <- getSymbols(s,src="csv",dir=".",col.names="Price",auto.assign=FALSE)
    }
    d <- data.frame(Date=as.Date(index(x)),Price=as.numeric(x))
    stopifnot(nrow(d)>=20,all(is.finite(d$Price)),!anyNA(d$Date),!anyDuplicated(d$Date))
    d[order(d$Date),]
  }),symbols)
}
calculate_statistics <- function(d){
  p <- d$Price
  d$SMA20 <- TTR::SMA(p,n=20)
  counts <- table(sprintf("%.2f",p))
  modes <- if(max(counts)==1) "None" else paste(names(counts)[counts==max(counts)],collapse=", ")
  list(series=d,summary=data.frame(N=length(p),Mean=mean(p),Median=median(p),
      Mode=modes,Frequency=max(counts),SD=sd(p),FinalSMA20=tail(d$SMA20,1)))
}
source("display.R")
stocks <- load_stock_data()
results <- lapply(stocks,calculate_statistics)
display_results(results)
