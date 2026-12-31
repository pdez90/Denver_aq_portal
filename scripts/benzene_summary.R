# Benzene instruments report rolling-hour products on asynchronous ~10-minute clocks.
# Summarize reports in each UTC clock hour; never relabel an individual report as exact-hour.
summarize_ccnd_benzene<-function(d){
 library(data.table)
 x<-as.data.table(d);x[,stamp:=as.POSIXct(time_utc,format='%Y-%m-%d %H:%M:%S',tz='UTC')]
 stopifnot(!anyNA(x$stamp),!anyDuplicated(paste(x$station,x$time_utc)))
 x[,time:=format(stamp,'%Y-%m-%d %H:00:00',tz='UTC')]
 out<-x[,{
  good<-is.finite(value);n<-sum(good);span<-if(n>1)as.numeric(difftime(max(stamp[good]),min(stamp[good]),units='mins')) else 0
  list(value=if(n>=4&&span>=30)mean(value[good]) else NA_real_,records=.N,valid_reports=n,span_minutes=span)
 },by=.(station,time)]
 out$date<-format(as.POSIXct(out$time,tz='UTC'),'%Y-%m-%d',tz='America/Denver')
 as.data.frame(out[order(station,time)])
}
