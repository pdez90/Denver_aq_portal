observations<-readRDS('data/observations.rds')
series_catalog<-do.call(rbind,lapply(split(observations,observations$id),function(d){
 data.frame(id=d$id[1],network=d$network[1],station=d$station[1],pollutant=d$pollutant[1],unit=d$unit[1],interval=d$interval[1],lat=d$lat[1],lon=d$lon[1],first=min(d$date),last=max(d$date),valid=sum(is.finite(d$value)),method=d$method[1])
}))
row.names(series_catalog)<-NULL
series_choices<-function(d) setNames(d$id,paste(d$network,d$station,d$pollutant,paste0('(',d$unit,')'),sep=' · '))
get_series<-function(id,daily=FALSE){
 d<-observations[observations$id==id,];if(!nrow(d))return(d)
 if(daily && d$interval[1]=='hourly'){
  d<-do.call(rbind,lapply(split(d,d$date),function(x){
   r<-x[1,];n<-sum(is.finite(x$value));r$value<-if(n>=18)mean(x$value,na.rm=TRUE) else NA_real_;r$time<-paste(r$date,'00:00:00');r$records<-n;r$interval<-'daily';r$method<-paste('Daily mean of',n,'hourly labels; minimum 18 required');r
  }))
 }
 rownames(d)<-NULL;d
}
match_series<-function(first,second,daily=FALSE,start='1900-01-01',end='2100-01-01'){
 a<-get_series(first,daily);b<-get_series(second,daily)
 stopifnot(nrow(a)>0,nrow(b)>0)
 compatible<-a$pollutant[1]==b$pollutant[1] && a$unit[1]==b$unit[1]
 warning<-if(compatible)'' else paste('Exploratory comparison: different pollutants or units. Correlation describes co-variation, not equivalence, a common source or health risk. Separate scales are used; no subtraction or conversion is performed.',if(any(c(a$unit[1],b$unit[1])=='AQI'))'AQI is an index, not concentration; its nonlinear transformation and averaging affect the association.' else '')
 if(!daily && (a$interval[1]!='hourly'||b$interval[1]!='hourly'))return(list(data=data.frame(),reason='One or both series are daily samples/summaries. Select daily comparison.'))
 a<-a[a$date>=as.character(start)&a$date<=as.character(end),];b<-b[b$date>=as.character(start)&b$date<=as.character(end),]
 key<-if(daily)'date' else 'time'
 d<-merge(a[c(key,'value','censored','records')],b[c(key,'value','censored','records')],by=key,suffixes=c('_a','_b'))
 d<-d[is.finite(d$value_a)&is.finite(d$value_b),];names(d)[1]<-'time'
 list(data=d,compatible=compatible,warning=warning,reason=if(nrow(d))'' else 'No finite overlapping measurements for these dates. Check the coverage dates for both series.')
}
