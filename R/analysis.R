# Descriptive screening only; differences do not identify a pollution source.
compare_station <- function(data, station, month, minimum_peers = 3L) {
  sites <- setdiff(names(data), "local_time")
  stopifnot(station %in% sites, month %in% sprintf("%02d", 1:12),
            minimum_peers >= 1)
  d <- data[substr(data$local_time, 6, 7) == month, , drop = FALSE]
  other <- d[setdiff(sites, station)]
  peers <- if (!nrow(d)) numeric() else apply(other, 1, function(x) {
    usable <- x[is.finite(x)]
    if (length(usable) >= minimum_peers) median(usable) else NA_real_
  })
  data.frame(time = d$local_time, station = d[[station]], peers = peers,
             difference = d[[station]] - peers)
}

haversine_km <- function(lat1,lon1,lat2,lon2) {
 r<-pi/180; a<-sin((lat2-lat1)*r/2)^2+cos(lat1*r)*cos(lat2*r)*sin((lon2-lon1)*r/2)^2
 6371*2*asin(pmin(1,sqrt(a)))
}
safe_correlation <- function(x,y,method="pearson",minimum=24L) {
 use<-is.finite(x)&is.finite(y)
 if(sum(use)<minimum || sd(x[use])==0 || sd(y[use])==0)return(NA_real_)
 cor(x[use],y[use],method=method)
}
match_monitors <- function(first,second,site1,site2,start,end,remove_hour=FALSE) {
 d<-merge(data.frame(time=first$local_time,x=first[[site1]]),
          data.frame(time=second$local_time,y=second[[site2]]),by="time",sort=TRUE)
 d<-d[substr(d$time,1,10)>=as.character(start)&substr(d$time,1,10)<=as.character(end),]
 d<-d[is.finite(d$x)&is.finite(d$y),]
 if(remove_hour && nrow(d)) {
  hour<-substr(d$time,12,13)
  d$x<-d$x-ave(d$x,hour,FUN=mean);d$y<-d$y-ave(d$y,hour,FUN=mean)
 }
 d
}

# Fixed, preceding baseline prevents the selected episode from setting its own threshold.
# This is an exploratory screen, not a health standard or source attribution model.
flag_unusual <- function(data, start, end, baseline_days=30L, minimum_hours=168L) {
 start<-as.Date(start);end<-as.Date(end)
 stopifnot(length(start)==1,length(end)==1,!is.na(start),!is.na(end),end>=start)
 days<-as.Date(substr(data$local_time,1,10));sites<-setdiff(names(data),"local_time")
 baseline<-days>=start-baseline_days & days<start
 selected<-which(days>=start & days<=end)
 observations<-list();coverage<-list()
 for(site in sites){
  reference<-data[[site]][baseline];reference_days<-days[baseline]
  valid<-is.finite(reference);n<-sum(valid);ndays<-length(unique(reference_days[valid]))
  threshold<-if(n>=minimum_hours && ndays>=7)as.numeric(quantile(reference[valid],.99,type=7)) else NA_real_
  values<-data[[site]][selected]
  others<-as.matrix(data[selected,setdiff(sites,site),drop=FALSE])
  peers<-if(length(selected))apply(others,1,function(x){x<-x[is.finite(x)];if(length(x)>=3)median(x) else NA_real_}) else numeric()
  flagged<-ifelse(is.finite(values)&is.finite(threshold),values>threshold,NA)
  observations[[site]]<-data.frame(time=data$local_time[selected],station=rep(site,length(selected)),value=values,
    baseline_p99=rep(threshold,length(selected)),peer_median=peers,difference=values-peers,flagged=flagged)
  coverage[[site]]<-data.frame(station=site,selected_numeric_hours=sum(is.finite(values)),
    baseline_hours=n,baseline_days=ndays,threshold_p99=threshold,flagged_hours=if(is.finite(threshold)&&any(is.finite(values)))sum(flagged,na.rm=TRUE) else NA_integer_,
    status=if(!any(is.finite(values)))"No measurements in selected period" else if(!is.finite(threshold))"Insufficient preceding baseline" else "Screened")
 }
 observations<-do.call(rbind,observations);rownames(observations)<-NULL
 flagged<-observations[which(observations$flagged),]
 events<-data.frame(station=character(),start=character(),end=character(),flagged_hours=integer(),peak=numeric(),threshold_p99=numeric(),peer_median_at_peak=numeric())
 if(nrow(flagged))for(site in unique(flagged$station)){
  d<-flagged[flagged$station==site,];d<-d[order(d$time),]
  gap<-c(TRUE,diff(as.numeric(as.POSIXct(d$time,tz="America/Denver")))>3600)
  for(z in split(d,cumsum(gap))){
   peak<-which.max(z$value)
   events<-rbind(events,data.frame(station=site,start=z$time[1],end=tail(z$time,1),flagged_hours=nrow(z),peak=z$value[peak],threshold_p99=z$baseline_p99[1],peer_median_at_peak=z$peer_median[peak]))
  }
 }
 list(observations=observations,coverage=do.call(rbind,coverage),events=events,
      baseline_start=start-baseline_days,baseline_end=start-1)
}

pair_ground_model <- function(observed, model, mapping, station, start, end, daily=FALSE) {
 stopifnot(station %in% names(observed),station %in% mapping$station)
 cell<-mapping$cell_id[match(station,mapping$station)]
 o<-data.frame(valid_utc=format(as.POSIXct(observed$local_time,tz="America/Denver"),"%Y-%m-%d %H:%M:%S",tz="UTC"),
   local_time=observed$local_time,observed=observed[[station]])
 m<-model[model$cell_id==cell,setdiff(names(model),"local_time"),drop=FALSE]
 stopifnot(!anyDuplicated(o$valid_utc),!anyDuplicated(m$valid_utc))
 d<-merge(o,m,by="valid_utc",sort=TRUE)
 d<-d[substr(d$local_time,1,10)>=as.character(start)&substr(d$local_time,1,10)<=as.character(end),]
 d<-d[is.finite(d$observed)&is.finite(d$model_pm25),]
 d$residual<-d$observed-d$model_pm25
 d$paired_hours<-rep(1L,nrow(d))
 if(daily && nrow(d)) {
  groups<-split(d,substr(d$local_time,1,10))
  d<-do.call(rbind,lapply(groups,function(x){
   if(nrow(x)<18L)return(NULL)
   data.frame(date=substr(x$local_time[1],1,10),observed=mean(x$observed),model_pm25=mean(x$model_pm25),residual=mean(x$residual),
     paired_hours=nrow(x),minimum_lead_hours=min(x$lead_hours),maximum_lead_hours=max(x$lead_hours),cell_id=x$cell_id[1])
  }))
  if(is.null(d))d<-data.frame(date=character(),observed=numeric(),model_pm25=numeric(),residual=numeric(),paired_hours=integer(),minimum_lead_hours=numeric(),maximum_lead_hours=numeric(),cell_id=character())
 }
 d
}
model_metrics<-function(d,minimum=24L){
 n<-nrow(d)
 data.frame(pairs=n,mean_observed=if(n)mean(d$observed) else NA_real_,mean_modeled=if(n)mean(d$model_pm25) else NA_real_,
   bias_model_minus_observed=if(n)mean(d$model_pm25-d$observed) else NA_real_,
   MAE=if(n)mean(abs(d$residual)) else NA_real_,RMSE=if(n)sqrt(mean(d$residual^2)) else NA_real_,
   Pearson=safe_correlation(d$observed,d$model_pm25,minimum=minimum),Spearman=safe_correlation(d$observed,d$model_pm25,"spearman",minimum))
}
