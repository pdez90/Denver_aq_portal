# Comparable fixed-site series. Mobile routes remain a separate exploration layer.
# Native intervals and censoring stay explicit; no AQI inversion or non-detect substitution.
library(data.table)
read_csv<-function(n)read.csv(paste0('data/',n,'.csv'),stringsAsFactors=FALSE)
parts<-list();loc<-read_csv('ccnd_stations')
for(g in c('h2s','pm')){
 d<-read_csv(g)
 for(s in loc$station){p<-loc[loc$station==s,];t<-as.POSIXct(d$local_time,tz='America/Denver')
 parts[[paste(g,s)]]<-data.frame(network='CCND',station=s,pollutant=if(g=='pm')'PM2.5' else 'Hydrogen sulfide',unit=if(g=='pm')'ug/m3' else 'ppb',
  time=format(t,'%Y-%m-%d %H:%M:%S',tz='UTC'),date=substr(d$local_time,1,10),value=d[[s]],lat=p$latitude,lon=p$longitude,interval='hourly',censored=0,records=1,
  method=if(g=='pm')'Hourly block' else 'Rolling one-hour value sampled hourly',clock='America/Denver')
 }
}
d<-merge(readRDS('data/ccnd_benzene_hourly.rds'),loc,by='station')
parts$ccnd_benzene<-data.frame(network='CCND',station=d$station,pollutant='Benzene',unit='ppb',time=d$time,date=d$date,value=d$value,lat=d$latitude,lon=d$longitude,interval='hourly',censored=0,records=d$records,
 method='Mean of rolling-hour benzene reports within clock hour [label,label+1h); >=4 valid reports spanning >=30 min',clock='America/Denver; UTC hour-bin start')
d<-merge(readRDS('data/ccnd_remaining_hourly.rds'),loc,by='station')
parts$ccnd_remaining<-data.frame(network='CCND',station=d$station,pollutant=d$pollutant,unit=d$unit,time=d$time,date=d$date,value=d$value,lat=d$latitude,lon=d$longitude,interval='hourly',censored=0,records=d$records,method=d$method,clock='America/Denver; UTC hour-bin start')
d<-read_csv('lma_history')
parts$lma<-data.frame(network='Love My Air',station=d$station,pollutant=d$pollutant,unit=d$unit,time=d$time_utc,date=substr(d$local_time,1,10),value=d$value,lat=d$lat,lon=d$lon,interval='hourly',censored=0,records=1,method=paste('Provider graph AQI',ifelse(is.na(d$nowcast_method),'method unspecified',d$nowcast_method)),clock='America/Denver')
for(q in c('','_q1')){
 d<-readRDS(paste0('data/fenceline_daily',q,'.rds'));p<-read_csv(paste0('fenceline_locations',q));d<-merge(d,p,by=c('facility','path'),all.x=TRUE)
 parts[[paste0('fence',q)]]<-data.frame(network=paste(d$facility,'fenceline'),station=paste(d$facility,d$path),pollutant=d$pollutant,unit='ppb',time=paste(d$date,'00:00:00'),date=d$date,value=d$median_detected_ppb,lat=d$lat,lon=d$lon,interval='daily',censored=d$below_detection_records,records=d$source_records,
  method='Daily median of detected one-hour products; censored values excluded',clock='Provider date; clock alignment unverified')
}
d<-readRDS('data/cdphe_stationary.rds');d$parameter_name<-trimws(d$parameter_name);d$unit_name<-trimws(d$unit_name);d$unit_name[d$unit_name=='ppbv']<-'ppb'
value<-d$parameter_value;value[is.na(d$qc_code)|d$qc_code!=0|(!is.na(d$qualifier_codes)&d$qualifier_codes!='')]<-NA_real_
parts$cdphe<-data.frame(network='CDPHE stationary',station=d$site,pollutant=d$parameter_name,unit=d$unit_name,time=d$datetime,date=substr(d$datetime,1,10),value=value,lat=d$lat,lon=d$lon,interval='daily',censored=as.integer(!is.na(d$qualifier_codes)&d$qualifier_codes!=''),records=1,method='24-hour source sample; unflagged QC=0 only',clock='Provider sample date')
z<-as.data.frame(rbindlist(parts));z$id<-paste(z$network,z$station,z$pollutant,z$unit,sep=' | ')
# Same-site replicate samples are reduced to their screened mean; original rows remain in the stationary download.
if(anyDuplicated(paste(z$id,z$time))){
 z<-as.data.table(z)[, {r<-.SD[1];if(.N>1){r$value<-if(any(is.finite(value)))mean(value,na.rm=TRUE) else NA_real_;r$records<-sum(records);r$censored<-sum(censored);r$method<-paste(r$method,'; mean of screened same-time replicate samples')};r},by=.(id,time)]
 z<-as.data.frame(z)
}
stopifnot(all(is.finite(z$lat)),all(is.finite(z$lon)),!anyDuplicated(paste(z$id,z$time)))
z<-z[order(z$id,z$time),];saveRDS(z,'data/observations.rds',compress='xz');message('Saved ',nrow(z),' fixed-site records / ',length(unique(z$id)),' series')
