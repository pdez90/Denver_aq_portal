# Daily spatial summaries for exploration; never used as inputs to hourly correlations.
# install.packages("data.table")
library(data.table)
source("R/analysis.R")
read_data<-function(n)read.csv(paste0("data/",n,".csv"),stringsAsFactors=FALSE)
master<-list()
# Sum/count/min/max of strictly screened numeric values; total records also retained.
reduce<-function(d) {
 d<-as.data.table(d)
 d[,value:=as.numeric(value)]
 d[,.(records=.N,numeric_records=sum(is.finite(value)),
      value_sum=sum(value,na.rm=TRUE),
      minimum=if(any(is.finite(value)))min(value,na.rm=TRUE) else NA_real_,
      maximum=if(any(is.finite(value)))max(value,na.rm=TRUE) else NA_real_),
   by=.(network,location,lat,lon,date,pollutant,unit)]
}
loc<-read_data("ccnd_stations")
for(g in c("h2s","pm")){
 d<-read_data(g)
 z<-rbindlist(lapply(loc$station,function(station){
  p<-loc[loc$station==station,]
  data.table(network="CCND",location=station,lat=p$latitude,lon=p$longitude,
   date=substr(d$local_time,1,10),pollutant=if(g=="h2s")"Hydrogen sulfide" else "PM2.5",unit=if(g=="h2s")"ppb" else "µg/m³",value=d[[station]])
 }))
 master[[g]]<-reduce(z)
}
d<-merge(readRDS('data/ccnd_benzene_native.rds'),loc,by='station')
master$ccnd_benzene<-reduce(data.frame(network='CCND',location=d$station,lat=d$latitude,lon=d$longitude,date=substr(d$local_time,1,10),pollutant='Benzene',unit='ppb',value=d$value))
for(name in c('CO','NO2','SO2','tVOC','Toluene','Ethylbenzene','Xylenes')){
 d<-merge(readRDS(paste0('data/ccnd_',name,'_native.rds')),loc,by='station')
 master[[paste0('ccnd_',name)]]<-reduce(data.frame(network='CCND',location=d$station,lat=d$latitude,lon=d$longitude,date=substr(d$local_time,1,10),pollutant=d$pollutant,unit=d$unit,value=d$value))
}
d<-readRDS("data/cdphe_stationary.rds")
flags<-ifelse(is.na(d$qualifier_codes),"",d$qualifier_codes)
value<-ifelse(d$qc_code==0 & flags=="",d$parameter_value,NA_real_)
master$stationary<-reduce(data.frame(network="CDPHE stationary",location=d$site,lat=d$lat,lon=d$lon,
 date=substr(d$datetime,1,10),pollutant=d$parameter_name,unit=d$unit_name,value=value))
d<-readRDS("data/cdphe_mobile.rds")
gps<-ifelse(is.na(d$GPS_flag),"",d$GPS_flag)
flags_table<-read_data("cdphe_flags")
null_codes<-c("QG","XG","SX",flags_table$flag[flags_table$context=="Mobile" & flags_table$type=="Null Data Qualifier"])
invalid<-grepl(paste0("(^|[, ])(",paste(null_codes,collapse="|"),")([, ]|$)"),gps)
d<-d[!invalid & is.finite(d$Latitude)&is.finite(d$Longitude),]
for(p in c("Benzene","Hydrogen_Sulfide","Hydrogen_Cyanide","Toluene","Xylene","Trimethylbenzene","Methane")){
 flag<-d[[paste0(p,"_flag")]]
 v<-d[[paste0(p,"_ppbV")]];v[!is.na(flag)&flag!=""]<-NA_real_
 name<-gsub("_"," ",p);name<-paste0(toupper(substr(name,1,1)),tolower(substr(name,2,nchar(name))))
 master[[p]]<-reduce(data.frame(network="CDPHE mobile (approx. 100 m cells)",location=paste(d$route,d$asset,round(d$Latitude,3),round(d$Longitude,3)),
  lat=round(d$Latitude,3),lon=round(d$Longitude,3),date=d$date,pollutant=name,unit="ppb",value=v))
}
d<-rbind(readRDS("data/fenceline_daily.rds"),readRDS("data/fenceline_daily_q1.rds"));loc<-read_data("fenceline_locations")
q1loc<-read_data("fenceline_locations_q1");stopifnot(all(paste(q1loc$facility,q1loc$path) %in% paste(loc$facility,loc$path)))
stopifnot(!anyDuplicated(paste(loc$facility,loc$path)))
d<-merge(d,loc,by=c("facility","path"),all.x=TRUE)
stopifnot(all(is.finite(d$lat)),all(is.finite(d$lon)))
master$fence<-data.table(network="Facility fenceline",location=paste(d$facility,d$path),lat=d$lat,lon=d$lon,date=d$date,pollutant=d$pollutant,unit="ppb",
 records=d$source_records,numeric_records=d$detected_records,
 value_sum=ifelse(d$detected_records>0,d$mean_detected_ppb*d$detected_records,0),minimum=d$minimum_ppb,maximum=d$maximum_ppb)
d<-read_data("lma_history")
# The graph history is the canonical Love My Air series in every analytical view.
# Keep the original site-list capture for quality/provenance, not a second map layer.
# Fail explicitly if a future capture contains usable hours absent from that history.
snapshot<-read_data("schools");usable<-snapshot[is.finite(snapshot$AQI),]
stopifnot(all(paste(usable$id,substr(gsub("T"," ",usable$updated_utc),1,13)) %in%
 paste(d$station_id,substr(d$time_utc,1,13))))
stopifnot(!anyDuplicated(paste(d$station_id,d$time_utc,d$pollutant)))
master$lma<-reduce(data.frame(network="Love My Air",location=d$station,lat=d$lat,lon=d$lon,date=substr(d$local_time,1,10),pollutant="PM2.5 AQI",unit="AQI",value=d$value))
out<-as.data.frame(rbindlist(master));out<-out[order(out$network,out$location,out$date,out$pollutant),]
rownames(out)<-NULL
saveRDS(out,"data/master_daily.rds",compress="xz")
message("Saved ",nrow(out)," daily spatial summaries")
