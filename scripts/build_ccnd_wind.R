# Reuse the immutable workbook already captured for the pollutant archive.
args<-commandArgs(TRUE);path<-if(length(args))args[1] else 'pipeline/raw/ccnd.xlsx'
stopifnot(file.exists(path))
source('scripts/wind_summary.R')
src<-read.csv('data/sources.csv',stringsAsFactors=FALSE);src<-src[src$file=='ccnd.xlsx',]
stopifnot(nrow(src)==1,identical(digest::digest(file=path,algo='sha256'),src$sha256))
info<-as.data.frame(readxl::read_excel(path,sheet='Info',col_names=FALSE,.name_repair='minimal'))
stopifnot(any(info[[1]]=='Wind Speed' & info[[2]]=='1-min' & info[[3]]=='MPH',na.rm=TRUE),any(info[[1]]=='Wind Direction' & info[[3]]=='Degrees',na.rm=TRUE))
read_sheet<-function(sheet){
 d<-as.data.frame(readxl::read_excel(path,sheet=sheet,col_types='text',.name_repair='minimal'))[,1:8]
 # Excel serial dates are local civil clock labels. Round to seconds before parsing.
 serial<-suppressWarnings(as.numeric(d$Time));keep<-is.finite(serial);d<-d[keep,];serial<-serial[keep]
 local<-format(as.POSIXct(round((serial-25569)*86400),origin='1970-01-01',tz='UTC'),'%Y-%m-%d %H:%M:%S',tz='UTC')
 utc<-as.POSIXct(local,tz='America/Denver')
 stopifnot(all(format(utc,'%Y-%m-%d %H:%M:%S',tz='America/Denver')==local),!anyDuplicated(utc),all(substr(local,1,10)>='2026-01-01' & substr(local,1,10)<='2026-03-31'))
 d$time_utc<-format(utc,'%Y-%m-%d %H:%M:%S',tz='UTC');d$Date<-d$Time<-NULL;d
}
ws<-read_sheet('WS');wd<-read_sheet('WD');stopifnot(identical(ws$time_utc,wd$time_utc))
loc<-read.csv('data/ccnd_stations.csv');parts<-lapply(loc$station,function(s)data.frame(station=s,time_utc=ws$time_utc,speed_mph=suppressWarnings(as.numeric(ws[[s]])),direction_raw=suppressWarnings(as.numeric(wd[[s]]))))
out<-summarize_ccnd_wind(do.call(rbind,parts));out<-merge(out,loc[c('station','latitude','longitude')],by='station');names(out)[names(out)=='latitude']<-'lat';names(out)[names(out)=='longitude']<-'lon'
out$source<-'CCND Q1 2026 WS/WD';out$north_reference<-'Provider direction; QAPP specifies magnetic north; no declination correction';out$window<-'Trailing 60 minutes before UTC label; >=45 valid minutes; speed-weighted circular direction, resultant >=0.2'
out<-out[order(out$station,out$time_utc),];saveRDS(out,'data/ccnd_wind.rds',compress='xz')
src$sheets<-'WS; WD; Info';src$method<-out$window[1];src$invalid<-'Source -1, blank and nonnumeric values are missing; direction outside 0..360 and negative speed excluded';src$north_reference<-out$north_reference[1];write.csv(src,'data/ccnd_wind_sources.csv',row.names=FALSE)
print(aggregate(cbind(hours=rep(1,nrow(out)),valid_speed=is.finite(out$speed_ms),valid_direction=is.finite(out$direction))~station,data=out,sum))
