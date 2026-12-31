# Archived routine airport METAR winds, not winds measured at pollution monitors.
# Rscript scripts/build_wind.R [raw cache directory]
args<-commandArgs(TRUE);cache<-if(length(args))args[1] else 'pipeline/wind_raw';dir.create(cache,recursive=TRUE,showWarnings=FALSE)
url<-'https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py?station=DEN&station=BJC&station=APA&data=drct&data=sknt&year1=2026&month1=1&day1=1&year2=2026&month2=12&day2=31&tz=Etc%2FUTC&format=onlycomma&latlon=yes&elev=no&missing=M&trace=T&direct=no&report_type=3'
f<-file.path(cache,'asos_2026.csv');if(!file.exists(f))download.file(url,f,mode='wb',quiet=TRUE)
hash<-digest::digest(file=f,algo='sha256');manifest<-'data/wind_sources.csv'
if(file.exists(manifest))stopifnot(hash==read.csv(manifest)$sha256[1])
d<-read.csv(f,na.strings=c('M',''),stringsAsFactors=FALSE);stopifnot(all(c('station','valid','lon','lat','drct','sknt')%in%names(d)))
d$time_utc<-format(as.POSIXct(d$valid,tz='UTC'),'%Y-%m-%d %H:%M:%S',tz='UTC');d$speed_ms<-d$sknt*0.514444444;d$direction<-d$drct
bad<-!is.finite(d$speed_ms)|d$speed_ms<0;d$speed_ms[bad]<-NA_real_
d$direction[!is.finite(d$direction)|d$direction<0|d$direction>360|d$speed_ms==0]<-NA_real_
d$direction<-d$direction%%360;d<-d[order(d$station,d$time_utc),];d<-d[!duplicated(d[c('station','time_utc')]),]
saveRDS(d,'data/wind.rds',compress='xz')
write.csv(data.frame(file=basename(f),url=url,sha256=hash,retrieved_utc=format(file.info(f)$mtime,'%Y-%m-%d %H:%M:%S',tz='UTC')) ,manifest,row.names=FALSE)
message(nrow(d),' routine weather reports; ',paste(range(d$time_utc),collapse=' to '))
