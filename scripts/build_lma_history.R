# Public graph history, preserved as AQI; never invert NowCast AQI into concentration.
# Rscript scripts/build_lma_history.R [raw-cache]
library(jsonlite)
args<-commandArgs(trailingOnly=TRUE);raw_dir<-if(length(args))args[1] else 'pipeline/lma_raw'
dir.create(raw_dir,recursive=TRUE,showWarnings=FALSE)
u<-'https://denver.lovemyair.com/Data/GetSiteList?selectedPartners=bdd2be0c-a32d-49bd-b33d-40d7309e3886&selectedIT=2,3,1&projectId=58fa4f58-c406-4e85-8120-a9c28b6c4867'
get_json<-function(url,path){if(!file.exists(path))download.file(url,path,quiet=TRUE,mode='wb');fromJSON(path,simplifyVector=FALSE)}
roster<-get_json(u,file.path(raw_dir,'sites.json'));rows<-list();sources<-list()
for(i in seq_along(roster)){
 s<-roster[[i]];p<-Filter(function(x)identical(x$parameterDescription,'PM2.5') && identical(x$units,'AQI'),s$parameters)[[1]];stopifnot(p$units=='AQI')
 url<-paste0('https://denver.lovemyair.com/Data/GetParameterDetails?parameterId=',p$parameterId)
 f<-file.path(raw_dir,paste0(p$parameterId,'.json'));d<-get_json(url,f)
 stopifnot(d$units=='AQI',d$graphData$subtitle=='AQI')
 g<-d$graphData$series[[1]]$data
 if(length(g))rows[[i]]<-do.call(rbind,lapply(g,function(x){
  value<-if(is.null(x$y))NA_real_ else as.numeric(x$y)
  ok<-is.finite(value)&&value>=0&&!identical(tolower(x$color),'#cccccc')
  t<-as.POSIXct(x$x/1000,origin='1970-01-01',tz='UTC')
  data.frame(network='Love My Air',station=s$siteName,station_id=s$siteId,lat=s$lat,lon=s$long,
    time_utc=format(t,'%Y-%m-%d %H:%M:%S',tz='UTC'),local_time=format(t,'%Y-%m-%d %H:%M:%S',tz='America/Denver'),
    pollutant='PM2.5 AQI',unit='AQI',value=if(ok)value else NA_real_,raw_value=value,
    screening=if(ok)'Numeric nonnegative provider graph value' else 'Missing, negative sentinel or offline-color value',
    nowcast_method=if(is.null(x$nowCastMethodCode))NA_character_ else x$nowCastMethodCode,
    source_url=url,stringsAsFactors=FALSE)
 }))
 sources[[i]]<-data.frame(file=basename(f),url=url,sha256=digest::digest(f,file=TRUE,algo='sha256'),retrieved_utc=format(file.info(f)$mtime,'%Y-%m-%dT%H:%M:%SZ',tz='UTC'))
 message('Read ',i,' / ',length(roster),' sites')
}
z<-do.call(rbind,rows);stopifnot(!anyDuplicated(paste(z$station_id,z$time_utc)))
write.csv(z,'data/lma_history.csv',row.names=FALSE,na='')
write.csv(do.call(rbind,sources),'data/lma_history_sources.csv',row.names=FALSE)
