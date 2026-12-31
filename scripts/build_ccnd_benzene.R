# Run before build_observations.R and build_master.R. No new download is required.
args<-commandArgs(TRUE);path<-if(length(args))args[1] else 'pipeline/raw/ccnd.xlsx'
src<-read.csv('data/sources.csv',stringsAsFactors=FALSE);src<-src[src$file=='ccnd.xlsx',]
stopifnot(nrow(src)==1,identical(digest::digest(file=path,algo='sha256'),src$sha256))
info<-as.data.frame(readxl::read_excel(path,sheet='Info',col_names=FALSE,.name_repair='minimal'))
stopifnot(any(info[[1]]=='Benzene'&info[[2]]=='1-hr and 24-hr rolling average'&info[[3]]=='ppb',na.rm=TRUE))
d<-as.data.frame(readxl::read_excel(path,sheet='Benzene-1hr',skip=2,col_names=FALSE,col_types='text',.name_repair='minimal'))
header<-readxl::read_excel(path,sheet='Benzene-1hr',n_max=1,col_names=FALSE,col_types='text',.name_repair='minimal')
stations<-as.character(unlist(header[1,seq(1,18,3)]))
stopifnot(setequal(stations,read.csv('data/ccnd_stations.csv')$station))
native<-do.call(rbind,lapply(seq_along(stations),function(i){
 t<-suppressWarnings(as.numeric(d[[3*i-1]]));date<-suppressWarnings(as.numeric(d[[3*i-2]]));t[is.finite(t)&t<1]<-floor(date[is.finite(t)&t<1])+t[is.finite(t)&t<1]
 keep<-is.finite(t);v<-suppressWarnings(as.numeric(d[[3*i]]));v[!is.finite(v)|v<0]<-NA_real_
 local<-format(as.POSIXct(round((t[keep]-25569)*86400),origin='1970-01-01',tz='UTC'),'%Y-%m-%d %H:%M:%S',tz='UTC')
 utc<-as.POSIXct(local,format='%Y-%m-%d %H:%M:%S',tz='America/Denver')
 valid_clock<-!is.na(utc)&format(utc,'%Y-%m-%d %H:%M:%S',tz='America/Denver')==local
 stopifnot(!anyDuplicated(utc[valid_clock]),all(substr(local,1,10)>='2026-01-01'&substr(local,1,10)<='2026-03-31'))
 data.frame(station=stations[i],local_time=local,time_utc=format(utc,'%Y-%m-%d %H:%M:%S',tz='UTC'),reported_value=v[keep],value=ifelse(valid_clock,v[keep],NA_real_),clock_status=ifelse(valid_clock,'Valid local clock','Unresolvable local clock; excluded'),unit='ppb',method='Provider one-hour rolling average; original report timestamp')
}))
saveRDS(native,'data/ccnd_benzene_native.rds',compress='xz')
source('scripts/benzene_summary.R');hourly<-summarize_ccnd_benzene(native[!is.na(native$time_utc),])
saveRDS(hourly,'data/ccnd_benzene_hourly.rds',compress='xz')
src$sheets<-'Benzene-1hr; Info';src$method<-'Mean of rolling-hour reports within UTC clock hour [label,label+1h); at least 4 finite reports spanning 30 minutes; not an independent hourly block concentration'
src$invalid<-'Blank, #N/A, nonnumeric and negative values are missing; nonexistent DST clock times retained in native download but excluded from summaries; no non-detect substitution';write.csv(src,'data/ccnd_benzene_sources.csv',row.names=FALSE)
print(aggregate(cbind(reports=rep(1,nrow(native)),valid=is.finite(native$value))~station,native,sum))
print(aggregate(cbind(hours=rep(1,nrow(hourly)),valid=is.finite(hourly$value))~station,hourly,sum))
