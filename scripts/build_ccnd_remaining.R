# Complete the ten pollutant measures in the pinned Q1 community-sensor workbook.
# PM2.5, H2S and benzene retain their documented existing import paths.
library(data.table)
path<-'pipeline/raw/ccnd.xlsx';src<-read.csv('data/sources.csv',stringsAsFactors=FALSE);src<-src[src$file=='ccnd.xlsx',]
stopifnot(nrow(src)==1,identical(digest::digest(file=path,algo='sha256'),src$sha256))
spec<-data.frame(sheet=c('CO','NO2','SO2','tVOC','Toluene-1hr','Ethylbenzene-1hr','Xylenes-1hr'),pollutant=c('Carbon monoxide','Nitrogen dioxide','Sulfur dioxide','Total VOCs','Toluene','Ethylbenzene','Xylenes'),unit=c('ppm','ppb','ppb','ppm','ppb','ppb','ppb'),minimum=c(9L,45L,45L,9L,4L,4L,4L))
loc<-read.csv('data/ccnd_stations.csv');hourly_parts<-list();audit<-list()
clock_rows<-function(date,time,value,station,unit){
 t<-suppressWarnings(as.numeric(time));dt<-suppressWarnings(as.numeric(date));small<-is.finite(t)&t<1;t[small]<-floor(dt[small])+t[small]
 keep<-is.finite(t);v<-suppressWarnings(as.numeric(value));v[!is.finite(v)|v<0]<-NA_real_
 local<-format(as.POSIXct(round((t[keep]-25569)*86400),origin='1970-01-01',tz='UTC'),'%Y-%m-%d %H:%M:%S',tz='UTC')
 utc<-as.POSIXct(local,format='%Y-%m-%d %H:%M:%S',tz='America/Denver');valid<-!is.na(utc)&format(utc,'%Y-%m-%d %H:%M:%S',tz='America/Denver')==local
 stopifnot(!anyDuplicated(utc[valid]),all(substr(local,1,10)>='2026-01-01'&substr(local,1,10)<='2026-03-31'))
 data.table(station=station,local_time=local,time_utc=format(utc,'%Y-%m-%d %H:%M:%S',tz='UTC'),reported_value=v[keep],value=ifelse(valid,v[keep],NA_real_),clock_status=ifelse(valid,'Valid local clock','Unresolvable local clock; excluded'),unit=unit)
}
info<-as.data.frame(readxl::read_excel(path,sheet='Info',col_names=FALSE,.name_repair='minimal'))
for(i in seq_len(nrow(spec))){
 s<-spec[i,];message('Reading ',s$sheet)
 triple<-i>4;header<-readxl::read_excel(path,sheet=s$sheet,n_max=1,col_names=FALSE,col_types='text',.name_repair='minimal')
 stations<-as.character(unlist(header[1,if(triple)seq(1,18,3) else 3:8]));stopifnot(setequal(stations,loc$station))
 name<-sub('-1hr','',s$sheet);stopifnot(any((info[[1]]==name|grepl(paste0('(',name,')'),info[[1]],fixed=TRUE))&info[[3]]==s$unit,na.rm=TRUE))
 d<-as.data.frame(readxl::read_excel(path,sheet=s$sheet,skip=if(triple)2 else 1,col_names=FALSE,col_types='text',.name_repair='minimal'))
 native<-rbindlist(lapply(seq_along(stations),function(j)clock_rows(d[[if(triple)3*j-2 else 1]],d[[if(triple)3*j-1 else 2]],d[[if(triple)3*j else j+2]],stations[j],s$unit)))
 native$pollutant<-s$pollutant;native$method<-'Provider one-hour rolling average; original report timestamp'
 saveRDS(as.data.frame(native),paste0('data/ccnd_',name,'_native.rds'),compress='xz')
 x<-native[!is.na(time_utc)];x[,stamp:=as.POSIXct(time_utc,format='%Y-%m-%d %H:%M:%S',tz='UTC')];x[,time:=format(stamp,'%Y-%m-%d %H:00:00',tz='UTC')]
 h<-x[,{good<-is.finite(value);n<-sum(good);span<-if(n>1)as.numeric(difftime(max(stamp[good]),min(stamp[good]),units='mins')) else 0;list(value=if(n>=s$minimum&&span>=30)mean(value[good]) else NA_real_,records=.N,valid_reports=n,span_minutes=span)},by=.(station,time)]
 h$date<-format(as.POSIXct(h$time,tz='UTC'),'%Y-%m-%d',tz='America/Denver');h$pollutant<-s$pollutant;h$unit<-s$unit;h$method<-paste0('Mean of rolling-hour reports in [label,label+1h); >=',s$minimum,' valid reports spanning >=30 min')
 hourly_parts[[i]]<-h;audit[[i]]<-data.frame(s,native_reports=nrow(native),valid_native=sum(is.finite(native$value)),invalid_clocks=sum(is.na(native$time_utc)),hour_bins=nrow(h),usable_hours=sum(is.finite(h$value)))
 rm(d,native,x);gc()
}
saveRDS(as.data.frame(rbindlist(hourly_parts)),'data/ccnd_remaining_hourly.rds',compress='xz')
write.csv(do.call(rbind,audit),'data/ccnd_pollutant_import.csv',row.names=FALSE)
src$sheets<-paste(spec$sheet,collapse='; ');src$method<-'Rolling-hour reports summarized by UTC hour bin; 45 reports for minute NO2/SO2, 9 for five-minute CO/tVOC, 4 for approximately ten-minute BTEX, all spanning >=30 min. Missing/negative/nonexistent clocks excluded; no interpolation. Existing PM2.5/H2S/benzene methods unchanged.'
write.csv(src,'data/ccnd_remaining_sources.csv',row.names=FALSE)
