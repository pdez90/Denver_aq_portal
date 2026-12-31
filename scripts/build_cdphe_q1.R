# Extend the existing Q2 archive with the source catalog's Q1 deployments.
options(timeout=180)
raw_dir<-'pipeline/cdphe_raw';dir.create(raw_dir,recursive=TRUE,showWarnings=FALSE)
files<-c('2026_Q1_Commerce City-Suncor & Phillips 66.xlsx','2026_Q1_N. Commerce City-HEP Terminal.xlsx','HB21-1189 Q1 2026 read me.pdf')
catalog<-read.csv('data/cdphe_catalog.csv',stringsAsFactors=FALSE);src<-catalog[match(files,catalog$label),c('label','url')];names(src)[1]<-'file';stopifnot(!anyNA(src$url))
for(i in 1:3)if(!file.exists(file.path(raw_dir,files[i])))download.file(src$url[i],file.path(raw_dir,files[i]),mode='wb')
src$sha256<-vapply(file.path(raw_dir,files),digest::digest,character(1),file=TRUE,algo='sha256');src$retrieved_utc<-format(file.info(file.path(raw_dir,files))$mtime,tz='UTC',format='%Y-%m-%dT%H:%M:%SZ')
old<-read.csv('data/cdphe_sources.csv',stringsAsFactors=FALSE);idx<-match(src$file,old$file);stopifnot(all(is.na(idx)|src$sha256==old$sha256[idx]));src$retrieved_utc[!is.na(idx)]<-old$retrieved_utc[idx[!is.na(idx)]]
parts<-list()
for(i in 1:2)for(month in c('January','February','March')){
 d<-as.data.frame(readxl::read_excel(file.path(raw_dir,files[i]),sheet=month,col_types='text'));names(d)[1]<-'asset'
 for(n in grep('ppbV$|ppm$|^Latitude$|^Longitude$|mph$|deg$|percent$|_mb$|_F$',names(d),value=TRUE))d[[n]]<-as.numeric(d[[n]])
 d$route<-c('Suncor / Phillips 66','Holly Energy Partners')[i];d$source_file<-files[i];d$source_sheet<-month;d$source_row<-seq_len(nrow(d))+1L;d$date<-substr(d$Local_Time_MST,1,10)
 stopifnot(all(grepl('-0700$',d$Local_Time_MST)),all(d$date>='2026-01-01'&d$date<='2026-03-31'))
 d$time_utc<-format(as.POSIXct(d$Local_Time_MST,format='%Y-%m-%d %H:%M:%S%z',tz='UTC'),'%Y-%m-%d %H:%M:%S',tz='UTC');stopifnot(!anyNA(d$time_utc));parts[[paste(i,month)]]<-d;message(month,' ',d$route[1],': ',nrow(d))
}
q1<-as.data.frame(data.table::rbindlist(parts,fill=TRUE));existing<-readRDS('data/cdphe_mobile.rds');existing<-existing[!existing$source_file%in%files,];out<-as.data.frame(data.table::rbindlist(list(existing,q1),fill=TRUE));stopifnot(!anyDuplicated(paste(out$source_file,out$source_sheet,out$source_row)))
saveRDS(out,'data/cdphe_mobile.rds',compress='xz')
flags<-as.data.frame(readxl::read_excel(file.path(raw_dir,files[1]),sheet='Qualifier Flags',skip=1,col_types='text',.name_repair='minimal'))[,1:3];names(flags)<-c('flag','description','type');flags$context<-'Mobile';flags<-flags[!is.na(flags$flag),];flags<-unique(rbind(read.csv('data/cdphe_flags.csv',stringsAsFactors=FALSE),flags));write.csv(flags,'data/cdphe_flags.csv',row.names=FALSE,na='')
mdl<-as.data.frame(readxl::read_excel(file.path(raw_dir,files[1]),sheet='Quarterly Summary',range='B6:F12',col_names=FALSE,col_types='text',.name_repair='minimal'));names(mdl)<-c('pollutant','CAT_LOD','EMU_LOD','CAT_MDL_ppbv','EMU_MDL_ppbv');mdl$quarter<-'2026 Q1'
previous<-read.csv('data/cdphe_mobile_mdl.csv',stringsAsFactors=FALSE);if(!'quarter'%in%names(previous))previous$quarter<-'2026 Q2';previous<-previous[previous$quarter!='2026 Q1',];write.csv(rbind(previous,mdl),'data/cdphe_mobile_mdl.csv',row.names=FALSE,na='')
write.csv(rbind(old[!old$file%in%files,],src),'data/cdphe_sources.csv',row.names=FALSE,na='');catalog$availability[catalog$label%in%files]<-'Integrated in this release';write.csv(catalog,'data/cdphe_catalog.csv',row.names=FALSE,na='')
message('Total ',nrow(out),' records; ',nrow(unique(out[c('route','asset','date')])),' deployments')
