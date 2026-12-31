# Offline-first comparison of provider-published one-hour products, Q3 2026.
# This script retains non-detect counts, never substitutes zero, and summarizes by
# provider date/path. It does not infer common UTC interval bounds across providers.
options(timeout=180)
args<-commandArgs(trailingOnly=TRUE)
raw_dir<-if(length(args))args[1] else "pipeline/fenceline_raw"
dir.create(raw_dir,recursive=TRUE,showWarnings=FALSE)
quarter<-if(length(args)>1)as.integer(args[2]) else 3L
stopifnot(quarter %in% c(1L,3L))
output_file<-function(stem,ext)paste0("data/",stem,if(quarter==1L)"_q1" else "",ext)
sources<-data.frame(facility=c("Suncor","Sinclair / Holly","Phillips 66"),
 file=c("suncor_2026q3.zip","holly_2026q3.zip","phillips66_2026q3.xlsx"),
 url=c("https://spectrum-reports.s3.us-east-2.amazonaws.com/suncor/Suncor+Q3+2026+Data+Packet.zip",
 "https://spectrum-reports.s3.us-east-2.amazonaws.com/holly/Holly+Energy+Q3+2026+Data+Packet.zip",
 "https://phillips66denverfenceline.sensible-edp.com/assets/P66%20Data%20Packet_Q3%202026.xlsx"),stringsAsFactors=FALSE)
if(quarter==1L){sources$file<-gsub("q3","q1",sources$file);sources$url<-gsub("Q3","Q1",sources$url)}
for(i in seq_len(nrow(sources))) {
 p<-file.path(raw_dir,sources$file[i]);if(!file.exists(p))download.file(sources$url[i],p,mode="wb",quiet=TRUE)
 if(grepl("zip$",p))unzip(p,exdir=file.path(raw_dir,sub(".zip$","",sources$file[i])))
}
sources$sha256<-vapply(file.path(raw_dir,sources$file),digest::digest,character(1),file=TRUE,algo="sha256")
sources$retrieved_utc<-format(file.info(file.path(raw_dir,sources$file))$mtime,tz="UTC",format="%Y-%m-%dT%H:%M:%SZ")
if(file.exists(output_file("fenceline_sources",".csv"))){
 old<-read.csv(output_file("fenceline_sources",".csv"));stopifnot(identical(sources$sha256,old$sha256));sources$retrieved_utc<-old$retrieved_utc
}
read_sheet<-function(p,s)as.data.frame(readxl::read_excel(p,sheet=s,col_types="text",.name_repair="unique"))
number<-function(x)suppressWarnings(as.numeric(x))
summary_rows<-list();locations<-list();monthly_limits<-list()
summarize<-function(d,facility,compound) {
 groups<-split(seq_len(nrow(d)),paste(d$date,d$path,sep="|"))
 out<-do.call(rbind,lapply(groups,function(idx){
  x<-d[idx,];values<-x$value[x$detected]
  data.frame(facility=facility,pollutant=compound,date=x$date[1],path=x$path[1],
   source_records=nrow(x),detected_records=sum(x$detected),below_detection_records=sum(x$below),
   missing_or_other_flags=sum(!x$detected & !x$below),
   minimum_ppb=if(length(values))min(values) else NA_real_,
   median_detected_ppb=if(length(values))median(values) else NA_real_,
   maximum_ppb=if(length(values))max(values) else NA_real_,
   mean_detected_ppb=if(length(values))mean(values) else NA_real_,
   median_MDL_ppb=if(any(is.finite(x$mdl)))median(x$mdl,na.rm=TRUE) else NA_real_,stringsAsFactors=FALSE)
 }))
 out
}
compounds<-c("Benzene","Hydrogen cyanide","Hydrogen sulfide")
for(i in 1:2){
 p<-list.files(file.path(raw_dir,sub(".zip$","",sources$file[i])),pattern="xlsx$",full.names=TRUE)[1]
 sheet<-if(i==1)"Tab 5 - Data" else "Tab 5 - Covered Air Toxics"
 d<-read_sheet(p,sheet)
 loc<-unique(d[,c("Path","Latitude","Longitude")]);names(loc)<-c("path","lat","lon")
 loc$lat<-number(gsub("°","",loc$lat));loc$lon<-number(gsub("°","",loc$lon));loc$facility<-sources$facility[i]
 locations[[i]]<-loc
 m<-read_sheet(p,"Tab 1 - Monthly Data Summary")
 m<-m[m$Compound %in% compounds,]
 monthly_limits[[i]]<-data.frame(facility=sources$facility[i],month=m$Month,pollutant=m$Compound,median_MDL_ppb=number(m[["Median 1hr DL"]])*1000)
 for(compound in compounds){
  val_name<-if(i==1)compound else paste("1-hr",compound)
  flag_name<-if(i==1)paste("Flags",compound) else paste("1-hr Flags",compound)
  flag<-ifelse(is.na(d[[flag_name]]),"",d[[flag_name]])
  v<-number(d[[val_name]])*1000
  below<-grepl("(^|[ ,])MD([ ,]|$)",flag)
  # Only unflagged numeric values are treated as detected; flags remain represented in counts.
  x<-data.frame(date=substr(d$Datetime,1,10),path=d$Path,value=v,
   detected=is.finite(v)&flag=="",below=below,mdl=NA_real_)
  summary_rows[[paste(i,compound)]]<-summarize(x,sources$facility[i],compound)
 }
 rm(d);gc(FALSE)
}
p<-file.path(raw_dir,sources$file[3])
d<-read_sheet(p,"Valid Data_1h avg")
# readxl returns numeric Excel serials when datetime cells are requested as text.
t<-as.POSIXct(number(d[[1]])*86400,origin="1899-12-30",tz="UTC")
stopifnot(all(format(t,"%Y",tz="UTC")=="2026"))
for(compound in compounds){
 provider_name<-c(Benzene="Benzene",`Hydrogen cyanide`="HCN",`Hydrogen sulfide`="H2S")[[compound]]
 idx<-d$Compound==provider_name
 stopifnot(any(idx))
 v<-number(d[["Compound Concentration (ppb)"]][idx]);mdl<-number(d[["Compound MDL (ppb)"]][idx])
 below<-grepl("MDL",d[["Compound Concentration (ppb)"]][idx],fixed=TRUE) | (is.finite(v)&is.finite(mdl)&v<mdl)
 below[is.na(below)]<-FALSE
 x<-data.frame(date=format(t[idx],"%Y-%m-%d",tz="UTC"),path=as.character(d$Path[idx]),value=v,
  detected=is.finite(v)&!below,below=below,mdl=mdl)
 summary_rows[[paste(3,compound)]]<-summarize(x,sources$facility[3],compound)
}
# Coordinates are reported instrument locations, not centroids of optical paths.
loc <- as.data.frame(readxl::read_excel(p,sheet="LATLON",range="A1:C6",col_names=FALSE,col_types="text"))
stopifnot(nrow(loc)==6,all(number(loc[[1]])>39),all(number(loc[[2]])< -104))
locations[[3]] <- data.frame(path=as.character(loc[[3]]),lat=number(loc[[1]]),lon=number(loc[[2]]),facility=sources$facility[3])

out<-do.call(rbind,summary_rows);rownames(out)<-NULL
stopifnot(nrow(unique(out[c("facility","pollutant")]))==9)
stopifnot(all(out$date>=if(quarter==1L)"2026-01-01" else "2026-07-01",out$date<=if(quarter==1L)"2026-03-31" else "2026-09-30"),all(out$detected_records+out$below_detection_records+out$missing_or_other_flags==out$source_records))
saveRDS(out,output_file("fenceline_daily",".rds"),compress="xz")
write.csv(do.call(rbind,locations),output_file("fenceline_locations",".csv"),row.names=FALSE,na="")
write.csv(do.call(rbind,monthly_limits),output_file("fenceline_monthly_limits",".csv"),row.names=FALSE,na="")
write.csv(sources,output_file("fenceline_sources",".csv"),row.names=FALSE,na="")
message("Saved ",nrow(out)," daily path/pollutant summaries")
