# EPA public bulk hourly emissions. All measurement/substitution indicators retained.
library(data.table)
args<-commandArgs(trailingOnly=TRUE)
p<-if(length(args))args[1] else 'pipeline/cems_raw/emissions-hourly-2025-co.csv'
u<-'https://api.epa.gov/easey/bulk-files/emissions/hourly/state/emissions-hourly-2025-co.csv'
if(!file.exists(p)){dir.create(dirname(p),recursive=TRUE,showWarnings=FALSE);download.file(u,p,mode='wb',quiet=TRUE)}
d<-fread(p);d<-d[`Facility ID`==469]
stopifnot(nrow(d)>0,all(d[['Facility Name']]=='Cherokee'),all(d$Hour %in% 0:23),!anyDuplicated(d[,.(Date,Hour,`Unit ID`)]))
saveRDS(as.data.frame(d),'data/cherokee_cems.rds',compress='xz')
write.csv(data.frame(file=basename(p),url=u,sha256=digest::digest(p,file=TRUE,algo='sha256'),retrieved_utc=format(file.info(p)$mtime,'%Y-%m-%dT%H:%M:%SZ',tz='UTC'),scope='Full Colorado hourly 2025 bulk CSV; portal retains Cherokee facility 469'), 'data/cems_sources.csv',row.names=FALSE)
message('Saved ',nrow(d),' Cherokee unit-hours; units: ',paste(unique(d[['Unit ID']]),collapse=', '))
