# Public NCAR GDEX OPeNDAP grid metadata and NCSS hourly subsets; only required cells are read, not full files.
# install.packages(c("ncdf4", "digest", "curl"))
library(ncdf4)
source("R/analysis.R")
args<-commandArgs(trailingOnly=TRUE)
raw_dir<-if(length(args))args[1] else "pipeline/ncar_raw"
start_date<-if(length(args)>1)args[2] else "2026-03-25"
end_date<-if(length(args)>2)args[3] else "2026-03-31"
dir.create(raw_dir,recursive=TRUE,showWarnings=FALSE)
base<-"https://tds.gdex.ucar.edu/thredds/dodsC/files/d340000/"
make_url<-function(t)paste0(base,format(t,"%Y%m",tz="UTC"),"/wrfout_hourly_d01_",format(t,"%Y-%m-%d_%H:%M:%S",tz="UTC"),".nc")
observed<-read.csv("data/pm.csv")
selected<-observed[substr(observed$local_time,1,10)>=start_date & substr(observed$local_time,1,10)<=end_date,]
stopifnot(nrow(selected)>0,!anyDuplicated(selected$local_time))
times<-as.POSIXct(selected$local_time,tz="America/Denver")
stopifnot(!anyNA(times),!anyDuplicated(as.numeric(times)))
metadata_file<-file.path(raw_dir,"grid.rds")
if(!file.exists(metadata_file)){
 u<-make_url(times[1]);n<-nc_open(u)
 lat<-ncvar_get(n,"XLAT");lon<-ncvar_get(n,"XLONG")
 stopifnot(identical(dim(lat),dim(lon)),ncatt_get(n,0,"DX")$value==12000)
 st<-read.csv("data/ccnd_stations.csv")
 loc<-do.call(rbind,lapply(seq_len(nrow(st)),function(i){
  dist<-haversine_km(st$latitude[i],st$longitude[i],lat,lon);k<-which.min(dist);idx<-arrayInd(k,dim(lat))
  data.frame(station=st$station[i],station_lat=st$latitude[i],station_lon=st$longitude[i],grid_x=idx[1,1],grid_y=idx[1,2],grid_lat=lat[k],grid_lon=lon[k],distance_km=dist[k])
 }))
 saveRDS(list(lat=lat,lon=lon,mapping=loc,source_url=u),metadata_file)
 nc_close(n)
}
grid<-readRDS(metadata_file);loc<-grid$mapping
cells<-unique(loc[c("grid_x","grid_y","grid_lat","grid_lon")])
cells$cell_id<-paste0("d01_x",cells$grid_x,"_y",cells$grid_y)
loc$cell_id<-paste0("d01_x",loc$grid_x,"_y",loc$grid_y)
fetch_subset<-function(url,path){
 for(attempt in 1:4){
  response<-curl::curl_fetch_memory(url,handle=curl::new_handle(connecttimeout=15,timeout=45))
  if(response$status_code==200){writeBin(response$content,path);Sys.sleep(.75);return(invisible(path))}
  if(response$status_code %in% c(429,503) && attempt<4){
   headers<-rawToChar(response$headers);line<-grep("^retry-after:",strsplit(tolower(headers),"\r\n")[[1]],value=TRUE)
   delay<-if(length(line))suppressWarnings(as.numeric(sub("retry-after: *","",line[1]))) else 30
   if(!is.finite(delay))delay<-30
   message("Provider requests retry; waiting ",delay," seconds.");Sys.sleep(delay)
  } else stop("NCAR subset HTTP ",response$status_code)
 }
}
extract_time<-function(i){
 t<-times[i];u<-make_url(t)
 query<-c(var="PM2_5_DRY_SFC",north=max(cells$grid_lat)+.01,south=min(cells$grid_lat)-.01,
  east=max(cells$grid_lon)+.01,west=min(cells$grid_lon)-.01,time=format(t,"%Y-%m-%dT%H:%M:%SZ",tz="UTC"),accept="netcdf",addLatLon="true")
 subset_url<-paste0(sub("/dodsC/","/ncss/grid/",u),"?",paste(paste0(names(query),"=",vapply(query,URLencode,character(1),reserved=TRUE)),collapse="&"))
 cache<-file.path(raw_dir,paste0(format(t,"%Y%m%d%H",tz="UTC"),".nc"))
 if(!file.exists(cache))fetch_subset(subset_url,cache)
 n<-nc_open(cache);on.exit(nc_close(n))
 units<-ncatt_get(n,"PM2_5_DRY_SFC","units")$value
 stopifnot(n$dim$Time$units=="secs since 1970-01-01 00:00:00")
 valid<-as.POSIXct(ncvar_get(n,"Time"),origin="1970-01-01",tz="UTC")
 init<-ncatt_get(n,0,"START_DATE")$value
 stopifnot(units=="ug/m3",as.numeric(valid)==as.numeric(t),ncatt_get(n,0,"DX")$value==12000)
 lead<-as.numeric(difftime(valid,as.POSIXct(init,format="%Y-%m-%d_%H:%M:%S",tz="UTC"),units="hours"))
 stopifnot(is.finite(lead),lead>=0,lead<=48)
 lat<-as.vector(ncvar_get(n,"lat"));lon<-as.vector(ncvar_get(n,"lon"));values<-as.vector(ncvar_get(n,"PM2_5_DRY_SFC"))
 stopifnot(length(lat)==length(lon),length(lat)==length(values))
 rows<-do.call(rbind,lapply(seq_len(nrow(cells)),function(j){
  cell<-cells[j,];distance<-haversine_km(cell$grid_lat,cell$grid_lon,lat,lon);k<-which.min(distance)
  # NCSS reconstructs geographic coordinates from projection; require agreement within 100 m.
  stopifnot(distance[k]<.1)
  data.frame(cell_id=cell$cell_id,valid_utc=format(valid,"%Y-%m-%d %H:%M:%S",tz="UTC"),local_time=selected$local_time[i],
   initialization_utc=gsub("_"," ",init),lead_hours=lead,model_pm25=values[k],unit="ug/m3",variable="PM2_5_DRY_SFC",grid_km=12,grid_lat=cell$grid_lat,grid_lon=cell$grid_lon)
 }))
 rows$source_file<-basename(cache)
 rows$source_url<-subset_url
 if(i%%12==0)message("Read ",i," / ",length(times)," hourly subsets")
 list(data=rows,source_url=subset_url,model_title=ncatt_get(n,0,"TITLE")$value,
  retrieved_utc=format(file.info(cache)$mtime,"%Y-%m-%dT%H:%M:%SZ",tz="UTC"))
}
# Two small subset readers limit server load; each honors Retry-After responses.
result<-parallel::mclapply(seq_along(times),extract_time,mc.cores=if(.Platform$OS.type=="windows")1L else 2L)
stopifnot(all(vapply(result,function(x)is.list(x)&&!inherits(x,"try-error"),logical(1))))
out<-do.call(rbind,lapply(result,`[[`,"data"));rownames(out)<-NULL
sources<-data.frame(file=paste0(format(times,"%Y%m%d%H",tz="UTC"),".nc"),
 url=vapply(result,`[[`,character(1),"source_url"),
 sha256=vapply(file.path(raw_dir,paste0(format(times,"%Y%m%d%H",tz="UTC"),".nc")),digest::digest,character(1),file=TRUE,algo="sha256"),
 retrieved_utc=vapply(result,`[[`,character(1),"retrieved_utc"),
 hash_scope="Provider NCSS NetCDF subset, not full upstream NetCDF",
 model_title=vapply(result,`[[`,character(1),"model_title"))
if(file.exists("data/ncar_pm25.csv")){
 previous<-read.csv("data/ncar_pm25.csv")
 overlap<-merge(out,previous,by=c("cell_id","valid_utc"),suffixes=c(".new",".old"))
 if(nrow(overlap))stopifnot(all(abs(overlap$model_pm25.new-overlap$model_pm25.old)<1e-7 | (is.na(overlap$model_pm25.new)&is.na(overlap$model_pm25.old))),
  identical(overlap$initialization_utc.new,overlap$initialization_utc.old))
}
write.csv(out,"data/ncar_pm25.csv",row.names=FALSE,na="")
write.csv(loc,"data/ncar_station_cells.csv",row.names=FALSE)
outline<-do.call(rbind,lapply(seq_len(nrow(cells)),function(j){
 cell<-cells[j,];x<-cell$grid_x;y<-cell$grid_y
 boxes<-list(list(x=c(x-1,x),y=c(y-1,y)),list(x=c(x-1,x),y=c(y,y+1)),list(x=c(x,x+1),y=c(y,y+1)),list(x=c(x,x+1),y=c(y-1,y)))
 data.frame(cell_id=cell$cell_id,corner=seq_along(boxes),
  lat=vapply(boxes,function(b)mean(grid$lat[b$x,b$y]),numeric(1)),
  lon=vapply(boxes,function(b)mean(grid$lon[b$x,b$y]),numeric(1)))
}))
write.csv(outline,"data/ncar_cell_outline.csv",row.names=FALSE)
write.csv(sources,"data/ncar_sources.csv",row.names=FALSE)
message("Saved ",nrow(out)," cell-hours for ",nrow(cells)," distinct model cells and ",length(times)," valid times.")

write.csv(data.frame(source_url=grid$source_url,grid_cache_sha256=digest::digest(metadata_file,algo="sha256",file=TRUE),coordinate_method="Nearest great-circle center from original XLAT/XLONG; outline averages neighboring centers"),"data/ncar_grid_provenance.csv",row.names=FALSE)
