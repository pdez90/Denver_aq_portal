# Rebuild coordinates from the saved public provider roster, not a live overwrite.
p<-"pipeline/metadata/ccnd_sites_2026-12-30.json"
d<-jsonlite::fromJSON(p)
out<-data.frame(station=paste0("CM",d$siteName),latitude=d$lat,longitude=d$long,
 source_url="https://www.ccnd-air.com/Home/GetCommunitySites",
 coordinate_note="Provider station metadata retrieved 2026-12-30; historical relocations not independently verified")
stopifnot(nrow(out)==6,all(is.finite(out$latitude)),all(is.finite(out$longitude)))
write.csv(out,"data/ccnd_stations.csv",row.names=FALSE)
