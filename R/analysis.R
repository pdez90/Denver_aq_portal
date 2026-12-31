# Descriptive screening only; differences do not identify a pollution source.
compare_station <- function(data, station, month, minimum_peers = 3L) {
  sites <- setdiff(names(data), "local_time")
  stopifnot(station %in% sites, month %in% sprintf("%02d", 1:12),
            minimum_peers >= 1)
  d <- data[substr(data$local_time, 6, 7) == month, , drop = FALSE]
  other <- d[setdiff(sites, station)]
  peers <- if (!nrow(d)) numeric() else apply(other, 1, function(x) {
    usable <- x[is.finite(x)]
    if (length(usable) >= minimum_peers) median(usable) else NA_real_
  })
  data.frame(time = d$local_time, station = d[[station]], peers = peers,
             difference = d[[station]] - peers)
}
