library(geosphere)

toSec <- function(hms) {
  as.integer(substr(hms, 1, 2)) * 3600L +
    as.integer(substr(hms, 4, 5)) * 60L +
    as.integer(substr(hms, 7, 8))
}

toHms <- function(sec) {
  h <- sec %/% 3600L
  m <- (sec %% 3600) %/% 60L
  s <- sec %% 60L
  sprintf("%02d:%02d:%02d", h, m, s)
}

getActiveService <- function(targetDate, calDt, calDatesDt) {
  d <- as.Date(targetDate, format="%Y-%m-%d")
  weekday <- tolower(weekdays(d))
  dInteger <- as.integer(format(d, "%Y%m%d"))
  
  active <- calDt$service_id[
    calDt$start_date <= dInteger &
      calDt$end_date >= dInteger &
      calDt[[weekday]] == 1
  ]
  
  addedService <- calDatesDt$service_id[calDatesDt$date == dInteger & calDatesDt$exception_type == 1][1]
  removedService <- calDatesDt$service_id[calDatesDt$date == dInteger & calDatesDt$exception_type == 2][1]

  setdiff(c(active, addedService), removedService)
}

expandStops <- function(stopsDt, stopId, includeSister, maxWalk) {
  stopz <- stopId
  parent <- stopsDt[stop_id == stopId, parent_station][1]
  lon <- stopsDt[stop_id == stopId, stop_lon][1]
  lat <- stopsDt[stop_id == stopId, stop_lat][1]
  
  if (includeSister && !is.na(parent) && nzchar(parent)) {
    stopz <- c(stopz, stopsDt[parent_station == parent, stop_id])
  }
  if (includeSister && !is.na(lon) && !is.na(lat)) {
    stopz <- c(stopz, stopsDt[stop_lon == lon & stop_lat == lat, stop_id])
  }
  if (maxWalk > 0  && !is.na(lon) && !is.na(lat)) {
    dt <- stopsDt[!is.na(stop_lon) & !is.na(stop_lat), c("stop_id", "stop_lon", "stop_lat")]
    d <- distHaversine(c(lon, lat), cbind(dt$stop_lon, dt$stop_lat))
    stopz <- c(stopz, dt[d <= maxWalk, stop_id])
  }
  
  unique(stopz)
}

transferLookup <- function(transfersDt, stopsDt, default_min_sec = 180, same_stop_xfer_sec = 120) {
  t_text <- transfersDt[is.na(transfersDt$transfer_type) | transfersDt$transfer_type != 3,
                        c("from_stop_id", "to_stop_id", "min_transfer_time")]
  t_text[is.na(min_transfer_time), min_transfer_time := default_min_sec]
  
  t_same <- stopsDt[, .(
    from_stop_id = stop_id,
    to_stop_id = stop_id,
    min_transfer_time = same_stop_xfer_sec
    )]
  
  has_parent <- stopsDt[nzchar(parent_station, keepNA = TRUE), c("stop_id", "parent_station")]

  t_parent <- has_parent[has_parent, on = .(parent_station), allow.cartesian = TRUE]
  t_parent <- t_parent[stop_id != i.stop_id, .(
      from_stop_id = stop_id,
      to_stop_id = i.stop_id,
      min_transfer_time = default_min_sec
    )]
  
  t <- rbindlist(list(t_text, t_same, t_parent))
  
  no_xfer <- unique(transfersDt[transfer_type == 3L, .(from_stop_id, to_stop_id)])
  if (nrow(no_xfer) > 0L) {
    t <- t[!no_xfer, on = .(from_stop_id, to_stop_id)]
  }
  
  setnames(t, old = c("from_stop_id", "to_stop_id"), new = c("xfer_from_stop_id", "xfer_to_stop_id"))
  unique(t, by = c("xfer_from_stop_id", "xfer_to_stop_id"))
}

getItin <- function(targetDate,
                    transfersDt = transfers, stopsDt = stops,
                    calDt = calendar, calDatesDt = calendar_dates, tripsDt = trips,
                    stopTimesDt = stop_times,
                    orig_stop_id, orig_sister = F,  orig_max_walk = 0,
                    dest_stop_id, dest_sister = T, dest_max_walk = 50,
                    dep_start_hms, dep_end_hms,
                    max_xfer_sec = 900,
                    sort = 1) {
  dts <- c("stopsDt", "tripsDt", "transfersDt", "stopTimesDt", "calDt", "calDatesDt")
  dtsList <- lapply(mget(dts, envir = environment()), function(dt) {
    dt[gtfs_active_date <= as.integer(gsub("-", "", targetDate)) & as.integer(gsub("-", "", targetDate)) <= gtfs_end_date]
  })
  list2env(dtsList, envir = environment())
  
  print(head(calDt))
  
  valid_xfers <- transferLookup(transfersDt, stopsDt)
  
  active_srv <- getActiveService(targetDate, calDt, calDatesDt)
  print(paste0(length(active_srv), " active services found!"))
  
  active_trips <- tripsDt[tripsDt$service_id %chin% active_srv,
                      c("trip_id", "route_id", "direction_id", "trip_headsign")]
  trips_st <- stopTimesDt[stopTimesDt$trip_id %chin% active_trips$trip_id,
                           c("trip_id", "stop_id", "stop_sequence", "arrival_time", "departure_time")]
  
  trips_st$arr_sec <- toSec(trips_st$arrival_time)
  trips_st$dep_sec <- toSec(trips_st$departure_time)
  trips_st[, c("arrival_time", "departure_time") := NULL]
  
  orig_stop_ids <- expandStops(stopsDt, orig_stop_id, orig_sister, orig_max_walk)
  dest_stop_ids <- expandStops(stopsDt, dest_stop_id, dest_sister, dest_max_walk)
  
  win_start <- toSec(dep_start_hms)
  win_end   <- toSec(dep_end_hms)
  
  orig <- trips_st[trips_st$stop_id %chin% orig_stop_ids &
                     trips_st$dep_sec >= win_start & trips_st$dep_sec <= win_end, ]
          setnames(orig, old = "stop_id", new = "orig_id")
          if (nrow(orig) == 0) return(data.table())
  dest <- trips_st[trips_st$stop_id %chin% dest_stop_ids &
                     trips_st$arr_sec >= win_start, ]
          setnames(dest, old = "stop_id", new = "dest_id")
  
  direct_table <- merge(orig, dest, by = "trip_id", suffixes = c("_orig", "_dest"))
  direct_table <- direct_table[direct_table$stop_sequence_orig < direct_table$stop_sequence_dest, ]
  direct_table <- merge(direct_table, active_trips, by = "trip_id")
  
  direct_table$orig <- stopsDt$stop_name[match(direct_table$orig_id, stopsDt$stop_id)]
  direct_table$dest <- stopsDt$stop_name[match(direct_table$dest_id, stopsDt$stop_id)]
  
  
  direct <- if (nrow(direct_table) > 0) {
    data.table(
      n_transfers    = 0,
      orig           = direct_table$orig,
      orig_id        = direct_table$orig_id,
      leg1_trip      = direct_table$trip_id,
      leg1_route     = direct_table$route_id,
      leg1_dir       = direct_table$direction_id,
      leg1_headsign  = direct_table$trip_headsign,
      leg1_dep_sec   = direct_table$dep_sec_orig,
      leg1_arr_sec   = direct_table$arr_sec_dest,
      xfer_from      = NA,
      xfer_from_id   = NA,
      xfer_to        = NA,
      xfer_to_id     = NA,
      sched_xfer_sec = NA,
      min_xfer_sec   = 0,
      leg2_trip      = NA,
      leg2_route     = NA,
      leg2_dir       = NA,
      leg2_headsign  = NA,
      leg2_dep_sec   = NA,
      dest           = direct_table$dest,
      dest_id        = direct_table$dest_id,
      dest_arr_sec   = direct_table$arr_sec_dest
    )
  } else NULL
  
  leg1_all <- merge(orig[, c("orig_id", "trip_id", "stop_sequence", "dep_sec")], 
                    trips_st[trips_st$arr_sec >= win_start, !"dep_sec"], 
                    by = "trip_id", suffixes = c("_orig", "_mid"))
              setnames(leg1_all, old = "arr_sec", new = "arr_sec_mid")
  leg1_all <- leg1_all[leg1_all$stop_sequence_orig < leg1_all$stop_sequence_mid, ]
  leg1_all <- merge(leg1_all, active_trips, by = "trip_id")
  
  leg1_xfer <- merge(valid_xfers, leg1_all, by.x = "xfer_from_stop_id", by.y = "stop_id")
  
  leg2_all <- merge(trips_st[trips_st$dep_sec >= win_start, !"arr_sec"], 
                    dest[, c("dest_id", "trip_id", "stop_sequence", "arr_sec")],
                    by = "trip_id", suffixes = c("_mid", "_dest"))
              setnames(leg2_all, old = "dep_sec", new = "dep_sec_mid")
  leg2_all <- leg2_all[leg2_all$stop_sequence_mid < leg2_all$stop_sequence_dest, ]
  leg2_all <- merge(leg2_all, active_trips, by = "trip_id")
  
  one_xfer_table <- merge(leg1_xfer, leg2_all, by.x = "xfer_to_stop_id", by.y = "stop_id",
                    suffixes = c("_1", "_2"), allow.cartesian = TRUE)
  
  one_xfer_table$sched_xfer_sec <- one_xfer_table$dep_sec_mid - one_xfer_table$arr_sec_mid
  
  one_xfer_table <- one_xfer_table[
    one_xfer_table$trip_id_1 != one_xfer_table$trip_id_2 &
      one_xfer_table$sched_xfer_sec >= one_xfer_table$min_transfer_time &
      one_xfer_table$sched_xfer_sec <= max_xfer_sec,
  ]
  
  setnames(one_xfer_table, old = c("dep_sec", "arr_sec"), new = c("dep_sec_orig", "arr_sec_dest"))
  
  one_xfer_table$orig <- stopsDt$stop_name[match(one_xfer_table$orig_id, stopsDt$stop_id)]
  one_xfer_table$dest <- stopsDt$stop_name[match(one_xfer_table$dest_id, stopsDt$stop_id)]

  one_xfer_table$xfer_from <- stopsDt$stop_name[match(one_xfer_table$xfer_from_stop_id, stopsDt$stop_id)]
  one_xfer_table$xfer_to   <- stopsDt$stop_name[match(one_xfer_table$xfer_to_stop_id, stopsDt$stop_id)]
  
  one_xfer <- if (nrow(one_xfer_table) > 0) {
    data.table(
      n_transfers    = 1,
      orig           = one_xfer_table$orig,
      orig_id        = one_xfer_table$orig_id,
      leg1_trip      = one_xfer_table$trip_id_1,
      leg1_route     = one_xfer_table$route_id_1,
      leg1_dir       = one_xfer_table$direction_id_1,
      leg1_headsign  = one_xfer_table$trip_headsign_1,
      leg1_dep_sec   = one_xfer_table$dep_sec_orig,
      leg1_arr_sec   = one_xfer_table$arr_sec_mid,
      xfer_from      = one_xfer_table$xfer_from,
      xfer_from_id   = one_xfer_table$xfer_from_stop_id,
      xfer_to        = one_xfer_table$xfer_to,
      xfer_to_id     = one_xfer_table$xfer_to_stop_id,
      sched_xfer_sec = one_xfer_table$sched_xfer_sec,
      min_xfer_sec   = one_xfer_table$min_transfer_time,
      leg2_trip      = one_xfer_table$trip_id_2,
      leg2_route     = one_xfer_table$route_id_2,
      leg2_dir       = one_xfer_table$direction_id_2,
      leg2_headsign  = one_xfer_table$trip_headsign_2,
      leg2_dep_sec   = one_xfer_table$dep_sec_mid,
      dest           = one_xfer_table$dest,
      dest_id        = one_xfer_table$dest_id,
      dest_arr_sec   = one_xfer_table$arr_sec_dest
    )
  } else NULL
  
  dt <- rbindlist(list(direct, one_xfer))
  
  if (sort == 0) {
    dt
  } else if (sort == 1) {
    setorder(dt, dest_arr_sec)
  } else if (sort == 2) {
    dt[, .dur := dest_arr_sec - leg1_dep_sec]
    setorder(dt, .dur)
    dt[, .dur := NULL]
  }
  return(dt)
}
