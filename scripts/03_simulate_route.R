# FUTURE: change default_sec to real average, min_n for valid pools, headway for waitng, upgrade xfer wait

# simLeg use AR(1) Equation 

getPool <- function(pool_list, key) {
  pool <- pool_list[[key]]
  if (!is.null(pool) && nrow(pool) > 0) {
    return(pool[[1]])
  }
  return(integer(0))
}

sampleFromPool <- function(pool, default_sec = 0) {
  if (length(pool) == 0) return(default_sec)
  if (length(pool) == 1) return(pool[1])
  sample(pool, size = 1, replace = TRUE)
}

getStops <- function(tripId, startStop, endStop) {
  dt <- stop_times[trip_id == tripId][order(stop_sequence)]
  startPosition <- which(dt$stop_id == startStop)[1]
  endPosition <- which(dt$stop_id == endStop)[1]
  if (is.na(startPosition) || is.na(endPosition) || startPosition > endPosition) {
    return(c(startStop, endStop))
  }
  dt$stop_id[startPosition:endPosition]
}

getXferWait <- function(curr_sec, itinRow, distr = distr) {
  missed <- NULL
  delay_sec <- 0
  if (!is.null(distr)) {
    tod_delay <- timeOfDay(itinRow$leg2_dep_sec)
    delay_key <- paste(itinRow$leg2_route, itinRow$xfer_to_id, tod_delay, sep = "|")
    delay_pool <- getPool(distr$delay, delay_key)
    delay_sec <- sampleFromPool(delay_pool, default_sec = 0)
  }
  
  leg2_act_dep <- itinRow$leg2_dep_sec + delay_sec
  
  if ((curr_sec + itinRow$min_xfer_sec) > leg2_act_dep) {
    missed <- TRUE
    tod_hw <- timeOfDay(curr_sec)
    hw_key <- paste(itinRow$leg2_route, itinRow$leg2_dir, itinRow$xfer_to_id, tod_hw, sep = "|")
    hw_pool <- getPool(distr$hw, hw_key)
    xferWait <- max(sampleFromPool(hw_pool, default_sec = 300), itinRow$min_xfer_sec)
  } else {
    missed <- FALSE
    xferWait <- leg2_act_dep - curr_sec
  }
  list(xfer_wait = xferWait, missed = missed)
}

simLeg <- function(stops, route_id, direction_id, start_sec,
                   distr = distr,
                   shock_sd = 30, rho = 0.6, min_seg_sec = 5,
                   delay_sec = NULL) {
  mLeg1 <- FALSE 
  if (is.null(delay_sec)) {
    delay_sec <- 0
    if (!is.null(distr)) {
      tod_delay <- timeOfDay(start_sec)
      delay_key <- paste(route_id, stops[1], tod_delay, sep = "|")
      delay_pool <- getPool(distr$delay, delay_key)
      delay_sec <- sampleFromPool(delay_pool, default_sec = 0)
    }
    if (delay_sec < 0) {
      mLeg1 <- TRUE
      tod_hw <- timeOfDay(start_sec)
      hw_key <- paste(route_id, direction_id, stops[1], tod_hw, sep = "|")
      hw_pool <- getPool(distr$hw, hw_key)
      delay_sec <- max(0, sampleFromPool(hw_pool, default_sec = 300))
    }
  }
  
  curr_sec <- start_sec + delay_sec
  total_tt <- 0
  total_dwell <- 0
  state <- 0
  
  traj <- list(
    data.table(
      index = 1,
      stop_id = stops[1],
      curr_sec = curr_sec,
      elapsed_sec = curr_sec - start_sec
    )
  )
  
  if (length(stops) >= 2) {
    for (i in seq_len(length(stops) - 1)) {
      if (i > 1) {
        dwell_sec <- 0
        if (!is.null(distr)) {
          tod_dwell <- timeOfDay(curr_sec)
          dwell_key <- paste(route_id, direction_id, stops[i], tod_dwell, sep = "|")
          dwell_pool <- getPool(distr$dwell, dwell_key)
          dwell_sec <- sampleFromPool(dwell_pool, default_sec = 0)
        }
        curr_sec <- curr_sec + dwell_sec
        total_dwell <- total_dwell + dwell_sec
      }
      
      tod_tt <- timeOfDay(curr_sec)
      tt_key <- paste(route_id, direction_id, stops[i], stops[i + 1], tod_tt, sep = "|")
      tt_pool <- getPool(distr$tt, tt_key)
      base_tt <- sampleFromPool(tt_pool, default_sec = 60)
      
      shock <- rnorm(1, mean = 0, sd = shock_sd)
      state <- rho * state + shock
      seg_tt <- max(min_seg_sec, base_tt + state)
      
      total_tt <- total_tt + seg_tt
      curr_sec <- curr_sec + seg_tt
      
      traj[[length(traj) + 1]] <- data.table(
        index = i + 1,
        stop_id = stops[i + 1],
        curr_sec = curr_sec,
        elapsed_sec = curr_sec - start_sec
      )
    }
  }
  list(curr_sec = curr_sec, total_tt = total_tt, total_dwell = total_dwell, traj = rbindlist(traj), mLeg1 = mLeg1)
}

simItin <- function(itinRow) {
  if (itinRow$n_transfers == 0) {
    stops <- getStops(itinRow$leg1_trip, itinRow$orig_id, itinRow$dest_id)
    res <- simLeg(stops, itinRow$leg1_route, itinRow$leg1_dir, itinRow$leg1_dep_sec, distr)
    res$traj[, leg := 1]
    return(list(dt = res$traj, missed = NA, mLeg1 = res$mLeg1))
  }
  if (itinRow$n_transfers == 1) {
    leg1Stops <- getStops(itinRow$leg1_trip, itinRow$orig_id, itinRow$xfer_from_id)
    res1 <- simLeg(leg1Stops, itinRow$leg1_route, itinRow$leg1_dir, itinRow$leg1_dep_sec, distr)
    res1$traj[, leg := 1]
    
    xw <- getXferWait(res1$traj[.N, curr_sec], itinRow, distr)

    xferWait <- xw$xfer_wait
    
    leg2Stops <- getStops(itinRow$leg2_trip, itinRow$xfer_to_id, itinRow$dest_id)
    res2 <- simLeg(leg2Stops, itinRow$leg2_route, itinRow$leg2_dir, res1$curr_sec + xferWait, distr, delay_sec = 0)
    
    indexOffset <- res1$traj[.N, index]
    elapsedOffset <- res1$traj[.N, elapsed_sec] + xferWait
    res2$traj[, `:=`(
      index = index + indexOffset,
      elapsed_sec = elapsed_sec + elapsedOffset,
      leg = 2
    )]
    
    return(list(dt = rbindlist(list(res1$traj, res2$traj)), missed = xw$missed, mLeg1 = res1$mLeg1))
  }
}

simItinRepl <- function(itinRow, nSims = 60, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  
  runs <- vector("list", nSims)
  missedCount <- logical(nSims)
  mLeg1Count <- logical(nSims)
  for (i in seq_len(nSims)) {
    res <- simItin(itinRow)
    dt <- res$dt
    if (!"leg" %in% names(dt)) dt[, leg := 1]
    dt[, sim_id := i]
    runs[[i]] <- dt
    missedCount[i] <- res$missed
    mLeg1Count[i] <- res$mLeg1
  }
  
  return(list(dt = rbindlist(runs, use.names = TRUE, fill = TRUE), missed_count = missedCount, mLeg1Count = mLeg1Count))
}

getSchedLeg <- function(stopTimesDt, stops, tripId) {
  curr_sec <- toSec(stopTimesDt[trip_id == tripId & stop_id == stops[1], departure_time][1])
  start_sec <- curr_sec

  traj <- list(
    data.table(
      index = 1,
      stop_id = stops[1],
      curr_sec = curr_sec,
      elapsed_sec = 0
    )
  )
  
  if (length(stops) >= 2) {
    for (i in seq_len(length(stops) - 1)) {
      tt <- toSec(stopTimesDt[trip_id == tripId & stop_id == stops[i + 1], arrival_time][1]) -
        toSec(stopTimesDt[trip_id == tripId & stop_id == stops[i], departure_time][1])

      curr_sec <- curr_sec + tt
      
      traj[[length(traj) + 1]] <- data.table(
        index = i + 1,
        stop_id = stops[i + 1],
        curr_sec = curr_sec,
        elapsed_sec = curr_sec - start_sec
      )
    }
  }
  list(curr_sec = curr_sec, traj = rbindlist(traj))
}

getSchedItin <- function(itinRow, stopTimesDt = stop_times) {
  if (itinRow$n_transfers == 0) {
    stops <- getStops(itinRow$leg1_trip, itinRow$orig_id, itinRow$dest_id)
    res <- getSchedLeg(stopTimesDt, stops, itinRow$leg1_trip)
    res$traj[, leg := 1]
    return(res$traj)
  }
  if (itinRow$n_transfers == 1) {
    leg1Stops <- getStops(itinRow$leg1_trip, itinRow$orig_id, itinRow$xfer_from_id)
    res1 <- getSchedLeg(stopTimesDt, leg1Stops, itinRow$leg1_trip)
    res1$traj[, leg := 1]
    
    
    leg2Stops <- getStops(itinRow$leg2_trip, itinRow$xfer_to_id, itinRow$dest_id)
    res2 <- getSchedLeg(stopTimesDt, leg2Stops, itinRow$leg2_trip)
    
    xferWait <- itinRow$sched_xfer_sec[1]
    
    indexOffset <- res1$traj[.N, index]
    elapsedOffset <- res1$traj[.N, elapsed_sec] + xferWait
    res2$traj[, `:=`(
      index = index + indexOffset,
      elapsed_sec = elapsed_sec + elapsedOffset,
      leg = 2
    )]
    
    return(rbindlist(list(res1$traj, res2$traj)))
  }
}