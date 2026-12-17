library(ggplot2)

plotTimeElapsed <- function(itinRow = itin[1, ], runsDt = runs, schedDt = sched) {
  dt <- runsDt$dt
  p <- ggplot(data = dt, aes(x = index, y = elapsed_sec / 60)) + 
    geom_path(
      aes(group = sim_id),
      color = "dodgerblue", 
      linewidth = 0.05,
      alpha = 0.1
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.9, na.rm = T),
      geom = "path", 
      linetype = 1, 
      alpha = 0.6, 
      linewidth = 0.75,
      aes(color = "P10/P90")
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.9, na.rm = T),
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "goldenrod3"
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.75, na.rm = T),
      geom = "path",
      linetype = 5,
      alpha = 1, 
      linewidth = 1,
      aes(color = "Q1/Q3")
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.75, na.rm = T),
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "darkgreen"
    ) + 
    stat_summary(
      fun = median,
      geom = "path", 
      linetype = 6, 
      alpha = 1, 
      linewidth = 1,
      aes(color = "median")
    ) + 
    stat_summary(
      fun = median,
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "firebrick"
    ) +
    stat_summary(
      fun = ~ quantile(.x, 0.25, na.rm = T),
      geom = "path",
      linetype = 5,
      alpha = 1, 
      linewidth = 1,
      aes(color = "Q1/Q3")
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.25, na.rm = T),
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "darkgreen"
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.1, na.rm = T),
      geom = "path",
      linetype = 1, 
      alpha = 0.6, 
      linewidth = 0.75,
      aes(color = "P10/P90")
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.1, na.rm = T),
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "goldenrod3"
    ) +
    geom_path(
      data = schedDt,
      aes(x = index,
          y = elapsed_sec / 60,
          color = "Scheduled"),
      linewidth = 1,
      alpha = 0.5,
      inherit.aes = FALSE
    ) + 
    scale_color_manual(
      name = NULL, values = c("Scheduled" = "black", "Q1/Q3" = "darkgreen", "median" = "firebrick", "P10/P90" = "goldenrod3")
    )
  if (sum(dt$leg %in% 2) > 0) {
    p <- p +
      labs(
        x = "Stop Id", y = "Elapsed min",
        title ="Monte Carlo Travel-Time Trajectories",
        subtitle = sprintf(
          "%s (%s) -> %s (%s) | Dep: %s | %d sims\nLeg 1: %s (%s) -> %s (%s)\nLeg 2: %s (%s) -> %s (%s)\nScheduled Arrival: %s | Total Elapsed Time: %.1f",
          itinRow$orig, itinRow$orig_id, itinRow$dest, itinRow$dest_id, toHms(dt$curr_sec[1]), uniqueN(dt$sim_id),
          itinRow$orig, itinRow$orig_id, itinRow$xfer_from, itinRow$xfer_from_id, itinRow$xfer_to, itinRow$xfer_to_id, itinRow$dest, itinRow$dest_id,
          toHms(itinRow$dest_arr_sec), round(schedDt[.N, elapsed_sec] / 60, 1)
        ),
        caption = sprintf(
          "Leg 1 Early Departed: %d times | Missed transfer: %d times",
          sum(runsDt$mLeg1, na.rm = TRUE), sum(runsDt$missed_count, na.rm = TRUE)
        )
      ) +
      geom_rect(
        data = data.table(
          xmin = max(dt[leg == 1, index]),
          xmax = min(dt[leg == 2, index]),
          ymin = min(dt$elapsed_sec) / 60,
          ymax = max(dt$elapsed_sec) / 60
        ),
        aes(xmin = xmin,
            xmax = xmax,
            ymin = ymin,
            ymax = ymax,
            fill = "Transfer"),
        color = "transparent",
        alpha = 0.1,
        inherit.aes = FALSE
      ) +
      scale_fill_manual(name = NULL, values = c("Transfer" = "hotpink"))
  } else {
    p <- p +
      labs(
        x = "Stop Id", y = "Elapsed min",
        title ="Monte Carlo Travel-Time Trajectories",
        subtitle = sprintf(
          "%s (%s) -> %s (%s) | Dep: %s | %d sims\nScheduled Arrival: %s | Total Elapsed Time:  %.1f",
          itinRow$orig, itinRow$orig_id, itinRow$dest, itinRow$dest_id, toHms(dt$curr_sec[1]), uniqueN(dt$sim_id),
          toHms(itinRow$dest_arr_sec), round(schedDt[.N, elapsed_sec] / 60, 1)
        ),
        caption = sprintf(
          "Leg 1 Early Departed: %d times",
          sum(runsDt$mLeg1, na.rm = TRUE)
        )
      )
  }
  
  p <- p
  
  p <- p +
    coord_cartesian(clip = "off") +
    scale_x_continuous(
      breaks = dt$index[dt$sim_id == 1],
      labels = dt$stop_id[dt$sim_id == 1]
    ) + 
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.background = element_blank(),
      panel.grid.major = element_line(alpha("grey", alpha = 0.3)),
      panel.grid.minor = element_blank()
    )
    
  p
}

plotVariance <- function(itinRow = itin[1, ], runsDt = runs, schedDt = sched) {
  dt <- copy(runsDt$dt)
  dt[schedDt[, .(index, curr_sec)], sched_curr := i.curr_sec, on = "index"]
  dt[, diff := curr_sec - sched_curr]
  print(mean(dt[index == max(index), diff]))
  p <- ggplot(data = dt, aes(x = index, y = diff / 60)) + 
    geom_path(
      aes(group = sim_id),
      color = "dodgerblue", 
      linewidth = 0.05,
      alpha = 0.1
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.9, na.rm = T),
      geom = "path", 
      linetype = 1, 
      alpha = 0.6, 
      linewidth = 0.75,
      aes(color = "P10/P90")
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.9, na.rm = T),
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%+.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "goldenrod3"
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.75, na.rm = T),
      geom = "path",
      linetype = 5,
      alpha = 1, 
      linewidth = 1,
      aes(color = "Q1/Q3")
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.75, na.rm = T),
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%+.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "darkgreen"
    ) + 
    stat_summary(
      fun = median,
      geom = "path", 
      linetype = 6, 
      alpha = 1, 
      linewidth = 1,
      aes(color = "median")
    ) + 
    stat_summary(
      fun = median,
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%+.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "firebrick"
    ) +
    stat_summary(
      fun = ~ quantile(.x, 0.25, na.rm = T),
      geom = "path",
      linetype = 5,
      alpha = 1, 
      linewidth = 1,
      aes(color = "Q1/Q3")
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.25, na.rm = T),
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%+.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "darkgreen"
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.1, na.rm = T),
      geom = "path",
      linetype = 1, 
      alpha = 0.6, 
      linewidth = 0.75,
      aes(color = "P10/P90")
    ) + 
    stat_summary(
      fun = ~ quantile(.x, 0.1, na.rm = T),
      geom = "text",
      aes(label = ifelse(after_stat(x) == max(after_stat(x)), sprintf("%+.1f", round(after_stat(y), 1)), "")),
      hjust = -0.2,
      color = "goldenrod3"
    ) +
    geom_hline(
      aes(yintercept = 0, color = "Scheduled"),
      linewidth = 1,
      alpha = 0.5,
      inherit.aes = FALSE
    ) + 
    scale_color_manual(
      name = NULL, values = c("Scheduled" = "black", "Q1/Q3" = "darkgreen", "median" = "firebrick", "P10/P90" = "goldenrod3")
    )
  if (sum(dt$leg %in% 2) > 0) {
    p <- p +
      labs(
        x = "Stop Id", y = "Elapsed Variance (min)",
        title ="Monte Carlo Travel-Time vs Schedule Variance Trajectories",
        subtitle = sprintf(
          "%s (%s) -> %s (%s) | Dep: %s | %d sims\nLeg 1: %s (%s) -> %s (%s)\nLeg 2: %s (%s) -> %s (%s)\nScheduled Arrival: %s | Total Elapsed Time: %.1f",
          itinRow$orig, itinRow$orig_id, itinRow$dest, itinRow$dest_id, toHms(dt$curr_sec[1]), uniqueN(dt$sim_id),
          itinRow$orig, itinRow$orig_id, itinRow$xfer_from, itinRow$xfer_from_id, itinRow$xfer_to, itinRow$xfer_to_id, itinRow$dest, itinRow$dest_id,
          toHms(itinRow$dest_arr_sec), round(schedDt[.N, elapsed_sec] / 60, 1)
        ),
        caption = sprintf(
          "Leg 1 Early Departed: %d times | Missed transfer: %d times",
          sum(runsDt$mLeg1, na.rm = TRUE), sum(runsDt$missed_count, na.rm = TRUE)
        )
      ) +
      geom_rect(
        data = data.table(
          xmin = max(dt[leg == 1, index]),
          xmax = min(dt[leg == 2, index]),
          ymin = min(dt$diff) / 60,
          ymax = max(dt$diff) / 60
        ),
        aes(xmin = xmin,
            xmax = xmax,
            ymin = ymin,
            ymax = ymax,
            fill = "Transfer"),
        color = "transparent",
        alpha = 0.1,
        inherit.aes = FALSE
      ) +
      scale_fill_manual(name = NULL, values = c("Transfer" = "hotpink"))
  } else {
    p <- p +
      labs(
        x = "Stop Id", y = "Elapsed Variance (min)",
        title ="Monte Carlo Travel-Time vs Schedule Variance Trajectories",
        subtitle = sprintf(
          "%s (%s) -> %s (%s) | Dep: %s | %d sims\nScheduled Arrival: %s | Total Elapsed Time:  %.1f",
          itinRow$orig, itinRow$orig_id, itinRow$dest, itinRow$dest_id, toHms(dt$curr_sec[1]), uniqueN(dt$sim_id),
          toHms(itinRow$dest_arr_sec), round(schedDt[.N, elapsed_sec] / 60, 1)
        ),
        caption = sprintf(
          "Leg 1 Early Departed: %d times",
          sum(runsDt$mLeg1, na.rm = TRUE)
        )
      )
  }
  
  p <- p
  
  p <- p +
    coord_cartesian(clip = "off") +
    scale_x_continuous(
      breaks = dt$index[dt$sim_id == 1],
      labels = dt$stop_id[dt$sim_id == 1]
    ) + 
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.background = element_blank(),
      panel.grid.major = element_line(alpha("grey", alpha = 0.3)),
      panel.grid.minor = element_blank()
    )
  
  p
}

