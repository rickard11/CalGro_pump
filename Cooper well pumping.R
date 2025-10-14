library(ggplot2)
library(gt)
#Here we are going to plot the Cooper well in October ~3g/min to understand recovery timne

Cooper<-read.csv("Cooper plus Well 20250915-20251014.csv")
colnames(Cooper)<-c("DateTime","wl")
Cooper$DateTime<-as.POSIXct(Cooper$DateTime,format="%m/%d/%Y %H:%M")
Cooper<-Cooper[Cooper$DateTime>"2025-10-03 01:00:00",]

#Now we need a function to add a Flag at the start where water level 
#Drops (# increases) by more than 10 feet in an hour
flag_pumping_starts_irregular <- function(df, depth_col = "wl", time_col = "DateTime", threshold = 10, time_window_mins = 90) {
  df <- df[order(df[[time_col]]), ]  # Ensure data is sorted by time
  df$pumping_flag <- FALSE
  n <- nrow(df)
  for (i in 1:(n - 1)) {
    current_time <- df[[time_col]][i]
    current_depth <- df[[depth_col]][i]
   time_limit <- current_time + as.difftime(time_window_mins, units = "mins")
   in_window <- which(df[[time_col]] > current_time & df[[time_col]] <= time_limit)
   if (length(in_window) > 0) {
      future_depths <- df[[depth_col]][in_window]
      # Now we check if the depth increases (i.e., gets deeper) by >= threshold
      if (any(future_depths - current_depth >= threshold)) {
        df$pumping_flag[i] <- TRUE
      }
    }
  }
return(df)
}
df <- flag_pumping_starts_irregular(Cooper)#Pump start flag
df$pumping_flag <- with(df, pumping_flag & (c(TRUE, diff(pumping_flag) != 0)))# Keep only the first TRUE in a run


flag_pumping_ends <- function(df, depth_col = "wl", time_col = "DateTime", threshold = 10, time_window_mins = 60) {
  df <- df[order(df[[time_col]]), ]  # Ensure data is sorted by time
  df$pumping_end_flag <- FALSE
  n <- nrow(df)
  for (i in 1:(n - 1)) {
    current_time <- df[[time_col]][i]
    current_depth <- df[[depth_col]][i]
    time_limit <- current_time + as.difftime(time_window_mins, units = "mins")
    in_window <- which(df[[time_col]] > current_time & df[[time_col]] <= time_limit)
    if (length(in_window) > 0) {
      future_depths <- df[[depth_col]][in_window]
      if (any(current_depth - future_depths >= threshold)) {
        df$pumping_end_flag[i] <- TRUE
      }
    }
  }
  return(df)
}

df <- flag_pumping_ends(df)#pump end flag
df$pumping_end_flag <- with(df, pumping_end_flag & (c(TRUE, diff(pumping_end_flag) != 0)))# Keep only the first TRUE in a run

#Now calculate pump_of_flag-0.5, then calculate time of following green flag until return. 
add_recovery_flag <- function(df, depth_col = "wl", time_col = "DateTime", 
                              pump_on_col = "pumping_flag", pump_off_col = "pumping_end_flag",
                              threshold = 0.5) {
  
  # Make sure flags are logical
  df[[pump_on_col]] <- as.logical(df[[pump_on_col]])
  df[[pump_off_col]] <- as.logical(df[[pump_off_col]])
  
  df$recovery_flag <- FALSE  # initialize
  
  # Sort by time just in case
  df <- df[order(df[[time_col]]), ]
  
  pump_on_indices <- which(df[[pump_on_col]])
  
  for (i in which(df[[pump_off_col]])) {
    # Step 1: Find most recent pump_on before this pump_off
    past_pump_ons <- pump_on_indices[pump_on_indices < i]
    if (length(past_pump_ons) == 0) next
    
    last_pump_on_index <- tail(past_pump_ons, 1)
    pump_on_depth <- df[[depth_col]][last_pump_on_index]
    recovery_depth <- pump_on_depth + threshold
    
    # Step 2: Search forward for recovery point
    for (j in i:nrow(df)) {
      if (df[[depth_col]][j] <= recovery_depth) {
        df$recovery_flag[j] <- TRUE
        break  # only flag the first recovery point
      }
    }
  }
  
  return(df)
}

df <- add_recovery_flag(df)

ggplot(df, aes(x = DateTime, y = wl)) +
  geom_line(color = "black") +
  geom_point(data = subset(df, pumping_flag == TRUE),
             aes(x = DateTime, y = wl),
             color = "red", size = 3, shape = 19) +
  geom_point(data = subset(df, pumping_end_flag == TRUE),
             aes(x = DateTime, y = wl),
             color = "darkgreen", size = 3, shape = 19) +
  geom_point(data = subset(df, recovery_flag == TRUE),
             aes(x = DateTime, y = wl),
             color = "black", fill="green",size = 3.2, shape = 23) +
  scale_y_reverse() +
  labs(title = "Well Depth with Pumping and Recovery Flags",
       x = "Time", y = "Well Depth (ft)") +
  theme_minimal()


################################################################################
calculate_recovery_time <- function(df, time_col = "DateTime", 
                                    pump_off_col = "pumping_end_flag", recovery_col = "recovery_flag") {
  # Defensive checks
  if (!(pump_off_col %in% names(df))) stop(paste("Column", pump_off_col, "not found in dataframe"))
  if (!(recovery_col %in% names(df))) stop(paste("Column", recovery_col, "not found in dataframe"))
  
  # Coerce to logical safely
  df[[pump_off_col]] <- as.logical(df[[pump_off_col]])
  df[[recovery_col]] <- as.logical(df[[recovery_col]])
  
  # Initialize column
  df$recovery_time_mins <- NA
  
  # Sort by time just in case
  df <- df[order(df[[time_col]]), ]
  
  # Get index of recovery_flag == TRUE
  recovery_indices <- which(df[[recovery_col]])
  
  if (length(recovery_indices) == 0) {
    warning("No recovery flags found.")
    return(df)
  }
  
  # For each pump_off, find the next recovery and calculate time difference
  pump_off_indices <- which(df[[pump_off_col]])
  
  for (i in pump_off_indices) {
    pump_off_time <- df[[time_col]][i]
    
    # Find the first recovery *after* this point
    future_recoveries <- recovery_indices[recovery_indices > i]
    
    if (length(future_recoveries) == 0) {
      # No recovery after this pump_off
      next
    }
    
    recovery_index <- future_recoveries[1]
    recovery_time <- df[[time_col]][recovery_index]
    
    # Compute time difference in minutes
    df$recovery_time_mins[i] <- as.numeric(difftime(recovery_time, pump_off_time, units = "mins"))
  }
  
  return(df)
}


df <- calculate_recovery_time(df)

################################################################################
#Adding shaded area
# Get indices of pump_off and recovery
pump_off_indices <- which(df$pumping_end_flag)
recovery_indices <- which(df$recovery_flag)

# Build shading intervals
shade_df <- data.frame()

for (i in pump_off_indices) {
  # Find the next recovery after this pump off
  next_recovery <- recovery_indices[recovery_indices > i][1]
  
  if (!is.na(next_recovery)) {
    shade_df <- rbind(shade_df, data.frame(
      xmin = df$DateTime[i],
      xmax = df$DateTime[next_recovery],
      ymin = -Inf,
      ymax = Inf
    ))
  }
}

q<-ggplot(df, aes(x = DateTime, y = wl)) +
  # Shaded areas
  geom_rect(data = shade_df, 
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = "lightgreen", alpha = 0.3, inherit.aes = FALSE) +
  
  # The rest of your plot
  geom_line(color = "black") +
  geom_point(data = subset(df, pumping_flag == TRUE),
             aes(x = DateTime, y = wl),
             color = "red", size = 3, shape = 19) +
  geom_point(data = subset(df, pumping_end_flag == TRUE),
             aes(x = DateTime, y = wl),
             color = "darkgreen", size = 3, shape = 19) +
  geom_point(data = subset(df, recovery_flag == TRUE),
             aes(x = DateTime, y = wl),
             color = "black", fill = "green", size = 3.2, shape = 23) +
  scale_y_reverse() +
  labs(title = "Well Depth with Pumping and Recovery Flags",
       x = "Time", y = "Well Depth (ft)") +
  theme_minimal()
ggplotly(q)
#Make pretty table
Recovery<-df[!is.na(df$recovery_time_mins),c(1,6)]
colnames(Recovery)<-c("Date","Recovery (min)")
Recovery$`Recovery (hours)`<-Recovery$`Recovery (min)`/60
Recovery$Date<-as.Date(Recovery$Date)
df_table <- Recovery %>%
  gt() %>%
  tab_header(title = "Recovery Time of Cooper well") %>%
  fmt_number(columns = c("Date", "Recovery (min)","Recovery (hours)"), decimals = 1)
df_table



#write.csv(df,"Cooper_new.csv")





