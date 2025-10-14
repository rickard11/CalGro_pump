library(ggplot2)
library(gt)
library(plotly)
#Here we are going to plot the Cooper well in October ~3g/min to understand recovery timne

Cooper_May<-read.csv("Las Piletas Cooper Well 20250425-20250809.csv")
colnames(Cooper_May)<-c("DateTime","wl")
Cooper_May$DateTime<-as.POSIXct(Cooper_May$DateTime,format="%Y-%m-%d %H:%M:%S")
Cooper_May<-Cooper_May[Cooper_May$DateTime>"2025-04-26 04:00:00"& Cooper_May$DateTime<"2025-08-09 08:00:00",]
ggplot(Cooper_May)+geom_line(aes(x=DateTime,y=wl))+theme_bw()+scale_y_reverse()

flag_pumping_starts_irregular <- function(df, depth_col = "wl", time_col = "DateTime", threshold = 35, time_window_mins = 90) {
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
df <- flag_pumping_starts_irregular(Cooper_May)#Pump start flag
df$pumping_flag <- with(df, pumping_flag & (c(TRUE, diff(pumping_flag) != 0)))# Keep only the first TRUE in a run


flag_pumping_ends <- function(df, depth_col = "wl", time_col = "DateTime", threshold = 25, time_window_mins = 60) {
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

May<-ggplot(df, aes(x = DateTime, y = wl)) +
  geom_line(color = "black") +
  geom_point(data = subset(df, pumping_flag == TRUE),
             aes(x = DateTime, y = wl),
             color = "red", size = 3, shape = 19) +
  geom_point(data = subset(df, pumping_end_flag == TRUE),
             aes(x = DateTime, y = wl),
             color = "darkgreen", size = 3, shape = 19) +
  geom_point(data = subset(df, recovery_flag == TRUE),
             aes(x = DateTime, y = wl),
             color = "black", fill="green",size = 3.2, shape = 23,alpha=0.5) +
  scale_y_reverse() +
  labs(title = "Well Depth with Pumping and Recovery Flags",
       x = "Time", y = "Well Depth (ft)") +
  theme_minimal()

ggplotly(May)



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

ggplot(df, aes(x = DateTime, y = wl)) +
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






#Now calculate drawdon time
#First plot tank fill up and calculate gpm
library(cowplot)
library(dplyr)
library(lubridate)
tank<-read.csv("HQ Tanks Water Tank 20250401-20251010.csv")
tank
colnames(tank)<-c("DateTime","wl_in","vol_gal")
tank$DateTime<-as.POSIXct(tank$DateTime)
tank_short<-tank[tank$DateTime<"2025-05-12"& tank$DateTime>"2025-05-01",]
df_short<-df[df$DateTime<"2025-05-12"& df$DateTime>"2025-05-01",]

p1<-ggplot(df_short)+geom_line(aes(x=DateTime,y=wl))+scale_y_reverse()+theme_bw()
p2<-ggplot(tank_short)+geom_line(data=tank_short,aes(x=DateTime,y=vol_gal))+theme_bw()


plot_grid(p1, p2,nrow=2)

library(dplyr)
library(lubridate)

# example assumes columns: DateTime (POSIXct), vol_gal (numeric)
tank_short <- tank_short %>%
  arrange(DateTime) %>%
  mutate(
    dt_min = as.numeric(difftime(DateTime, lag(DateTime), units = "mins")),
    dV = vol_gal - lag(vol_gal),
    rate_gpm = dV / dt_min,
    is_filling = rate_gpm > 0
  )

# ---- robust fill grouping using rle() ----
r <- rle(tank_short$is_filling)
group_id <- rep(seq_along(r$lengths), r$lengths)
tank_short$fill_group <- ifelse(tank_short$is_filling, group_id, NA_integer_)

# ---- summarize by refill ----
refills <- tank_short %>%
  filter(!is.na(fill_group)) %>%
  group_by(fill_group) %>%
  summarise(
    start_time = first(DateTime),
    end_time   = last(DateTime),
    vol_change = max(vol_gal, na.rm = TRUE) - min(vol_gal, na.rm = TRUE),
    duration_min = as.numeric(difftime(last(DateTime), first(DateTime), units = "mins")),
    fill_rate_gpm = vol_change / duration_min,
    .groups = "drop"
  ) %>%
  filter(duration_min > 0)

refills %>% select(start_time, fill_rate_gpm, duration_min, vol_change)




library(dplyr)
library(lubridate)

# Assume tank has DateTime and vol_gal columns
tank_short <- tank_short %>%
  arrange(DateTime) %>%
  mutate(
    dt_min = as.numeric(difftime(DateTime, lag(DateTime), units = "mins")),
    dV = vol_gal - lag(vol_gal),
    rate_gpm = dV / dt_min,
    is_filling = rate_gpm > 0
  )

# --- Identify consecutive TRUE segments robustly ---
r <- rle(tank_short$is_filling)
group_id <- rep(seq_along(r$lengths), r$lengths)
tank_short$fill_group <- ifelse(tank_short$is_filling, group_id, NA_integer_)

# --- Summarize fill events ---
refills <- tank_short %>%
  filter(!is.na(fill_group)) %>%
  group_by(fill_group) %>%
  summarise(
    start_time   = first(DateTime),
    end_time     = last(DateTime),
    vol_change   = max(vol_gal, na.rm = TRUE) - min(vol_gal, na.rm = TRUE),
    duration_min = as.numeric(difftime(last(DateTime), first(DateTime), units = "mins")),
    fill_rate_gpm = vol_change / duration_min,
    .groups = "drop"
  )

# --- Filter out small/noisy events ---
# adjust thresholds here ↓↓↓
refills_clean <- refills %>%
  filter(
    vol_change > 500,         # must add more than 50 gallons
    duration_min > 5         # must last longer than 5 minutes
  ) %>%
  arrange(start_time)

# --- View result ---
refills_clean %>%
  select(start_time, fill_rate_gpm, duration_min, vol_change)


#Calculating well drawdown
df_short<-df[df$DateTime<"2025-05-12"& df$DateTime>"2025-05-01",]
df_short <- df_short %>%
  arrange(DateTime) %>%
  mutate(
    dt_min = as.numeric(difftime(DateTime, lag(DateTime), units = "mins")),
    dWL = wl - lag(wl),
    rate_ft_per_min = dWL / dt_min,
    is_drawing = rate_ft_per_min > 0.1   # adjust threshold for your data
  )

#EXcel cheat and reupload
df_short<-read.csv("df_short.csv")
df_short$DateTime<-as.POSIXct(df_short$DateTime,format="%m/%d/%Y %H:%M")
r <- rle(df_short$is_drawing)
group_id <- rep(seq_along(r$lengths), r$lengths)
df_short$draw_group <- ifelse(df_short$is_drawing, group_id, NA_integer_)



df_short <- df_short %>%
  group_by(draw_group) %>%
  mutate(
    time_since_start_min = as.numeric(difftime(DateTime, first(DateTime), units = "mins"))
  ) %>%
  ungroup()

df_short<-as.data.frame(df_short)
df_short_plot<-df_short[!is.na(df_short$draw_group),]

ggplot(df_short_plot) +
  geom_line(aes(x = time_since_start_min, y = wl, group = draw_group)) +
  labs(
    x = "Minutes since pump start",
    y = "Water Level (ft)",
    title = "Drawdown curves for each pumping event"
  ) +
  theme_minimal()



## Now color by pumping rate
refills_clean$day<-as.Date(refills_clean$start_time)
refills_clean_plot<-refills_clean[,6:7]
df_short_plot$day<-as.Date(df_short_plot$DateTime)
df_short_plot<-merge(df_short_plot,refills_clean_plot,by="day",all.x=TRUE)

ggplot(df_short_plot) +
  geom_line(aes(x = time_since_start_min, y = wl, group = draw_group,))+
  labs(
    x = "Minutes since pump start",
    y = "Water Level (ft)",
    title = "Drawdown curves for each pumping event"
  ) +
  theme_minimal()

#Repeat with new data
df_new<-read.csv("Cooper_new.csv")
df_new$DateTime<-as.POSIXct(df_new$DateTime)

df_new <- df_new %>%
  arrange(DateTime) %>%
  mutate(
    dt_min = as.numeric(difftime(DateTime, lag(DateTime), units = "mins")),
    dWL = wl - lag(wl),
    rate_ft_per_min = dWL / dt_min,
    is_drawing = rate_ft_per_min > 0.1   # adjust threshold for your data
  )

#write.csv(df_new,"df_new.csv")
#EXcel cheat and reupload
df_new<-read.csv("df_new.csv")
df_new$DateTime<-as.POSIXct(df_new$DateTime,format="%m/%d/%Y %H:%M")
r <- rle(df_new$is_drawing)
group_id <- rep(seq_along(r$lengths), r$lengths)
df_new$draw_group <- ifelse(df_new$is_drawing, group_id, NA_integer_)


df_new <- df_new %>%
  group_by(draw_group) %>%
  mutate(
    time_since_start_min = as.numeric(difftime(DateTime, first(DateTime), units = "mins"))
  ) %>%
  ungroup()

df_new<-as.data.frame(df_new)
df_new_plot<-df_new[!is.na(df_new$draw_group),]

ggplot(df_new_plot) +
  geom_line(aes(x = time_since_start_min, y = wl, group = draw_group)) +
  labs(
    x = "Minutes since pump start",
    y = "Water Level (ft)",
    title = "Drawdown curves for each pumping event"
  ) +
  theme_minimal()

df_new_plot$rate<-"2-4 gpm"
df_short_plot$rate<-"6-9 gpm"

str(df_new_plot)
df_new_plot<-df_new_plot[,c(14,4,13,15)]
df_short_plot<-df_short_plot[,c(4,13,14,16)]
str(df_short_plot)

bind<-rbind(df_new_plot,df_short_plot)

ggplot(bind) +
  geom_line(aes(x = time_since_start_min, y = wl, group = draw_group,color=rate)) +
  labs(
    x = "Minutes since pump start",
    y = "Water Level (ft)",
    title = "Drawdown curves for each pumping event"
  ) +
  theme_minimal()
