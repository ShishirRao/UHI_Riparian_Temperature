#The 2 missing files are associated with USGS gauges
# 1. ID08170990_nwis00010_JacobsWell_2024_12_31.csv and
# 2. ID08181500_nwis00010_Medina_2024_12_31.csv
# Out of these, Jacobs well is outside the study area. Read the Median guage from USGS

site_id <- "USGS-08181500"
param_temp <- "00010" # Code for temperature

instant_temp <- read_waterdata_continuous(
  monitoring_location_id = site_id,
  parameter_code = param_temp,
  time = c("2012-01-01","2012-04-01"),
  #time = c(as.Date("2009-01-01"), as.Date("2009-12-01"))
  #"2007-10-01T00:00:00Z/2008-03-01T00:00:00Z"
  chunk_size = NA
)

#Download quarterly data

# 1. Generate start and end dates for every quarter from 2012 to 2024
quarters <- data.frame(
  start = seq(as.Date("2012-01-01"), as.Date("2012-12-31"), by = "3 months")
) %>%
  mutate(
    # End date is the day before the next quarter starts
    end = seq(as.Date("2012-04-01"), as.Date("2013-01-01"), by = "3 months") - 1,
    # Format as characters to avoid the sprintf error
    start_str = format(start, "%Y-%m-%d"),
    end_str = format(end, "%Y-%m-%d")
  )

# 2. Define a safe function to download data for a single quarter
fetch_quarterly_data <- function(start_d, end_d) {
  message(paste("Downloading data from", start_d, "to", end_d, "..."))
  # Pause for 3 seconds before executing the request to respect API limits
  Sys.sleep(3)
  # Using tryCatch to handle quarters where no data might exist without crashing the loop
  tryCatch({
    data <- read_waterdata_continuous(
      monitoring_location_id = site_id,
      parameter_code = param_temp,
      time = c(start_d, end_d),
      limit = 5000
    )
    return(data)
  }, error = function(e) {
    message(paste("Warning: Failed to download or no data for period:", start_d, "to", end_d))
    return(NULL)
  })
}

# 3. Loop through all quarters, fetch data, and bind rows dynamically
# purrr::map2_dfr automatically binds the resulting data frames together
all_temp_data <- map2_dfr(quarters$start_str, quarters$end_str, fetch_quarterly_data)




df$date_time =  as.character(df$date_time)
#date_time =  parse_date_time(date_time, orders = c("mdy IMS p", "ymd HMS","%m/%d/%Y %H:%M"))
df$parsed_date_time =  parse_date_time(df$date_time, orders = c(
  "%m/%d/%Y %I:%M:%S %p",
  "%Y-%m-%d %H:%M:%S",
  "%m/%d/%Y %H:%M:%S",
  "%m/%d/%Y %H:%M",
  "%Y-%m-%d %H:%M",
  "%Y-%m-%d",              # Date only for midnight
  "%m/%d/%Y",
  "%m/%d/%y"
))
head(date_time)
parse_date_time(as.character("3/12/2022 16:45"),orders = c("mdy IMS p", "ymd HMS","mdy HM"))
parse_date_time(as.character(df$date_time[1]),orders = c("mdy IMS p", "ymd HMS","mdy HM"))

identical(date_time[1], "3/12/2022 16:45")


temp_data %>%
  group_by(FileName) %>%
  #filter(FileName == "ID20880805_V2_CiboloPreserveDown_2024_02_13") %>%
  filter(FileName == "ID20987513_V2_SanAntonioRoosevelt_2024_02_09") %>%
  summarise(
    start_date = if (all(is.na(date_time))) as.POSIXct(NA)
    else min(date_time, na.rm = TRUE))



# Select one segment with a usable width
test_stream <- SA_stream_width %>%
  filter(!is.na(RF_Width_m), RF_Width_m > 0) %>%
  slice(1)

names(test_stream)



# Create buffer polygons around stream segments

stream_buffer_15m <- SA_stream_utm |>
  st_buffer(dist = 15)

stream_buffer_30m <- SA_stream_utm |>
  st_buffer(dist = 30)

stream_buffer_100m <- SA_stream_utm |>
  st_buffer(dist = 100)

#plot buffers

ggplot() +
  geom_sf(
    data = stream_buffer_100m,
    fill = "lightgreen",
    color = NA,
    alpha = 0.35
  ) +
  geom_sf(
    data = stream_buffer_30m,
    fill = "forestgreen",
    color = NA,
    alpha = 0.45
  ) +
  geom_sf(
    data = SA_stream_utm,
    color = "steelblue",
    linewidth = 0.25
  ) +
  geom_sf(
    data = SA_loggers_utm,
    color = "red",
    size = 1.5
  ) +
  coord_sf(datum = NA) +
  theme_bw() +
  labs(
    title = "Preliminary Riparian Buffers",
    subtitle = "30 m and 100 m buffers around stream centerlines"
  )


# Estimated half-channel width
half_width <- test_stream$RF_Width_m / 2

# Outer buffer: half-channel width + 15 m
outer_buffer <- st_buffer(
  test_stream,
  dist = half_width + 15
)

# Estimated stream channel polygon
channel_polygon <- st_buffer(
  test_stream,
  dist = half_width
)

# Remove estimated channel from outer buffer
riparian_15m <- st_difference(
  outer_buffer,
  st_geometry(channel_polygon)
)

# Visualize
ggplot() +
  geom_sf(
    data = outer_buffer,
    fill = "lightgreen",
    color = NA
  ) +
  geom_sf(
    data = channel_polygon,
    fill = "lightblue",
    color = NA
  ) +
  geom_sf(
    data = riparian_15m,
    fill = "forestgreen",
    alpha = 0.6,
    color = NA
  ) +
  geom_sf(
    data = test_stream,
    color = "blue",
    linewidth = 0.7
  ) +
  coord_sf(datum = NA) +
  theme_void() +
  labs(
    title = "Estimated 15 m Riparian Buffer",
    subtitle = "Using STREAM-geo predicted channel width"
  )

if(FALSE){
  st_write(
    st_transform(test_stream, 4326),
    "E:/Shishir/postdoc/Data/Results/Shapefiles/test_stream.shp",
    delete_dsn = TRUE
  )

  st_write(
    st_transform(channel_polygon, 4326),
    "E:/Shishir/postdoc/Data/Results/Shapefiles/test_channel.shp",
    delete_dsn = TRUE
  )

  st_write(
    st_transform(riparian_15m, 4326),
    "E:/Shishir/postdoc/Data/Results/Shapefiles/test_riparian_15m.shp",
    delete_dsn = TRUE
  )

  # Export as shapefile
  st_write(
    st_transform(SA_stream, 4326),
    "E:/Shishir/postdoc/Data/Results/Shapefiles/SA_stream_GEE.shp",
    delete_dsn = TRUE
  )

  st_write(
    st_transform(SA_wshed, 4326),
    "E:/Shishir/postdoc/Data/Results/Shapefiles/SA_wshed_GEE.shp",
    delete_dsn = TRUE
  )
}

ggplot() +
  geom_sf(
    data = buffer_comparison,
    aes(fill = method),
    color = NA,
    alpha = 0.65
  ) +
  geom_sf(
    data = logger_streams_valid,
    color = "blue",
    linewidth = 0.4
  ) +
  geom_sf(
    data = loggers,
    color = "red",
    size = 1.5
  ) +
  facet_wrap(~method) +
  scale_fill_manual(
    values = c(
      "Centerline-based (w/2 m)" = "lightblue",
      "Estimated bank-based (15 m)" = "forestgreen"
    )
  ) +
  coord_sf(datum = NA) +
  theme_void(base_size = 12) +
  theme(
    legend.position = "none",
    strip.text = element_text(size = 12, face = "bold")
  ) +
  labs(
    title = "Comparison of Riparian Buffer Methods",
    subtitle = "NHDPlus reaches associated with temperature monitoring stations"
  )

# Extract relevant buffers
test_centerline <- centerline_buffer %>%
  filter(segment_id == selected_segment_id)

test_bank <- bank_buffer %>%
  filter(segment_id == selected_segment_id)

test_logger <- loggers %>%
  filter(stationID == selected_station)

ggplot() +
  geom_sf(
    data = test_centerline,
    fill = "lightblue",
    alpha = 0.5,
    color = "blue"
  ) +
  geom_sf(
    data = test_bank,
    fill = "forestgreen",
    alpha = 0.5,
    color = "darkgreen"
  ) +
  geom_sf(
    data = test_logger,
    color = "red",
    size = 3
  ) +
  coord_sf(datum = NA) +
  theme_minimal() +
  labs(
    title = paste("Riparian Buffer Comparison:", selected_station)
  )



# A. CENTERLINE-BASED BUFFER
# Half of predicted channel width
half_width <- logger_streams_valid$RF_Width_m / 2

centerline_buffer <- st_buffer(
  logger_streams_valid,
  dist = half_width
)

# B. ESTIMATED BANK-BASED BUFFER
# Inner polygon: estimated stream channel

# Outer polygon: channel half-width + 15 m
outer_buffer <- st_buffer(
  st_geometry(logger_streams_valid),
  dist = half_width + 15
)

# Subtract each channel polygon from its corresponding outer buffer
bank_buffer_geometry <- st_sfc(
  lapply(seq_along(outer_buffer), function(i) {

    st_difference(
      outer_buffer[i],
      centerline_buffer[i]
    )[[1]]

  }),
  crs = st_crs(outer_buffer)
)

# Create sf object
bank_buffer <- logger_streams_valid
# Assign the corrected geometries
st_geometry(bank_buffer) <- bank_buffer_geometry


# Label the two approaches
centerline_buffer$method <- "Centerline-based (w/2 m)"
bank_buffer$method <- "Estimated bank-based (15 m)"

# Combine for faceted plotting
buffer_comparison <- bind_rows(
  centerline_buffer,
  bank_buffer
)
