library(sf)
library(dplyr)
library(ggplot2)

st_crs(SA_stream)
st_crs(SA_loggers)

table(st_geometry_type(SA_stream))
table(st_geometry_type(SA_loggers))

SA_stream_utm  <- st_transform(SA_stream, 26914)
SA_loggers_utm <- st_transform(SA_loggers, 26914)
SA_wshed_utm   <- st_transform(SA_wshed, 26914)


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


# but these stream buffers are drawn from the centerline. Ideally we want the buffers drawn from the bank

# let us look at this stream width dataset called stream geo
# https://figshare.com/s/1f389676c959d8f886d6


# Read STREAM-geo attributes

stream_geo <- read.csv("E:/Shishir/postdoc/Data/stream/Stream_geo_24463240/STREAM-geo_River_Geometry.csv")

# Select predicted river widths
stream_widths <- stream_geo %>%
  transmute(
    COMID = as.character(COMID),
    XGB_Width_m,
    RF_Width_m,
    MLP_Width_m
  )

# Join to your existing stream network
SA_stream_width <- SA_stream %>%
  mutate(COMID = as.character(COMID)) %>%
  left_join(stream_widths, by = "COMID")

# Check width availability
SA_stream_width %>%
  st_drop_geometry() %>%
  summarise(
    total_reaches = n(),
    reaches_with_width = sum(!is.na(RF_Width_m) &
                               RF_Width_m > 0),
    median_width_m = median(RF_Width_m, na.rm = TRUE),
    max_width_m = max(RF_Width_m, na.rm = TRUE)
  )


# visualizing stream geo widths

# Project to UTM Zone 14N
SA_stream_width <- st_transform(SA_stream_width, 26914)

# Select one segment with a usable width
test_stream <- SA_stream_width %>%
  filter(!is.na(RF_Width_m), RF_Width_m > 0) %>%
  slice(1)

names(test_stream)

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


# Project to UTM Zone 14N (meters)
streams <- st_transform(SA_stream_width, 26914)
loggers <- st_transform(SA_loggers, 26914)

# Keep one point per monitoring station
loggers <- loggers %>%
  distinct(stationID, .keep_all = TRUE)

# Unique identifier for each stream feature
streams$segment_id <- seq_len(nrow(streams))

# Find nearest stream segment to each logger
nearest_segment <- st_nearest_feature(loggers, streams)

# Assign segment IDs
loggers$segment_id <- streams$segment_id[nearest_segment]

# Distance from logger to assigned stream segment
loggers$distance_to_stream_m <- as.numeric(
  st_distance(
    loggers,
    streams[nearest_segment, ],
    by_element = TRUE
  )
)

# Inspect the results
loggers %>%
  st_drop_geometry() %>%
  select(
    stationID,
    segment_id,
    distance_to_stream_m
  ) %>%
  arrange(desc(distance_to_stream_m))


# Extract unique segments containing/nearest to loggers
logger_streams <- streams %>%
  filter(segment_id %in% loggers$segment_id)

# Check selection
cat("Total logger stations:", nrow(loggers), "\n")
cat("Unique stream segments:", nrow(logger_streams), "\n")

# Check predicted widths
logger_streams %>%
  st_drop_geometry() %>%
  summarise(
    total_segments = n(),
    with_width = sum(!is.na(RF_Width_m) & RF_Width_m > 0),
    missing_width = sum(is.na(RF_Width_m) | RF_Width_m <= 0),
    median_width = median(RF_Width_m[RF_Width_m > 0],
                          na.rm = TRUE)
  )


# Retain segments with valid predicted widths
logger_streams_valid <- logger_streams %>%
  filter(!is.na(RF_Width_m), RF_Width_m > 0)

logger_streams_valid %>%
  select(
    segment_id,
    COMID,
    XGB_Width_m,
    RF_Width_m,
    MLP_Width_m,
    Mean_Width_m
  )


# A. CENTERLINE-BASED BUFFER
centerline_buffer <- st_buffer(
  logger_streams_valid,
  dist = 15
)

# B. ESTIMATED BANK-BASED BUFFER
# Half of predicted channel width
half_width <- logger_streams_valid$RF_Width_m / 2

# Inner polygon: estimated stream channel
channel_buffer <- st_buffer(
  st_geometry(logger_streams_valid),
  dist = half_width
)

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
      channel_buffer[i]
    )[[1]]

  }),
  crs = st_crs(outer_buffer)
)

# Create sf object
bank_buffer <- logger_streams_valid
# Assign the corrected geometries
st_geometry(bank_buffer) <- bank_buffer_geometry


# Label the two approaches
centerline_buffer$method <- "Centerline-based (15 m)"
bank_buffer$method <- "Estimated bank-based (15 m)"

# Combine for faceted plotting
buffer_comparison <- bind_rows(
  centerline_buffer,
  bank_buffer
)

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
      "Centerline-based (15 m)" = "lightblue",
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


selected_station <- loggers$stationID[1]

# Get associated segment
selected_segment_id <- loggers %>%
  st_drop_geometry() %>%
  filter(stationID == selected_station) %>%
  pull(segment_id)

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

