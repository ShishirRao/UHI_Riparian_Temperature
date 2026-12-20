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

# let us look at this stream width dataset called stream geo
# https://figshare.com/s/1f389676c959d8f886d6


# Read STREAM-geo attributes

#stream_geo <- read.csv("E:/Shishir/postdoc/Data/stream/Stream_geo_24463240/STREAM-geo_River_Geometry.csv")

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


# Project to UTM Zone 14N
SA_stream_width <- st_transform(SA_stream_width, 26914)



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

names(streams)

# Assign width of the stream to each logger location
loggers$XGB_Width_m <- streams$XGB_Width_m[nearest_segment]
loggers$RF_Width_m <- streams$RF_Width_m[nearest_segment]
loggers$MLP_Width_m <- streams$MLP_Width_m[nearest_segment]
loggers$NHDPus_V2_COMID <- streams$COMID[nearest_segment]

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
  dplyr::select(
    stationID,
    segment_id,
    distance_to_stream_m
  ) %>%
  arrange(desc(distance_to_stream_m))

loggers <- loggers %>%
  mutate(
    distance_class = case_when(
      distance_to_stream_m <= 10 ~ "0-10 m",
      distance_to_stream_m <= 30 ~ "10-30 m",
      distance_to_stream_m <= 60 ~ "30-60 m",
      distance_to_stream_m > 60 ~ ">60 m"
    )
  )

if (FALSE){
st_write(
  st_transform(loggers, 4326),
  "E:/Shishir/postdoc/Data/Results/Shapefiles/loggers_distance.shp",
  delete_dsn = TRUE
)
}

# Number of loggers in each category
table(loggers$distance_class)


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
  dplyr::select(
    segment_id,
    COMID,
    XGB_Width_m,
    RF_Width_m,
    MLP_Width_m
  )


# now each logger location has the COMID from NHDplus v2 and the width of the segment from stream geo
# now find out and extract nhd_hr segments closest to logger locations

nhd_hr <- st_transform(nhd_hr, 26914)

# Drop Z and M dimensions, retaining only XY
nhd_hr <- st_zm(nhd_hr, drop = TRUE, what = "ZM")

# Unique identifier for each stream feature
nhd_hr$segment_id <- seq_len(nrow(nhd_hr))

# Find nearest HR stream segment to each logger
nearest_hr <- st_nearest_feature(loggers, nhd_hr)

# Assign segment IDs
loggers$segment_id_nhd_hr <- nhd_hr$segment_id[nearest_hr]

# Extract unique segments containing/nearest to loggers
logger_streams_nhd_hr <- nhd_hr %>%
  filter(segment_id %in% loggers$segment_id_nhd_hr)

# Check
cat("Total logger stations:", nrow(loggers), "\n")
cat("Unique HR stream segments:", nrow(logger_streams_nhd_hr), "\n")

logger_width_matches <- loggers %>%
  st_drop_geometry() %>%
  dplyr::select(
    stationID,
    segment_id,          # Nearest V2 segment
    segment_id_nhd_hr,   # Nearest HR segment
    XGB_Width_m,
    RF_Width_m,
    MLP_Width_m
  )

View(logger_width_matches)


logger_width_matches %>%
  group_by(segment_id_nhd_hr) %>%
  summarise(
    n_loggers = n(),
    n_distinct_widths = n_distinct(RF_Width_m, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_distinct_widths > 1)

# Selected NHDPlus HR reaches
st_write(
  logger_streams_nhd_hr,
  file.path(out_dir, "selected_HR.shp"),
  delete_dsn = TRUE
)



# WIDTH-ADJUSTED RIPARIAN BUFFER DELINEATION

# Predicted stream channel half-width
half_width <- logger_streams_valid$RF_Width_m / 2


# A. CHANNEL BUFFER (W/2)

# Represents estimated channel footprint
# Includes any overhanging canopy above the channel

channel_buffer <- st_buffer(
  st_geometry(logger_streams_valid),
  dist = half_width
)

channel_canopy_buffer <- logger_streams_valid
st_geometry(channel_canopy_buffer) <- channel_buffer

channel_canopy_buffer$method <- "Channel canopy"



# B. BANK BUFFER (15 m beyond channel)

# Outer boundary = channel half-width + 15 m
outer_buffer <- st_buffer(
  st_geometry(logger_streams_valid),
  dist = half_width + 15
)

# Subtract corresponding channel polygon
bank_buffer_geometry <- st_sfc(
  lapply(seq_along(outer_buffer), function(i) {

    st_difference(
      outer_buffer[i],
      channel_buffer[i]
    )[[1]]

  }),
  crs = st_crs(outer_buffer)
)

bank_canopy_buffer <- logger_streams_valid
st_geometry(bank_canopy_buffer) <- bank_buffer_geometry

bank_canopy_buffer$method <- "Bank canopy"


# --------------------------------------------------
# C. COMBINE FOR COMPARISON
# --------------------------------------------------

buffer_comparison <- bind_rows(
  channel_canopy_buffer,
  bank_canopy_buffer
)


# --------------------------------------------------
# D. QUALITY CHECKS
# --------------------------------------------------

cat("Channel buffers:", nrow(channel_canopy_buffer), "\n")
cat("Bank buffers:", nrow(bank_canopy_buffer), "\n")

table(st_is_valid(channel_canopy_buffer))
table(st_is_valid(bank_canopy_buffer))

table(st_geometry_type(channel_canopy_buffer))
table(st_geometry_type(bank_canopy_buffer))

#quality checks

# Check how many loggers are associated with
# selected segments that have valid widths

loggers %>%
  st_drop_geometry() %>%
  mutate(
    valid_width = segment_id %in%
      logger_streams_valid$segment_id
  ) %>%
  count(valid_width)

summary(loggers$distance_to_stream_m)

loggers %>%
  st_drop_geometry() %>%
  filter(distance_to_stream_m > 30) %>%
  dplyr::select(
    stationID,
    segment_id,
    distance_to_stream_m
  )


if(FALSE){
st_write(
  st_transform(channel_canopy_buffer, 4326),
  "E:/Shishir/postdoc/Data/Results/Shapefiles/channel_canopy_buffer.shp",
  delete_dsn = TRUE
)

st_write(
  st_transform(bank_canopy_buffer, 4326),
  "E:/Shishir/postdoc/Data/Results/Shapefiles/bank_canopy_buffer.shp",
  delete_dsn = TRUE
)

st_write(
  st_transform(logger_streams_valid, 4326),
  "E:/Shishir/postdoc/Data/Results/Shapefiles/logger_streams_valid.shp",
  delete_dsn = TRUE
)

st_write(
  st_transform(logger_streams_nhd_hr, 4326),
  "E:/Shishir/postdoc/Data/Results/Shapefiles/logger_streams_nhd_hr.shp",
  delete_dsn = TRUE
)


}
