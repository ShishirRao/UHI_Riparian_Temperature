library(sf)
library(dplyr)
library(ggplot2)

st_crs(SA_stream)
st_crs(SA_loggers)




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
