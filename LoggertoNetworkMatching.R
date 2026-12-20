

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

# Reading other stream layers to check if they have better resolution: nhdplus and 3hdp
#https://prd-tnm.s3.amazonaws.com/index.html?prefix=StagedProducts/Hydrography/NHDPlusHR/VPU/Current/GDB/

# Path to your downloaded and extracted geodatabase
gdb_path <- "E:/Shishir/postdoc/Data/stream/NHDPlusHR_HUC41210/NHDPLUS_H_1210_HU4_GDB/NHDPLUS_H_1210_HU4_GDB.gdb"

# Inspect available layers
st_layers(gdb_path)

# Read stream flowlines
nhd_hr <- st_read(
  gdb_path,
  layer = "NHDFlowline"
)

# Project to UTM Zone 14N
nhd_hr <- st_transform(nhd_hr, 26914)

# Export to WGS84
if(FALSE){
  st_write(
    st_transform(nhd_hr, 4326),
    "E:/Shishir/postdoc/Data/Stream/NHDPlusHR_HUC41210/NHDPLUS_H_1210_HU4_GDB/NHDPlusHR_HUC41210.shp",
    delete_dsn = TRUE
  )
}


if (FALSE){
  # commenting this out because 3dhp is the same as nhdplus hr
  #https://www.usgs.gov/3d-hydrography-program/access-3dhp-data-products

  # Get HUC4 1210 boundary
  huc4_1210 <- get_huc(
    id = "1210",
    type = "huc04"
  )

  # Transform to UTM Zone 14N
  huc4_1210 <- st_transform(huc4_1210, 26914)

  # Inspect
  plot(st_geometry(huc4_1210))

  dhp_streams <- get_3dhp(
    AOI = huc4_1210,
    type = "flowline"
  )

  st_write(
    dhp_streams,
    "E:/Shishir/postdoc/Data/Stream/3dhp_all_CONUS_20260112_GDB/3DHP_HUC4_1210.shp",
    delete_dsn = TRUE
  )

  names(dhp_streams)
  grep("workunit", names(dhp_streams),
       value = TRUE, ignore.case = TRUE)
  dhp_streams %>%
    st_drop_geometry() %>%
    count(workunitid, sort = TRUE)

}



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
if (FALSE){
  write.csv(loggers, "E:/Shishir/postdoc/Data/Results/stationIDs_COMID_NHDPLUS_HR_width.csv")

  st_write(
    logger_streams_nhd_hr,
    file.path(out_dir, "selected_HR.shp"),
    delete_dsn = TRUE
  )
}


# updating logger table from visual inspection of unique station IDS
loggers <- loggers %>%
  mutate(
    hr_location_qc = case_when(
      stationID %in% c("Fessenden010", "Fessenden020") ~
        "HR channel missing",
      stationID == "GuadalupeNorth010" ~
        "Check HR channel assignment",
      TRUE ~ "Provisionally accepted"
    ),

    width_transfer_qc = case_when(
      stationID %in% c("Fessenden010", "Fessenden020") ~
        "No HR channel",
      stationID %in% c(
        "Fessenden030",
        "Clark020",
        "GuadalupeNorth010"
      ) ~ "Width requires verification",
      TRUE ~ "Provisionally accepted"
    )
  )
