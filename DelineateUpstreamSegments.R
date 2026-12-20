# Run this after LoggertoNetworkMatching. here I will delineate the upstream reaches for each station ID for NHDPlus HR network

# Path to downloaded and extracted geodatabase
gdb_path <- "E:/Shishir/postdoc/Data/stream/NHDPlusHR_HUC41210/NHDPLUS_H_1210_HU4_GDB/NHDPLUS_H_1210_HU4_GDB.gdb"


st_layers(gdb_path)

# Read network connectivity table
hr_flow <- st_read(
  gdb_path,
  layer = "NHDPlusFlow",
  quiet = TRUE
)

# Add official HR ID to each logger
loggers$hr_NHDPlusID <- nhd_hr$NHDPlusID[nearest_hr]

# Official HR ID for GuadalupeNorth010
target_id <- loggers %>%
  st_drop_geometry() %>%
  filter(stationID == "GuadalupeNorth010") %>%
  pull(hr_NHDPlusID)

# Immediately upstream flowlines
upstream_links <- hr_flow %>%
  filter(ToNHDPID == target_id)

# Immediately downstream flowlines
downstream_links <- hr_flow %>%
  filter(FromNHDPID == target_id)

upstream_links
downstream_links

nhd_hr %>%
  st_drop_geometry() %>%
  filter(NHDPlusID == target_id) %>%
  select(NHDPlusID, FlowDir)


