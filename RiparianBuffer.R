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
  theme_minimal() +
  labs(
    title = "Preliminary Riparian Buffers",
    subtitle = "30 m and 100 m buffers around stream centerlines"
  )
