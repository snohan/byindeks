library(tidyverse)
library(sf)
library(leaflet)


# To find through traffic, draw a polygon and filter:
# ASSET_ROUTE(
#   AND(
#     START(),
#     NOT(
# 	    INSIDE(
# 	      AREA(name="buskerudbyen")
# 	    )
#     )
#   ),
#   ANY(),
#   INSIDE(
#     AREA(name="buskerudbyen")
#   ),
#   ANY(),
#   AND(
#     NOT(
#   	 	INSIDE(
#      		AREA(name="buskerudbyen")
#      	)
#     ),
#     END()
#   )
# ) |
# RECORD(
# 	INSIDE(
# 		AREA(name="buskerudbyen")
# 	)
# )

through_traffic <- 
  sf::st_read("through_traffic/buskerudbyen_g_2025-W46.geojson") |> 
  # sf::st_read("through_traffic/buskerudbyen_g_2026-W24.geojson") |> 
  # sf::st_read("through_traffic/buskerudbyen_g_2026-W46.geojson") |> 
  sf::st_drop_geometry() |> 
  dplyr::select(
    segment_id = id,
    n_trips_through = count
  )


# No duplicates:
# length(unique(through$segment_id))

all_traffic <- 
  sf::st_read("through_traffic/buskerudbyen_t_2025-W46.geojson") |> 
  # sf::st_read("through_traffic/buskerudbyen_t_2026-W24.geojson") |> 
  # sf::st_read("through_traffic/buskerudbyen_t_2026-W46.geojson") |> 
  dplyr::select(
    segment_id = id,
    road_name = displayName,
    n_trips_all = count
  )

through_traffic_share <-
  dplyr::left_join(
    all_traffic,
    through_traffic,
    by = "segment_id"
  ) |> 
  dplyr::mutate(
    through_ratio = n_trips_through / n_trips_all
  )


source("H:/Programmering/R/byindeks/leaflet_nvdb_map_setup.R")
pal <- leaflet::colorNumeric(
  palette = "viridis",
  domain = c(0, 1)
)

through_traffic_share |> 
  leaflet::leaflet(
      options =
        leafletOptions(
          crs = nvdb_crs,
          zoomControl = F
        )
    ) |>
    leaflet::addTiles(
      urlTemplate = nvdb_map_url,
      attribution = nvdb_map_attribution
    ) |>
  addPolylines(
    color = ~pal(through_ratio),
    weight = 5,
    opacity = 0.9,
    label = ~paste0("Andel: ", round(through_ratio, 2), ". Antall INRIX-turer: ", n_trips_all)
  ) |>
  addLegend(
    pal = pal,
    values = ~through_ratio,
    title = "Share",
    position = "bottomright"
  )



