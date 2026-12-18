source("api_trafikkdata_v2_getter.R")

tidy_kmdt <- function(raw_kmdt_df) {

  raw_kmdt_df |> 
  purrr::list_rbind() |> 
  dplyr::filter(
    klasse %in% c("LMV")
  ) |> 
  dplyr::left_join(
    trps |> 
      sf::st_drop_geometry() |> 
      dplyr::select(trp_id, trp_name, road_category_and_number),
    by = "trp_id"
  ) |> 
  dplyr::select(
    trp_id, trp_name, road_category_and_number,
    periode_startdato = periodeFra, 
    ar, dagtype,
    periode_navn = navn, klasse, gjennomsnitt, dekningsgrad_prosent
  ) |> 
  dplyr::mutate(
    periode_startdato = 
      lubridate::ymd_hms(periode_startdato, tz = "CET") |> 
      lubridate::date()
  )
}


# Task: Compare CMDT and MDT ----
# 1. Length classes, simple: OK
# 2. Vehicle classes, norsikt 2: OK
# 3. My own CMDT and system CMDT: OK
# 4. Stepwise calculation: 
# 5. Check TRP monthly index calculations: OK


# Choosing some TRPs to compare: TRPs used in city index
city_ids <- c(960, 952, 959, 8952)

trps <-
  purrr::map(
    city_ids,
    ~ readr::read_rds(paste0("index_trp_metadata/trp_", .x, ".rds"))  
  ) |> 
  purrr::list_rbind() |> 
  dplyr::select(trp_id, name, road_category_and_number, municipality_name) |> 
  dplyr::filter(stringr::str_detect(trp_id, "V"))


# 1. Length classes, simple ----
mdts_length <- 
  purrr::map(
    trps$trp_id[1:40],
    ~ trafikkdata_api_get_xdt("mdt", .x, 2025, 2025, classification = "LENGDEKLASSE_ENKEL")
  ) |> 
  purrr::list_rbind()

mdts_length_tidy <-
  mdts_length |> 
  dplyr::select(
    trp_id, aar, maaned, dagtype, klasse, mdt = gjennomsnitt, mdt_coverage = dekningsgrad_prosent
  ) |> 
  dplyr::filter(klasse == "[..,5.6)")

kmdts_length <- 
  purrr::map(
    trps$trp_id[1:40],
    ~ trafikkdata_api_get_xdt("kmdt", .x, 2025, 2025, classification = "LENGDEKLASSE_ENKEL")
  ) |> 
  purrr::list_rbind() |> 
  dplyr::mutate(
    # need comparable period names for påske (as in my own cmdt)
    navn = stringr::str_to_lower(navn) |> stringr::str_replace("pa", "på")
  )
  
kmdts_length_tidy <-
  kmdts_length |> 
  dplyr::mutate(
    #  need month numbers to compare with mdt
    maaned = stringr::str_sub(periodeFra, 1, 10) |> lubridate::as_date() |> lubridate::month()
  ) |> 
    dplyr::select(
    trp_id, aar, maaned, dagtype, klasse, kmdt = gjennomsnitt, kmdt_coverage = dekningsgrad_prosent
  ) |> 
  dplyr::filter(
    klasse == "[..,5.6)",
    # can only compare complete months with mdt
    maaned %in% c(1, 2, 7:12)
  )

# Compare
compare_length <-
  dplyr::inner_join(
    mdts_length_tidy,
    kmdts_length_tidy,
    by = dplyr::join_by(trp_id, aar, maaned, dagtype, klasse)
  ) |> 
  dplyr::mutate(
    diff_perc = 100 * (kmdt / mdt - 1)
  )

# TODO: should also compare coverage


# 2. Vehicle classes, norsikt 2 ----
mdts_class <- 
  purrr::map(
    trps$trp_id[1:40],
    ~ trafikkdata_api_get_xdt("mdt", .x, 2025, 2025, classification = "NORSIKTKLASSE_NIVA2")
  ) |> 
  purrr::list_rbind()

mdts_class_tidy <-
  mdts_class |> 
  dplyr::select(
    trp_id, ar, maned, dagtype, klasse, mdt = gjennomsnitt, mdt_coverage = dekningsgrad_prosent
  )

kmdts_class <- 
  purrr::map(
    trps$trp_id[1:40],
    ~ trafikkdata_api_get_xdt("kmdt", .x, 2025, 2025, classification = "NORSIKTKLASSE_NIVA2")
  ) |> 
  purrr::list_rbind() |> 
  dplyr::mutate(
    # need comparable period names for påske (as in my own cmdt)
    navn = stringr::str_to_lower(navn) |> stringr::str_replace("pa", "på")
  )
  
kmdts_class_tidy <-
  kmdts_class |> 
  dplyr::mutate(
    #  need month numbers to compare with mdt
    maned = stringr::str_sub(periodeFra, 1, 10) |> lubridate::as_date() |> lubridate::month()
  ) |> 
    dplyr::select(
    trp_id, ar, maned, dagtype, klasse, kmdt = gjennomsnitt, kmdt_coverage = dekningsgrad_prosent
  ) |> 
  dplyr::filter(
    # can only compare complete months with mdt
    maned %in% c(1, 2, 7:12)
  )

# Compare
compare_class <-
  dplyr::inner_join(
    mdts_class_tidy,
    kmdts_class_tidy,
    by = dplyr::join_by(trp_id, ar, maned, dagtype, klasse)
  ) |> 
  dplyr::mutate(
    diff_perc = 100 * (kmdt / mdt - 1)
  )

# TODO: should also compare coverage


# 3. My own CMDT and system CMDT ----
kmdts_homemade <-
  purrr::map(
    city_ids,
    ~ readr::read_rds(paste0("data_indexpoints_tidy/cmdt_", .x, ".rds"))
  ) |> 
  purrr::list_rbind()
# A bug in my calculation led to all days being shifted +1...
# So cannot make a fair comparison, but it doesn't look all too bad. :)

# Meådal
source("get_from_trafficdata_api.R")
source("calendar_functions.R")
kmdt_example <- calculate_calendar_adjusted_mdt("18672V578623", 2025)

compare_homemade <-
  dplyr::inner_join(
    kmdts_length |> 
      dplyr::filter(klasse == "[..,5.6)") |> 
      dplyr::select(trp_id, aar, maaned = navn, kmdt_api = gjennomsnitt),
    kmdt_example |> 
      dplyr::filter(length_class == "korte") |> 
      dplyr::select(trp_id, aar = year, maaned = month, kmdt_homemade = mdt),
    by = dplyr::join_by(trp_id, aar, maaned)
  ) |> 
  dplyr::mutate(
    diff_perc = 100 * (kmdt_homemade / kmdt_api - 1)
  )


# 4. Stepwise calculation ----
source("calendar_functions.R")
complete_calendar <- make_complete_calendar_year(2025)
day_type_weights_relative <- readr::read_rds("H:/Programmering/R/byindeks/calendar_weights/day_type_weights_relative.rds")

# Big diff in class, mdt vs kmdt 
# Supposedly due to coverage?
# 10236V72161 9, 10, 12
# 44210V2411509 1

# Start with daily traffic, with class coverage
dt <- trafikkdata_api_get_dt("44210V2411509", "2025-01-01T00:00:00+01:00", "2025-02-28T01:00:00+01:00", classification = "NORSIKTKLASSE_NIVA2")

dt_tidy <-
  dt |> 
  dplyr::filter(
    klasse == "LMV"
  ) |> 
  dplyr::mutate(
    dato = lubridate::ymd_hms(fra, tz = "CET") |> lubridate::as_date()
  ) |> 
  dplyr::left_join(
    complete_calendar |> dplyr::select(date, month, non_working_day),
    by = dplyr::join_by(dato == date)
  )

mdt <-
  dt_tidy |> 
  dplyr::filter(
    dekningsgrad_prosent >= 95
  ) |> 
  dplyr::summarise(
    mdt = base::mean(antallPasseringer),
    dager = n(),
    .by = c(trp_id, month)
  )

mdt_y_h <-
  dt_tidy |> 
  dplyr::filter(
    dekningsgrad_prosent >= 97.5
  ) |> 
  dplyr::summarise(
    mdt = base::mean(antallPasseringer),
    dager = n(),
    .by = c(trp_id, month, non_working_day)
  ) |> 
  dplyr::left_join(
    day_type_weights_relative,
    by = dplyr::join_by(month, non_working_day)
  )

kmdt <- 
  mdt_y_h |> 
  dplyr::summarise(
    kmdt = base::sum(mdt * weight),
    dager = base::sum(dager),
    .by = c(trp_id, month)
  )

# 5. Check index calculations ----
# Rolvsøysund bru, ok, but coverage is wrong before recalculation in ES (as of Oct 26)
kmdt_rolv <- trafikkdata_api_get_xdt("kmdt", "26581V971445", 2023, 2024, classification = "NORSIKTKLASSE_NIVA2")
kmdt_rolv_h <- trafikkdata_api_get_xdt("kmdt", "26581V971445", 2023, 2024, day_type = "HELGEDOGN", classification = "NORSIKTKLASSE_NIVA2")
kmdt_rolv_y <- trafikkdata_api_get_xdt("kmdt", "26581V971445", 2023, 2024, day_type = "YRKEDOGN", classification = "NORSIKTKLASSE_NIVA2")



# Links ----
# Finn trafikklenke-id-ene som tilhører et behov i nettleserens utviklerverktøy
# API-kallet heter planningneed
# Se under network/preview og positioningParams

oslo <- trafikkdata_api_get_traffic_links(2025, county_numbers = c(3, 32)) 
link_ids_in_forslag <- jsonlite::fromJSON("vegnett_oslo_forslag.txt")

oslo_sf <- 
  oslo |> 
  tidy_links()
  
tidy_links <- function(link_df) {

  link_df |> 
    dplyr::select(
      id,
      ar,
      tidyselect::starts_with("vegsystem"),
      funksjonsklasse,
      geometry
    ) |> 
    dplyr::filter(id %in% link_ids_in_forslag) |> 
    dplyr::mutate(
      geometry = geometry$coordinates |> purrr::map(sf::st_linestring) |> sf::st_sfc(crs = 4326)
    ) |> 
    sf::st_sf()
}
  
sf::st_write(oslo_sf, "trafikklenker_oslo.gpkg")

## TRD
link_ids_in_forslag <- jsonlite::fromJSON("vegnett_trd_forslag.txt")
# trd_links <- jsonlite::fromJSON("vegnett_trd.json")

# Lastet ned geojson-fil med nyeste trafikklenker
traffic_links_2026 <- sf::st_read("H:/my_data/traffic_links_2026.geojson")

trd_links <- 
  traffic_links_2026 |> 
  dplyr::filter(id %in% link_ids_in_forslag) |> 
  dplyr::select(
    id, funksjonsklasse = functionClass, vegkategori = roadCategory, roadSystemReferences
  ) |> 
  dplyr::mutate(
    vegreferanser = purrr::map_chr(roadSystemReferences, ~ base::paste(.x, collapse = ", "))
  ) |> 
  dplyr::select(-roadSystemReferences)

sf::st_write(trd_links, "trafikklenker_trd.gpkg")



# All potential TRPs in a city ----
trps <- trafikkdata_api_get_trps()


## Bergen
trps_bergen <-
  trps |> 
  dplyr::filter(
    municipality_number %in% c(4631, 1627, 4626, 4601, 4624),
    registration_frequency == "KONTINUERLIG",
    traffic_type == "MOTORKJORETOY"
  ) |> 
  dplyr::select(
    trp_id, trp_name, road_category_and_number, first_day_with_dataquality, last_day_with_data
  )

trps_bergen_2018 <-
  trps_bergen |> 
  dplyr::filter(
    first_day_with_dataquality < "2018-02-01"
    # last_day_with_data > "2022-10-01"
  )

kmdt_bergen_2018 <-
  purrr::map(
    trps_bergen_2018$trp_id,
    ~ trafikkdata_api_get_xdt("kmdt", .x, 2018, 2023, classification = "KJORETOYKLASSER_NIVA1") 
  ) |> 
  tidy_kmdt()




## Tromsø
trps_tromso <- 
  trps |> 
  dplyr::filter(
    municipality_number == 5501,
    registration_frequency == "KONTINUERLIG",
    traffic_type == "MOTORKJORETOY"
  ) |> 
  dplyr::select(
    trp_id, trp_name, road_category_and_number, first_day_with_dataquality, last_day_with_data
  )

trps_tromso_2019 <-
  trps_tromso |> 
  dplyr::filter(
    first_day_with_dataquality < "2019-01-01",
    last_day_with_data > "2022-10-01"
  )

trps_tromso_2022 <-
  trps_tromso |> 
  dplyr::filter(
    first_day_with_dataquality < "2022-01-01",
    last_day_with_data > "2022-01-01"
  )



kmdt_tromso_2019 <-
  purrr::map(
    trps_tromso_2019$trp_id,
    ~ trafikkdata_api_get_xdt("kmdt", .x, 2019, 2022, classification = "KJORETOYKLASSER_NIVA2") 
  ) |> 
  tidy_kmdt()

kmdt_tromso_2022 <-
  purrr::map(
    trps_tromso_2022$trp_id,
    ~ trafikkdata_api_get_xdt("kmdt", .x, 2022, 2022, classification = "KJORETOYKLASSER_NIVA2") 
  ) |> 
  tidy_kmdt()



## Trondheim
trps_trd <- 
  trps |> 
  dplyr::filter(
    municipality_name %in% c("Trondheim", "Melhus", "Skaun", "Orkland", "Malvik", "Stjørdal"),
    registration_frequency == "KONTINUERLIG",
    traffic_type == "MOTORKJORETOY",
    last_day_with_data > "2020-01-01",
    first_day_with_dataquality < "2019-01-01"
  ) |> 
  dplyr::select(
    trp_id, trp_name, road_category_and_number, municipality_name, first_day_with_dataquality, last_day_with_data
  )

sf::st_write(trps_trd, "trp_trd.gpkg")


# KMDT check ----
kmdt <- 
  trafikkdata_api_get_xdt("kmdt", trp_id = "65523V444273", 2019, 2025, classification = "KJORETOYKLASSER_NIVA1") |> 
  dplyr::filter(klasse == "LMV")
