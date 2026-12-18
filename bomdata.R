# Setup ----
library(tidyverse)
source("bomdata_exclusions.R")

toll_station_directions <- 
  readr::read_csv("C:/users/snohan/documents/autopass_raw/toll_directions.csv") |> 
  dplyr::rename(
    nvdb_id = 'NVDB ID',
    name = 'toll station name',
    direction = 'toll station direction',
    lane = 'toll station lane',
    code = 'toll station code',
    key = 'toll station key'
  ) |> 
  dplyr::filter(
    # Ranheim duplicates
    !(nvdb_id == "1025201243" & code == 99)
  ) |> 
  dplyr::mutate(
    nvdb_id = stringr::str_remove(nvdb_id, "^0+"),
    # correct lane numbers where i have changed them
    lane = dplyr::case_when(
      nvdb_id == "937707803" & lane == 3 ~ 1,
      nvdb_id == "937707803" & lane == 4 ~ 2,
      nvdb_id == "264832270" & lane == 2 ~ 6,
      nvdb_id == "264832270" & lane == 3 ~ 4,
      nvdb_id == "264832270" & lane == 4 ~ 2,
      nvdb_id == "264832271" & lane == 2 ~ 1,
      nvdb_id == "264832271" & lane == 3 ~ 3,
      nvdb_id == "1025201243" & lane == 7 ~ 1,
      nvdb_id == "1025201243" & lane == 8 ~ 2,
      TRUE ~ lane
    ),
    lane = as.character(lane)
  )


# Autopass Analytics CSV exports ----
raw <- 
  readr::read_csv("C:/users/snohan/documents/autopass_raw/leirfoss.csv") |> 
  dplyr::rename(
    nvdb_id = 'NVDB ID',
    direction = 'toll station direction',
    lane = 'toll station lane',
    class = 'vehicle class ID',
    traffic = 'Accepted passages'
  ) |> 
  dplyr::mutate(
    class = dplyr::case_when(class == 1 ~ "lmv", class == 2 ~ "hmv"),
    date = lubridate::as_date(date)
  ) |> 
  tidyr::pivot_wider(
    names_from = class,
    values_from = traffic
  )

readr::write_csv2(raw, "H:/autopass_dt/dt_2025_leirfoss.csv")


# Trondheim 2019-2025 ----
toll_station_info_trd <- readr::read_rds(file = "bomdata_trondheim/trd_toll_stations.rds")

# toll_station_directions_trd <-
#   toll_station_directions |> 
#   dplyr::filter(nvdb_id %in% c(toll_station_info_trd$nvdb_id, "264832270"))

## Daily lane ----
daily_lane_2019_202103 <-
  readr::read_rds(file = "bomdata_trondheim/data_2019_2021_hourly.rds") |> 
  dplyr::summarise(
    traffic = sum(traffic),
    .by = c(trp_id, lane, date, class)
  )

daily_lane_202104 <-
  readxl::read_xlsx(path = "H:/Programmering/R/byindeks/bomdata_trondheim/raw_2021-5_/bom_2021-04.xlsx") |>
  dplyr::select(
    date = Dato,
    Stasjon,
    lane = 'Kjørefelt',
    class = Klasse,
    traffic = Passeringer
  ) |>
  dplyr::mutate(
    date = lubridate::as_date(date),
    trp_id = stringr::str_extract(Stasjon, "\\[?[:digit:]+\\]{1}") |>
      stringr::str_sub(2, -2) |>
      base::as.numeric() |>
      base::as.character(),
    trp_id =
      dplyr::case_when(
        trp_id %in% c("10034", "10035") ~ "512",
        # trp_id %in% c("57") ~ "56",
        TRUE ~ trp_id
      ),
    lane = base::as.character(lane),
    class =
      dplyr::case_when(
        class == "Ukjent" ~ "ukjent",
        class == "1" ~ "lette",
        class == "2" ~ "tunge"
      )
  ) |>
  dplyr::mutate(
    # Mapping lanes same as done for 2019-202103
    lane = dplyr::case_when(
      trp_id == "57" & lane == "2" ~ "1",
      trp_id == "57" & lane == "3" ~ "3",
      trp_id == "56" & lane == "2" ~ "6",
      trp_id == "56" & lane == "3" ~ "4",
      trp_id == "56" & lane == "4" ~ "2",
      TRUE ~ lane
    ),
    # To be consistent with 2019_202103
    trp_id =
      dplyr::case_when(
        trp_id %in% c("57") ~ "56",
        TRUE ~ trp_id
      )
  ) |> 
  dplyr::filter(
    trp_id %in% toll_station_info_trd$trp_id
  ) |>
  # dplyr::select(
  #   trp_id,
  #   lane,
  #   date,
  #   class,
  #   traffic
  # ) |>
  # Data set has a hidden parameter (hour rule, maybe) - summarize
  dplyr::summarise(
    traffic = sum(traffic),
    .by = c(trp_id, lane, date, class)
  )

apar_files <-
  list.files(
    "H:/Programmering/R/byindeks/bomdata_trondheim/raw_apar_2021-5_",
    pattern = "2021.*|2022.*|2023.*|2024.*|2025.*",
    all.files = TRUE,
    no.. = TRUE,
    full.names = TRUE
  )

hourly_lane_202105_2025 <-
  do.call(
    bind_rows,
    lapply(
      apar_files,
      readr::read_rds
    )
  )

# Need to split 56 into 56 and 57.
# Lanes of 56 appears first in the data for each month, then 57.
hourly_lane_202105_2025_kroppan <-
  hourly_lane_202105_2025 |> 
  dplyr::filter(trp_id == "56") |> 
  dplyr::mutate(
    year = lubridate::year(date),
    month = lubridate::month(date),
    day = lubridate::mday(date)
  ) |> 
  dplyr::mutate(
    id_orig = base::cumsum(day < dplyr::lag(day, default = 0)) + 1,
    .by = c(trp_id, year, month)
  ) |> 
  dplyr::mutate(
    trp_id = dplyr::case_when(
      id_orig == 1 ~ "56",
      TRUE ~ "57"
    )
  ) |> 
  dplyr::mutate(
    # Mapping lanes same as done for 2019-202103
    lane = dplyr::case_when(
      trp_id == "57" & lane == "2" ~ "1",
      trp_id == "57" & lane == "3" ~ "3",
      trp_id == "56" & lane == "2" ~ "6",
      trp_id == "56" & lane == "3" ~ "4",
      trp_id == "56" & lane == "4" ~ "2",
      TRUE ~ lane
    ),
    # To be consistent with 2019_202103
    trp_id =
      dplyr::case_when(
        trp_id %in% c("57") ~ "56",
        TRUE ~ trp_id
      )
  )

daily_lane_202105_2025 <-
  dplyr::bind_rows(
    hourly_lane_202105_2025_kroppan,
    hourly_lane_202105_2025 |> dplyr::filter(!(trp_id == "56"))
  ) |> 
  # dplyr::filter(
  #   trp_id %in% tolling_station_ids_original
  # ) |> 
  dplyr::summarise(
    traffic = sum(traffic),
    .by = c(trp_id, lane, date, class)
  ) |> 
  dplyr::mutate(
    date = lubridate::as_date(date)
  )

## Gather all daily lane ----
daily_lane_2019_2025 <-
  dplyr::bind_rows(
    daily_lane_2019_202103,
    daily_lane_202104,
    daily_lane_202105_2025
  ) |> 
  dplyr::filter(
    !(class == "ukjent")
  ) |> 
  dplyr::mutate(
    day = lubridate::mday(date),
    month = lubridate::floor_date(date, "month"),
    year = lubridate::year(date)
  ) |> 
  # Exclusions
  tidy_toll_data_trd() |> 
  dplyr::left_join(
    toll_station_info_trd |> dplyr::select(trp_id, nvdb_id),
    by = "trp_id"
  ) |> 
  dplyr::select(-day, -month, -year) |> 
  dplyr::mutate(
    class = dplyr::case_when(class == "lette" ~ "lmv", class == "tunge" ~ "hmv")
  ) |> 
  tidyr::pivot_wider(
    names_from = class,
    values_from = traffic
  ) |> 
  dplyr::mutate(
    nvdb_id = dplyr::case_when(
      # Separate Kroppan bru by NVDB ID
      # 2019-202103 and 202104 and 202105
      # 56 has lanes 1, 3, 2, 4, 6; but 1, 3 belongs to 57/264832271
      trp_id == "56" & lane %in% c(1, 3) ~ "264832271",
      # Ranheim changed nvdb id in 2025 from 264832263 to 1025201243
      nvdb_id == "1025201243" & date < "2025-08-25" ~ "264832263",
      # Bjørndalen/sør for Nydalsbrua changed nvdb id
      nvdb_id == "1018012521" & date < "2023-09-01" ~ "264832265",
      TRUE ~ nvdb_id
    ),
    # Need explicit zeros
    lmv = tidyr::replace_na(lmv, 0),
    hmv = tidyr::replace_na(hmv, 0)
  ) |> 
  # Add direction info from Autopass
  dplyr::left_join(
    toll_station_directions |> dplyr::select(nvdb_id, direction, lane),
    by = dplyr::join_by(nvdb_id, lane)
  )

# Split csv by year
csv_year <- 2025
daily_lane_2019_2025 |> 
  dplyr::filter(
    lubridate::year(date) == csv_year
  ) |> 
  dplyr::select(nvdb_id, direction, lane, date, lmv, hmv) |> 
  readr::write_csv2(base::paste0("H:/autopass_dt/dt_", csv_year,"_trondheim.csv"))


# Nord-Jæren 2018-2025 ----
# Toll station info from NVDB
toll_station_info_nj <- 
  readr::read_rds("bomdata_nj/bomstasjoner_nj.rds") |> 
  dplyr::filter(
    # Remove Gausel bussvei, though traffic from this still is summed with the other Gausel toll station. 
    # This removal for listing and mapping purposes, and to avoid this data being counted twice.
    !(nvdb_id %in% c("1026491363")),
    # Skipping stations on Buøy and Hundvåg
    trp_id < 800
  )

## 2018-2021 from Ferde ----
daily_lane_2018_2021_nj <-
  purrr::map(
    c("2018", "2019", "2020", "2021_jan_april", "2021_mai_des"),
    ~ readxl::read_excel("bomdata_nj/nj_bomdata_daily_ferde.xlsx", sheet = .x, skip = 1, na = c("-"))
  ) |> 
  purrr::list_rbind() |> 
  tidyr::pivot_longer(
    cols = -date,
    names_to = c("trp_id", "class"),
    names_sep = "_",
    values_to = "traffic"
  ) |> 
  tidyr::pivot_wider(
    id_cols = c(date, trp_id),
    names_from = class,
    values_from = traffic
  ) |> 
  dplyr::mutate(
    lette = dplyr::coalesce(liten, 0) + dplyr::coalesce(u, 0),
    tunge = dplyr::coalesce(stor, 0)
  ) |> 
  dplyr::select(trp_id, date, lmv = lette, hmv = tunge) |> 
  dplyr::mutate(
    # Fake lane
    lane = "1",
    date = lubridate::as_date(date)
    # day = lubridate::mday(date),
    # month = lubridate::floor_date(date, "month"),
    # year = lubridate::year(date)
  ) |>
  dplyr::left_join(
    toll_station_info_nj |> dplyr::select(trp_id, nvdb_id),
    by = "trp_id"
  ) |> 
  # Add direction info from Autopass
  dplyr::left_join(
    toll_station_directions |> dplyr::select(nvdb_id, direction, lane),
    by = dplyr::join_by(nvdb_id, lane)
  )



## Gather all hourly data
hourly_files_nj <-
  base::list.files(
    "H:/Programmering/R/byindeks/bomdata_nj/analytics",
    pattern = "2022.*|2023.*|2024.*|2025.*",
    # pattern = "2024.*|2025.*",
    # pattern = "2026.*",
    all.files = TRUE,
    no.. = TRUE,
    full.names = TRUE
  )

hourly_data_nj <-
  do.call(
    bind_rows,
    lapply(
      hourly_files_nj,
      readr::read_rds
    )
  )

## Daily by lane
daily_lane_2021_2025_nj <-
  hourly_data_nj |> 
  # NB! 201, 801 and 802 is duplicated in all hourly files!!!
  dplyr::distinct() |> 
  dplyr::summarise(
    traffic = sum(traffic),
    .by = c(trp_id, lane, date, class)
  ) |> 
  dplyr::mutate(
    date = lubridate::as_date(date),
    weekday = lubridate::wday(date, week_start = 1),
    day = lubridate::mday(date),
    month = lubridate::floor_date(date, "month"),
    first_wday = lubridate::wday(month, week_start = 1),
    day_aligned_by_weekday = day + (first_wday - 1),
    year = lubridate::year(date)    
  ) |> 
  # The flipping of 107
  dplyr::filter(
    !(trp_id %in% c("107", "110", "114") & date >= ymd("2022-12-12") & lane == 1)
  ) |> 
  dplyr::mutate(
    lane = 
      dplyr::case_when(
        trp_id %in% c("107", "110", "114") ~ as.factor(1),
        TRUE ~ lane
      ),
    lane = factor(lane, levels = c("1", "3", "5", "7", "2", "4", "6", "8"))
  )


# Exclusions
  tidy_toll_data_nj()