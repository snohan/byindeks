# Packages ----
library(tidyverse)
library(httr2) # https://httr2.r-lib.org/
library(sf)

source("split_road_system_reference.R")


# Basics ----
# API spec:
# https://trafikkdata-api-v2.atlas.vegvesen.no/swagger-ui/index.html

basic_request <- 
  httr2::request("https://trafikkdata-api-v2.atlas.vegvesen.no/") |> 
  httr2::req_headers(
    "accept" = "application/json",
    "x-client" = "snorre.hansen@vegvesen.no"
  )


trafikkdata_api_paginate <- function(req) {

  responses_all_pages <- 
    httr2::req_perform_iterative(
      req,
      next_req = httr2::iterate_with_cursor(
        "start",
        resp_param_value = function(resp) {
          
          body <- httr2::resp_body_json(resp)

          if(!body$metadata$harFlereResultater) {
            return(NULL)
          }

          body$metadata$neste$start

        }
      ),
      max_reqs = Inf
    )

}

parse_resultater <- function(resultater) {

  if (is.null(resultater) || length(resultater) == 0) {
    return(tibble::tibble())
  }

  if ("dagtyper" %in% names(resultater)) {

    resultater |>
      tidyr::unnest(dagtyper) |>
      jsonlite::flatten()

  }else{

    resultater |>
      jsonlite::flatten()

  }
  
}


trafikkdata_api_bind_pages <- function(resp) {
  
  resp |>
    purrr::map(
      ~ httr2::resp_body_json(
        .x,
        simplifyVector = TRUE
      )$resultater |> 
        parse_resultater()
    ) |> 
    purrr::list_rbind()

}

tidy_xdt <- function(data) {

  if (nrow(data) == 0) {
    return(data)
  }

  data |>
    tidyr::unnest(dplyr::where(base::is.list)) |> 
    dplyr::select(
    -periodeTil, 
    -tidyselect::starts_with("beregningsmetode"), 
    -kilde, 
    -tidyselect::contains("beskrivelse"), 
    -tidyselect::contains("konfidens"),
    # -tidyselect::contains("inkluderte"), 
    # -tidyselect::contains("ekskluderte"), 
    # -tidyselect::contains("utilgjengelige"), 
    # -tidyselect::contains("antallTotalt"), 
    -tidyselect::contains("runnlagsenhet"), 
    # -tidyselect::contains("Grense")
  ) |> 
  dplyr::rename(
    # klasse = tidyselect::contains("klasse"),
    dekningsgrad_prosent = tidyselect::contains("dekningsgrad.prosent")
  ) 
}

tidy_dt <- function(data) {

  if (nrow(data) == 0) {
    return(data)
  }

  data |>
    tidyr::unnest(dplyr::where(base::is.list)) |> 
    dplyr::select(
      -til, 
      -kilde, 
      -tidyselect::contains("beskrivelse"), 
      -tidyselect::contains("niva"), 
      -tidyselect::contains("antallTotalt"), 
      -tidyselect::contains("inkluderte"), 
      -tidyselect::contains("usikre"), 
      -tidyselect::contains("utilgjengelige"), 
      -tidyselect::contains("enhet")
    ) |> 
    dplyr::rename(
      dekningsgrad_prosent = tidyselect::contains("dekningsgrad.prosent")
    ) 
}


# Queries ----
trafikkdata_api_get_trps <- function(
  county_numbers = NULL,
  include = c("EGENSKAPER", "TIDSPUNKTER_FOR_DATA", "LOKASJON", "KOORDINATER", "KJORERETNING")
  ) {

  # Testing:
  
  req <- 
    basic_request |> 
    httr2::req_url_path_append(
      "v2",
      "trafikkregistreringspunkter"
    ) |> 
    httr2::req_url_query(
      fylkesnummer = county_numbers,
      inkluder = include,
      .multi = "explode"
    )
  
data <- 
  trafikkdata_api_paginate(req) |>
  purrr::map(
    ~ httr2::resp_body_json(
      .x,
      simplifyVector = TRUE
      )$resultater
  ) |> 
  purrr::list_rbind() |> 
  tidyr::unnest(egenskaper) |> 
  tidyr::unnest(lokasjon) |> 
  tidyr::unnest(fylke, names_sep = "") |> 
  tidyr::unnest(kommune, names_sep = "") |> 
  tidyr::unnest(kjoreretning) |> 
  tidyr::unnest(koordinater) |> 
  tidyr::unnest(tidspunkterForData) |> 
  tidyr::unnest(vegsystemreferanse) |> 
  dplyr::rename(road_reference = kortform) |> 
  split_road_system_reference() |> 
  dplyr::select(
    trp_id = id, trp_name = navn,
    traffic_type = trafikanttype,
    road_category, road_category_and_number,
    county_number = fylkenummer, county_name = fylkenavn,
    municipality_number = kommunenummer, municipality_name = kommunenavn,
    direction_from_according_from_current_metering = fraEtterVegsystemreferanse,
    direction_from_according_to_current_metering = tilEtterVegsystemreferanse,
    speed_limit = fartsgrense,
    registration_frequency = registreringshyppighet,
    status = driftsstatus,
    first_day_with_dataquality = forsteDataMedKvalitetsmetrikker,
    last_day_with_data = sisteDogntrafikk,
    wkt
  ) |> 
  dplyr::mutate(
    first_day_with_dataquality = lubridate::ymd_hms(first_day_with_dataquality, tz = "cet") |> lubridate::as_date(),
    last_day_with_data = lubridate::ymd_hms(last_day_with_data, tz = "cet") |> lubridate::as_date()
  ) |> 
  sf::st_as_sf(wkt = "wkt", crs = 4326)
  
}

trafikkdata_api_get_xdt <- function(
  xdt = "kmdt",
  trp_id, 
  year_from, year_to, 
  day_type = NULL, 
  classification = NULL,
  road_division = NULL, 
  include = NULL
  ) {

  # Query parameters:
  # xdt: choose aggregate level: sdt, mdt, kmdt, aadt
  # fra: year as int
  # til: year as int
  # dagtype: ALLEDOGN (default), HELGEDOGN, YRKEDOGN
  # klassifisering: ALLE_KLASSIFISERINGER, INGEN_KLASSIFISERING (default), LENGDEKLASSE_ENKEL, LENGDEKLASSE_DETALJERT, 
  #   KJORETOYKLASSER_NIVA1, KJORETOYKLASSER_NIVA2, KJORETOYKLASSER_NIVA3, KJORETOYKLASSER_NIVA4
  # oppdeling: ALLE_OPPDELINGER, TVERRSNITT (default), KJORERETNING, KJOREFELT
  # inkluder: KJORERETNINGSDETALJER

  # NB! The API can return a nested response with several classifications, but the parsing will be cumbersome.

  xdt_level <-
    dplyr::case_when(
      xdt == "mdt" ~ "manedsdogntrafikk",
      xdt == "kmdt" ~ "kalenderjustertmanedsdogntrafikk",
      xdt == "sdt" ~ "sesongdogntrafikk",
      xdt == "aadt" ~ "arsdogntrafikk"
    )

  req <- 
    basic_request |> 
    httr2::req_url_path_append(
      "v2",
      "beta",
      "trafikkmengde",
      "trafikkregistreringspunkter",
      trp_id,
      xdt_level
    ) |> 
    httr2::req_url_query(
      fra = year_from,
      til = year_to,
      dagtype = day_type,
      klassifisering = classification,
      oppdeling = road_division,
      inkluder = include,
      .multi = "explode"
    )
  
data <- 
  trafikkdata_api_paginate(req) |> 
  trafikkdata_api_bind_pages() |> 
  tidy_xdt() |> 
  dplyr::mutate(trp_id)

}


trafikkdata_api_get_dt <- function(
  trp_id, 
  from, to, 
  classification = NULL,
  road_division = NULL, 
  include = NULL
  ) {

  # Query parameters:
  # fra, til: datetime string, e.g. 2024-01-01T00:00:00Z
  # klassifisering: ALLE_KLASSIFISERINGER, INGEN_KLASSIFISERING (default), LENGDEKLASSE_ENKEL, LENGDEKLASSE_DETALJERT, 
  #   KJORETOYKLASSER_NIVA2, KJORETOYKLASSER_NIVA3, KJORETOYKLASSER_NIVA4
  # oppdeling: ALLE_OPPDELINGER, TVERRSNITT (default), RETNING, KJOREFELT
  # inkluder: KJORERETNINGSDETALJER

  # NB! The API can return a nested response with several classifications, but the parsing will be cumbersome.

  # trp_id <- "03908B2426198"
  # from <- "2026-11-01T00:00:00Z"
  # to <- "2026-11-04T06:00:00Z"
  # classification = NULL
  # road_division = NULL 
  # include = NULL

  req <- 
    basic_request |> 
    httr2::req_url_path_append(
      "v2",
      "beta",
      "trafikkmengde",
      "trafikkregistreringspunkter",
      trp_id,
      "dogntrafikk"
    ) |> 
    httr2::req_url_query(
      fra = from,
      til = to,
      klassifisering = classification,
      oppdeling = road_division,
      inkluder = include,
      .multi = "explode"
    )
  
data <- 
  trafikkdata_api_paginate(req) |> 
  trafikkdata_api_bind_pages() |> 
  tidy_dt() |> 
  dplyr::mutate(trp_id) |> 
  dplyr::relocate(trp_id)

}


trafikkdata_api_get_traffic_links <- function(
  year, 
  county_numbers = NULL,
  municipality_numbers = NULL, 
  include = "EGENSKAPER"
  ) {

  # Query parameters:
  # year: int
  # county_numbers, municipality_numbers: single or multiple ids
  # inkluder: 

  # Testing:
  # year <- 2025
  # county_numbers <- NULL
  # municipality_numbers <- 5029
  # include = NULL

  req <- 
    basic_request |> 
    httr2::req_headers(
      "accept" = "application/geo+json",
    ) |> 
    httr2::req_url_path_append(
      "v2",
      "beta",
      "trafikklenker",
      year,
      "geojson"
    ) |> 
    httr2::req_url_query(
      fylkesnummer = county_numbers,
      kommunenummer = municipality_numbers,
      inkluder = include,
      .multi = "explode"
    )
  
data <- 
  trafikkdata_api_paginate(req) |>
  purrr::map(
    ~ httr2::resp_body_json(
      .x,
      simplifyVector = TRUE
      )$features
  ) |> 
  purrr::list_rbind() |> 
  tidyr::unnest(properties) |> 
  tidyr::unnest(egenskaper)

}

