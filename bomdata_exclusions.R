# Excluding data from toll stations

# Exclusions may be monthly or daily

# Trondheim ----
# Tungasletta høy andel ukjente juli og aug 2018, ukjentandel er over 30 %!
# 85 and 86: 2021-01, 2021-03--2021-04 (high ratio of unknowns intermittently)
# Keep Nord for Sluppen bru (55) and not Bjørndalen (54) when Oslovegen is closed.
# - Bjørndalen is out of service.

# 56 siste halvdel av 2022: ombygging av veg (kulverter) med innsnevring har nok ført til flytting av bomstasjoner og mulig redusert antall felt

# 55 flyttet fra Nord for Sluppen bru til Oslovegen nord for Nydalsbrua med oppstart medio august 2023
# Skal derfor behandles som nytt punkt etter det. Men ligger nå på samme lenke som TRP Oslovegen.

tidy_toll_data_trd <- function(df) {

  df |>
  dplyr::filter(!(trp_id == "51" & date %in% ymd(c("2025-10-04")))) |>
  dplyr::filter(!(trp_id == "52" & date %in% ymd(c("2022-05-12", "2022-05-13", "2022-05-20")))) |>
  dplyr::filter(!(trp_id == "52" & date %in% ymd(c("2023-01-18", "2023-01-19", "2023-04-24", "2023-04-25", "2023-04-26")))) |>
  dplyr::filter(!(trp_id == "52" & date %in% ymd(c("2025-10-04")))) |>
  dplyr::filter(!(trp_id == "54" & month == "2021-03-01")) |>
  dplyr::filter(!(trp_id == "54" & month == "2021-04-01")) |>
  dplyr::filter(!(trp_id == "54" & month == "2021-05-01")) |>
  dplyr::filter(!(trp_id == "54" & month == "2021-06-01")) |>
  dplyr::filter(!(trp_id == "54" & month == "2021-07-01")) |>
  dplyr::filter(!(trp_id == "54" & date %in% seq.Date(as.Date("2021-08-01"), as.Date("2021-08-15"), 1))) |>
  dplyr::filter(!(trp_id == "54" & year == 2022)) |>
  dplyr::filter(!(trp_id == "54" & month == "2024-10-01")) |>
  dplyr::filter(!(trp_id == "54" & month == "2024-11-01")) |>
  dplyr::filter(!(trp_id == "54" & month == "2024-12-01")) |>
  dplyr::filter(!(trp_id == "54" & date %in% seq.Date(as.Date("2025-02-26"), as.Date("2025-03-09"), 1))) |>
  dplyr::filter(!(trp_id == "55" & month == "2021-05-01")) |>
  dplyr::filter(!(trp_id == "55" & month == "2021-06-01")) |>
  dplyr::filter(!(trp_id == "55" & month == "2021-07-01")) |>
  dplyr::filter(!(trp_id == "55" & date %in% seq.Date(as.Date("2021-08-01"), as.Date("2021-08-15"), 1))) |>
  dplyr::filter(!(trp_id == "55" & date %in% ymd(c("2023-06-26")))) |>
  dplyr::filter(!(trp_id == "55" & month %in% seq.Date(as.Date("2023-07-01"), as.Date("2030-12-01"), by = "month"))) |>
  dplyr::filter(!(trp_id == "55" & date %in% seq.Date(as.Date("2025-02-26"), as.Date("2025-03-09"), 1))) |>
  dplyr::filter(!(trp_id == "56" & month == "2021-04-01")) |>
  dplyr::filter(!(trp_id == "59" & date %in% seq.Date(as.Date("2023-07-27"), as.Date("2023-07-28"), 1))) |>
  dplyr::filter(!(trp_id == "59" & date %in% ymd(c("2025-08-17", "2025-10-26")))) |>
  dplyr::filter(!(trp_id == "60" & date %in% ymd(c("2025-10-26")))) |>
  dplyr::filter(!(trp_id == "61" & date %in% ymd(c("2023-06-20")))) |>
  dplyr::filter(!(trp_id == "62" & date %in% ymd(c("2023-04-12", "2023-04-13")))) |>
  dplyr::filter(!(trp_id == "62" & date %in% ymd(c("2026-04-25", "2026-04-26")))) |>
  dplyr::filter(!(trp_id == "63")) |>
  dplyr::filter(!(trp_id == "64" & date %in% ymd(c("2023-06-23")))) |>
  dplyr::filter(!(trp_id == "66" & month %in% seq.Date(as.Date("2026-06-01"), as.Date("2026-08-01"), by = "month"))) |>
  dplyr::filter(!(trp_id == "67" & date %in% ymd(c("2023-06-27", "2023-06-28")))) |>
  dplyr::filter(!(trp_id == "67" & date %in% seq.Date(as.Date("2025-02-24"), as.Date("2025-03-09"), 1))) |>
  dplyr::filter(!(trp_id == "67" & date %in% seq.Date(as.Date("2025-05-12"), as.Date("2025-10-31"), 1))) |>
  dplyr::filter(!(trp_id == "67" & month %in% seq.Date(as.Date("2025-08-01"), as.Date("2027-12-01"), by = "month"))) |>
  dplyr::filter(!(trp_id == "68" & date %in% seq.Date(as.Date("2025-02-24"), as.Date("2025-03-09"), 1))) |>
  dplyr::filter(!(trp_id == "68" & month %in% seq.Date(as.Date("2025-08-01"), as.Date("2027-12-01"), by = "month"))) |>
  dplyr::filter(!(trp_id == "69" & date %in% ymd(c("2023-07-04", "2023-07-05")))) |>
  dplyr::filter(!(trp_id == "72" & month == "2021-04-01")) |>
  dplyr::filter(!(trp_id == "72" & date %in% ymd(c("2025-11-09", "2025-11-10", "2025-11-15", "2025-11-16", "2025-11-17")))) |>
  dplyr::filter(!(trp_id == "85" & date %in% ymd(c("2021-01-11", "2021-01-12", "2021-01-13", "2025-10-04")))) |>
  dplyr::filter(!(trp_id == "86" & month == "2021-01-01")) |>
  dplyr::filter(!(trp_id == "86" & month == "2021-03-01")) |>
  dplyr::filter(!(trp_id == "86" & month == "2021-04-01"))
}


# Nord-Jæren ----
tidy_toll_data_nj <- function(df) {

  df |> 
  # Check dates by weekday in each month, the plot doesn't show day of month on x axis!
  dplyr::filter(!(trp_id == "104" & date %in% ymd(c("2019-08-10", "2019-08-11", "2019-08-12", "2019-11-09")))) |> 
  dplyr::filter(!(trp_id == "106" & date %in% ymd(c("2019-03-09", "2019-03-10", "2019-11-09")))) |> 
  dplyr::filter(!(trp_id == "106" & date %in% seq.Date(as.Date("2022-03-21"), as.Date("2022-03-24"), 1))) |> 
  dplyr::filter(!(trp_id == "106" & date %in% ymd(c("2023-05-14", "2023-05-15", "2023-05-16")))) |> 
  dplyr::filter(!(trp_id == "107" & date %in% ymd(c("2018-11-06", "2018-11-07")))) |> 
  dplyr::filter(!(trp_id == "107" & date %in% ymd(c("2019-02-19", "2019-02-20", "2019-02-21", "2022-12-12", "2025-06-01", "2026-06-28")))) |> 
  dplyr::filter(!(trp_id == "108" & date %in% ymd(c("2020-03-04", "2026-05-01", "2026-05-02")))) |> 
  dplyr::filter(!(trp_id == "110" & date %in% seq.Date(as.Date("2021-11-08"), as.Date("2021-11-11"), 1))) |> 
  dplyr::filter(!(trp_id == "112" & date %in% seq.Date(as.Date("2018-10-01"), as.Date("2018-10-10"), 1))) |> 
  dplyr::filter(!(trp_id == "112" & date %in% ymd(c("2025-06-01")))) |> 
  dplyr::filter(!(trp_id == "113" & date %in% seq.Date(as.Date("2018-10-01"), as.Date("2018-10-16"), 1))) |> 
  dplyr::filter(!(trp_id == "113" & date %in% ymd(c("2019-11-09", "2022-03-15")))) |> 
  dplyr::filter(!(trp_id == "113" & date %in% seq.Date(as.Date("2021-06-07"), as.Date("2021-06-14"), 1))) |> 
  dplyr::filter(!(trp_id == "113" & date %in% seq.Date(as.Date("2022-03-20"), as.Date("2022-03-24"), 1))) |> 
  dplyr::filter(!(trp_id == "114" & date %in% seq.Date(as.Date("2020-10-05"), as.Date("2020-10-08"), 1))) |> 
  dplyr::filter(!(trp_id == "114" & date %in% ymd(c("2023-10-27")))) |> 
  dplyr::filter(!(trp_id == "201" & date %in% seq.Date(as.Date("2019-01-07"), as.Date("2019-01-14"), 1))) |> 
  dplyr::filter(!(trp_id == "201" & date %in% ymd(c("2020-09-12", "2023-09-18", "2023-09-19")))) |> 
  dplyr::filter(!(trp_id == "201" & date %in% seq.Date(as.Date("2024-09-02"), as.Date("2024-09-09"), 1))) |> 
  dplyr::filter(!(trp_id == "203" & date %in% seq.Date(as.Date("2018-10-01"), as.Date("2018-10-04"), 1))) |> 
  dplyr::filter(!(trp_id == "203" & date %in% ymd(c("2018-10-15", "2018-10-16", "2018-10-17")))) |> 
  dplyr::filter(!(trp_id == "204" & date %in% ymd(c("2018-11-27", "2018-11-28")))) |> 
  dplyr::filter(!(trp_id == "206" & date %in% ymd(c("2024-09-09", "2024-09-14")))) |> 
  dplyr::filter(!(trp_id == "207" & date %in% ymd(c("2024-06-22", "2024-06-23", "2024-09-09")))) |> 
  dplyr::filter(!(trp_id == "208" & date %in% ymd(c("2018-11-23", "2023-06-21")))) |> 
  dplyr::filter(!(trp_id == "209" & date %in% ymd(c("2018-11-23")))) |> 
  dplyr::filter(!(trp_id == "210" & date %in% ymd(c("2019-08-19", "2020-10-08")))) |> 
  dplyr::filter(!(trp_id == "302" & date %in% ymd(c("2019-03-05")))) |> 
  dplyr::filter(!(trp_id == "303" & date %in% ymd(c("2018-11-17", "2018-11-18", "2019-04-04", "2019-04-05", "2021-11-19", "2021-11-20", "2021-11-21")))) |> 
  dplyr::filter(!(trp_id == "305" & date %in% seq.Date(as.Date("2018-10-01"), as.Date("2018-10-10"), 1))) |> 
  dplyr::filter(!(trp_id == "306" & date %in% ymd(c("2018-12-01", "2018-12-02", "2018-12-03")))) |> 
  dplyr::filter(!(trp_id == "308" & date %in% seq.Date(as.Date("2018-10-01"), as.Date("2018-10-18"), 1))) |> 
  dplyr::filter(!(trp_id == "308" & date %in% ymd(c("2018-10-25")))) |> 
  dplyr::filter(!(trp_id == "308" & date %in% seq.Date(as.Date("2025-02-28"), as.Date("2025-05-31"), 1))) |> 
  dplyr::filter(!(trp_id == "309" & date %in% ymd(c("2018-12-01", "2018-12-02", "2018-12-03", "2021-09-13")))) |> 
  dplyr::filter(!(trp_id == "310" & date %in% ymd(c("2019-06-15", "2021-09-11", "2026-06-13")))) |> 
  dplyr::filter(!(trp_id == "401" & date %in% ymd(c("2018-12-03")))) |> 
  dplyr::filter(!(trp_id == "402" & date %in% seq.Date(as.Date("2019-07-06"), as.Date("2019-07-10"), 1))) |> 
  dplyr::filter(!(trp_id == "402" & date %in% seq.Date(as.Date("2020-01-04"), as.Date("2020-01-07"), 1))) |> 
  dplyr::filter(!(trp_id == "402" & date %in% ymd(c("2019-07-16", "2020-03-02", "2020-03-10")))) |> 
  dplyr::filter(!(trp_id == "402" & date %in% ymd(c("2020-06-19", "2020-06-20", "2020-06-21", "2020-07-08", "2020-08-01", "2020-08-02", "2020-08-03", "2020-10-03")))) |> 
  dplyr::filter(!(trp_id == "403" & date %in% ymd(c("2019-06-15", "2019-06-16")))) |> 
  dplyr::filter(!(trp_id == "501" & date %in% ymd(c("2018-11-30")))) |> 
  dplyr::filter(!(trp_id == "502" & date %in% ymd(c("2018-12-08", "2018-12-09")))) |> 
  dplyr::filter(!(trp_id == "603" & date %in% ymd(c("2018-11-12")))) |> 
  dplyr::filter(!(trp_id == "603" & date %in% seq.Date(as.Date("2018-11-30"), as.Date("2018-12-05"), 1))) |> 
  dplyr::filter(!(trp_id == "604" & date %in% ymd(c("2019-06-20"))))
  # dplyr::filter(!(trp_id == "54" & month == "2021-07-01")) |>
  # dplyr::filter(!(trp_id == "54" & year == 2022)) |>

}