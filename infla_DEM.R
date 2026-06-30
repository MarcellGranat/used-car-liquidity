library(tidyverse)

inflation_df <- rio::import("~/Downloads/Fogyasztói árindex 1990.csv", skip = 5) |>
  janitor::clean_names() |> 
  tibble() |> 
  select(1:3) |> 
  set_names("coicop", "time", "inflation") |> 
  mutate(coicop = ifelse(coicop == "", NA, coicop)) |> 
  fill(coicop) |>
  slice(-1) |> 
  filter(coicop == "Mind\xf6sszesen Kiad\xe1si f\xf5csoportok") |> 
  filter(!str_detect(time, "\xe9v")) |> 
  mutate(year = str_extract(time, "\\d{4}")) |> 
  mutate(
    .by = year,
    time = as.Date(str_c(year, "-", row_number(), "-01")),
  ) |> 
  select(- year) |> 
  mutate(
    inflation = str_replace(inflation, ",", "."),
    inflation = as.numeric(inflation) / 100,
    inflation = inflation / inflation[time == "1995-01-01"]
    ) |> 
  filter(time >= "1994-06-01", time < "2002-01-01") |> 
  select(time, inflation)

library(rdbnomics)

dem_df <- rdbnomics::rdb(ids = "BUBA/BBEX3/M.HUF.DEM.CA.AC.A01") |> 
  tibble() |> 
  select(time = period, dem = value) |> 
  filter(time >= "1994-06-01", time < "2002-01-01")

full_join(dem_df, inflation_df) |> 
  openxlsx::write.xlsx("infla_DEM.xlsx")
