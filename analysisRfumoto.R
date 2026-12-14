# 生データ：絶対に手で編集しない
dir.create("data_raw", showWarnings = FALSE)
# 図や表：コードからいつでも再生成できる
dir.create("results", showWarnings = FALSE)
usethis::use_git()

library(tidyverse)
library(rgbif)
ferns_gbif <- occ_search(
  scientificName = "Dennstaedtiaceae",   # コバノイシカグマ科
  country        = "JP",                  # 日本
  hasCoordinate  = TRUE,                  # 緯度経度がある
  basisOfRecord  = "PRESERVED_SPECIMEN",  # 標本
  year           = "1980,2026",           # 1980年以降
  limit          = 10000
)

ferns_gbif$meta$count    # 件数
ferns_raw <- ferns_gbif$data
dim(ferns_raw)           

# 必要な列だけ残して、生データとして保存
ferns_raw <- ferns_raw |>
  select(
    key, species, scientificName, taxonRank,
    decimalLatitude, decimalLongitude, coordinateUncertaintyInMeters,
    year, institutionCode, catalogNumber
  )

write_csv(ferns_raw, "data_raw/dennstaedtiaceae_gbif.csv")
ferns_raw <- read_csv("data_raw/dennstaedtiaceae_gbif.csv")
ferns_raw
ferns_raw |>
  select(species, lat = decimalLatitude, long = decimalLongitude)
ferns_raw |>
  filter(year >= 2020)
ferns_raw |>
  filter(!is.na(coordinateUncertaintyInMeters)) |>
  mutate(uncertainty_km = coordinateUncertaintyInMeters / 1000) |>
  select(coordinateUncertaintyInMeters, uncertainty_km)
ferns_raw |>
  count(taxonRank)
ferns_raw |>
  filter(is.na(species)) |>
  select(scientificName, taxonRank)
ferns <- ferns_raw |>
  filter(!is.na(species)) |>                          # 種名がある
  mutate(coordinateUncertaintyInMeters =
           replace_na(coordinateUncertaintyInMeters, 0)) |> # 誤差 NA → 0
  filter(coordinateUncertaintyInMeters <= 10000) |>    # 座標の誤差 10km 以下
  select(species, lat = decimalLatitude, long = decimalLongitude) |>
  distinct()                                           # 重複を除く

ferns
ferns |>
  distinct(species) |>
  nrow()
