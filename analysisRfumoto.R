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

