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
grid_size <- 0.2

ferns_grid <- ferns |>
  mutate(
    lat_cell  = floor(lat / grid_size) * grid_size + grid_size / 2,
    long_cell = floor(long / grid_size) * grid_size + grid_size / 2
  ) |>
  distinct(species, lat_cell, long_cell) |>
  mutate(present = 1)                      # この地点にいる = 1

ferns_grid
comm_matrix <- ferns_grid |>
  pivot_wider(names_from = species, values_from = present, values_fill = 0)

dim(comm_matrix)
richness <- ferns_grid |>
  count(lat_cell, long_cell, name = "richness")

richness |>
  arrange(desc(richness))
library(sf)
japan <- rnaturalearth::ne_countries(
  country = "Japan", scale = "medium", returnclass = "sf"
)

richness_map <- ggplot() +
  geom_sf(data = japan, fill = "grey90", color = "grey60") +
  geom_tile(
    data = richness,
    aes(x = long_cell, y = lat_cell, fill = richness)
  ) +
  scale_fill_viridis_c() +
  labs(x = NULL, y = NULL, fill = "Richness") +
  theme_bw()
ggsave("results/richness_map.png", richness_map, width = 6, height = 6)

library(ape)
library(ftolr)

fern_tree <- ft_tree(drop_og = TRUE)
fern_tree
head(fern_tree$tip.label, 3)
ferns_grid <- ferns_grid |>
  mutate(species_tree = str_replace(species, " ", "_"))

species_list <- ferns_grid |>
  distinct(species_tree) |>
  mutate(in_tree = species_tree %in% fern_tree$tip.label)

species_list |>
  count(in_tree)
species_list |>
  filter(!in_tree)
hymeno_tree <- keep.tip(
  fern_tree,
  species_list |>
    filter(in_tree) |>
    pull(species_tree)
)
plot(hymeno_tree, cex = 0.8)

calc_pd <- function(species, tree) {
  sub_tree <- keep.tip(tree, species)   # 群集の種だけの系統樹
  sum(sub_tree$edge.length)             # 枝の長さの合計
}
pd_by_cell <- ferns_grid |>
  filter(species_tree %in% hymeno_tree$tip.label) |>
  group_by(lat_cell, long_cell) |>
  filter(n() >= 2) |>                     # 2種以上の地点
  summarize(
    richness = n(),
    pd       = calc_pd(species_tree, hymeno_tree),
    .groups  = "drop"
  )

pd_by_cell
pd_richness_plot <- ggplot(
  pd_by_cell,
  aes(x = richness, y = pd)
) +
  geom_point(alpha = 0.5) +
  geom_smooth() +
  labs(
    x = "Species richness",
    y = "Phylogenetic diversity (PD)"
  ) +
  theme_bw()

pd_richness_plot
pd_map <- ggplot() +
  geom_sf(
    data = japan,
    fill = "grey90", color = "grey60"
  ) +
  geom_tile(
    data = pd_by_cell,
    aes(x = long_cell, y = lat_cell, fill = pd)
  ) +
  scale_fill_viridis_c() +
  labs(x = NULL, y = NULL, fill = "PD") +
  theme_bw()

pd_map

usethis::use_readme_md()
