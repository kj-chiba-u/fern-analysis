# raw data：絶対に手で編集しない
dir.create("data_raw", showWarnings = FALSE)
# figure：コードからいつでも再生成できる
dir.create("results", showWarnings = FALSE)

library(tidyverse)
library(rgbif)
library(sf)
library(ape)
library(ftolr)
#get data from GBIF
ferns_gbif <- occ_search(
  scientificName = "Lindsaeaceae",   #family
  country        = "AU",                  # country
  hasCoordinate  = TRUE,                  # 緯度経度がある
  basisOfRecord  = "PRESERVED_SPECIMEN",  # 標本
  year           = "1980,2026",           # 1980年以降
  limit          = 10000
)

#check the raw data
ferns_gbif$meta$count    # 件数
ferns_raw <- ferns_gbif$data
dim(ferns_raw)           # 列が 140 もある！

# cut column必要な列だけ残して、生データとして保存
ferns_raw <- ferns_raw |>
  select(
    key, species, scientificName, taxonRank,
    decimalLatitude, decimalLongitude, coordinateUncertaintyInMeters,
    year, institutionCode, catalogNumber
  )
#create raw data csv
write_csv(ferns_raw, "data_raw/hymenophyllaceae_gbif.csv")


#load raw data from csv file
ferns_raw <- read_csv("data_raw/hymenophyllaceae_gbif.csv")
ferns_raw

#use select() to choose column
ferns_raw |>
  select(species, lat = decimalLatitude, long = decimalLongitude)

#use filter() to choose year
ferns_raw |>
  filter(year >= 2020)

#use mutate() to change the contents of a column
ferns_raw |>
  filter(!is.na(coordinateUncertaintyInMeters)) |>
  mutate(uncertainty_km = coordinateUncertaintyInMeters / 1000) |>
  select(coordinateUncertaintyInMeters, uncertainty_km)

#use count tocount the number of things in the data
ferns_raw |>
  count(taxonRank)

#use distinct to obtain unique values
ferns_raw |>
  distinct(species) |>
  nrow()

#make clean data box 
ferns <- ferns_raw |>
  filter(!is.na(species)) |>                          # 種名がある
  mutate(coordinateUncertaintyInMeters =
           replace_na(coordinateUncertaintyInMeters, 0)) |> # 誤差 NA → 0
  filter(coordinateUncertaintyInMeters <= 10000) |>    # 座標の誤差 10km 以下
  select(species, lat = decimalLatitude, long = decimalLongitude) |>
  distinct()                                           # 重複を除く

#make grid
grid_size <- 0.2

ferns_grid <- ferns |>
  mutate(
    lat_cell  = floor(lat / grid_size) * grid_size + grid_size / 2,
    long_cell = floor(long / grid_size) * grid_size + grid_size / 2
  ) |>
  distinct(species, lat_cell, long_cell) |>
  mutate(present = 1)                      # この地点にいる = 1

#create comm matrix
comm_matrix <- ferns_grid |>
  pivot_wider(names_from = species, values_from = present, values_fill = 0)

dim(comm_matrix)

richness <- ferns_grid |>
  count(lat_cell, long_cell, name = "richness")

richness |>
  arrange(desc(richness))

#making map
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
  labs(
    title = "Hymenophyllaceae species richness in Japan",
    x = NULL, y = NULL, fill = "Richness"
  ) +
  theme_bw()

#save map
ggsave("results/richness_map.png", richness_map, width = 6, height = 6)

#mean richness by latitude (occupied cells only)
richness_by_lat <- richness |>
  group_by(lat_cell) |>
  summarise(mean_richness = mean(richness), n_cells = n(), .groups = "drop")

ggplot(richness_by_lat, aes(x = lat_cell, y = mean_richness)) +
  geom_line() +
  geom_point() +
  labs(x = "緯度", y = "平均種数") +
  theme_bw()

ggsave("results/richness_by_lat.png", width = 6, height = 4)



#load ftol
fern_tree <- ft_tree(drop_og = TRUE)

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

#make function calc_PD
calc_pd <- function(species, tree) {
  sub_tree <- keep.tip(tree, species)   # 群集の種だけの系統樹
  sum(sub_tree$edge.length)             # 枝の長さの合計
}
#calculate PD by cell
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

#scatter plot: richness vs PD
ggplot(pd_by_cell, aes(x = richness, y = pd)) +
  geom_point() +
  labs(x = "種数（richness）", y = "PD") +
  theme_bw()

ggsave("results/richness_pd.png", width = 6, height = 4)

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
