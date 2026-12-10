# 生データ：絶対に手で編集しない
dir.create("data_raw", showWarnings = FALSE)
# 図や表：コードからいつでも再生成できる
dir.create("results", showWarnings = FALSE)

library(tidyverse)
library(rgbif)
#get data from GBIF
ferns_gbif <- occ_search(
  scientificName = "Hymenophyllaceae",   # コケシノブ科
  country        = "JP",                  # 日本
  hasCoordinate  = TRUE,                  # 緯度経度がある
  basisOfRecord  = "PRESERVED_SPECIMEN",  # 標本
  year           = "1980,2026",           # 1980年以降
  limit          = 10000
)

#check the raw data
ferns_gbif$meta$count    # 件数
ferns_raw <- ferns_gbif$data
dim(ferns_raw)           # 列が 140 もある！

# 必要な列だけ残して、生データとして保存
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

ferns
