# DESCRIPTION ==================================================================
#>
#> Purpose: Split FIA data into a testing set and a training set, using EPA EMAP
#> hexes to spatially stratify the sample.
#> 
#> Outputs: train_CIDs.csv. A CSV file containing one column ("CID") where each
#> row is the CID.
#> 
#> Notes:
#>
#> Data Sources: 
#> - Error data: 04_fvs_runs.R and 05_calculate_err.R
#> - EPA EMAP hexes: https://www.earthdata.nasa.gov/data/catalog/ornl-cloud-fia-forest-biomass-estimates-1873-1
#> 
# ==============================================================================

library(sf)
library(dplyr)
library(here)
library(ggplot2)
library(viridis)
library(patchwork)

# Spatial Data ----
variants <- here('raw_data', 'FVSVariantMap20210525', 
                 'FVS_Variants_and_Locations.shp') |>
  st_read() |>
  filter(FVSVariant != 'AK') |>
  mutate(ie_locs = factor(ifelse(FVSVariant == 'IE'|FVSVariant == 'EM', FVSLocName, NA))) |>
  group_by(ie_locs, FVSVariant) |>
  summarize() |>
  ungroup()

ie_buffered <- filter(variants, FVSVariant == 'IE') |>
  select(geometry) |>
  summarize() |>
  st_buffer(dist = 100*1000) |>
  st_intersection(variants) |># don't want to go up into Canada
  summarize() |>
  st_convex_hull()
ie_hexes <- st_read(here('raw_data', 
                          'FIA_Forest_Biomass_Estimates_1873',
                          'data',
                          'CONUSbiohex2020.shp')) |>
  select(EMAP_HEX, geometry) |>
  st_transform(crs = st_crs(variants)) |>
  st_filter(ie_buffered,
            .predicate = st_intersects)

states <- usmap::us_map(regions = 'states', include = c('ID', 'MT', 'OR', 'WA')) |>
  st_transform(crs = st_crs(ie_buffered))

# Error data ----
trees_err <- readRDS(here('data', 'sim_outputs', 'all_IE_uncalib_err.RDS')) |>
  filter(calib_use) |>
  mutate(rm = fia_dg == 0)

stand_info <- readRDS(here('data', 'sim_outputs', 'all_IE_uncalib_err.RDS')) |>
  filter(!died, !broke, !started_broken) |>
  group_by(CID) |>
  summarize() |>
  ungroup() |>
  # want to get plot information back
  left_join(distinct(trees_err[c('CID', 'LATITUDE', 'LONGITUDE',
                                 'EMAP_HEX',  'LOCATION', 'ECOREGION', 
                                 'AGE', 'ASPECT', 'SLOPE', 'ELEVFT', 'PV_CODE', 
                                 'dominant_sp', 'matched_by')]))

fia_per_hex <- stand_info |>
  distinct(CID, EMAP_HEX) |>
  group_by(EMAP_HEX) |>
  tally() |>
  right_join(ie_hexes) |> # includes hexes without any data, which will get n = NA
  mutate(n = ifelse(is.na(n), 0, n)) |>
  st_as_sf() 

plot(fia_per_hex)

# Test/train split ----
N <- length(unique(stand_info$CID))
sample_prop <- 0.7
hexes <- unique(fia_per_hex$EMAP_HEX)

fia_per_hex$n_samp <- floor(fia_per_hex$n*sample_prop)

train_CIDs <- character(0)

for(h in seq_along(hexes)){
  curr_hex <- hexes[h]
  n_strat <- fia_per_hex$n_samp[h]
  cids <- stand_info$CID[stand_info$EMAP_HEX == curr_hex]
  samp <- sample(cids, size = n_strat, replace = FALSE)
  train_CIDs <- c(train_CIDs, samp)
}


train <- stand_info |>
  filter(CID %in% train_CIDs) |>
  distinct(CID, EMAP_HEX) |>
  group_by(EMAP_HEX) |>
  tally() |>
  right_join(ie_hexes) |>
  mutate(n = ifelse(is.na(n), 0, n)) |>
  st_as_sf()

test <- stand_info |>
  filter(!CID %in% train_CIDs) |>
  distinct(CID, EMAP_HEX) |>
  group_by(EMAP_HEX) |>
  tally() |>
  right_join(ie_hexes) |>
  mutate(n = ifelse(is.na(n), 0, n)) |>
  st_as_sf() 

n_train <- sum(train$n)
n_test <- sum(test$n)
n_total <- n_train+n_test

ggplot(train)+geom_sf(aes(fill = n))+scale_fill_viridis(option = 'mako')+labs(title = paste0('Train (n = ', n_train,')'))+
  ggplot(test)+geom_sf(aes(fill = n))+scale_fill_viridis(option = 'rocket')+labs(title = paste0('Test (n = ', n_test, ')'))+
  ggplot(fia_per_hex)+geom_sf(aes(fill = n))+scale_fill_viridis(option = 'magma')+labs(title = paste0('All (n = ', n_total, ')'))&
  theme(legend.position = 'bottom', legend.title.position = 'bottom',
        legend.title = element_text(hjust = 0.5))&
  labs(fill = '# of plots')
ggsave(here('figures', 'test_train.png'))

# Set aside encoding training data ----
enc_train <- sample(train_CIDs, size = (1/3)*n_train, replace = FALSE)

# Create df for RF fitting and save out for reproducibility ----
# species with at least 1000 trees
keep_sp <- c('Douglas-fir', 'lodgepole pine',
             'subalpine fir', 'Grand fir',
             'Engelmann spruce', 'western larch',
             'ponderosa pine', 'western redcedar',
             'western hemlock', 'mountain hemlock',
             'whitebark pine')
rf_data <- readRDS(file.path('data', 'sim_outputs', 'all_IE_uncalib_err.RDS')) |>
  mutate(forest_type_grp = case_when(FOREST_TYPE_FIA >= 180 & FOREST_TYPE_FIA < 200 ~ 180,
                                     FOREST_TYPE_FIA >= 200 & FOREST_TYPE_FIA < 220 ~ 200,
                                     FOREST_TYPE_FIA >= 220 & FOREST_TYPE_FIA < 240 ~ 220,
                                     FOREST_TYPE_FIA >= 240 & FOREST_TYPE_FIA < 260 ~ 240,
                                     FOREST_TYPE_FIA >= 260 & FOREST_TYPE_FIA < 280 ~ 260,
                                     FOREST_TYPE_FIA >= 280 & FOREST_TYPE_FIA < 300 ~ 280,
                                     FOREST_TYPE_FIA >= 300 & FOREST_TYPE_FIA < 320 ~ 300,
                                     FOREST_TYPE_FIA >= 320 & FOREST_TYPE_FIA < 340 ~ 320,
                                     FOREST_TYPE_FIA >= 360 & FOREST_TYPE_FIA < 370 ~ 360,
                                     FOREST_TYPE_FIA >= 700 & FOREST_TYPE_FIA < 800 ~ 700,
                                     FOREST_TYPE_FIA >= 900 & FOREST_TYPE_FIA < 910 ~ 900,
                                     FOREST_TYPE_FIA >= 960 & FOREST_TYPE_FIA < 970 ~ 960),
         train = CID %in% train_CIDs,
         enc = CID %in% enc_train)|>
  # only keep live, large trees with non-zero FVS DDS growth
  filter(calib_use, 
         !is.infinite(ldds_err_zadj), 
         fia_dbh_1 >= 5,
         common_name %in% keep_sp) |> 
  # summarize to stand-species level
  group_by(CID, ASPECT, SLOPE, ELEVFT, PV_CODE, ECOREGION, LOCATION,
           forest_type_grp, PHYSIO_REGION, LONGITUDE, LATITUDE,
           dominant_sp, common_name, enc, train) |>
  summarize(ldds_err = mean(ldds_err_zadj)) |>
  ungroup() |>
  mutate(n_sec = ifelse(substr(ECOREGION, 1, 1) == 'M', 5, 4),
         ecosection = factor(substr(ECOREGION, 1, n_sec)),
         dominant_sp = factor(dominant_sp),
         sasp = sin(ASPECT*pi/180),
         casp = cos(ASPECT*pi/180),
         fs_region = (LOCATION-LOCATION %% 100)/100) |>
  left_join(readxl::read_xlsx(file.path('raw_data', 'ecosections.xlsx'),
                              sheet = 1)) 

write.csv(data.frame(CID = train_CIDs,
                     encode = train_CIDs %in% enc_train), 
          file = file.path('data', 'train_CIDs.csv'),
          row.names = FALSE)
write.csv(rf_data, file = file.path('data', 'prepped_data.csv'), row.names = FALSE)
