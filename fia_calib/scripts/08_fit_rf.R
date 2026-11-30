# DESCRIPTION ==================================================================
#>
#> Purpose: Fit a random forest model to the training data.
#> 
#> Outputs: Ranger random forest object.
#> 
#> Notes:
#>
#> Data Sources: Ecosection data collected from McNab et al 2007 and a 1994
#> USFS publication.
#> 
# ==============================================================================

library(ranger)
library(dplyr)
# Read in ecosection related data ----------------------------------------------
ecosections <- readxl::read_xlsx(file.path('raw_data', 'ecosections.xlsx'),
                                 sheet = 1)

# Read in tree-level error data and subset to training data alone --------------
train_CIDs <- read.csv(file.path('data', 'train_CIDs.csv')) |>
  mutate(CID = as.character(CID))
tree_data <- readRDS(file.path('data', 'sim_outputs', 'all_IE_uncalib_err.RDS')) |>
  inner_join(train_CIDs)

sp_table <- sort(table(tree_data$common_name), decreasing = TRUE)
keep_sp <- names(sp_table)[sp_table >= 1000]

# Transform variables and only keep species that have at least 1000 trees
train_data <- readRDS(file.path('data', 'sim_outputs', 'all_IE_uncalib_err.RDS')) |>
  inner_join(train_CIDs) |> # keep training conditions only 
  # deal with 0 growth trees
  mutate(fia_dbh_2_adj = ifelse(fia_dg == 0, fia_dbh_2+0.025, fia_dbh_2),
         fia_dds_adj = rFVSIEtools::dob_to_dib(fvs_sp, fia_dbh_2_adj)^2-
           rFVSIEtools::dob_to_dib(fvs_sp, fia_dbh_1)^2,
         ldds_err_adj = (10/REM_INT)*log(fia_dds_adj)-log(fvs_dds),
         forest_type_grp = case_when(FOREST_TYPE_FIA >= 180 & FOREST_TYPE_FIA < 200 ~ 180,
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
                                    FOREST_TYPE_FIA >= 960 & FOREST_TYPE_FIA < 970 ~ 960))|>
  # only keep live, large trees with non-zero FVS DDS growth
  filter(calib_use, 
         !is.infinite(ldds_err_adj), 
         fia_dbh_1 >= 5,
         common_name %in% keep_sp) |> 
  # summarize to stand-species level
  group_by(CID, ASPECT, SLOPE, ELEVFT, PV_CODE, ECOREGION, LOCATION,
           forest_type_grp, PHYSIO_REGION, LONGITUDE, LATITUDE,
           dominant_sp, common_name) |>
  summarize(ldds_err = mean(ldds_err_adj)) |>
  ungroup() |>
  mutate(n_sec = ifelse(substr(ECOREGION, 1, 1) == 'M', 5, 4),
         ecosection = factor(substr(ECOREGION, 1, n_sec)),
         dominant_sp = factor(dominant_sp),
         sasp = sin(ASPECT*pi/180),
         casp = cos(ASPECT*pi/180),
         fs_region = (LOCATION-LOCATION %% 100)/100) |>
  left_join(ecosections) 

# Encoding for categorical variables -------------------------------------------
# Smooth Mean
enc_CIDs <- train_data |>
  group_by(PV_CODE, LOCATION) |>
  slice_sample(prop = 0.14) |>
  ungroup()

m <- 4 # smoothing parameter 

global_mean <- mean(enc_CIDs$ldds_err)

loc_sm <- enc_CIDs |>
  select(LOCATION, ldds_err) |>
  group_by(LOCATION) |>
  summarize(local_mean = mean(ldds_err),
            n_loc = n()) |>
  mutate(location_sm = (local_mean*n_loc+global_mean*m)/(n_loc+m)) |>
  select(LOCATION, location_sm)

pv_sm <- enc_CIDs |>
  select(PV_CODE, ldds_err) |>
  group_by(PV_CODE) |>
  summarize(local_mean = mean(ldds_err),
            n_pv = n()) |>
  mutate(pv_sm = (local_mean*n_pv+global_mean*m)/(n_pv+m)) |>
  select(PV_CODE, pv_sm)

# Ordered factor
loc_summ <- train_data |>
  select(ldds_err, LOCATION) |>
  summarize(mean = mean(ldds_err, na.rm = TRUE), .by = LOCATION) |>
  arrange(desc(mean))

pv_summ <- train_data |>
  select(ldds_err, PV_CODE) |>
  summarize(mean = mean(ldds_err, na.rm = TRUE), .by = PV_CODE) |>
  arrange(desc(mean))
# Put together RF dataframe ----------------------------------------------------
rf_data <- train_data |>
  filter(!CID %in% enc_CIDs$CID) |>
  left_join(loc_sm) |>
  left_join(pv_sm) |>
  mutate(forest_type_grp_fac = factor(forest_type_grp),
         pv_num = as.numeric(PV_CODE),
         rel_elev = (ELEVFT-min_elev)/(max_elev-min_elev),
         location_of = factor(LOCATION, levels = loc_summ$LOCATION, ordered = TRUE),
         pv_of = factor(PV_CODE, levels = pv_summ$PV_CODE, ordered = TRUE))

v5_vars <- c('ldds_err',
             'ecosection', 
             'common_name', 
             'pv_sm', 'location_sm', 
             'sasp', 'casp', 'ELEVFT')

v5.0_vars <- c('ldds_err',
             'ecosection', 
             'common_name', 
             'pv_of', 'location_of', 
             'sasp', 'casp', 'ELEVFT')

v6_vars <- c('ldds_err',
             'ecosection_numeric', 'PHYSIO_REGION',  
             'common_name',
             'location_sm', 'pv_sm',
             'sasp', 'casp', 'SLOPE', 'ELEVFT', 
             'mountainous', 'maritime_influence', 'climate_temp', 'summer_hot',
             'winter_cold', 'winter_precip', 'spring_precip', 'summer_precip',
             'fall_precip', 'min_precip', 'max_precip', 'min_elev', 'max_elev',
             'min_grow_days', 'max_grow_days', 'rel_elev')
v7_vars <- c('ldds_err',
             'PHYSIO_REGION',  
             'common_name',
             'location_sm', 'pv_sm',
             'sasp', 'casp', 'SLOPE', 'ELEVFT', 
             'mountainous', 'maritime_influence', 'climate_temp', 'summer_hot',
             'winter_cold', 'winter_precip', 'spring_precip', 'summer_precip',
             'fall_precip', 'min_precip', 'max_precip', 'min_elev', 'max_elev',
             'min_grow_days', 'max_grow_days', 'rel_elev')
v8.1_vars <- c('ldds_err',
               'ecosection_numeric', 'PHYSIO_REGION', 'forest_type_grp_fac',
               'common_name',
               'location_sm', 'pv_sm', 'fs_region',
               'sasp', 'casp', 'SLOPE', 'ELEVFT')

mtries <- list(v5 = 2, v5.0 = 2, v6 = 5, v7 = 5, v8.1 = 3)
ntrees <- list(v5 = 1000, v5.0 = 1000, v6 = 2500, v7 = 2500, v8.1 = 2500)
vars <- list(v5 = v5_vars, v5.0 = v5.0_vars, v6 = v6_vars, v7 = v7_vars, v8.1 = v8.1_vars)
rm(tree_data, train_CIDs, train_data, ecosections)
saveRDS(rf_data, file.path('data', 'rf_train_data.RDS'))
# Tune mtry and min node size using grid search ----
# mod_rec <- recipes::recipe(ldds_err ~ ., data = rf_data)
# 
# mod_to_tune <-  parsnip::rand_forest(mode = 'regression',
#                                      mtry = parsnip::tune(),
#                                      trees = parsnip::tune()) |>
#   parsnip::set_engine('ranger', respect.unordered.factors = 'partition',
#                       importance = 'none')
# wf <- workflows::workflow() |>
#   workflows::add_model(mod_to_tune) |>
#   workflows::add_recipe(mod_rec)
# 
# # list out args for tuning
# tune::tune_args(wf)
# mtries <- seq(5, 15, by = 1)
# ntrees <- seq(1000, 3000, by = 500)
# 
# par_grid <- expand.grid(mtry = mtries, trees = ntrees)
# 
# tune_pars <- hardhat::extract_parameter_set_dials(wf) |>
#   dials::finalize(select(rf_data, -ldds_err))
# folds <- rsample::vfold_cv(rf_data, v = 5)
# 
# search_res <- tune::tune_grid(wf,
#                               resamples = folds,
#                               param_info = tune_pars,
#                               grid = par_grid,
#                               metrics = yardstick::metric_set(yardstick::rmse,
#                                                               yardstick::rsq_trad),
#                               control = tune::control_grid(verbose = TRUE))
# 
# tune::autoplot(search_res)+
#   ggplot2::theme_bw()+
#   ggplot2::scale_x_continuous(breaks = seq(5, 15, by = 1),
#                               labels = seq(5, 15, by = 1))
# ggplot2::ggsave(file.path('figures', 'v6.1_cv_results.png'), width = 6, height = 6)
# rm(mod_rec, mod_to_tune, par_grid, folds, wf, tune_pars)
  
# From the plot, mtry = 6 and ntrees = 2500 looks ideal.

# Fit RF ----
for(i in seq_along(names(mtries))){
  curr_version <- names(mtries)[i]
  vname <- paste0('err_rf_', curr_version, '.RDS')
  cat('RF ', curr_version, '\n')
  dat <- rf_data[, vars[[curr_version]]]
  err_rf <- ranger(ldds_err ~ .,
                   data = dat,
                   num.trees = ntrees[[curr_version]],
                   mtry = mtries[[curr_version]],
                   importance = 'impurity',
                   respect.unordered.factors = 'partition',
                   keep.inbag = TRUE)
  saveRDS(err_rf, file = file.path('model_outputs', vname))
  rm(err_rf, dat)
  cat('Finished ', curr_version, '\n')
}
