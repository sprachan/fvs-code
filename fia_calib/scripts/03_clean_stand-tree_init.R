# DESCRIPTION ==================================================================
#>
#> Purpose: Prepare FIA stand and tree init data for running in FVS by:
#> ********* Stand Tables ***********
#> * Matching habitat types to IE-recognized ones
#> * Filtering out stands (conditions) with IE-unrecognized habitat types in 
#>   their first measurement
#> * Filtering out stands (conditions) that had only been measured once
#> * Adding a "cycleat" column that reflects the year that FVS ought to project
#>   to i.e., the measurement year after the first measurement
#> * Replacing STAND_ID values (see def in FIA2FVS document) with CID to improve
#>   post-run processing.
#> 
#>   
#> ********* Tree Tables ***********
#> * Flagging trees whose species ID changed between measurements as "not use"
#> * Flagging trees with DBH < 3" as "not use"
#> * Only keeping trees that are in stands that made it through the filtering
#>   process
#> * Creating a dataframe that allows PID/TUID combos to be mapped to integer
#>   FVS tree IDs.
#> 
#> Outputs: FVS-ready database: data/fvs_ready.db, which contains:
#> * FVS_StandInit: Filtered stands
#> * FVS_TreeInit: First measurement of filtered trees
#> * FVS_allTrees: All measurements of filtered trees
#> * Tree_ID_KEY: Links PID/TUID combinations to integer FVS tree IDs
#> 
#> Notes: fvs_ready.db/FVS_StandInit.STAND_ID == CID
#>
#> Data Sources: 
#> - FIA data
#> https://research.fs.usda.gov/products/dataandtools/fia-datamart
#> - PV/PA lookup tables from FVS-IE Variant Overview (Appendix tables 11.1.1 and 11.1.2)
# ==============================================================================
library(dplyr)
library(ggplot2)

# Functions ----
get_dom_sp <- function(sci_name){
  sci <- tolower(sci_name)
  ifelse(sci == 'undefined', NA, 
         ifelse(substr(sci, 1, 5) == 'PICEA', 
                'PICEA', 
                substr(sci_name, 1, 4)))
}

clean_ie <- function(df){
  df |> dplyr::mutate(HABTYPCD = as.character(HABTYPCD),
                      IE_COMMON_NAME = tolower(IE_COMMON_NAME),
                      SCIENTIFIC_NAME = sub(' ', '', SCIENTIFIC_NAME))
}

fix_ie_sci <- function(fia_sci){
  key <- c('PSME/PSSPS' = 'PSME/AGSP', 'PIPO/PSSPS' = 'PIPO/AGSP', 
           'ABLA/LUGLH' = 'ABLA/LUHI', 'ABLA/ALVIS' = 'ABLA/ALSI')
  to_check <- substr(sub('EQAR', 'EQUI', fia_sci), 1, 10)
  case_when(to_check %in% names(key) ~ unname(key[to_check]),
            grepl('ABLA-PIAL/VASC', to_check, ignore.case = TRUE) ~ to_check, 
            grepl('-.*/', to_check) ~ NA,
            to_check == 'PSME/CELE3/CAGE2'|to_check == 'PSME/2SHRUB' ~ 'PSME',
            length(to_check) == 4 ~ to_check,
            .default = substr(to_check, 1, 9))
}

get_hab_series <- function(fia_sci, abbr_ie){
  case_when(grepl('-.*/', fia_sci) ~ NA,
            substr(abbr_ie, 1, 4) == 'ABGR' ~ 500,
            substr(abbr_ie, 1, 4) == 'PSME' ~ 260,
            substr(abbr_ie, 1, 5) == 'PICEA' ~ 420,
            substr(abbr_ie, 1, 5) == 'PIEN/' ~ 410,
            abbr_ie == 'PIEN' ~ 400,
            substr(abbr_ie, 1, 5) == 'PICO/' ~ 900,
            substr(abbr_ie, 1, 4) == 'PIPO' ~ 100)
}

# Get FVS-ready "stand" (condition) and tree data ----
fia_conds <- readRDS(file.path('data', 'fia_condspat_filt.RDS')) |>
  select(-STATECD, -UNITCD, -COUNTYCD, -KINDCD, -INTENSITY, -STDORGCD, -x, -y, -epsg)

fvs_stand_init_list <- vector('list', 4)
fvs_tree_init_list <- vector('list', 4)
states <- c('MT', 'WA', 'ID', 'OR')

for(i in seq_along(states)){
  db_loc <- file.path('raw_data', 'fia', 
                      paste0('SQLite_FIADB_', states[i], '.db'))
  conn <- DBI::dbConnect(RSQLite::SQLite(), db_loc)
  
  copy_to(conn, df = fia_conds, name = 'FILT_CONDS', 
          overwrite = TRUE, temporary = TRUE)
  
  fvs_stand_init_list[[i]] <- tbl(conn, 'FVS_STANDINIT_COND') |>
    inner_join(tbl(conn, 'FILT_CONDS'), by = join_by(STAND_CN == CN)) |>
    collect()
  fvs_tree_init_list[[i]] <- tbl(conn, 'FVS_TREEINIT_COND') |>
    inner_join(tbl(conn, 'FILT_CONDS'), by = join_by(STAND_CN == CN)) |>
    collect()
  
  DBI::dbDisconnect(conn)
}

fvs_stand_init <- bind_rows(fvs_stand_init_list) 
fvs_tree_init <- bind_rows(fvs_tree_init_list)
rm(fvs_stand_init_list, fvs_tree_init_list)


# Clean-up habitat types ----
# Goal: Minimize stands that run with default habitat types.
#> Some habitat types that ought to be recognized by IE "fall through the cracks" 
#> presumably due to region-specific codes that nonetheless refer to the same 
#> habitat types.

## Get relevant data ----
# Read in reference table so we can connect PV/PA codes to scientific names
conn <- DBI::dbConnect(RSQLite::SQLite(), db_loc)
ref_habtypes <- dplyr::tbl(conn, 'REF_HABTYP_DESCRIPTION') |>
  select(-CREATED_DATE, -MODIFIED_DATE) |>
  collect() |>
  mutate(PLANT_ASSOC = is.na(as.integer(HABTYPCD)),
         habtyp_int = as.integer(HABTYPCD),
         habtyp_series = ifelse(habtyp_int >= 100&habtyp_int<1000,
                                habtyp_int-habtyp_int%%10, # subtracts ones place
                                habtyp_int),
         COMMON_NAME = tolower(COMMON_NAME),
         # some common names have trailing parens like (blue mountains)
         common_no_parens = gsub("\\s*\\([^)]*\\)\\s*$", "", COMMON_NAME),
         dominant_sp = get_dom_sp(SCIENTIFIC_NAME)) |>
  filter(SCIENTIFIC_NAME != '?')
DBI::dbDisconnect(conn)

ref_habtypes_nopub <- ref_habtypes |>
  # COMMON_NAME and PUB_CD seem to similarly count the same habitat types
  #> in different locations as being something different
  select(-PUB_CD, -CN, -COMMON_NAME) |>
  distinct()

# habitat type tables from FVS-IE overview for finding recognized hab types
ie_habtypes <- read.csv(file.path('raw_data', 'ie_habtypes.csv')) |>
  rename(HABTYPCD = Habitat.Code,
         SCIENTIFIC_NAME = Abbreviation,
         IE_COMMON_NAME = Habitat.Type.Name,
         IE_HABTYP = Original.Habitat.Type)|>
  clean_ie()

ie_pas <- read.csv(file.path('raw_data', 'ie_plantassocs.csv')) |>
  rename(PA_CD = Code,
         SCIENTIFIC_NAME = Plant.Association.Abbreviation,
         IE_COMMON_NAME = Description,
         HABTYPCD = Mapped.Habitat.Type) |>
  clean_ie() |>
  select(-Plant.Assoc.FVS.Seq.Number)

ie_all <- ie_pas |>
  select(PA_CD, HABTYPCD) |>
  left_join(ie_habtypes) |> # if any habitat type codes match, bring over
  bind_rows(ie_habtypes) |> # and append ie habtypes as well
  # need to have a column that has habitat type regardless of if it's a PA
  #> code or a PV code.
  mutate(gen_cd = ifelse(is.na(PA_CD), HABTYPCD, PA_CD),
         dominant_sp = case_when(substr(SCIENTIFIC_NAME, 1, 5) == 'PICEA' ~ 'PICEA',
                                 SCIENTIFIC_NAME == 'Other' ~ 'Other',
                                 .default = substr(SCIENTIFIC_NAME, 1, 4)))

## Find matching habitat types ----
# match all PV/PV Ref combos in the FIA data
pv_matches <- fvs_stand_init |>
  distinct(PV_FIA_HABTYPCD1, PV_REF_CODE) |>
  filter(!is.na(PV_FIA_HABTYPCD1)|!is.na(PV_REF_CODE)) |>
  mutate(PV_REF_CODE = as.character(PV_REF_CODE))

fia_hab_ref <- pv_matches |>
  filter(!is.na(PV_REF_CODE)) |>
  distinct() |>
  # associate these with info from the FIA reference table
  left_join(ref_habtypes, by = join_by(PV_FIA_HABTYPCD1 == HABTYPCD,
                                       PV_REF_CODE == PUB_CD)) 
fia_hab_noref <- pv_matches |>
  filter(is.na(PV_REF_CODE)) |>
  distinct() |>
  left_join(ref_habtypes_nopub, by = join_by(PV_FIA_HABTYPCD1 == HABTYPCD))

fia_hab <- bind_rows(fia_hab_ref, fia_hab_noref) |>
  mutate(ie_recognized = case_when(PLANT_ASSOC == FALSE ~ habtyp_series %in% ie_habtypes$HABTYPCD,
                                   PLANT_ASSOC == TRUE ~ PV_FIA_HABTYPCD1 %in% ie_pas$PA_CD))
ggplot(fia_hab)+
  geom_bar(aes(x = dominant_sp, fill = ie_recognized))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# if there was a PV code match with an IE hab code, use the IE habitat code 
#> ie., left-most column in variant overview tables 11.1.1 and 11.1.2
code_match <- fia_hab |>
  filter(ie_recognized) |>
  mutate(join_key = ifelse(PLANT_ASSOC, PV_FIA_HABTYPCD1, habtyp_series)) |>
  left_join(ie_all[c('gen_cd', 'HABTYPCD', 'IE_HABTYP')], by = join_by(join_key == gen_cd)) |>
  mutate(clean_code = ifelse(PLANT_ASSOC, IE_HABTYP, PV_FIA_HABTYPCD1), # makes sure that PA codes are recognized when appropriate
         matched_by = 'code',
         abbr_ie = fix_ie_sci(SCIENTIFIC_NAME))

# otherwise, attempt to match by scientific name/abbreviation
abb_match <- fia_hab |>
  filter(!ie_recognized|is.na(ie_recognized), !is.na(SCIENTIFIC_NAME)) |>
  select(PV_FIA_HABTYPCD1, PV_REF_CODE, SCIENTIFIC_NAME, common_no_parens) |>
  mutate(abbr_ie = fix_ie_sci(toupper(SCIENTIFIC_NAME))) |>
  filter(SCIENTIFIC_NAME != 'ABLA') |> # ABLA series are indistinguishable from FIA info
  left_join(ie_habtypes, by = join_by(abbr_ie == SCIENTIFIC_NAME)) |>
  mutate(clean_code = ifelse(is.na(IE_HABTYP), 
                             get_hab_series(SCIENTIFIC_NAME, abbr_ie),
                             IE_HABTYP)) |>
  filter(!is.na(clean_code)) |>
  mutate(matched_by = 'abbreviation',
         clean_code = as.character(clean_code))

hab_key <- bind_rows(code_match, abb_match) |>
  mutate(dominant_sp = ifelse(is.na(dominant_sp), substr(abbr_ie, 1, 4), dominant_sp)) |>
  select(PV_FIA_HABTYPCD1, PV_REF_CODE, dominant_sp, IE_HABTYP, clean_code, matched_by) |>
  distinct()

# Filter stands ----
fia_has_hab <- fvs_stand_init |>
  select(PID, CID, STATE, PV_FIA_HABTYPCD1, PV_REF_CODE, LOCATION, INV_YEAR) |>
  mutate(PV_REF_CODE = as.character(PV_REF_CODE)) |>
  slice_head(n = 1, by = CID) |>
  left_join(hab_key)

ggplot(fia_has_hab)+
  geom_bar(aes(x = dominant_sp))

ggplot(fia_has_hab)+
  geom_bar(aes(x = factor(STATE), fill = dominant_sp))
ggplot(fia_has_hab)+
  geom_bar(aes(x = factor(LOCATION), fill = dominant_sp))

fvs_stand_init_filt <- fvs_stand_init |>
  group_by(CID) |>
  arrange(CID, INV_YEAR) |>
  mutate(PV_REF_CODE = as.character(PV_REF_CODE),
         N_MEAS_COND = n(),
         REM_CD_COND = row_number()) |>
  ungroup() |>
  left_join(fia_has_hab[c('CID', 'clean_code', 'IE_HABTYP', 'dominant_sp', 'matched_by')]) |>
  filter(# omit stands with non-translatable habitat types
         !is.na(clean_code),
         # only want stands that have been remeasured
         N_MEAS_COND > 1) |>
  # drop columns that won't be processed by FVS; use translated habitat codes
  select(-ADDFILES, -COMPARTMENT, -CREATED_DATE, -DATUM, -ELEVATION, 
         -FOREST_TYPE, -FVSKEYWORDS, -GIS_LINK, -GROUPS,
         -INVYR, -MAX_SDI, -MODEL_TYPE, -MODIFIED_DATE, -PHOTO_CODE,
         -PHOTO_REF, -VERSION) |>
  # want FVS to use the translated habitat codes, which are in "HABCODE"
  rename(FIA_PV_REF = PV_REF_CODE, FIA_PV = PV_CODE, PV_CODE = clean_code) |>
  mutate(STAND_ID = CID)
stopifnot(nrow(fvs_stand_init_filt) == length(unique(fvs_stand_init_filt$STAND_CN)))

fvs_trees_all <- fvs_tree_init |>
  select(-STAND_ID) |>
  # only keep trees associated with retained stands
  inner_join(distinct(fvs_stand_init_filt[c('STAND_CN', 'STAND_ID', 'INV_YEAR')]),
             by = join_by(STAND_CN)) |>
  # drop unnecessary columns
  select(-STANDPLOT_CN, -TAG_ID, -DISTANCE, -SITE_TREE_FLAG, 
         -PV_CODE, -PV_REF_CODE, -BH_YEARS,
         -CREATED_DATE, -MODIFIED_DATE, -VERSION, -PLT_CN, -CONDID,
         -COND_STATUS_CD, -RESERVCD, -OWNCD, -CONDPROP_UNADJ, 
         -INVYR) |>
  mutate(FIA_TREE_ID = TREE_ID,
         PLT_NUM = substr(STANDPLOT_ID, nchar(STANDPLOT_ID), nchar(STANDPLOT_ID)),
         TUID = paste0(PID, PLT_NUM, TREE_ID)) |>
  select(-TREE_ID)
stopifnot(nrow(fvs_trees_all) == length(unique(fvs_trees_all$TREE_CN)))

# Filter trees ----
## Check for mismatched species ----
# Presumably due to measurement error (though I'm worried it's because the 
#> tree unique identifier is in fact not unique...)
sp_mismatches <- fvs_trees_all |>
  group_by(TUID) |>
  arrange(INV_YEAR) |>
  mutate(N_MEAS_TRE = n(),
         REM_CD_TRE = row_number(),
         INV_YEAR = as.character(INV_YEAR)) |>
  filter(N_MEAS_TRE >= 2) |>
  select(TUID, SPECIES, REM_CD_TRE, INV_YEAR) |>
  tidyr::pivot_wider(names_from = REM_CD_TRE, values_from = c(SPECIES, INV_YEAR)) |>
  mutate(match12 = SPECIES_1 == SPECIES_2,
         match23 = SPECIES_2 == SPECIES_3, 
         match13 = SPECIES_1 == SPECIES_3) |>
  # if there was ever any disagreement, mark as mismatch
  filter(!match12|!match23|!match13) |>
  mutate(discard = case_when(is.na(SPECIES_3)&match12 ~ FALSE, # only marked as mismatch bc year 3 not there
                             .default = TRUE))

## Trees that shrunk ----
trees_yy <- fvs_trees_all |>
  ungroup() |>
  select(TUID, CID, REM_CD, DIAMETER, HT, N_MEAS, HISTORY, HTTOPK) |>
  filter(REM_CD <= 2, N_MEAS >= 2) |>
  tidyr::pivot_wider(names_from = REM_CD,
                     values_from = c(DIAMETER, HT, HISTORY, HTTOPK)) |>
  filter(!is.na(DIAMETER_1), !is.na(HT_1)) |>
  mutate(DG = DIAMETER_2-DIAMETER_1,
         HG = HT_2-HT_1,
         started_dead = HISTORY_1 != 1,
         died = HISTORY_2 != 1,
         started_broken = !is.na(HTTOPK_1),
         broke = !is.na(HTTOPK_2),
         diam_shrunk = !started_dead & !died & DG < 0,
         ht_shrunk = !started_dead & !died & !broke & HG < -10) |>
  mutate(discard = started_dead|died|started_broken|broke|diam_shrunk|ht_shrunk) 

flagged_trees <- unique(c(trees_yy$TUID[trees_yy$discard], 
                          sp_mismatches$TUID[sp_mismatches$discard]))

## Assign TREE_IDs that can be mapped to TUID ----
tree_id_key <- fvs_trees_all |>
  select(CID, TUID) |>
  distinct() |>
  group_by(CID) |>
  arrange(TUID) |>
  mutate(TREE_ID = row_number()) |>
  ungroup() 
stopifnot(nrow(tree_id_key) == length(unique(tree_id_key$TUID)))

## Final tree output ----
fvs_trees_all <- fvs_trees_all |>
  # column flagging whether or not the tree will be used in calibration
  mutate(calib_use = case_when(DIAMETER < 3 ~ FALSE,
                               TUID %in% flagged_trees ~ FALSE,
                               .default = TRUE),
         sp_mismatch = TUID %in% sp_mismatches$TUID)

fvs_tree_init_out <- fvs_trees_all |>
  left_join(tree_id_key) |>
  filter(REM_CD == 1)

stopifnot(nrow(fvs_tree_init_out) == length(unique(fvs_tree_init_out$TREE_CN)))
stopifnot(nrow(fvs_tree_init_out) == length(unique(fvs_tree_init_out$TUID)))

# Look at how many stands and trees we kept at this step ----
100*(length(unique(fvs_stand_init_filt$STAND_ID))/length(unique(fvs_stand_init$CID)))
# kept 96% of all input stands
100*(length(unique(fvs_tree_init_out$TUID[fvs_tree_init_out$calib_use]))/length(unique(fvs_trees_all$TUID)))
# kept 46% of all input trees

# Write stand and tree tables to SQLite database for FVS ease of access ----
conn <- DBI::dbConnect(RSQLite::SQLite(), file.path('data', 'fvs_ready.db'))
DBI::dbWriteTable(conn, name = 'FVS_StandInit', value = fvs_stand_init_filt, overwrite = TRUE)
DBI::dbWriteTable(conn, name = 'FVS_TreeInit', value = fvs_tree_init_out, overwrite = TRUE)
DBI::dbWriteTable(conn, name = 'FIA_allTrees', 
                  value = fvs_trees_all, overwrite = TRUE)
DBI::dbWriteTable(conn, name = 'Tree_ID_KEY', value = tree_id_key, overwrite = TRUE)
DBI::dbDisconnect(conn)
