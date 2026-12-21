# ---------------------------------------------------------------
# Script: 06_get_tables.R
# Purpose: get tablulated values shown in SI of paper
# Author: Kayalvizhi Sadayappan
# Date: 2026-12-21
# Version: 1.0.2
#
# Inputs:
#   - Folder: data/raw/
#   - Files:BRT_train_data_7213_catchments.txt  
#           global_river_segment_classes.txt
#           BRT_input_data_global.txt
#   - Folder: results/
#   - Files:predicted_nitrate_concentrations_global.txt  
#           BRT_predictions_7213sites.txt
#   - Source: Download BRT_train_data_7213_catchments.txt from the GitHub repository and
#             rest from Zenodo
#
# Outputs:
#   - Folder: data/processed/
#   - Files: NO3N_GRQA_daily_cleaned.txt (contains daily observations for all sites after cleaning)
#            NO3N_sites_GRQA.txt  (contains mean nitrate concentrations for all sites)
#
# Dependencies:
#   - R packages: dplyr, readr, lubridate
# Runtime: The code ran on 1 CPU with 32 GB of memory and completed in approximately 7.5 minutes.
# ---------------------------------------------------------------
library(readr)
library(hydroGOF)
library(dplyr)

#function to get spearman and pearson correlation between predicted nitrate and 
#selected features
get_cor_table <- function(global_master,features) {
  data.frame(
    feature = features,
    spearman_cor = sapply(features, function(f) {
      cor(global_master[[f]], global_master$mean_nit,
          method = "spearman", use = "complete.obs")
    }),
    pearson_cor = sapply(features, function(f) {
      cor(global_master[[f]], global_master$mean_nit,
          method = "pearson", use = "complete.obs")
    }),
    spearman_pval = sapply(features, function(f) {
      x = cor.test(global_master[[f]], global_master$mean_nit,
                   method = "spearman", use = "complete.obs")
      return (round(x$p.value,2))
    }),
    pearson_pval = sapply(features, function(f) {
      x = cor.test(global_master[[f]], global_master$mean_nit,
                   method = "pearson", use = "complete.obs")
      return (round(x$p.value,2))
    })
  )}

#function to get summary of population and area where nitrate levels were
#exceeded
get_summary_pop_area_table <- function(global_df, feature) {
  global_df %>%
    filter(!is.na(.data[[feature]])) %>%
    group_by(.data[[feature]]) %>%
    summarise(pop = sum(pop_2020,na.rm=T)/1E9,
              per_pop = sum(pop_2020,na.rm=T)*100/
                sum(global_df$pop_2020,na.rm=T),
              area = sum(area_km2,na.rm=T)/1E6,
              per_area = sum(area_km2,na.rm=T)*100/
                sum(global_df$area_km2,na.rm=T),
              
              pop_0.5_mgL_mean = sum(pop_2020[mean_nit>0.5],na.rm=T)/1E9,
              pop_0.5_mgL_p10 = sum(pop_2020[p10_nit>0.5],na.rm=T)/1E9,
              pop_0.5_mgL_p90 = sum(pop_2020[p90_nit>0.5],na.rm=T)/1E9,
              
              per_pop_0.5_mgL_mean = sum(pop_2020[mean_nit>0.5],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$mean_nit>0.5],na.rm=T),
              per_pop_0.5_mgL_p10 = sum(pop_2020[p10_nit>0.5],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$p10_nit>0.5],na.rm=T),
              per_pop_0.5_mgL_p90 = sum(pop_2020[p90_nit>0.5],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$p90_nit>0.5],na.rm=T),
              
              area_0.5_mgL_mean = sum(area_km2[mean_nit>0.5],na.rm=T)/1E6,
              area_0.5_mgL_p10 = sum(area_km2[p10_nit>0.5],na.rm=T)/1E6,
              area_0.5_mgL_p90 = sum(area_km2[p90_nit>0.5],na.rm=T)/1E6,
              
              per_area_0.5_mgL_mean = sum(area_km2[mean_nit>0.5],na.rm=T)*100/
                sum(global_df$area_km2[global_df$mean_nit>0.5],na.rm=T),
              per_area_0.5_mgL_p10 = sum(area_km2[p10_nit>0.5],na.rm=T)*100/
                sum(global_df$area_km2[global_df$p10_nit>0.5],na.rm=T),
              per_area_0.5_mgL_p90 = sum(area_km2[p90_nit>0.5],na.rm=T)*100/
                sum(global_df$area_km2[global_df$p90_nit>0.5],na.rm=T),
              
              pop_1.0_mgL_mean = sum(pop_2020[mean_nit>1.0],na.rm=T)/1E9,
              pop_1.0_mgL_p10 = sum(pop_2020[p10_nit>1.0],na.rm=T)/1E9,
              pop_1.0_mgL_p90 = sum(pop_2020[p90_nit>1.0],na.rm=T)/1E9,
              
              per_pop_1.0_mgL_mean = sum(pop_2020[mean_nit>1.0],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$mean_nit>1.0],na.rm=T),
              per_pop_1.0_mgL_p10 = sum(pop_2020[p10_nit>1.0],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$p10_nit>1.0],na.rm=T),
              per_pop_1.0_mgL_p90 = sum(pop_2020[p90_nit>1.0],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$p90_nit>1.0],na.rm=T),
              
              area_1.0_mgL_mean = sum(area_km2[mean_nit>1.0],na.rm=T)/1E6,
              area_1.0_mgL_p10 = sum(area_km2[p10_nit>1.0],na.rm=T)/1E6,
              area_1.0_mgL_p90 = sum(area_km2[p90_nit>1.0],na.rm=T)/1E6,
              
              per_area_1.0_mgL_mean = sum(area_km2[mean_nit>1.0],na.rm=T)*100/
                sum(global_df$area_km2[global_df$mean_nit>1.0],na.rm=T),
              per_area_1.0_mgL_p10 = sum(area_km2[p10_nit>1.0],na.rm=T)*100/
                sum(global_df$area_km2[global_df$p10_nit>1.0],na.rm=T),
              per_area_1.0_mgL_p90 = sum(area_km2[p90_nit>1.0],na.rm=T)*100/
                sum(global_df$area_km2[global_df$p90_nit>1.0],na.rm=T),
              
              pop_2.5_mgL_mean = sum(pop_2020[mean_nit>2.5],na.rm=T)/1E9,
              pop_2.5_mgL_p10 = sum(pop_2020[p10_nit>2.5],na.rm=T)/1E9,
              pop_2.5_mgL_p90 = sum(pop_2020[p90_nit>2.5],na.rm=T)/1E9,
              
              per_pop_2.5_mgL_mean = sum(pop_2020[mean_nit>2.5],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$mean_nit>2.5],na.rm=T),
              per_pop_2.5_mgL_p10 = sum(pop_2020[p10_nit>2.5],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$p10_nit>2.5],na.rm=T),
              per_pop_2.5_mgL_p90 = sum(pop_2020[p90_nit>2.5],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$p90_nit>2.5],na.rm=T),
              
              area_2.5_mgL_mean = sum(area_km2[mean_nit>2.5],na.rm=T)/1E6,
              area_2.5_mgL_p10 = sum(area_km2[p10_nit>2.5],na.rm=T)/1E6,
              area_2.5_mgL_p90 = sum(area_km2[p90_nit>2.5],na.rm=T)/1E6,
              
              per_area_2.5_mgL_mean = sum(area_km2[mean_nit>2.5],na.rm=T)*100/
                sum(global_df$area_km2[global_df$mean_nit>2.5],na.rm=T),
              per_area_2.5_mgL_p10 = sum(area_km2[p10_nit>2.5],na.rm=T)*100/
                sum(global_df$area_km2[global_df$p10_nit>2.5],na.rm=T),
              per_area_2.5_mgL_p90 = sum(area_km2[p90_nit>2.5],na.rm=T)*100/
                sum(global_df$area_km2[global_df$p90_nit>2.5],na.rm=T),
              
              pop_10_mgL_mean = sum(pop_2020[mean_nit>10],na.rm=T)/1E4,
              pop_10_mgL_p10 = sum(pop_2020[p10_nit>10],na.rm=T)/1E4,
              pop_10_mgL_p90 = sum(pop_2020[p90_nit>10],na.rm=T)/1E4,
              
              per_pop_10_mgL_mean = sum(pop_2020[mean_nit>10],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$mean_nit>10],na.rm=T),
              per_pop_10_mgL_p10 = sum(pop_2020[p10_nit>10],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$p10_nit>10],na.rm=T),
              per_pop_10_mgL_p90 = sum(pop_2020[p90_nit>10],na.rm=T)*100/
                sum(global_df$pop_2020[global_df$p90_nit>10],na.rm=T),
              
              area_10_mgL_mean = sum(area_km2[mean_nit>10],na.rm=T)/1E4,
              area_10_mgL_p10 = sum(area_km2[p10_nit>10],na.rm=T)/1E4,
              area_10_mgL_p90 = sum(area_km2[p90_nit>10],na.rm=T)/1E4,
              
              per_area_10_mgL_mean = sum(area_km2[mean_nit>10],na.rm=T)*100/
                sum(global_df$area_km2[global_df$mean_nit>10],na.rm=T),
              per_area_10_mgL_p10 = sum(area_km2[p10_nit>10],na.rm=T)*100/
                sum(global_df$area_km2[global_df$p10_nit>10],na.rm=T),
              per_area_10_mgL_p90 = sum(area_km2[p90_nit>10],na.rm=T)*100/
                sum(global_df$area_km2[global_df$p90_nit>10],na.rm=T))
}

#set root folder (user specific) as working directory
root_folder <- "/global-river-nitrate-model/"
setwd(root_folder)

#create output folder for saving figures
output_folder <- file.path("tables")
if (!dir.exists(output_folder)) dir.create(output_folder, recursive = TRUE)

#read input data containing GRQA IDs used to train the model
nit_df <- read_delim(file="data/raw/BRT_train_data_7213_catchments.txt",
                     delim = "\t", escape_double = FALSE,trim_ws = TRUE)
global_df <- read_delim("data/raw/global_river_segment_classes.txt",
                                           delim = "\t", escape_double = FALSE, trim_ws = TRUE)
nit_df[c("popden", "aridity_class", "continent")] = global_df[match(nit_df$COMID,global_df$COMID),
                                                c("popden_2020_per_km2", "aridity_class", "continent")]
nit_df$continent[which(nit_df$COMID == "23029954")] = "Europe"

#get model predictions
BRT_pred_7213sites <- read_delim("results/BRT_predictions_7213sites.txt", 
                                 delim = "\t", escape_double = FALSE, 
                                 trim_ws = TRUE)
nit_df$pred_nit <- BRT_pred_7213sites$pred_nit[match(nit_df$site_id,
                                                     BRT_pred_7213sites$site_id)]

#get global nitrate predictions
stream_char_cons <- read_delim(file="data/raw/BRT_input_data_global.txt",
                               delim = "\t", escape_double = FALSE,trim_ws = TRUE)
global_nit <- read_delim("results/predicted_nitrate_concentrations_global.txt",
                         delim = "\t", escape_double = FALSE, trim_ws = TRUE)
global_df <- left_join(global_df, global_nit, by = "COMID")
global_master <- left_join(stream_char_cons, global_df %>%
                             select(-area_km2), by="COMID")
                                     
#Table S1
table_S1 = nit_df %>% group_by(continent) %>%
  summarise(no_sites=n(),
            mean_meas_persite = mean(count_obs),
            sd_meas_persite = sd(count_obs),
            NSE = NSE(pred_nit,mean_nit),
            KGE = KGE(pred_nit,mean_nit),
            PBIAS = pbias(pred_nit,mean_nit),
            RMSE = rmse(pred_nit,mean_nit))

#Table S3
features = c("mean_nit","human_landuse","aridity_index")
table_S3 <- data.frame(
  feature = features,
  spearman_sd = sapply(features, function(f) {
    cor(global_df[[f]], global_df$sd_nit,
        method = "spearman", use = "complete.obs")
  }),
  pearson_sd = sapply(features, function(f) {
    cor(global_df[[f]], global_df$sd_nit,
        method = "pearson", use = "complete.obs")
  }),
  spearman_cv = sapply(features, function(f) {
    cor(global_df[[f]], global_df$cv_nit,
        method = "spearman", use = "complete.obs")
  }),
  pearson_cv = sapply(features, function(f) {
    cor(global_df[[f]], global_df$cv_nit,
        method = "pearson", use = "complete.obs")
  })
)

#Table S4
features = c("human_landuse","aridity_index","sand_mean","bdod_mean",
             "forest_mean", "grass_mean", "cec_mean")

tableS4_all <- get_cor_table(global_master,features)
colnames(tableS4_all)[2:5]=paste0("all_",colnames(tableS4_all)[2:5])
tableS4_undev <- get_cor_table(global_master %>%
                                    filter(landuse_class == "1. undev"),
                                  features)
colnames(tableS4_undev)[2:5]=paste0("undev_",colnames(tableS4_undev)[2:5])
tableS4_urban <- get_cor_table(global_master %>%
                                    filter(landuse_class == "3. urban"),
                                  features)
colnames(tableS4_urban)[2:5]=paste0("urban_",colnames(tableS4_urban)[2:5])
tableS4_agri <- get_cor_table(global_master %>%
                                    filter(landuse_class == "4. agri"),
                                  features)
colnames(tableS4_agri)[2:5]=paste0("agri_",colnames(tableS4_agri)[2:5])

table_S4 = left_join(tableS4_all, tableS4_undev, by="feature") 
table_S4 = left_join(table_S4, tableS4_urban, by="feature") 
table_S4 = left_join(table_S4, tableS4_agri, by="feature") 

#Table S5
features = c("crop_mean", "urban_mean", "MAT", "crop_nat_mean", "MAP", "sand_mean",
             "bdod_mean", "forest_mean", "grass_mean", "cec_mean", "mean_elev",     
             "mean_slope", "porosity", "nitrogen_mean", "soc_mean", "perm_harm_m2perd",
             "aqf_thick_m", "area_km2", "stream_density_perkm", "water_mean", "shrub_mean",
             "wetland_mean", "order1_per", "barren_mean", "max_order", "ice_mean")
table_S5 <- get_cor_table(nit_df, features)


#Table S6-10
table_S6 = get_summary_pop_area_table(global_df,"rural_urban_class")
table_S7 = get_summary_pop_area_table(global_df,"income_class")
table_S8 = get_summary_pop_area_table(global_df,"aridity_class")
table_S9 = get_summary_pop_area_table(global_df,"landuse_class")
table_S10 = get_summary_pop_area_table(global_df,"order_class")

#Table S11
table_S11 <- global_df %>% 
  filter(!is.na(continent)) %>%
  group_by(continent) %>%
  summarise(tot_pop = sum(pop_2020,na.rm=T)/1E9,
            per_pop_0.5_mgL_mean = sum(pop_2020[mean_nit>0.5],na.rm=T)*100/
              sum(pop_2020,na.rm=T),
            per_pop_0.5_mgL_p10 = sum(pop_2020[p10_nit>0.5],na.rm=T)*100/
              sum(pop_2020,na.rm=T),
            per_pop_0.5_mgL_p90 = sum(pop_2020[p90_nit>0.5],na.rm=T)*100/
              sum(pop_2020,na.rm=T),
            per_pop_1.0_mgL_mean = sum(pop_2020[mean_nit>1.0],na.rm=T)*100/
              sum(pop_2020,na.rm=T),
            per_pop_1.0_mgL_p10 = sum(pop_2020[p10_nit>1.0],na.rm=T)*100/
              sum(pop_2020,na.rm=T),
            per_pop_1.0_mgL_p90 = sum(pop_2020[p90_nit>1.0],na.rm=T)*100/
              sum(pop_2020,na.rm=T),
            per_pop_2.5_mgL_mean = sum(pop_2020[mean_nit>2.5],na.rm=T)*100/
              sum(pop_2020,na.rm=T),
            per_pop_2.5_mgL_p10 = sum(pop_2020[p10_nit>2.5],na.rm=T)*100/
              sum(pop_2020,na.rm=T),
            per_pop_2.5_mgL_p90 = sum(pop_2020[p90_nit>2.5],na.rm=T)*100/
              sum(pop_2020,na.rm=T))


#Table S12
table_S12 <- global_df %>% 
  filter(!is.na(continent)) %>%
  group_by(continent) %>%
  summarise(tot_area = sum(area_km2,na.rm=T)/1E6,
            per_area_0.5_mgL_mean = sum(area_km2[mean_nit>0.5],na.rm=T)*100/
              sum(area_km2,na.rm=T),
            per_area_0.5_mgL_p10 = sum(area_km2[p10_nit>0.5],na.rm=T)*100/
              sum(area_km2,na.rm=T),
            per_area_0.5_mgL_p90 = sum(area_km2[p90_nit>0.5],na.rm=T)*100/
              sum(area_km2,na.rm=T),
            per_area_1.0_mgL_mean = sum(area_km2[mean_nit>1.0],na.rm=T)*100/
              sum(area_km2,na.rm=T),
            per_area_1.0_mgL_p10 = sum(area_km2[p10_nit>1.0],na.rm=T)*100/
              sum(area_km2,na.rm=T),
            per_area_1.0_mgL_p90 = sum(area_km2[p90_nit>1.0],na.rm=T)*100/
              sum(area_km2,na.rm=T),
            per_area_2.5_mgL_mean = sum(area_km2[mean_nit>2.5],na.rm=T)*100/
              sum(area_km2,na.rm=T),
            per_area_2.5_mgL_p10 = sum(area_km2[p10_nit>2.5],na.rm=T)*100/
              sum(area_km2,na.rm=T),
            per_area_2.5_mgL_p90 = sum(area_km2[p90_nit>2.5],na.rm=T)*100/
              sum(area_km2,na.rm=T))

#save all tables
write.csv(table_S1, file = file.path(output_folder, "table_S1.csv"), row.names = F)
write.csv(table_S3, file = file.path(output_folder, "table_S3.csv"), row.names = F)
write.csv(table_S4, file = file.path(output_folder, "table_S4.csv"), row.names = F)
write.csv(table_S5, file = file.path(output_folder, "table_S5.csv"), row.names = F)
write.csv(table_S6, file = file.path(output_folder, "table_S6.csv"), row.names = F)
write.csv(table_S7, file = file.path(output_folder, "table_S7.csv"), row.names = F)
write.csv(table_S8, file = file.path(output_folder, "table_S8.csv"), row.names = F)
write.csv(table_S9, file = file.path(output_folder, "table_S9.csv"), row.names = F)
write.csv(table_S10, file = file.path(output_folder, "table_S10.csv"), row.names = F)
write.csv(table_S11, file = file.path(output_folder, "table_S11.csv"), row.names = F)
write.csv(table_S12, file = file.path(output_folder, "table_S12.csv"), row.names = F)
