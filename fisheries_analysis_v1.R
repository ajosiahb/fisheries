# Setup ------------------------------------------------------------

#Define a list of required packages
required_packages <- c("data.table",
                       "mgcv",
                       "haven",
                       "tidyverse",
                       "grid",
                       "gridExtra",
                       "ggpubr",
                       "viridis",
                       "patchwork",
                       "xtable",
                       "performance",
                       "spatialrisk",
                       "terra",
                       "sf",
                       "gt", 
                       "dplyr",
                       "purrr",
                       "webshot2",
                       "ncdf4",
                       "FNN",
                       "stars",
                       "progress",
                       "ggrepel",
                       "gstat",
                       "geoR",
                       "fields",
                       "readr"
)

# Function to check if packages are installed and install them if not
install_load_packages <- function(packages) {
  for (package in packages) {
    if (!requireNamespace(package, quietly = TRUE)) {
      install.packages(package, dependencies = TRUE)
      library(package, character.only = TRUE)
    } else {
      library(package, character.only = TRUE)
    }
  }
}

# Call the function to install and load packages
install_load_packages(required_packages)

if(Sys.info()[["user"]]=="mpk9bp"){
  setwd("/Users/mpk9bp/Documents/Fisheries")
}

## Set up folders 

folders <- c("figures", "tables", "predictions", "models")

for (folder in folders) {
  dir.create(here::here(folder), showWarnings = FALSE)
}

# Load functions
source("R/functions.R")
set.seed(1234)

# Set path to location for figures
figs <- "Figures"

# Read and format data

point1_2017 <- read_dta("data/fisheries_derived_data_product_2017.dta") 

colnames(point1_2017)

point1_2017$EEZ_J_highseas <- as_factor(point1_2017$EEZ_J_highseas) # Use as_factor rather than as.factor so that it takes the labels from the original haven_labelled variable.

point1_2017$asinh_kw_hours_norm <- asinh(point1_2017$kw_hours_norm) 

# Visualize predictors and data  ------------------------------------------------------------

sss_q <- as.numeric(quantile(point1_2017$sss, probs = c(.01,.99)))
depth_q <- as.numeric(quantile(point1_2017$Depth, probs = c(.01,.99)))
npp_q <- as.numeric(quantile(point1_2017$npp_standard, probs = c(.01,.99)))
sst_q <- as.numeric(quantile(point1_2017$sst_modis, probs = c(.01,.99)))
port_distance_q <- as.numeric(quantile(point1_2017$port_distance, probs = c(.01,.99)))

## Figure 1  ---------

### Predictor maps ---------

colnames(point1_2017)


plot_map(
  data = point1_2017,
  column = "npp_standard",
  title = NULL,
  file_name = "npp_map",
  lims = c(0, 1500),
  legend_position = "none"
)

plot_map(
  data = point1_2017,
  column = "sst_modis",
  title = "Sea Surface Temperatuer MODIS, °C",
  file_name = "sst_map",
  lims = c(-.8, sst_q[2]),
  legend_position = "none"
)

plot_map(
  data = point1_2017,
  column = "Depth",
  title = "depth",
  file_name = "depth_map",
  lims = c(0, 6000),
  legend_position = "none"
)

plot_map(
  data = point1_2017,
  column = "sss",
  title = "sss",
  file_name = "sss_map",
  lims = c(26, sss_q[2]),
  legend_position = "none"
)

plot_map(
  data = point1_2017,
  column = "npp_standard",
  title = NULL,
  file_name = "npp_map_legend",
  lims = c(0, 1500),
  legend_position = "bottom"
)

plot_map(
  data = point1_2017,
  column = "port_distance",
  title = "port_distance",
  file_name = "port_distance_map",
  lims = c(0, port_distance_q[2]),
  legend_position = "none"
)

### Legends ---------

plot_map(
  data = point1_2017,
  column = "sst_modis",
  title = "Sea Surface Temperatuer MODIS, °C",
  file_name = "sst_map_legend_v1",
  lims = c(-.8, sst_q[2]),
  legend_position = "bottom"
)

plot_map(
  data = point1_2017,
  column = "Depth",
  title = "depth",
  file_name = "depth_map_legend",
  lims = c(0, 6000),
  legend_position = "bottom",
  legend_breaks = c(0, 2000, 4000, 6000)
)

plot_map(
  data = point1_2017,
  column = "sss",
  title = "sss",
  file_name = "sss_map_legend",
  lims = c(26, sss_q[2]),
  legend_position = "bottom",
  legend_breaks = seq(26, 36, by = 2)
)

plot_map(
  data = point1_2017,
  column = "port_distance",
  title = "port_distance",
  file_name = "port_distance_map_legend",
  lims = c(0, port_distance_q[2]),
  legend_position = "bottom",
  legend_breaks = seq(0, 4000, by = 1000)
)

### FAO and EEZs map -------

# Data is from: Flanders Marine Institute (2025): MarineRegions.org. Available online at www.marineregions.org. Consulted on 2025-03-19.
# https://www.marineregions.org/disclaimer.php
# https://www.marineregions.org/downloads.php#fao
shapefile_data <- st_read("data/fao/World_Fao_Zones.shp")

# read in the ocean data if you don't yet have it
if (!exists("point1_ocean")) {
  point1_ocean <- read.csv("new_data/point1_ocean.csv")
}

colnames(point1_2017)
summary(point1_2017$EEZ_J_highseas)

# Make a new variable called is_inside_eez, which is a 0 for high seas, and a 1 for EEZs. 
point1_2017 <- point1_2017 %>% mutate(
  is_inside_eez = case_when(
    EEZ_J_highseas == "high_seas" ~ 0,
    TRUE ~ 1
  )
)

summary(point1_2017$is_inside_eez)

p <- ggplot() + 
  # Ocean Map Layer 
  geom_tile(data=subset(point1_ocean), aes(x=lon_id, y=lat_id, fill=factor(fill))) +  
  scale_fill_manual("fill", values = "#bfbfbf") +  
  geom_tile(data=subset(point1_2017), aes(x=lon_id, y=lat_id, fill=factor(is_inside_eez), color = factor(is_inside_eez))) +
  scale_fill_manual("is_inside_eez", values = c("#deebf7", "#386CB0", "blue"), 
                    guide = guide_legend(title.position = "left")) +
  scale_color_manual(values = c("#deebf7", "#386CB0", "blue"), guide = "none") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_void() +
  theme(panel.background = element_rect(fill = "#bfbfbf", colour = "#bfbfbf")) +
  theme(legend.title.align = 0.5,
        legend.direction = "horizontal",
        legend.box.just = "center", 
        plot.caption = element_text(size = 7, face = "italic"),
        legend.position = "none",
        plot.title = element_text(size = 7, face = "italic", hjust = 0.5, vjust = 1, margin = margin(t = 20)),
        plot.title.position = "plot") +
  # Add the shapefile borders
  geom_sf(data = shapefile_data, aes(geometry = geometry), fill = NA, color = "black", size = 0.3) + 
  labs(x = NULL, y = NULL, title = NULL)

# Save the map
ggsave(paste0(figs, "/fao_regions_map.png"), p, width = 8, height = 3.75, units = "cm")

point1_2017$is_inside_eez <- NULL # remove this column, no longer needed.

## Figure 2 ------------------------------------------------------------
# IMAS and GFW NFE at 0.5*

imas_gfw_data <- read_dta("data/imas_gfw_point5.dta") 

### 2a -------

plot_map_point5(
  data = imas_gfw_data,
  column = "asinh_gfw_nfe",
  title = NULL,
  file_name = "gfw_2017_point5",
  lims = c(0, 9),
  legend_position = "none"
)

### 2b -------

plot_map_point5(
  data = imas_gfw_data,
  column = "asinh_imas_nfe",
  title = NULL,
  file_name = "imas_2017",
  lims = c(0, 9),
  legend_position = "none"
)

# now one with a legend

##Legend breaks are wrong. 

plot_map_point5(
  data = imas_gfw_data,
  column = "asinh_imas_nfe",
  title = NULL,
  file_name = "imas_2017_legend",
  lims = c(0, 9),
  legend_position = "bottom"
)

### 2c -------

fig_2c_hist <- plot_trunc_hist(imas_gfw_data, "asinh_gfw_nfe", "asinh_imas_nfe", binwidth = 0.25, 
                               title = NULL, 
                               subtitle_size = 6,  
                               title_size = 7,  
                               x_label = "Nominal Fishing Effort, asinh(kW·h/km²)", 
                               y_label = "Frequency (in thousands)", 
                               observed_label = "GFW",
                               predicted_label = "IMAS",
                               colors = c("GFW" = "#A6739B", "IMAS" = "steelblue"),
                               x_limits = c(-.15, 9),
                               x_breaks = seq(0, 9, by = 2),  # X-axis at 0, 2, 4, 6
                               y_limits = c(-.06, 11),
                               y_breaks = seq(0, 15, by = 2),
                               show_legend = TRUE,
                               legend_text_size = 5.5,
                               # legend_title_size = 0,
                               legend_key_size = 0.3,
                               legend_position = "bottom",
                               annotations = TRUE,
                               arrow_vertical_offset = -3,  
                               arrow_size_multiplier = 1.1,
                               dashed_line = 0.5,   
                               line_extend = 1.1
) 

ggsave(paste0(figs, "/fig_2c_hist.png"), fig_2c_hist, width = 6, height = 6.5, units = "cm")

# Occurence Models ------------------------------------------------------------

# Set everything below 0.5 to 0
point1_2017 <- point1_2017 %>%
  mutate(
    asinh_kw_hours_norm_threshold = ifelse(asinh_kw_hours_norm < 0.5, 0, asinh_kw_hours_norm),
  )

# Make a binary column indicating fishing occurrence
point1_2017 <- point1_2017 %>%
  mutate(
    fished = ifelse(asinh_kw_hours_norm_threshold > 0, 1, 0)
  )

summary(point1_2017$fished)
# 27% of grid cells are fished

# Run occurence models

start.time <- Sys.time()

logitmod1 <- bam(fished ~ s(Depth, bs = "tp", k=6) + 
                   s(sst_modis, bs = "tp", k=6) + 
                   s(npp_standard, bs = "tp", k=6) + 
                   s(sss, bs = "tp", k=6) +
                   s(port_distance, bs = "tp", k=6)+ 
                   s(EEZ_J_highseas, bs="re"),
                 gamma = 1.4,
                 family = binomial(link = "logit"),
                 method = "fREML",  # Faster method 
                 discrete = TRUE,   # Use discretization for speed
                 data = point1_2017)
save(logitmod1, file = "Models/logitmodel1.rda")

# Logit model 2 is shown in figure 3a
logitmod2 <- bam(fished ~ s(Depth, bs = "tp",k=6) + 
                   s(sst_modis,  bs = "tp",k=6) + 
                   s(npp_standard, bs = "tp",k=6) + 
                   s(sss, bs = "tp",k=6) + 
                   s(EEZ_J_highseas, bs="re"),
                 gamma = 1.4,
                 family = binomial(link = "logit"),
                 method = "fREML",  # Faster method 
                 discrete = TRUE,   # Use discretization for speed
                 data = point1_2017)
save(logitmod2, file = "Models/logitmodel2.rda")

# Logit model 3 is shown in figure 3b
logitmod3 <- bam(fished ~ s(Depth, bs = "tp",k=6) + 
                   s(sst_modis,  bs = "tp",k=6) + 
                   s(npp_standard, bs = "tp",k=6) + 
                   s(sss, bs = "tp",k=6),
                 gamma = 1.4,
                 family = binomial(link = "logit"),
                 method = "fREML",  # Faster method 
                 discrete = TRUE,   # Use discretization for speed
                 data = point1_2017)
save(logitmod3, file = "Models/logitmodel3.rda")

end.time <- Sys.time()
time.taken <- end.time - start.time
time.taken

summary(logitmod1) # with all predictors and EEZ regions
summary(logitmod2) # Excluding port distance
summary(logitmod3) # Excluding port distance and EEZ regions

## Continuing forward with logit models 2 and 3, since logit model 1 has 
## a comparable deviance explained and adjusted R^2 to logit model 2, so 
## moving forward with the simpler option (logit model 2).

# # Load Models if you've already run them
# for (i in c(1:3)) {
#   load(paste0("Models/logitmodel",i,".rda"), verbose=TRUE)
# }

summary(point1_2017$PredictedFished_2)

point1_2017$PredictedFished_2 <- logitmod2$fitted.values
point1_2017$PredictedFished_3 <- logitmod3$fitted.values

## Maps (3a and 3b)  ------------------------------------------------------------
colnames(point1_2017)

## Current issues:
# Remove title
# its a little too flat. 
# spacing on the legend
plot_logit_map(
  data = point1_2017,
  column = "PredictedFished_2",
  title = NULL,
  file_name = "fig_3a_map"
)

plot_logit_map(
  data = point1_2017,
  column = "PredictedFished_3",
  title = NULL,
  file_name = "fig_3b_map"
)


## Histogram (3d)  ------------------------------------------------------------
colnames(point1_2017)

fig_3d_hist <- plot_trunc_hist(point1_2017, "PredictedFished_2", "PredictedFished_3", binwidth = 0.05, 
                               title = NULL, 
                               subtitle_size = 6,  # Smaller subtitle
                               title_size = 7,  # Smaller title
                               x_label = "Probability of being fished", 
                               y_label = "Frequency (in thousands)", 
                               observed_label = "Predictors and EEZ",
                               predicted_label = "Predictors Only",
                               colors = c("Predictors and EEZ" = "#A6739B", "Predictors Only" = "steelblue"),
                               x_limits = c(-.01, 1),
                               x_breaks = seq(0, 1, by = 0.2),  
                               y_limits = c(-.06, 600),
                               y_breaks = seq(0, 600, by = 100),
                               show_legend = TRUE,
                               legend_text_size = 5.5,
                               legend_key_size = 0.3,
                               legend_position = "bottom",
                               annotations = TRUE,
                               arrow_vertical_offset = -3,  
                               arrow_size_multiplier = 1.1,
                               dashed_line = 0.2,  
                               line_extend = 1.0,
                               arrow_horizontal_offset = -0.2
) 

ggsave(paste0(figs, "/fig_3d_hist.png"), fig_3d_hist, width = 6, height = 6.5, units = "cm")



## Confusion table column ------------------------------------------------------------

# Make a column that is a with a comparison using a 2x2 confusion or error matrix 
# of estimates of zero/non-zero values from the GFW occurrence GAM with predictors 
# only (logit model 3, figure 3b) and occurrence based on the IMAS nominal fishing 
# effort. Count probabilities < 0.2 as no fishing, > 0.2 as yes fishing (see fig 3d)

colnames(point1_2017)

threshold <- 20
threshold_decimal <- threshold / 100

# Create column name with the threshold value
predicted_col_name <- paste0("PredictedFished_3_", threshold, "percent")
false_zeros_col_name <- paste0("zero_predictions_mod3_", threshold, "percent")
asinh_col_name <- paste0("asinh_total_fishing_", threshold, "_percent")

# Create predictions based on threshold
point1_2017[[predicted_col_name]] <- ifelse(point1_2017$PredictedFished_3 < threshold_decimal, 0, 1)

# Create false zeros classification
point1_2017 <- point1_2017 %>%
  mutate(!!sym(false_zeros_col_name) := factor(case_when(
    fished == 1 ~ "observed fished",
    fished == 0 & !!sym(predicted_col_name) == 0 ~ "possible true zero",
    fished == 0 & !!sym(predicted_col_name) == 1 ~ "possible false zero"
  ), levels = c("observed fished", "possible true zero", "possible false zero")))

# this is the 0s and 1s column saying whether the probability of being fished from logit model 3
# is greater than or less than 20%. We used it to make the column: "FalseZeros_mod3_20percent" and
# now we won't need it.
point1_2017$PredictedFished_3_20percent <- NULL 

# asinh_col_name
# 
# # We Create asinh column with NA for false zeros
# point1_2017 <- point1_2017 %>%
#   mutate(!!sym(asinh_col_name) := ifelse(!!sym(false_zeros_col_name) == "possible false zero", 
#                                           NA, 
#                                           asinh_total_fishing_new))

colnames(point1_2017)
summary(point1_2017$zero_predictions_mod3_20percent)

colnames(point1_2017) # we are working with:
# asinh_imas_nfe_threshold (whether or not it's zero)
# zero_predictions_some_false
# zero_predictions_many_false
# Where these two ^ are "possible true zero", "possible false zero" or "observed fished"

point1_2017 <- point1_2017 %>%
  mutate(
    confusion_matrix_labels = case_when(
      zero_predictions_mod3_20percent == "possible false zero" & asinh_imas_nfe_threshold != 0 ~ "GFW model nonzero, IMAS nonzero",
      zero_predictions_mod3_20percent == "possible false zero" & asinh_imas_nfe_threshold == 0 ~ "GFW model nonzero, IMAS zero",
      zero_predictions_mod3_20percent == "possible true zero" & asinh_imas_nfe_threshold == 0 ~ "GFW model zero, IMAS zero",
      zero_predictions_mod3_20percent == "possible true zero" & asinh_imas_nfe_threshold != 0 ~ "GFW model zero, IMAS nonzero",
      zero_predictions_mod3_20percent == "observed fished" ~ "GFW data nonzero",
      TRUE ~ NA
    )
  )

head(point1_2017$confusion_matrix_labels)
class(point1_2017$confusion_matrix_labels)

point1_2017$confusion_matrix_labels <- as.factor(point1_2017$confusion_matrix_labels)
summary(point1_2017$confusion_matrix_labels)

### Confusion table map (3c)  ------------------------------------------------------------

# Create a zeros map for the legend
zeros_map <- ggplot() +
  xlim(-180, 180) +
  ylim(-90, 90) +
  
  # Ocean Map Layer
  geom_tile(
    data = subset(point1_ocean),
    aes(x = lon_id, y = lat_id, fill = factor(fill))
  ) +
  
  # Prediction Layer
  geom_tile(
    data = subset(point1_2017),
    aes(x = lon_id, y = lat_id, fill = factor(confusion_matrix_labels), color = factor(confusion_matrix_labels))
  ) +
  
  # Unified color & fill scale
  scale_fill_manual(
    name = "Comparing false zeros predictions with IMAS data",
    values = c("gray57", # NA color
               "gray38",      # GFW data nonzero
               "darkblue",    # False zero ✓
               "red",       # True zero ✓
               "orange",         # False zero ✗
               "white"       # True zero ✗
    ),
    labels = c("Model is missing predictor data", "GFW data is nonzero", "GFW model nonzero, IMAS nonzero", "GFW model nonzero, IMAS zero", "GFW model zero, IMAS nonzero", "GFW model zero, IMAS zero"),
    # labels = c("GFW data nonzero",      "GFW model nonzero, IMAS nonzero", "GFW model nonzero, IMAS zero",    "GFW model zero, IMAS nonzero", "GFW model zero, IMAS zero"),
    na.translate = FALSE,
    aesthetics = c("fill", "color")
  ) +
  
  scale_x_continuous(expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0)) +
  theme_void() +
  labs(x = "Longitude", y = "Latitude") +
  theme(
    panel.background = element_rect(fill = "#bfbfbf", color = "#bfbfbf"),
    legend.title.position = "bottom",
    legend.title.just = "center",
    legend.direction = "horizontal",
    legend.box = "vertical",
    legend.box.just = "center",
    plot.caption = element_text(size = 7, face = "italic"),
    legend.position = "bottom",
    legend.key = element_rect(color = "black", fill = NA)
    
  )

ggsave(paste0(figs, "/imas_gfw_zeros_comparison_map_legend.png"), zeros_map, width = 20, height = 11, units = "cm", bg = "white")

# Create a zeros map for just the map, no legend
zeros_map <- ggplot() +
  xlim(-180, 180) +
  ylim(-90, 90) +
  
  # Ocean Map Layer
  geom_tile(
    data = subset(point1_ocean),
    aes(x = lon_id, y = lat_id, fill = factor(fill))
  ) +
  
  # Prediction Layer
  geom_tile(
    data = subset(point1_2017),
    aes(x = lon_id, y = lat_id, fill = factor(confusion_matrix_labels), color = factor(confusion_matrix_labels))
  ) +
  
  # Unified color & fill scale
  scale_fill_manual(
    name = "Comparing false zeros predictions with IMAS data",
    values = c("gray57", # NA color
               "gray38",      # GFW data nonzero
               "darkblue",    # False zero ✓
               "red",       # True zero ✓
               "orange",         # False zero ✗
               "white"       # True zero ✗
    ),
    labels = c("Model is missing predictor data", "GFW data is nonzero", "GFW model nonzero, IMAS nonzero", "GFW model nonzero, IMAS zero", "GFW model zero, IMAS nonzero", "GFW model zero, IMAS zero"),
    # labels = c("GFW data nonzero",      "GFW model nonzero, IMAS nonzero", "GFW model nonzero, IMAS zero",    "GFW model zero, IMAS nonzero", "GFW model zero, IMAS zero"),
    na.translate = FALSE,
    aesthetics = c("fill", "color")
  ) +
  
  scale_x_continuous(expand = c(0,0)) +
  scale_y_continuous(expand = c(0,0)) +
  theme_void() +
  labs(x = "Longitude", y = "Latitude") +
  theme(
    panel.background = element_rect(fill = "#bfbfbf", colour = "#bfbfbf"),
    legend.title.position = "none",
    legend.position = "none"
  )

ggsave(paste0(figs, "/imas_gfw_zeros_comparison_map.png"), zeros_map, width = 16, height = 7.5, units = "cm", bg = "white")

# NFE Models ------------------------------------------------------------

## 1. Data set up ------------------------------------------------------------
# Make data with NAs for each model

point1_2017 <- point1_2017 %>% mutate(
  model1_data = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" # dark gray
    ~ asinh_kw_hours_norm,
    TRUE ~ NA
  ), # dark grey
  model2a_data = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" | # dark gray
      confusion_matrix_labels ==  "GFW model zero, IMAS zero" # white
    ~ asinh_kw_hours_norm,
    TRUE ~ NA
  ), # dark grey + white
  model2b_data = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" |  #dark gray
      confusion_matrix_labels ==  "GFW model zero, IMAS zero" |  # white
      confusion_matrix_labels == "GFW model zero, IMAS nonzero"  # orange
    ~ asinh_kw_hours_norm,
    TRUE ~ NA
  ), # This is dark gray + orange + white
  model2c_data = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" | #dark gray
      confusion_matrix_labels ==  "GFW model zero, IMAS zero" | #white
      confusion_matrix_labels == "GFW model nonzero, IMAS nonzero" |  #dark blue
      confusion_matrix_labels == "GFW model zero, IMAS nonzero" #orange
    ~ asinh_kw_hours_norm,
    TRUE ~ NA
  ) # This is all but red
)

## 2. Run the models ------------------------------------------------------------

set.seed(12345)

start.time <- Sys.time()

model1 <- bam(model1_data ~ s(Depth, bs = "tp",k=6) +
                s(sst_modis,  bs = "tp",k=6) +
                s(npp_standard, bs = "tp",k=6),
              family=gaussian(),
              method = "fREML",
              discrete = TRUE,  # use discretization for speed
              data = point1_2017)

save(model1, file = "Models/model1.rda")

summary(model1)

point1_2017$model1_fit_all <- predict.bam(model1, type="response", newdata=point1_2017)

end.time <- Sys.time()
time.taken <- end.time - start.time
time.taken

start.time <- Sys.time()

model2a <- bam(model2a_data ~ s(Depth, bs = "tp",k=6) +
                 s(sst_modis,  bs = "tp",k=6) +
                 s(npp_standard, bs = "tp",k=6),
               family=gaussian(),
               method = "fREML",
               discrete = TRUE,  # use discretization for speed
               data = point1_2017)

save(model2a, file = "Models/model2a.rda")

summary(model2a)

point1_2017$model2a_fit_all <- predict.bam(model2a, type="response", newdata=point1_2017)

end.time <- Sys.time()
time.taken <- end.time - start.time
time.taken


start.time <- Sys.time()

model2b <- bam(model2b_data ~ s(Depth, bs = "tp",k=6) +
                 s(sst_modis,  bs = "tp",k=6) +
                 s(npp_standard, bs = "tp",k=6),
               family=gaussian(),
               method = "fREML",
               discrete = TRUE,  # use discretization for speed
               data = point1_2017)

save(model2b, file = "Models/model2b.rda")

summary(model2b)

point1_2017$model2b_fit_all <- predict.bam(model2b, type="response", newdata=point1_2017)

end.time <- Sys.time()
time.taken <- end.time - start.time
time.taken

start.time <- Sys.time()

colnames(point1_2017)

model2c <- bam(model2c_data ~ s(Depth, bs = "tp",k=6) +
                 s(sst_modis,  bs = "tp",k=6) +
                 s(npp_standard, bs = "tp",k=6),
               family=gaussian(),
               method = "fREML",
               discrete = TRUE,  # use discretization for speed
               data = point1_2017)

save(model2c, file = "Models/model2c.rda")

summary(model2c)

point1_2017$model2c_fit_all <- predict.bam(model2c, type="response", newdata=point1_2017)

end.time <- Sys.time()
time.taken <- end.time - start.time
time.taken

## 3. Extrapolation cases ------------------------------------------------------------
# Make the predictions with the proper NAs and zeros for each case

summary(point1_2017$confusion_matrix_labels)

point1_2017 <- point1_2017 %>% mutate(
  case1a = case_when(
    confusion_matrix_labels ==  "GFW data nonzero"
    ~ model1_fit_all,
    confusion_matrix_labels ==  "GFW model zero, IMAS zero" |
      confusion_matrix_labels == "GFW model nonzero, IMAS nonzero" |
      confusion_matrix_labels == "GFW model nonzero, IMAS zero" |
      confusion_matrix_labels == "GFW model zero, IMAS nonzero"
    ~ 0,
    TRUE ~ NA
  ),
  case1b = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" |
      confusion_matrix_labels == "GFW model nonzero, IMAS nonzero"
    ~ model1_fit_all,
    confusion_matrix_labels ==  "GFW model zero, IMAS zero" |
      confusion_matrix_labels == "GFW model nonzero, IMAS zero" |
      confusion_matrix_labels == "GFW model zero, IMAS nonzero"
    ~ 0,
    TRUE ~ NA
  ),
  case1c = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" |
      confusion_matrix_labels == "GFW model nonzero, IMAS nonzero" |
      confusion_matrix_labels == "GFW model zero, IMAS nonzero"
    ~ model1_fit_all,
    confusion_matrix_labels ==  "GFW model zero, IMAS zero" |
      confusion_matrix_labels == "GFW model nonzero, IMAS zero"
    ~ 0,
    TRUE ~ NA
  ),
  case2a = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" |
      confusion_matrix_labels == "GFW model nonzero, IMAS nonzero" |
      confusion_matrix_labels == "GFW model zero, IMAS nonzero" |
      confusion_matrix_labels ==  "GFW model zero, IMAS zero"
    ~ model2a_fit_all,
    confusion_matrix_labels == "GFW model nonzero, IMAS zero"
    ~ 0,
    TRUE ~ NA
  ),
  case2b = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" |
      confusion_matrix_labels == "GFW model nonzero, IMAS nonzero" |
      confusion_matrix_labels == "GFW model zero, IMAS nonzero" |
      confusion_matrix_labels ==  "GFW model zero, IMAS zero"
    ~ model2b_fit_all,
    confusion_matrix_labels == "GFW model nonzero, IMAS zero"
    ~ 0,
    TRUE ~ NA
  ),
  case2c = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" |
      confusion_matrix_labels == "GFW model nonzero, IMAS nonzero" | 
      confusion_matrix_labels == "GFW model zero, IMAS nonzero" |
      confusion_matrix_labels ==  "GFW model zero, IMAS zero"
    ~ model2c_fit_all,
    confusion_matrix_labels == "GFW model nonzero, IMAS zero"
    ~ 0,
    TRUE ~ NA
  )
)
colnames(point1_2017)

# clear the memory-- we no longer need the models. 
rm(logitmod1, logitmod2, logitmod3, model1, model2a, model2b, model2c)
gc()

colnames(point1_2017)

# the lowest possible NFE is zero, cap predictions at zero (no negatives)

point1_2017 <- point1_2017 %>%
  mutate(
    across(
      c(
        case1a,
        case1b,
        case1c,
        case2a,
        case2b,
        case2c
      ),
      ~ pmax(., 0)
    )
  )

# NFE Figures  ------------------------------------------------------------

## Maps from figs 4 and 5 ---------

colnames(point1_2017)

columns_to_map <- c("asinh_kw_hours_norm", 
                    "case1a", "case1b", "case1c",
                    "case2a", "case2b", "case2c"
)

custom_palette <- colorRampPalette(c("white", "darkblue", "darkred", "yellow"))


for (col_name in columns_to_map){
  plot_map(
    data = point1_2017,
    column = col_name,
    title = NULL,
    file_name = paste0(col_name, "_map"),
    lims = c(0, 9),
    legend_position = "none"
  )
}

gc(full = TRUE)

## Histograms from figs 4 and 5 ---------

fig_4_hist <- plot_three_trunc_hist(point1_2017, observed_col = "asinh_kw_hours_norm", predicted1_col = "case1a", 
                                    predicted2_col = "case1b", binwidth = 0.25, 
                                    title = NULL, 
                                    subtitle_size = 6,  # Smaller subtitle
                                    title_size = 7,  # Smaller title
                                    hist_border_width = 0.2,
                                    x_label = "Nominal Fishing Effort, asinh(kW·h/km²)", 
                                    y_label = "Frequency (in thousands)", 
                                    observed_label = "GFW",
                                    predicted1_label = "Case 1a",
                                    predicted2_label = "Case 1b",
                                    colors = c("GFW" = "grey44", "Case 1a" = "orange3", "Case 1b" = "steelblue"),
                                    x_limits = c(-.15, 9),
                                    x_breaks = seq(-2, 9, by = 2),  # X-axis at 0, 2, 4, 6
                                    y_limits = c(-.06, 675), # was 550
                                    y_breaks = seq(0, 700, by = 100),
                                    show_legend = TRUE,
                                    legend_text_size = 5.5,
                                    legend_key_size = 0.3,
                                    legend_position = "bottom",
                                    annotations = TRUE,
                                    arrow_vertical_offset = -3,  
                                    arrow_size_multiplier = 1.1
) 

ggsave(paste0(figs, "/fig_4d_hist.png"), fig_4_hist, width = 6, height = 6.5, units = "cm")



fig_5_hist <- plot_three_trunc_hist(point1_2017, observed_col = "case1c", predicted1_col = "case2a", 
                                    predicted2_col = "case2c", binwidth = 0.25, 
                                    title = NULL, 
                                    subtitle_size = 6,  # Smaller subtitle
                                    title_size = 7,  # Smaller title
                                    hist_border_width = 0.2,
                                    x_label = "Nominal Fishing Effort, asinh(kW·h/km²)", 
                                    y_label = "Frequency (in thousands)", 
                                    observed_label = "Case 1c",
                                    predicted1_label = "Case 2a",
                                    predicted2_label = "Case 2c",
                                    colors = c("Case 1c" = "orange3", "Case 2a" = "#A6739B", "Case 2c" = "steelblue"),
                                    x_limits = c(-.15, 9),
                                    x_breaks = seq(-2, 9, by = 2),  # X-axis at 0, 2, 4, 6
                                    y_limits = c(-.06, 775), # was 550
                                    y_breaks = seq(0, 700, by = 100),
                                    show_legend = TRUE,
                                    legend_text_size = 5.5,
                                    legend_key_size = 0.3,
                                    legend_position = "bottom",
                                    annotations = TRUE,
                                    arrow_vertical_offset = -3,  
                                    arrow_size_multiplier = 1.1
) 

ggsave(paste0(figs, "/fig_5d_hist.png"), fig_5_hist, width = 6, height = 6.5, units = "cm")



# Metrics: Tables S3 and S4 ------------------------------------------------------------

## GFW (S3) ------------------------------------------------------------

# make a comparison column of only the positive GFW data

point1_2017 <- point1_2017 %>% mutate(
  asinh_kw_hours_norm_pos_only = case_when(
    confusion_matrix_labels ==  "GFW data nonzero"  #dark gray
    ~ asinh_kw_hours_norm,
    TRUE ~ NA
  )
)

model_cols <- c("case1a", "case2a", "case2b", 
                "case2c")

# Apply to all models
results_list <- lapply(model_cols, function(col) {
  compute_metrics(point1_2017$asinh_kw_hours_norm_pos_only, point1_2017[[col]])
})

# Convert to table
results_table <- do.call(rbind, results_list)
rownames(results_table) <- model_cols

results_table <- as.data.frame(results_table)

rownames(results_table) <- c(
  "Model 1",
  "Model 2a",
  "Model 2b",
  "Model 2c"
) 
# I'm writing model here rather than case because 
# the cases specify a particular extrapolation
# and here we're using only the positive GFW data
# for comparison.

# Keep two decimal places
results_table[] <- lapply(results_table, function(x) sprintf("%.2f", x))

colnames(results_table) <- c(
  "Mean, asinh(kW·h/km²)",
  "SD, asinh(kW·h/km²)",
  "RMSE, asinh(kW·h/km²)",
  "MAE, asinh(kW·h/km²)",
  "Bias, asinh(kW·h/km²)",
  "Percent Bias (%)",
  "Correlation (r)"
)

results_table
write.csv(results_table, "tables/table_S3.csv", row.names = TRUE)

## IMAS (S4) -----------------------------------------------------------

point1_2017 <- point1_2017 %>% mutate(
  asinh_imas_nfe_threshold_xred = case_when(
    confusion_matrix_labels ==  "GFW data nonzero" | #dark gray
      confusion_matrix_labels ==  "GFW model zero, IMAS zero" | #white
      confusion_matrix_labels == "GFW model nonzero, IMAS nonzero" |  #dark blue
      confusion_matrix_labels == "GFW model zero, IMAS nonzero" #orange
    ~ asinh_imas_nfe_threshold,
    TRUE ~ NA
  ) # This is all but red
)

# Vector of model prediction column names
model_cols <- c("case1a", "case1b", "case1c",
                "case2a", "case2b", "case2c")

# Apply to all models
results_list <- lapply(model_cols, function(col) {
  compute_metrics(point1_2017$asinh_imas_nfe_threshold_xred, point1_2017[[col]])
})

# Convert to table
results_table <- do.call(rbind, results_list)
rownames(results_table) <- model_cols

results_table <- as.data.frame(results_table)

results_table

rownames(results_table) <- c(
  "Case 1a",
  "Case 1b",
  "Case 1c",
  "Case 2a",
  "Case 2b",
  "Case 2c"
)

# keep two decimal places
results_table[] <- lapply(results_table, function(x) sprintf("%.2f", x))

colnames(results_table) <- c(
  "Mean, asinh(kW·h/km²)",
  "SD, asinh(kW·h/km²)",
  "RMSE, asinh(kW·h/km²)",
  "MAE, asinh(kW·h/km²)",
  "Bias, asinh(kW·h/km²)",
  "Percent Bias (%)",
  "Correlation (r)"
)

write.csv(results_table, "tables/table_S4.csv", row.names = TRUE)



# FAO regions comparison ----- 
## 1. Table S5 ----- 
# include case 1c and case 2a

# First, back transform the data and predictions out of the asinh transformation 
# in order to aggregate the data by the FAO regions. 
point1_2017$imas_nfe_threshold <- sinh(point1_2017$asinh_imas_nfe_threshold)
point1_2017$sinh_case1c <- sinh(point1_2017$case1c)
point1_2017$sinh_case2a <- sinh(point1_2017$case2a)

fishing_by_fao <- point1_2017 %>%
  # Group by FAO zone
  group_by(fao_zone) %>%
  # Calculate sum of fishing hours
  summarize(
    gfw_nfe = sum(kw_hours_norm, na.rm = TRUE),  # These calculations are simplifications-- here we assume grid cell size is equivalent.  To be more precise, change units from kW·h/km² to kW·h by multiplying by grid cell size before summing.
    imas_nfe = sum(imas_nfe_threshold, na.rm = TRUE), 
    model1c_nfe = sum(sinh_case1c, na.rm = TRUE),
    model2a_nfe = sum(sinh_case2a, na.rm = TRUE),
    IMAS_nonzero = sum(confusion_matrix_labels == "GFW model zero, IMAS nonzero" | 
                         confusion_matrix_labels == "GFW model nonzero, IMAS nonzero", na.rm = TRUE), # blue and orange. 
    # ^ This is the count of cells that IMAS say are non-zero but GFW has as zero. 
    grid_cell_area = sum(cell_area),
    num_cells = n(),
    .groups = "drop"
  ) %>%
  # Sort by FAO zone
  arrange(fao_zone)

# Add area data to the FAO regions.
# area data is from this site: https://openknowledge.fao.org/server/api/core/bitstreams/e5dfa032-e275-47ef-bb80-b80a82ef2868/content
# 48 and 58 are out of order on this list in the link.  Rearranged in my data input. 
# This is in km^2 
fishing_by_fao <- fishing_by_fao %>%
  mutate(fao_area = c(9300000, 6300000, 14400000, 14500000, 14100000, 3000000, 17500000, 18300000, 
                      11800000, 
                      29300000, 31100000, 
                      12700000, 
                      21500000, 7600000, 33300000, 48100000, 27700000, 30800000,
                      9600000)) 

# View the results
print(fishing_by_fao)

# Add production to the data frame
# XXX are missing (So I inputed NAs)
# Units are million tonnes, live weight (from table 4)
# Data is from this site: https://openknowledge.fao.org/server/api/core/bitstreams/9df19f53-b931-4d04-acd3-58a71c6b1a5b/content/sofia/2022/capture-fisheries-production.html
fishing_by_fao <- fishing_by_fao %>%
  mutate(production_2017 = c(NA, 1.75, 9.35, 1.46, 5.38, 1.35, 1.90, 1.70,
                             NA,
                             5.45, 7.10, 
                             NA,
                             20.26, 3.40, 12.76, 1.74, 0.47, 7.21, 
                             NA)) 

at <- "Atlantic Ocean and adjacent seas"
ind <- "Indian Ocean"
pa <- "Pacific Ocean"
so <- "Southern Ocean"
an <- "Antarctic"

fishing_by_fao <- fishing_by_fao %>%
  mutate(region = c(at, at, at, at, at, at, at, at,
                    so,
                    ind, ind, 
                    so,
                    pa, pa, pa, pa, pa, pa, 
                    so)) 

colnames(fishing_by_fao)

# Divide by the area of the FAO zone to get normalize NFE per FAO zone
fishing_by_fao <- fishing_by_fao %>%
  mutate(normalized_gfw_nfe = gfw_nfe / grid_cell_area,
         normalized_imas_nfe = imas_nfe / grid_cell_area,
         normalized_model1c_nfe = model1c_nfe / grid_cell_area,
         normalized_model2a_nfe = model2a_nfe / grid_cell_area)

print(fishing_by_fao)

# Normalize FAO production by dividing by the area.
# new units are tonnes/km^2 (I'm multiplying by a million because original FAO units were million tonnes, now our units are just tonnes.)
fishing_by_fao <- fishing_by_fao %>%
  mutate(normalized_production_2017 = production_2017 * 1000000 / grid_cell_area) 

colnames(fishing_by_fao)

# Now multiply by 1000 to convert from kw to Watts -- these numbers will be more reasonable.
fishing_by_fao <- fishing_by_fao %>%
  mutate(normalized_production_2017_kg  = 1000 * normalized_production_2017, 
         normalized_gfw_nfe_w = 1000 * normalized_gfw_nfe,
         normalized_imas_nfe_w = 1000 * normalized_imas_nfe,
         normalized_model2a_nfe_w = 1000 * normalized_model2a_nfe,  
         normalized_model1c_nfe_w = 1000 * normalized_model1c_nfe,  
         asinh_normalized_production_2017 = asinh(normalized_production_2017_kg),
         asinh_normalized_gfw_nfe_w = asinh(normalized_gfw_nfe_w),
         asinh_normalized_imas_nfe_w = asinh(normalized_imas_nfe_w),
         asinh_normalized_model1c_nfe_w = asinh(normalized_model1c_nfe_w),
         asinh_normalized_model2a_nfe_w = asinh(normalized_model2a_nfe_w),
  ) 

fishing_by_fao <- fishing_by_fao %>%
  mutate(percent_IMAS_nonzero = IMAS_nonzero / num_cells, # this is percent imas nonzero for GFW zero
  )

# This will be needed for the table below.
fishing_by_fao <- fishing_by_fao %>%
  mutate(
    fao_area_thousands = fao_area / 1000,
    grid_cell_area_thousands = grid_cell_area / 1000
  )

# Now create the table 
fishing_table <- fishing_by_fao %>%
  # Select only the columns you need
  select(fao_zone, region, grid_cell_area, percent_IMAS_nonzero,
         asinh_normalized_production_2017, asinh_normalized_gfw_nfe_w,
         asinh_normalized_imas_nfe_w, asinh_normalized_model1c_nfe_w,
         asinh_normalized_model2a_nfe_w) %>%
  # Round numeric columns for cleaner display
  mutate(
    asinh_normalized_production_2017 = round(asinh_normalized_production_2017, 2),
    asinh_normalized_gfw_nfe_w = round(asinh_normalized_gfw_nfe_w, 2),
    grid_cell_area = round(grid_cell_area, 0),
    asinh_normalized_imas_nfe_w = round(asinh_normalized_imas_nfe_w, 2),
    asinh_normalized_model1c_nfe_w = round(asinh_normalized_model1c_nfe_w, 2),
    asinh_normalized_model2a_nfe_w = round(asinh_normalized_model2a_nfe_w, 2),
    percent_IMAS_nonzero = round(percent_IMAS_nonzero, 2)
  ) %>%
  # Create the gt table
  gt() %>%
  # Add a title and subtitle
  tab_header(
    title = "2017 Nominal Fishing Effort and Production in FAO Fishing Zones"
  ) %>%
  # Format the columns with proper labels and number formatting
  cols_label(
    fao_zone = html("FAO<br>Zone"),
    asinh_normalized_production_2017 = html("FAO production,<br>asinh(kg/km²)"),
    grid_cell_area = html("Area,<br>(km²)"),
    percent_IMAS_nonzero = html("Proportion of false zero + fuzzy zero"),
    asinh_normalized_gfw_nfe_w = html("GFW NFE,<br>asinh(W·h/km²)"), 
    asinh_normalized_imas_nfe_w = html("IMAS NFE,<br>asinh(W·h/km²)"),
    asinh_normalized_model1c_nfe_w = html("case 1c NFE, asinh(W·h/km²)"),
    asinh_normalized_model2a_nfe_w = html("case 2a NFE, asinh(W·h/km²)")
  ) %>%
  tab_style(
    style = list(
      cell_text(align = "right")
    ),
    locations = cells_column_labels(everything())
  ) %>%
  # Hide the region column since it's in the row groups
  cols_hide(columns = c(region)) %>%
  # Format numeric columns
  fmt_number(
    columns = c(asinh_normalized_production_2017, percent_IMAS_nonzero, asinh_normalized_gfw_nfe_w,
                asinh_normalized_imas_nfe_w, asinh_normalized_model1c_nfe_w, asinh_normalized_model2a_nfe_w),
    decimals = 2,
    use_seps = TRUE
  ) %>%
  fmt_number(
    columns = grid_cell_area,
    decimals = 0,
    use_seps = TRUE
  )%>%
  # Add styling for the table
  tab_options(
    heading.title.font.size = 18,  # Increased title size
    column_labels.font.weight = "bold",
    table.border.top.width = px(3),
    table.border.bottom.width = px(3),
    column_labels.border.bottom.width = px(2),
    column_labels.border.bottom.color = "black",
    table_body.hlines.color = "gray90"
  ) %>%
  # Group rows by region in the specific order requested
  tab_row_group(
    label = "Atlantic Ocean and adjacent seas",
    rows = region == "Atlantic Ocean and adjacent seas"
  ) %>%
  tab_row_group(
    label = "Indian Ocean",
    rows = region == "Indian Ocean"
  ) %>%
  tab_row_group(
    label = "Pacific Ocean",
    rows = region == "Pacific Ocean"
  ) %>%
  tab_row_group(
    label = "Southern Ocean",
    rows = region == "Southern Ocean"
  ) %>%
  # Reorder the row groups
  row_group_order(
    groups = c(
      "Atlantic Ocean and adjacent seas",
      "Indian Ocean",
      "Pacific Ocean",
      "Southern Ocean"
    )
  ) %>%
  # Add a grand summary row
  grand_summary_rows(
    columns = c(asinh_normalized_production_2017, asinh_normalized_gfw_nfe_w,
                asinh_normalized_imas_nfe_w, asinh_normalized_model1c_nfe_w, asinh_normalized_model2a_nfe_w),
    fns = list(
      "Grand Total" = ~sum(., na.rm = TRUE)
    ),
    formatter = fmt_number,
    decimals = 2
  )

# Save the table
gtsave(fishing_table, filename = paste0("tables/table_S5.png"))

## now saving as a .csv 

colnames(fishing_by_fao)

fishing_csv <- fishing_by_fao %>%
  select(
    fao_zone,
    region,
    grid_cell_area,
    percent_IMAS_nonzero,
    asinh_normalized_production_2017,
    asinh_normalized_gfw_nfe_w,
    asinh_normalized_imas_nfe_w,
    asinh_normalized_model1c_nfe_w,
    asinh_normalized_model2a_nfe_w
  ) %>%
  mutate(
    `FAO Zone` = fao_zone,
    `FAO production, asinh(kg/km²)` =
      round(asinh_normalized_production_2017, 2),
    `Area, (km²)` =
      round(grid_cell_area, 0),
    `Proportion of false zero + fuzzy zero` =
      round(percent_IMAS_nonzero, 2),
    `GFW NFE, asinh(W·h/km²)` =
      round(asinh_normalized_gfw_nfe_w, 2),
    `IMAS NFE, asinh(W·h/km²)` =
      round(asinh_normalized_imas_nfe_w, 2),
    `case 1c NFE, asinh(W·h/km²)` =
      round(asinh_normalized_model1c_nfe_w, 2),
    `case 2a NFE, asinh(W·h/km²)` =
      round(asinh_normalized_model2a_nfe_w, 2)
  ) %>%
  select(
    Region = region,
    `FAO Zone`,
    `Area, (km²)`,
    `Proportion of false zero + fuzzy zero`,
    `FAO production, asinh(kg/km²)`,
    `GFW NFE, asinh(W·h/km²)`,
    `IMAS NFE, asinh(W·h/km²)`,
    `case 1c NFE, asinh(W·h/km²)`,
    `case 2a NFE, asinh(W·h/km²)`
  )

grand_total <- fishing_csv %>%
  summarise(
    Region = "Grand Total",
    `FAO Zone` = NA_real_,
    `Area, (km²)` = NA,
    `Proportion of false zero + fuzzy zero` = NA,
    `FAO production, asinh(kg/km²)` =
      round(sum(`FAO production, asinh(kg/km²)`, na.rm = TRUE), 2),
    `GFW NFE, asinh(W·h/km²)` =
      round(sum(`GFW NFE, asinh(W·h/km²)`, na.rm = TRUE), 2),
    `IMAS NFE, asinh(W·h/km²)` =
      round(sum(`IMAS NFE, asinh(W·h/km²)`, na.rm = TRUE), 2),
    `case 1c NFE, asinh(W·h/km²)` =
      round(sum(`case 1c NFE, asinh(W·h/km²)`, na.rm = TRUE), 2),
    `case 2a NFE, asinh(W·h/km²)` =
      round(sum(`case 2a NFE, asinh(W·h/km²)`, na.rm = TRUE), 2)
  )

fishing_csv <- bind_rows(fishing_csv, grand_total)

# Make only the Grand Total row's NAs blank
fishing_csv <- fishing_csv %>%
  mutate(
    across(
      everything(),
      ~ ifelse(
        Region == "Grand Total" & is.na(.),
        "",
        as.character(.)
      )
    )
  )


fishing_csv <- fishing_csv %>%
  mutate(
    Region = factor(
      Region,
      levels = c(
        "Atlantic Ocean and adjacent seas",
        "Indian Ocean",
        "Pacific Ocean",
        "Southern Ocean",
        "Grand Total"
      )
    )
  ) %>%
  arrange(Region, `FAO Zone`)

# Save CSV, writing all remaining NAs as "NA"
write_csv(
  fishing_csv,
  "tables/table_S5.csv",
  na = "NA"
)

## 2. Figure 7  ------------------------------------------------------------
colnames(fishing_by_fao)

fishing_long <- fishing_by_fao %>%
  pivot_longer(
    cols = c(asinh_normalized_gfw_nfe_w,
             asinh_normalized_imas_nfe_w,
             asinh_normalized_model2a_nfe_w,
             asinh_normalized_model1c_nfe_w),
    names_to = "effort_source",
    values_to = "effort_value"
  ) %>%
  mutate(
    effort_source = recode(
      effort_source,
      asinh_normalized_gfw_nfe_w = "GFW",
      asinh_normalized_imas_nfe_w = "IMAS",
      asinh_normalized_model1c_nfe_w = "Case 1c",
      asinh_normalized_model2a_nfe_w = "Case 2a"
    )
  )

fishing_by_fao %>%
  select(production_2017, percent_IMAS_nonzero)

colnames(fishing_by_fao)

fishing_by_fao %>%
  select(fao_zone)

colnames(fishing_long)

print(n=80,
      fishing_long %>% select(
        fao_zone, effort_source, effort_value
      )
)

### no legend ------

combined_plot <- ggplot(
  fishing_long,
  aes(
    x = asinh_normalized_production_2017,
    y = effort_value
  )
) +
  geom_point(
    data = subset(fishing_long, effort_source == "GFW"),
    aes(fill = percent_IMAS_nonzero),
    shape = 21,              # circle (supports fill)
    color = "black",
    size = 2,
    alpha = 0.8,
    stroke = 0.5
  ) +
  
  geom_point(
    data = subset(fishing_long, effort_source == "IMAS"),
    shape = 0,              # open square, was 15 for a filled square
    color = "black",
    size = 2,
    alpha = 0.8
  ) + 
  
  geom_point(
    data = subset(fishing_long, effort_source == "Case 1c"),
    shape = 17,              # triangle
    color = "black",
    size = 2,
    alpha = 1 # originally .8
  ) +
  
  geom_point(
    data = subset(fishing_long, effort_source == "Case 2a"),
    shape = 17,              # triangle
    color = "gray50",
    size = 2,
    alpha = 0.7
  ) +
  
  # All labels except 71
  geom_text(
    data = subset(
      fishing_long,
      effort_source == "GFW" & fao_zone != "71" & fao_zone != "34" & fao_zone != "47"
    ),
    aes(
      x = asinh_normalized_production_2017 + 0.10,
      y = effort_value + 0.035,
      label = fao_zone
    ),
    size = 3,
    alpha = 0.8
  ) +
  
  # Label 71, nudged downward to avoid the overlap
  geom_text(
    data = subset(
      fishing_long,
      effort_source == "GFW" & fao_zone == "71"
    ),
    aes(
      x = asinh_normalized_production_2017 + 0.10,
      y = effort_value + 0.035,
      label = fao_zone
    ),
    nudge_y = - 0.07,
    size = 3,
    alpha = 0.8
  ) + 
  
  # Label 34, nudged upward to avoid the overlap
  geom_text(
    data = subset(
      fishing_long,
      effort_source == "GFW" & fao_zone == "34"
    ),
    aes(
      x = asinh_normalized_production_2017 + 0.10,
      y = effort_value + 0.035,
      label = fao_zone
    ),
    nudge_y = 0.03,
    size = 3,
    alpha = 0.8
  ) + 
  
  
  # Label 47, nudged left to avoid the overlap
  geom_text(
    data = subset(
      fishing_long,
      effort_source == "GFW" & fao_zone == "47"
    ),
    aes(
      x = asinh_normalized_production_2017 + 0.10,
      y = effort_value + 0.035,
      label = fao_zone
    ),
    nudge_x = -.19,
    size = 3,
    alpha = 0.8
  ) + 
  
  labs(
    # title = "2017 Production and Fishing Effort Comparison by FAO regions",
    x = "asinh normalized FAO production, asinh(kg/km²)",
    y = "asinh nfe, asinh(W·h/km²)",
    fill = "Proportion of false zero (blue) + fuzzy zero (orange)",
    color = "Nominal fishing effort data source"
  ) +
  
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "white"),
    plot.background = element_rect(fill = "white"),
    # panel.grid.major = element_line(color = "gray80", size = 0.5),
    # panel.grid.minor = element_line(color = "gray90", size = 0.3),
    legend.position = "bottom"
  ) +
  
  # Gradient only applies to GFW fill
  scale_fill_gradientn(
    # colors = colorRampPalette(c("darkred", "brown3", "yellow"))(100),
    colors = colorRampPalette(c("darkred", "yellow"))(100),
    limits = c(0.35, 0.81)
  ) +
  coord_cartesian(ylim = c(4, 10)) +
  # coord_cartesian(ylim = c(0, 20)) +
  scale_y_continuous(breaks = seq(2, 10, by = 2))

combined_plot <- combined_plot +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA),
    
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid       = element_blank(),
    
    panel.border = element_blank(),
    
    axis.line = element_line(color = "black", linewidth = 0.4),
    
    legend.position = "bottom"
  )

ggsave(
  file.path(figs, "fig_7.png"), 
  combined_plot,
  width = 16,
  height = 12,
  units = "cm",
  dpi = 300
)

### legend ------

# Combine the legend produced here with the no-legend plot from above.

# The following code is to get a legend that includes the four symbols 
# for the four things being plotted (GFW, IMAS, and the two models)
# rather than having a legend that gives the proportion of false and
# fuzzy zeros.

combined_plot <- ggplot(
  fishing_long,
  aes(
    x = asinh_normalized_production_2017,
    y = effort_value
  )
) +
  geom_point(
    data = subset(fishing_long, effort_source == "GFW"),
    aes(
      fill = percent_IMAS_nonzero,
      shape = "GFW"
    ),
    color = "black",
    size = 2,
    alpha = 0.8,
    stroke = 0.5
  ) +
  geom_point(
    data = subset(fishing_long, effort_source == "IMAS"),
    aes(shape = "IMAS"),
    color = "black",
    size = 2,
    alpha = 0.8
  ) +
  geom_point(
    data = subset(fishing_long, effort_source == "Case 1c"),
    aes(shape = "Case 1c"),
    color = "black",
    size = 2,
    alpha = 1
  ) +
  geom_point(
    data = subset(fishing_long, effort_source == "Case 2a"),
    aes(shape = "Case 2a"),
    color = "gray50",
    size = 2,
    alpha = 0.7
  )

combined_plot <- combined_plot +
  scale_shape_manual(
    name = NULL,
    values = c(
      "GFW" = 21,
      "IMAS" = 0,
      "Case 1c" = 17,
      "Case 2a" = 17
    ),
    breaks = c("GFW", "IMAS", "Case 1c", "Case 2a")   # controls order
  ) +
  guides(
    shape = guide_legend(
      override.aes = list(
        fill = c("orange", "black", "black", "gray50"),
        color = c("black", "black", "black", "gray50"),
        size = 4,
        alpha = c(0.8, 0.8, 1, 0.7)
      )
    )
  )

combined_plot <- combined_plot +
  theme(
    legend.position = c(0.02, 0.98),   # inside plot (top-left)
    legend.justification = c(0, 1),
    
    legend.background = element_rect(
      fill = "white",
      color = "black",   # border around legend
      linewidth = 0.6
    ),
    
    legend.key = element_rect(fill = "white", color = NA),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

# Use just the legend. 
ggsave(
  file.path(figs, "fig_7_legend.png"),
  combined_plot,
  width = 16,
  height = 12,
  units = "cm",
  dpi = 300
)