# Setup ------------------------------------------------------------

## Packages ------------------------------------------------------------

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
                       "fields"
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

## Set up folders------------------------------------------------------------

folders <- c("figures", "tables", "predictions", "models")

for (folder in folders) {
  dir.create(here::here(folder), showWarnings = FALSE)
}

## Load functions ------------------------------------------------------------

source("R/functions.R")
set.seed(1234)

## Paths------------------------------------------------------------

# Set path to location for figures
figs <- "Figures"

# Read and format data ------------------------------------------------------------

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

## Figure 1 (predictor maps) ---------

### Just the maps ---------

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

### Maps with legends ---------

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

shapefile_data <- st_read("data/fao/World_Fao_Zones.shp")

point1_ocean <- read.csv("data/point1_ocean.csv")

## try uncommenting out these if it doesn't work

# st_crs(point1_2017)
# st_crs(shapefile_data)
# 
# st_bbox(shapefile_data)
# 
# st_coordinates(shapefile_data)[1:10, ]

colnames(point1_2017)
summary(point1_2017$EEZ_J_highseas)
# make is_inside_eez column (then delete it? or just keep it?)
## Something like: if point1_2017$EEZ_J_highseas == "high_seas" then 0, otherwise 1. Or maybe 1 and 0? 
# point1_2017$is_inside_eez = 0 for point1_2017$EEZ_J_highseas == "high_seas", else 1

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

## Figure 2 (IMAS and GFW NFE at 0.5*) ------------------------------------------------------------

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

point1_2017$PredictedFished_2 <- logitmod2$fitted.values
point1_2017$PredictedFished_3 <- logitmod3$fitted.values

## Figure 3 a, b and d ------------------------------------------------------------
### 3a and 3b  ------------------------------------------------------------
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


### 3d  ------------------------------------------------------------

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

## Confusion table ------------------------------------------------------------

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

### 3c  ------------------------------------------------------------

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

# Nominal Fishing Effort Models ------------------------------------------------------------

## 1. Make data with NAs for each model ------------------------------------------------------------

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

## 2. Run the nfe models ------------------------------------------------------------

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

## 3. Make the predictions with the proper NAs and zeros for each case ------------------------------------------------------------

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

## Figures 4 and 5 ------------------------------------------------------------

### Maps from figs 4 and 5 ---------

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