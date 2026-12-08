# Data processing functions -----------------


# Function to take inverse hyperbolic sine   
asinh <- function(x) {
  y <- log(x + sqrt(x ^ 2 + 1))
  return(y)
}

# Functions to calculate R2, MAE and RMSE 
rmse <- function(obs, pred) {
  sqrt(mean((pred - obs)^2, na.rm = TRUE))
}
mae  <- function(obs, pred) {
  mean(abs(pred - obs), na.rm = TRUE)
}

bias <- function(obs, pred) {
  mean(pred - obs, na.rm = TRUE)
}


# Helper function
calc_percent_bias <- function(observed, predicted, na.rm = TRUE) {
  if (length(observed) != length(predicted)) {
    stop("Observed and predicted vectors must be the same length.")
  }
  
  if (na.rm) {
    valid <- !is.na(observed) & !is.na(predicted)
    observed <- observed[valid]
    predicted <- predicted[valid]
  }
  
  sum_obs <- sum(observed)
  if (sum_obs == 0) {
    warning("Cannot compute percent bias: sum of observed values is zero.")
    return(NA)
  }
  return((sum(predicted - observed) / sum_obs) * 100)
}

compute_metrics <- function(obs, pred) {
  c(
    mean = mean(pred, na.rm = TRUE),
    sd = sd(pred, na.rm = TRUE), 
    RMSE = rmse(obs, pred),
    MAE = mae(obs, pred),
    bias = bias(obs, pred),
    percent_bias = calc_percent_bias(obs, pred),
    r  = cor(obs, pred, use = "complete.obs")
  )
}

# Plotting functions -----------------

## Maps  ------------------------------------------------------------

custom_palette <- colorRampPalette(c("white", "darkblue", "darkred", "yellow"))

plot_map <- function(data, column, title, file_name, 
                     lims = c(0, 9),
                     legend_breaks = NULL,
                     legend_position = "bottom") {
  
  if (!exists("point1_ocean")) {
    point1_ocean <- read.csv("new_data/point1_ocean.csv")
  }
  
  # Set up color scale with optional custom breaks
  if(is.null(legend_breaks)) {
    color_scale <- scale_color_gradientn(
      colors = custom_palette(100), 
      name = title,
      limits = lims,
      oob = scales::squish, , 
      guide = guide_colorbar(barwidth = 10, 
                             frame.colour = "black",  # Add black border
                             frame.linewidth = 0.25),  # Thin line width
      na.value = "gray57"
    )
  } else {
    color_scale <- scale_color_gradientn(
      colors = custom_palette(100), 
      name = title,
      limits = lims,
      breaks = legend_breaks,
      oob = scales::squish, 
      guide = guide_colorbar(barwidth = 10, 
                             frame.colour = "black",  # Add black border
                             frame.linewidth = 0.25),  # Thin line width      na.value = "gray57"
    )
  }
  
  p <- ggplot() +
    # Ocean Map Layer 
    geom_tile(data=subset(point1_ocean), aes(x=lon_id, y=lat_id, fill=factor(fill))) +  
    scale_fill_manual("fill", values = "gray57") +  
    
    # Fishing Effort Map Layer
    geom_tile(data = data, aes(x = lon_id, y = lat_id, color = .data[[column]]), na.rm = FALSE) +
    color_scale +  
    
    # Coordinate system settings
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0)) +
    
    # Theme settings
    theme_void() +
    labs(x = "Longitude", y = "Latitude") +
    theme(
      panel.background = element_rect(fill = "#bfbfbf", colour = "#bfbfbf"),  # background color
      legend.title.align = 0.5,
      legend.title.position = "top",
      legend.direction = "horizontal",
      legend.box.just = "center",
      plot.caption = element_text(size = 7, face = "italic"),
      legend.position = legend_position) +
    guides(fill = "none")  # Remove year legend
  
  if(legend_position == "none"){
    ggsave(paste0(figs, "/", file_name, ".png"), p, width = 16, height = 7.5, units = "cm", 
           bg = "white")
  } else {
    ggsave(paste0(figs, "/", file_name, ".png"), p, width = 20, height = 11, units = "cm", 
           bg = "white")
  }
  
  rm(p)
}

custom_palette_2 <- colorRampPalette(c("white", "darkblue"))

plot_logit_map <- function(data, column, title, file_name) {
  
  if (!exists("point1_ocean")) {
    point1_ocean <- read.csv("new_data/point1_ocean.csv")
  }
  
  p <- ggplot() +
    # Ocean Map Layer 
    geom_tile(data=subset(point1_ocean), aes(x=lon_id, y=lat_id, fill=factor(fill))) +  
    scale_fill_manual("fill", values = "gray57") +  
    
    # Fishing Effort Map Layer
    geom_tile(data = data, aes(x = lon_id, y = lat_id, color = .data[[column]]), na.rm = FALSE) +
    scale_color_gradientn(colors = custom_palette_2(100), 
                          name = title,
                          limits = c(0, 1),
                          breaks = seq(0, 1, by = 0.2),
                          oob = scales::squish, 
                          guide = guide_colorbar(barwidth = 10), 
                          na.value = "gray57") +  
    
    # Coordinate system settings
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0)) +
    
    # Theme settings
    theme_void() +
    labs(x = "Longitude", y = "Latitude") +
    theme(
      panel.background = element_rect(fill = "#bfbfbf", colour = "#bfbfbf"),  # background color
      legend.title.align = 0.5,
      legend.title.position = "top",
      legend.direction = "horizontal",
      legend.box.just = "center",
      plot.caption = element_text(size = 7, face = "italic"),
      legend.position = "bottom") +
    guides(fill = "none")  # Remove year legend
  
  ggsave(paste0(figs, "/", file_name, ".png"), p, width = 20, height = 11, units = "cm", 
         bg = "white")
  
  rm(p)
}

plot_map_point5 <- function(data, column, title, file_name, 
                            lims = c(asinh_total_fishing_q[1], asinh_total_fishing_q[2]),
                            legend_breaks = NULL, legend_position = "bottom") {
  
  if (!exists("point1_ocean")) {
    point1_ocean <- read.csv("new_data/point1_ocean.csv")
  }
  
  # Set up fill scale with optional custom breaks
  if(is.null(legend_breaks)) {
    fill_scale <- scale_fill_gradientn(
      colors = custom_palette(100), 
      name = title,
      limits = lims,
      oob = scales::squish, 
      guide = guide_colorbar(barwidth = 10, 
                             frame.colour = "black",  # Add black border
                             frame.linewidth = 0.25),  # Thin line width
      na.value = "gray57"
    )
  } else {
    fill_scale <- scale_fill_gradientn(
      colors = custom_palette(100), 
      name = title,
      limits = lims,
      breaks = legend_breaks,
      oob = scales::squish, 
      guide = guide_colorbar(barwidth = 10, 
                             frame.colour = "black",  # Add black border
                             frame.linewidth = 0.25),  # Thin line width
      na.value = "gray57"
    )
  }
  
  p <- ggplot() +
    # Ocean Map Layer (using alpha aesthetic to avoid conflict)
    geom_tile(data=subset(point1_ocean), aes(x=lon_id, y=lat_id, alpha=factor(fill)), fill = "gray57") +  
    scale_alpha_manual("fill", values = 1) +  
    
    # Fishing Effort Map Layer (using fill aesthetic for interior color)
    geom_tile(data = data, aes(x = lon_id, y = lat_id, fill = .data[[column]]), 
              width = .5, height = .5, na.rm = FALSE) +
    scale_fill_gradientn(
      colors = custom_palette(100), 
      name = title,
      limits = lims,
      breaks = if(is.null(legend_breaks)) waiver() else legend_breaks,
      oob = scales::squish, 
      guide = guide_colorbar(barwidth = 10, 
                             frame.colour = "black",
                             frame.linewidth = 0.25),
      na.value = "gray57"
    ) +  
    
    
    # Coordinate system settings
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0)) +
    
    # Theme settings
    theme_void() +
    labs(x = "Longitude", y = "Latitude") +
    theme(
      panel.background = element_rect(fill = "#bfbfbf", colour = "#bfbfbf"),  # background color
      legend.title.align = 0.5,
      legend.title.position = "top",
      legend.direction = "horizontal",
      legend.box.just = "center",
      plot.caption = element_text(size = 7, face = "italic"),
      legend.position = legend_position) +
    guides(alpha = "none")  # Remove year legend
  
  if(legend_position == "none"){
    # Save the plot
    ggsave(paste0(figs, "/", file_name, ".png"), p, width = 16, height = 7.5, units = "cm", 
           bg = "white")
  } else {
    ggsave(paste0(figs, "/", file_name, ".png"), p, width = 20, height = 11, units = "cm", 
           bg = "white")
  }
  
  rm(p)
}

## Histograms  ------------------------------------------------------------

# Function to get bin height for a given x position (to be used within histogram functions)
get_bin_height <- function(hist_data, x_pos) {
  idx <- which.min(abs(hist_data$x - x_pos))
  if (length(idx) == 0) return(0)
  return(hist_data$y[idx])
}

# function to handle single or dual truncated histograms
plot_trunc_hist <- function(data, observed_col, predicted_col = NULL, binwidth = 0.2,
                            title = NULL,
                            title_size = 14,
                            subtitle_size = 8,
                            hist_border_width = 0.3,
                            x_label = "asinh(hrs/km^2)",
                            y_label = "Frequency (in thousands)",
                            colors = c("Observed" = "#A6739B", "Predicted" = "steelblue"),
                            observed_label = "Observed",
                            predicted_label = "Predicted",
                            x_limits = c(-0.2, 6),
                            y_limits = c(-30, 800),
                            x_breaks = NULL,
                            y_breaks = NULL,
                            show_legend = TRUE,
                            legend_text_size = 8,
                            legend_title_size = 9,
                            legend_key_size = 0.4,
                            legend_position = "right",
                            annotations = TRUE,
                            arrow_vertical_offset = 0,
                            arrow_horizontal_offset = 0,  # Positive moves right, negative left
                            arrow_size_multiplier = 1,
                            dashed_line = NULL,  
                            line_size = 0.45,
                            line_extend = 1.1
) {
  
  # Determine if we're plotting single or dual histograms
  single_histogram <- is.null(predicted_col)
  
  # Use updated color labels
  if (single_histogram) {
    fill_colors <- setNames(colors[1], observed_label)
  } else {
    fill_colors <- setNames(colors, c(observed_label, predicted_label))
  }
  
  p <- ggplot() +
    # Observed data histogram (always present)
    geom_histogram(data = data, aes(x = .data[[observed_col]], y = after_stat(count/1000), fill = observed_label),
                   binwidth = binwidth, boundary = -.000001, color = "black", linewidth = hist_border_width, 
                   # alpha = 1)
                   alpha = 0.65)
  
  # Add predicted histogram only if predicted_col is provided
  if (!single_histogram) {
    p <- p +
      geom_histogram(data = data, aes(x = .data[[predicted_col]], y = after_stat(count/1000), fill = predicted_label),
                     binwidth = binwidth, boundary = -.000001, color = "black", linewidth = hist_border_width, 
                     # alpha = 1)
                     alpha = 0.5)
  }
  
  # Add labels and theme
  p <- p +
    labs(title = title, x = x_label, y = y_label, fill = "") +
    scale_x_continuous(limits = x_limits, breaks = x_breaks, expand = c(0, 0)) +
    scale_y_continuous(limits = y_limits, breaks = y_breaks, expand = c(0, 0), oob = scales::squish) +
    scale_fill_manual(values = fill_colors) +
    theme_minimal() +
    theme(panel.background = element_rect(fill = "white"),
          plot.background = element_rect(fill = "white", color = NA),
          plot.title = element_text(size = title_size),
          panel.grid.major = element_line(color = "gray80", size = 0.5),
          panel.grid.minor = element_line(color = "gray90", size = 0.3),
          axis.title = element_text(size = subtitle_size),
          axis.text = element_text(color = "black"),
          # legend.title = element_text(size = legend_title_size),
          legend.title = element_blank(),
          legend.text = element_text(size = legend_text_size),
          legend.key.size = unit(legend_key_size, "cm"),
          legend.position = legend_position,
          legend.margin = margin(0, 0, 0, 0),
          panel.border = element_rect(color = "gray70", fill = NA, size = 0.5),
          plot.margin = margin(5, 5, 5, 5, "mm"))
  
  # Hide legend if requested or if single histogram and legend would be redundant
  if (!show_legend || (single_histogram && show_legend == "auto")) {
    p <- p + theme(legend.position = "none")
  }
  
  # Add dashed vertical line capped at tallest bin (observed + predicted)
  if (!is.null(dashed_line)) {
    built_plot <- ggplot_build(p)
    
    # Extract histogram data
    hist_data_observed <- built_plot$data[[1]]
    bin_width <- binwidth
    
    # Heights from observed bins on either side
    left_obs  <- get_bin_height(hist_data_observed, dashed_line - bin_width/2)
    right_obs <- get_bin_height(hist_data_observed, dashed_line + bin_width/2)
    
    # Heights from predicted bins (if applicable)
    if (!single_histogram) {
      hist_data_predicted <- built_plot$data[[2]]
      left_pred  <- get_bin_height(hist_data_predicted, dashed_line - bin_width/2)
      right_pred <- get_bin_height(hist_data_predicted, dashed_line + bin_width/2)
    } else {
      left_pred <- right_pred <- 0
    }
    
    # Find the max of all four
    max_height <- max(left_obs, right_obs, left_pred, right_pred, na.rm = TRUE)
    
    # Add a small buffer (e.g. 5% higher)
    max_height <- max_height * line_extend
    
    # Add capped vertical segment
    p <- p +
      geom_segment(aes(x = dashed_line, xend = dashed_line, y = 0, yend = max_height),
                   linetype = "dashed", color = "red", size = line_size)
  }
  
  # Extract histogram bin data for annotations
  if (annotations) {
    built_plot <- ggplot_build(p)
    hist_data_observed <- built_plot$data[[1]]
    
    first_bin_observed <- hist_data_observed[which.min(abs(hist_data_observed$x)), ]
    first_bin_count_observed <- round(first_bin_observed$count / 1000, 0)
    
    # Calculate arrow positions
    arrow_x_pos <- first_bin_observed$x
    label_x_pos <- arrow_x_pos + 0.25 + arrow_horizontal_offset  # Added horizontal offset
    
    # Calculate vertical offset as proportion of y_limits range
    y_offset <- arrow_vertical_offset * (y_limits[2] - y_limits[1]) / 100
    
    # Observed arrow positions
    obs_arrow_bottom <- y_limits[2] * 0.89 + y_offset
    obs_arrow_top <- y_limits[2] * 0.98 + y_offset
    obs_arrow_mid <- y_limits[2] * 0.955 + y_offset
    obs_arrow_tip <- y_limits[2] * 0.981 + y_offset
    obs_arrow_inner_bottom <- y_limits[2] * 0.90 + y_offset
    obs_arrow_inner_top <- y_limits[2] * 0.98 + y_offset
    obs_arrow_inner_tip_start <- y_limits[2] * 0.978 + y_offset
    obs_arrow_inner_tip_end <- y_limits[2] * 0.979 + y_offset
    obs_text_y <- y_limits[2] * 0.95 + y_offset
    
    # Add observed arrow
    p <- p +
      annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
               y = obs_arrow_bottom, yend = obs_arrow_top,
               color = "black", size = 1.8 * arrow_size_multiplier, lineend = "butt") +
      annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
               y = obs_arrow_mid, yend = obs_arrow_tip,
               arrow = arrow(type = "closed", length = unit(0.05 * arrow_size_multiplier, "cm"), angle = 20),
               color = "black", size = 1.5 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
      annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
               y = obs_arrow_inner_bottom, yend = obs_arrow_inner_top,
               color = fill_colors[[observed_label]], size = 0.8 * arrow_size_multiplier, lineend = "butt") +
      annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
               y = obs_arrow_inner_tip_start, yend = obs_arrow_inner_tip_end,
               arrow = arrow(type = "closed", length = unit(0.04 * arrow_size_multiplier, "cm"), angle = 20),
               color = fill_colors[[observed_label]], size = 0.8 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
      annotate("text", x = label_x_pos, y = obs_text_y,
               label = as.character(first_bin_count_observed),
               size = 2.5 * arrow_size_multiplier, color = fill_colors[[observed_label]], hjust = 0)
    
    # Add predicted arrow only if we have predicted data
    if (!single_histogram) {
      hist_data_predicted <- built_plot$data[[2]]
      first_bin_predicted <- hist_data_predicted[which.min(abs(hist_data_predicted$x)), ]
      first_bin_count_predicted <- round(first_bin_predicted$count / 1000, 0)
      
      # Update arrow_x_pos to be the max of both histograms
      arrow_x_pos <- max(first_bin_observed$x, first_bin_predicted$x)
      label_x_pos <- arrow_x_pos + 0.25 + arrow_horizontal_offset  # Added horizontal offset
      
      # Predicted arrow positions
      pred_arrow_bottom <- y_limits[2] * 0.75 + y_offset
      pred_arrow_top <- y_limits[2] * 0.84 + y_offset
      pred_arrow_mid <- y_limits[2] * 0.839 + y_offset
      pred_arrow_tip <- y_limits[2] * 0.84 + y_offset
      pred_arrow_inner_bottom <- y_limits[2] * 0.76 + y_offset
      pred_arrow_inner_top <- y_limits[2] * 0.84 + y_offset
      pred_arrow_inner_tip_start <- y_limits[2] * 0.838 + y_offset
      pred_arrow_inner_tip_end <- y_limits[2] * 0.839 + y_offset
      pred_text_y <- y_limits[2] * 0.81 + y_offset
      
      # Add predicted arrow
      p <- p +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
                 y = pred_arrow_bottom, yend = pred_arrow_top,
                 color = "black", size = 1.8 * arrow_size_multiplier, lineend = "butt") +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
                 y = pred_arrow_mid, yend = pred_arrow_tip,
                 arrow = arrow(type = "closed", length = unit(0.05 * arrow_size_multiplier, "cm"), angle = 20),
                 color = "black", size = 1.5 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
                 y = pred_arrow_inner_bottom, yend = pred_arrow_inner_top,
                 color = fill_colors[[predicted_label]], size = 0.8 * arrow_size_multiplier, lineend = "butt") +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
                 y = pred_arrow_inner_tip_start, yend = pred_arrow_inner_tip_end,
                 arrow = arrow(type = "closed", length = unit(0.04 * arrow_size_multiplier, "cm"), angle = 20),
                 color = fill_colors[[predicted_label]], size = 0.8 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
        annotate("text", x = label_x_pos, y = pred_text_y,
                 label = as.character(first_bin_count_predicted),
                 size = 2.5 * arrow_size_multiplier, color = fill_colors[[predicted_label]], hjust = 0)
    }
  }
  
  return(p)
}

# Modified function to include annotations for only the first of the two histograms.
plot_trunc_hist_v2 <- function(data, observed_col, predicted_col = NULL, binwidth = 0.2,
                               title = NULL,
                               title_size = 14,
                               subtitle_size = 8,
                               hist_border_width = 0.3,
                               x_label = "asinh(hrs/km^2)",
                               y_label = "Frequency (in thousands)",
                               colors = c("Observed" = "#A6739B", "Predicted" = "steelblue"),
                               observed_label = "Observed",
                               predicted_label = "Predicted",
                               x_limits = c(-0.2, 6),
                               y_limits = c(-30, 800),
                               x_breaks = NULL,
                               y_breaks = NULL,
                               show_legend = TRUE,
                               legend_text_size = 8,
                               legend_title_size = 9,
                               legend_key_size = 0.4,
                               legend_position = "right",
                               annotations = TRUE,
                               arrow_vertical_offset = 0,
                               arrow_horizontal_offset = 0,  # Positive moves right, negative left
                               arrow_size_multiplier = 1,
                               dashed_line = NULL, 
                               line_size = 0.45,
                               line_extend = 1.1,
                               second_arrow = FALSE
) {
  
  # Determine if we're plotting single or dual histograms
  single_histogram <- is.null(predicted_col)
  
  # Use updated color labels
  if (single_histogram) {
    fill_colors <- setNames(colors[1], observed_label)
  } else {
    fill_colors <- setNames(colors, c(observed_label, predicted_label))
  }
  
  p <- ggplot() +
    # Observed data histogram (always present)
    geom_histogram(data = data, aes(x = .data[[observed_col]], y = after_stat(count/1000), fill = observed_label),
                   binwidth = binwidth, boundary = -.000001, color = "black", linewidth = hist_border_width, 
                   # alpha = 1)
                   alpha = 0.65)
  
  # Add predicted histogram only if predicted_col is provided
  if (!single_histogram) {
    p <- p +
      geom_histogram(data = data, aes(x = .data[[predicted_col]], y = after_stat(count/1000), fill = predicted_label),
                     binwidth = binwidth, boundary = -.000001, color = "black", linewidth = hist_border_width, 
                     # alpha = 1)
                     alpha = 0.5)
  }
  
  # Add labels and theme
  p <- p +
    labs(title = title, x = x_label, y = y_label, fill = "") +
    scale_x_continuous(limits = x_limits, breaks = x_breaks, expand = c(0, 0)) +
    scale_y_continuous(limits = y_limits, breaks = y_breaks, expand = c(0, 0), oob = scales::squish) +
    scale_fill_manual(values = fill_colors) +
    theme_minimal() +
    theme(panel.background = element_rect(fill = "white"),
          plot.background = element_rect(fill = "white", color = NA),
          plot.title = element_text(size = title_size),
          panel.grid.major = element_line(color = "gray80", size = 0.5),
          panel.grid.minor = element_line(color = "gray90", size = 0.3),
          axis.title = element_text(size = subtitle_size),
          axis.text = element_text(color = "black"),
          # legend.title = element_text(size = legend_title_size),
          legend.title = element_blank(),
          legend.text = element_text(size = legend_text_size),
          legend.key.size = unit(legend_key_size, "cm"),
          legend.position = legend_position,
          legend.margin = margin(0, 0, 0, 0),
          panel.border = element_rect(color = "gray70", fill = NA, size = 0.5),
          plot.margin = margin(5, 5, 5, 5, "mm"))
  
  # Hide legend if requested or if single histogram and legend would be redundant
  if (!show_legend || (single_histogram && show_legend == "auto")) {
    p <- p + theme(legend.position = "none")
  }
  
  # Add dashed vertical line capped at tallest bin (observed + predicted)
  if (!is.null(dashed_line)) {
    built_plot <- ggplot_build(p)
    
    # Extract histogram data
    hist_data_observed <- built_plot$data[[1]]
    bin_width <- binwidth
    
    # Heights from observed bins on either side
    left_obs  <- get_bin_height(hist_data_observed, dashed_line - bin_width/2)
    right_obs <- get_bin_height(hist_data_observed, dashed_line + bin_width/2)
    
    # Heights from predicted bins (if applicable)
    if (!single_histogram) {
      hist_data_predicted <- built_plot$data[[2]]
      left_pred  <- get_bin_height(hist_data_predicted, dashed_line - bin_width/2)
      right_pred <- get_bin_height(hist_data_predicted, dashed_line + bin_width/2)
    } else {
      left_pred <- right_pred <- 0
    }
    
    # Find the max of all four
    max_height <- max(left_obs, right_obs, left_pred, right_pred, na.rm = TRUE)
    
    # Add a small buffer (e.g. 5% higher)
    max_height <- max_height * line_extend
    
    # Add capped vertical segment
    p <- p +
      geom_segment(aes(x = dashed_line, xend = dashed_line, y = 0, yend = max_height),
                   linetype = "dashed", color = "red", size = line_size)
  }
  
  # Extract histogram bin data for annotations
  if (annotations) {
    built_plot <- ggplot_build(p)
    hist_data_observed <- built_plot$data[[1]]
    
    first_bin_observed <- hist_data_observed[which.min(abs(hist_data_observed$x)), ]
    first_bin_count_observed <- round(first_bin_observed$count / 1000, 0)
    
    # Calculate arrow positions
    arrow_x_pos <- first_bin_observed$x
    label_x_pos <- arrow_x_pos + 0.25 + arrow_horizontal_offset  # Added horizontal offset
    
    # Calculate vertical offset as proportion of y_limits range
    y_offset <- arrow_vertical_offset * (y_limits[2] - y_limits[1]) / 100
    
    # Observed arrow positions
    obs_arrow_bottom <- y_limits[2] * 0.89 + y_offset
    obs_arrow_top <- y_limits[2] * 0.98 + y_offset
    obs_arrow_mid <- y_limits[2] * 0.955 + y_offset
    obs_arrow_tip <- y_limits[2] * 0.981 + y_offset
    obs_arrow_inner_bottom <- y_limits[2] * 0.90 + y_offset
    obs_arrow_inner_top <- y_limits[2] * 0.98 + y_offset
    obs_arrow_inner_tip_start <- y_limits[2] * 0.978 + y_offset
    obs_arrow_inner_tip_end <- y_limits[2] * 0.979 + y_offset
    obs_text_y <- y_limits[2] * 0.95 + y_offset
    
    # Add observed arrow
    p <- p +
      annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
               y = obs_arrow_bottom, yend = obs_arrow_top,
               color = "black", size = 1.8 * arrow_size_multiplier, lineend = "butt") +
      annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
               y = obs_arrow_mid, yend = obs_arrow_tip,
               arrow = arrow(type = "closed", length = unit(0.05 * arrow_size_multiplier, "cm"), angle = 20),
               color = "black", size = 1.5 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
      annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
               y = obs_arrow_inner_bottom, yend = obs_arrow_inner_top,
               color = fill_colors[[observed_label]], size = 0.8 * arrow_size_multiplier, lineend = "butt") +
      annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
               y = obs_arrow_inner_tip_start, yend = obs_arrow_inner_tip_end,
               arrow = arrow(type = "closed", length = unit(0.04 * arrow_size_multiplier, "cm"), angle = 20),
               color = fill_colors[[observed_label]], size = 0.8 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
      annotate("text", x = label_x_pos, y = obs_text_y,
               label = as.character(first_bin_count_observed),
               size = 2.5 * arrow_size_multiplier, color = fill_colors[[observed_label]], hjust = 0)
    
    # Add predicted arrow only if we have predicted data
    if (second_arrow) {
      hist_data_predicted <- built_plot$data[[2]]
      first_bin_predicted <- hist_data_predicted[which.min(abs(hist_data_predicted$x)), ]
      first_bin_count_predicted <- round(first_bin_predicted$count / 1000, 0)
      
      # Update arrow_x_pos to be the max of both histograms
      arrow_x_pos <- max(first_bin_observed$x, first_bin_predicted$x)
      label_x_pos <- arrow_x_pos + 0.25 + arrow_horizontal_offset  # Added horizontal offset
      
      # Predicted arrow positions
      pred_arrow_bottom <- y_limits[2] * 0.75 + y_offset
      pred_arrow_top <- y_limits[2] * 0.84 + y_offset
      pred_arrow_mid <- y_limits[2] * 0.839 + y_offset
      pred_arrow_tip <- y_limits[2] * 0.84 + y_offset
      pred_arrow_inner_bottom <- y_limits[2] * 0.76 + y_offset
      pred_arrow_inner_top <- y_limits[2] * 0.84 + y_offset
      pred_arrow_inner_tip_start <- y_limits[2] * 0.838 + y_offset
      pred_arrow_inner_tip_end <- y_limits[2] * 0.839 + y_offset
      pred_text_y <- y_limits[2] * 0.81 + y_offset
      
      # Add predicted arrow
      p <- p +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
                 y = pred_arrow_bottom, yend = pred_arrow_top,
                 color = "black", size = 1.8 * arrow_size_multiplier, lineend = "butt") +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
                 y = pred_arrow_mid, yend = pred_arrow_tip,
                 arrow = arrow(type = "closed", length = unit(0.05 * arrow_size_multiplier, "cm"), angle = 20),
                 color = "black", size = 1.5 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
                 y = pred_arrow_inner_bottom, yend = pred_arrow_inner_top,
                 color = fill_colors[[predicted_label]], size = 0.8 * arrow_size_multiplier, lineend = "butt") +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos,
                 y = pred_arrow_inner_tip_start, yend = pred_arrow_inner_tip_end,
                 arrow = arrow(type = "closed", length = unit(0.04 * arrow_size_multiplier, "cm"), angle = 20),
                 color = fill_colors[[predicted_label]], size = 0.8 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
        annotate("text", x = label_x_pos, y = pred_text_y,
                 label = as.character(first_bin_count_predicted),
                 size = 2.5 * arrow_size_multiplier, color = fill_colors[[predicted_label]], hjust = 0)
    }
  }
  
  return(p)
}



# Modified function to plot up to 3 histograms with ordered annotations
# This is only working for me for 3 histograms, 2 histograms and it loses the color... (maybe if I put in all 3 colors, but only plot 2 colors it would work?) 

plot_three_trunc_hist <- function(data, observed_col, predicted1_col = NULL, predicted2_col = NULL, binwidth = 0.2, 
                                  title = NULL, 
                                  title_size = 14,
                                  subtitle_size = 8,
                                  hist_border_width = 0.3,
                                  x_label = "asinh(hrs/km^2)", 
                                  y_label = "Frequency (in thousands)", 
                                  colors = c("Observed" = "grey54", "Predicted1" = "#A6739B", "Predicted2" = "steelblue"),
                                  observed_label = "Observed",
                                  predicted1_label = "Predicted",
                                  predicted2_label = "Predicted 2",
                                  x_limits = c(-0.2, 6),
                                  y_limits = c(-30, 800),
                                  x_breaks = NULL,
                                  y_breaks = NULL,
                                  show_legend = TRUE,
                                  legend_text_size = 8,
                                  legend_title_size = 9,
                                  legend_key_size = 0.4,
                                  legend_position = "right",
                                  annotations = TRUE,
                                  arrow_vertical_offset = 0,  
                                  arrow_horizontal_offset = 0,  # Positive moves right, negative left
                                  arrow_size_multiplier = 1,
                                  dashed_line = NULL,   
                                  line_size = 0.45,
                                  line_extend = 1.1
) {  
  
  # Determine if we're plotting single, dual, or triple histograms
  single_histogram <- is.null(predicted1_col) & is.null(predicted2_col)
  dual_histogram1 <- !is.null(predicted1_col) & is.null(predicted2_col)
  dual_histogram2 <- is.null(predicted1_col) & !is.null(predicted2_col)
  triple_histogram <- !is.null(predicted1_col) & !is.null(predicted2_col)
  
  # Use updated color labels
  if (single_histogram) {
    fill_colors <- setNames(colors[1], observed_label)
  } else if (dual_histogram1) {
    fill_colors <- setNames(colors[c("Observed", "Predicted1")], c(observed_label, predicted1_label))
  } else if (dual_histogram2) {
    fill_colors <- setNames(colors[c("Observed", "Predicted2")], c(observed_label, predicted2_label))
  } else if (triple_histogram) {
    fill_colors <- setNames(colors, c(observed_label, predicted1_label, predicted2_label))
  }
  
  p <- ggplot() + 
    # Observed data histogram (always present)
    geom_histogram(data = data, aes(x = .data[[observed_col]], y = after_stat(count/1000), fill = observed_label), 
                   binwidth = binwidth, boundary = -.000001, color = "black", linewidth = hist_border_width,
                   alpha = 0.35)
  
  # Add predicted histogram only if predicted1_col is provided
  if (dual_histogram1) {
    p <- p + 
      geom_histogram(data = data, aes(x = .data[[predicted1_col]], y = after_stat(count/1000), fill = predicted1_label), 
                     binwidth = binwidth, boundary = -.000001, color = "black", linewidth = hist_border_width, 
                     alpha = 0.5)
    
  }
  
  # Add predicted histogram only if predicted2_col is provided
  if (dual_histogram2) {
    p <- p + 
      geom_histogram(data = data, aes(x = .data[[predicted2_col]], y = after_stat(count/1000), fill = predicted2_label), 
                     binwidth = binwidth, boundary = -.000001, color = "black", linewidth = hist_border_width, alpha = 0.5)
  }
  
  # Add both predicted histogram if two predicted columns are provided (in addition to observed)
  if (triple_histogram) {
    p <- p + 
      geom_histogram(data = data, aes(x = .data[[predicted1_col]], y = after_stat(count/1000), fill = predicted1_label), 
                     binwidth = binwidth, boundary = -.000001, color = "black", linewidth = hist_border_width, alpha = 0.5)
    
    p <- p + 
      geom_histogram(data = data, aes(x = .data[[predicted2_col]], y = after_stat(count/1000), fill = predicted2_label), 
                     binwidth = binwidth, boundary = -.000001, color = "black", linewidth = hist_border_width, alpha = 0.3)
  }
  
  # Add labels and theme
  p <- p + 
    labs(title = title, x = x_label, y = y_label, fill = "") +  
    scale_x_continuous(limits = x_limits, breaks = x_breaks, expand = c(0, 0)) +
    scale_y_continuous(limits = y_limits, breaks = y_breaks, expand = c(0, 0), oob = scales::squish) +  
    scale_fill_manual(values = fill_colors) +  
    theme_minimal() +
    theme(panel.background = element_rect(fill = "white"),
          plot.background = element_rect(fill = "white", color = NA),
          plot.title = element_text(size = title_size),
          panel.grid.major = element_line(color = "gray80", size = 0.5),
          panel.grid.minor = element_line(color = "gray90", size = 0.3),
          axis.title = element_text(size = subtitle_size),
          axis.text = element_text(color = "black"),
          # legend.title = element_text(size = legend_title_size),
          legend.title = element_blank(),
          legend.text = element_text(size = legend_text_size),
          legend.key.size = unit(legend_key_size, "cm"),
          legend.position = legend_position,
          legend.margin = margin(0, 0, 0, 0),
          panel.border = element_rect(color = "gray70", fill = NA, size = 0.5),
          plot.margin = margin(5, 5, 5, 5, "mm"))
  
  # Hide legend if requested 
  if (!show_legend) {
    p <- p + theme(legend.position = "none")
  }
  
  # Add dashed vertical line capped at tallest bin (observed + predicted)
  if (!is.null(dashed_line)) {
    built_plot <- ggplot_build(p)
    
    # Extract histogram data
    hist_data_observed <- built_plot$data[[1]]
    bin_width <- binwidth
    
    # Heights from observed bins on either side
    left_obs  <- get_bin_height(hist_data_observed, dashed_line - bin_width/2)
    right_obs <- get_bin_height(hist_data_observed, dashed_line + bin_width/2)
    
    # Heights from predicted bins (if applicable)
    if (!single_histogram) {
      hist_data_predicted1 <- built_plot$data[[2]]
      left_pred  <- get_bin_height(hist_data_predicted1, dashed_line - bin_width/2)
      right_pred <- get_bin_height(hist_data_predicted1, dashed_line + bin_width/2)
    } else {
      left_pred <- right_pred <- 0
    }
    
    # Find the max of all four
    max_height <- max(left_obs, right_obs, left_pred, right_pred, na.rm = TRUE)
    
    # Add a small buffer (e.g. 5% higher)
    max_height <- max_height * line_extend
    
    # Add capped vertical segment
    p <- p + 
      geom_segment(aes(x = dashed_line, xend = dashed_line, y = 0, yend = max_height),
                   linetype = "dashed", color = "red", size = line_size)
  }
  
  # Extract histogram bin data for annotations
  if (annotations) {
    built_plot <- ggplot_build(p)
    hist_data_observed <- built_plot$data[[1]]
    
    first_bin_observed <- hist_data_observed[which.min(abs(hist_data_observed$x)), ]
    first_bin_count_observed <- round(first_bin_observed$count / 1000, 0)
    
    # Calculate arrow positions
    arrow_x_pos <- first_bin_observed$x
    label_x_pos <- arrow_x_pos + 0.25 + arrow_horizontal_offset
    
    # Calculate vertical offset as proportion of y_limits range
    y_offset <- arrow_vertical_offset * (y_limits[2] - y_limits[1]) / 100
    
    # Create a list to store histogram data for ordering
    hist_list <- list()
    hist_list[[1]] <- list(
      label = observed_label,
      color = fill_colors[[observed_label]],
      count = first_bin_count_observed,
      x_pos = first_bin_observed$x
    )
    
    # Add predicted data if available
    if (dual_histogram1 || triple_histogram) {
      hist_data_predicted1 <- built_plot$data[[2]]
      first_bin_predicted1 <- hist_data_predicted1[which.min(abs(hist_data_predicted1$x)), ]
      first_bin_count_predicted1 <- round(first_bin_predicted1$count / 1000, 0)
      
      hist_list[[2]] <- list(
        label = predicted1_label,
        color = fill_colors[[predicted1_label]],
        count = first_bin_count_predicted1,
        x_pos = first_bin_predicted1$x
      )
      
      # Update arrow_x_pos to be the max of histograms
      arrow_x_pos <- max(arrow_x_pos, first_bin_predicted1$x)
    }
    
    if (dual_histogram2) {
      hist_data_predicted2 <- built_plot$data[[2]]
      first_bin_predicted2 <- hist_data_predicted2[which.min(abs(hist_data_predicted2$x)), ]
      first_bin_count_predicted2 <- round(first_bin_predicted2$count / 1000, 0)
      
      hist_list[[2]] <- list(
        label = predicted2_label,
        color = fill_colors[[predicted2_label]],
        count = first_bin_count_predicted2,
        x_pos = first_bin_predicted2$x
      )
      
      # Update arrow_x_pos to be the max of histograms
      arrow_x_pos <- max(arrow_x_pos, first_bin_predicted2$x)
    }
    
    if (triple_histogram) {
      hist_data_predicted2 <- built_plot$data[[3]]
      first_bin_predicted2 <- hist_data_predicted2[which.min(abs(hist_data_predicted2$x)), ]
      first_bin_count_predicted2 <- round(first_bin_predicted2$count / 1000, 0)
      
      hist_list[[3]] <- list(
        label = predicted2_label,
        color = fill_colors[[predicted2_label]],
        count = first_bin_count_predicted2,
        x_pos = first_bin_predicted2$x
      )
      
      # Update arrow_x_pos to be the max of histograms
      arrow_x_pos <- max(arrow_x_pos, first_bin_predicted2$x)
    }
    
    # Sort histograms by count (highest to lowest)
    hist_list <- hist_list[order(sapply(hist_list, function(x) x$count), decreasing = TRUE)]
    
    # Update label position
    label_x_pos <- arrow_x_pos + 0.25 + arrow_horizontal_offset
    
    # Define arrow position sets (top, middle, bottom)
    arrow_positions <- list(
      # Top position (originally for observed)
      list(
        bottom = y_limits[2] * 0.89 + y_offset,
        top = y_limits[2] * 0.98 + y_offset,
        mid = y_limits[2] * 0.955 + y_offset,
        tip = y_limits[2] * 0.981 + y_offset,
        inner_bottom = y_limits[2] * 0.90 + y_offset,
        inner_top = y_limits[2] * 0.98 + y_offset,
        inner_tip_start = y_limits[2] * 0.978 + y_offset,
        inner_tip_end = y_limits[2] * 0.979 + y_offset,
        text_y = y_limits[2] * 0.95 + y_offset
      ),
      # Middle position (originally for predicted1)
      list(
        bottom = y_limits[2] * 0.75 + y_offset,
        top = y_limits[2] * 0.84 + y_offset,
        mid = y_limits[2] * 0.839 + y_offset,
        tip = y_limits[2] * 0.84 + y_offset,
        inner_bottom = y_limits[2] * 0.76 + y_offset,
        inner_top = y_limits[2] * 0.84 + y_offset,
        inner_tip_start = y_limits[2] * 0.838 + y_offset,
        inner_tip_end = y_limits[2] * 0.839 + y_offset,
        text_y = y_limits[2] * 0.81 + y_offset
      ),
      # Bottom position (originally for predicted2)
      list(
        bottom = y_limits[2] * 0.61 + y_offset,
        top = y_limits[2] * 0.7 + y_offset,
        mid = y_limits[2] * 0.679 + y_offset,
        tip = y_limits[2] * 0.703 + y_offset,
        inner_bottom = y_limits[2] * 0.62 + y_offset,
        inner_top = y_limits[2] * 0.7 + y_offset,
        inner_tip_start = y_limits[2] * 0.696 + y_offset,
        inner_tip_end = y_limits[2] * 0.699 + y_offset,
        text_y = y_limits[2] * 0.67 + y_offset
      )
    )
    
    # Add arrows for each histogram in order of count
    for (i in seq_along(hist_list)) {
      hist_data <- hist_list[[i]]
      pos <- arrow_positions[[i]]
      
      # Add arrow segments
      p <- p +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos, 
                 y = pos$bottom, yend = pos$top, 
                 color = "black", size = 1.8 * arrow_size_multiplier, lineend = "butt") +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos, 
                 y = pos$mid, yend = pos$tip,
                 arrow = arrow(type = "closed", length = unit(0.05 * arrow_size_multiplier, "cm"), angle = 20), 
                 color = "black", size = 1.5 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos, 
                 y = pos$inner_bottom, yend = pos$inner_top,
                 color = hist_data$color, size = 0.8 * arrow_size_multiplier, lineend = "butt") +
        annotate("segment", x = arrow_x_pos, xend = arrow_x_pos, 
                 y = pos$inner_tip_start, yend = pos$inner_tip_end,
                 arrow = arrow(type = "closed", length = unit(0.04 * arrow_size_multiplier, "cm"), angle = 20), 
                 color = hist_data$color, size = 0.8 * arrow_size_multiplier, linejoin = "mitre", lineend = "butt") +
        annotate("text", x = label_x_pos, y = pos$text_y, 
                 label = as.character(hist_data$count), 
                 size = 2.5 * arrow_size_multiplier, color = hist_data$color, hjust = 0)
    }
  }
  
  return(p)
}


