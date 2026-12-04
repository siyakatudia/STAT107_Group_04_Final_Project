# functions to standardize the datasets for plotting 

prepare_plot_data <- function(data) {
  
  if ("Category" %in% names(data)) {
    group <- data$Category
    value <- data$x
    
    if ("Avg_Net_Worth" %in% names(data)) {
      value <- data$Avg_Net_Worth
    } else {
      value <- data$x
    }
    
  } else if ("Race" %in% names(data)){
    group <- data$Race
    
    if ("Avg_Net_Worth" %in% names(data)) {
      value <- data$Avg_Net_Worth
      
    } else if ("Liabilities" %in% names(data)) {
      value <- data$Liabilities
    } else {
      value <- data$x
    }
    
  } else if ("Education Level" %in% names(data)) {
    group <- data$`Education Level`
    if ("Avg_Net_Worth" %in% names(data)) {
      value <- data$Avg_Net_Worth
    } else if ("Net Worth" %in% names(data)) {
      value <- data$`Net Worth`
      
    } else if ("Retirement Account Value" %in% names(data)) {
      value <- data$`Retirement Account Value`
      
    } else if ("Financial Assets" %in% names(data)) {
      value <- data$`Financial Assets`
      
    } else if ("Liabilities" %in% names(data)) {
      value <- data$Liabilities
      
    } else if ("Debt" %in% names(data)) {
      value <- data$Debt
    } else {
      stop("Unrecognized education value column")
    }
  
} else {
  stop("Unrecognized dataset format")
}
  
  plot_data <- data.frame(
    Year = as.numeric(data$Year),
    Group = as.character(group),
    Value = as.numeric(value)
  )
  
  return(plot_data)
}


#function to create a line plot 

plot_group_trend <- function(data, plot_title, y_label, group_label = "Group") {
  ggplot(data, aes(x = Year, y = Value, color = Group)) + geom_line(linewidth = 1) + labs(title = plot_title, x = "Year", y = y_label, color = group_label)
}


#function to create a box plot 

plot_group_boxplot <- function(data, plot_title, y_label, group_label = "Group") {
  ggplot(data, aes(x = Group, y = Value, fill = Group)) + geom_boxplot() + labs(title = plot_title, x = group_label, y = y_label)
}

# Funtion that creates the linear model graph of ratio_col_name and year_col_name. (The ratio we are observing of the data frame graphed over time)
# Uses the ratio data frames created in 21_Data_Processing.Rmd
# Returns model_for_ratio to view the summary
linear_graph <- function(race_df, ratio_col_name, year_col_name, title, race_color, ylabel){
  
  model_for_ratio <- lm(ratio_col_name ~ year_col_name, race_df)
  
  plot(year_col_name, ratio_col_name,
       pch = 16,
       col = race_color,
       main = title,
       xlab = "Year",
       ylab = ylabel,
       ylim = c(min(c(0.8, ratio_col_name), na.rm = TRUE), max(ratio_col_name, na.rm = TRUE) * 1.15))
  
  abline(model_for_ratio, col = "red", lwd = 2)
  
  abline(h = 1, lty = 2, col = "black")
  
  legend("bottomright",
         legend = c("Observed Ratio", "Linear Trend", "Equality Reference (Ratio = 1)"),
         col = c(race_color, "red", "black"),
         pch = c(19, NA, NA),
         lty = c(NA, 1, 2),
         lwd = c(NA, 2, 1))
  return(model_for_ratio)
}

## Plot Functions (defaulted to work with scf_mean and dfa_levels. can be adjusted for the other data sets by specifying where the race category will be coming from (ex: scf_median$Category, dfa_shares_$Category, etc.))

scf_race_boxplot <- function(scf_comparison_factor, race_category = scf_mean$Category){
  boxplot(scf_comparison_factor ~ race_category, col = color_cord, xlab = NULL, ylab = NULL)
}

dfa_race_boxplot <- function(dfa_comparison_factor, race_category = dfa_levels$Category){
  boxplot(dfa_comparison_factor ~ race_category, col = color_cord, xlab = NULL, ylab = NULL)
}
