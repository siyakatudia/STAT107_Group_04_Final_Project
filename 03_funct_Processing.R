#Load datasets to be used here:
dfa_levels <- read.csv("Data/Raw/DFA/dfa-race-levels.csv")
dfa_levels_detail <- read.csv("Data/Raw/DFA/dfa-race-levels-detail.csv")
scf_mean <- read.csv("Data/Raw/SCF/interactive_bulletin_charts_racecl4_mean.csv")
dfa_education_detail <- read.csv("Data/Raw/DFA/dfa-education-levels-detail.csv") 
scf_education_mean <- read.csv("Data/Raw/SCF/interactive_bulletin_charts_edcl_mean.csv")
# scf_levels_mean <- read.csv("Data/Raw/SCF/")

#Diego's code:

# takes in dataset, looks for column name requested,
# then renames the requested column to the desired new column name
renameColumn <- function(dataset, nameOfCol, toRenameVec) {
  if (all(nameOfCol %in% names(dataset)) && (length(nameOfCol) == length(toRenameVec))) {
    names(dataset)[match(nameOfCol, names(dataset))] <- toRenameVec
    
    return(dataset)
  } else {
    stop("Input valid column name and identical length to replace.")
  }
}

# takes in dataset, then a column argument to identify which column the entry
# name comes from. Then, the old entry name is inputted, followed by the desired 
# name to replace the old entry name with
dataEntryRename <- function(data, column, oldEntryName, newEntryName) {
  if (!(column %in% names(data))) {
    stop("Enter valid column name to modify entries of.")
  }
  newData <- data
  if (is.factor(newData[[column]])) {
    if (!(oldEntryName %in% levels(newData[[column]]))) {
      stop ("Enter valid entry name to change")
    } else {
      index <- which(levels(newData[[column]]) == oldEntryName)
      levels(newData[[column]])[index] <- newEntryName
    }
  } else {
    if (!(oldEntryName %in% newData[[column]])) {
      stop ("Enter valid entry name to change")
    } else {
      newData[[column]][newData[[column]] == oldEntryName] <- newEntryName
    }
  }
  return (newData)
}



# nominal dollars (not adjusted for inflation)
# Averages each year's quarters into a single year
# drops 1989 and 2026
# continues to calculate average dollars per household for each category
dfaRetrieveAnnualAvgPerHousehold <- function(data) {
  yrsOnly <- substring(data$Date, 1, 4)
  numYrsConv <- as.numeric(yrsOnly)
  
  logVecRange <- numYrsConv >= 1990 & numYrsConv <= 2025
  
  newData <- data[logVecRange, ]
  newData$Date <- numYrsConv[logVecRange]
  
  numericCols <- names(newData)[sapply(newData, is.numeric)]
  
  financialCols <- setdiff(numericCols, c("Date", "Household.count"))
  
  for (col in financialCols) {
    newData[[col]] <- (newData[[col]] * 1000000) / newData[["Household.count"]]
  }
  
  annualData <- aggregate(. ~ Date + Category, data = newData, FUN = mean)
  
  
  return(annualData)
}


# calculates ratios based on a primary baseline and secondary argument
# then takes financial measure and outputs ratios as a new column
calculateRaceRatio <- function(data, primRace, secRace, category) {
  if (primRace == secRace) {
    stop ("Enter two unique race categories from your data set")
  }
  
  if (!(category %in% names(data))) {
    stop("Enter a valid category. Our team's arguments for the DFA set are Net.worth, Assets, and Liabilities")
  }
  
  if (!(primRace %in% data[[2]]) || !(secRace %in% data[[2]])) {
    stop("Either one or both race arguments are invalid. Enter a valid race argument from your data input")
  }
  
  #1 represents the column position of the date in the data set
  #2 represents the column position of the category (race in this case) in the data set

  data_primRace <- data[data[[2]] == primRace, c(1, which(names(data) == category))]
  data_secRace <- data[data[[2]] == secRace, c(1, which(names(data) == category))]
  
  data_primRace <- renameColumn(data_primRace, names(data_primRace)[2], "Primary_Race")
  data_secRace <- renameColumn(data_secRace, names(data_secRace)[2], "Secondary_Race")
  
  newData <- merge(data_primRace, data_secRace, by = names(data)[1])
  
  newData$Ratios <- ifelse(newData$Secondary_Race == 0, NA, (newData$Primary_Race / newData$Secondary_Race))
  
  return (newData)
}


# same concept as previous function, but with the education tables instead.

calculateEduRatio <- function(data, primEdu, secEdu, category) {
  if (primEdu == secEdu) {
    stop ("Enter two unique education levels from your data set")
  }
  
  if (!(category %in% names(data))) {
    stop("Enter a valid category from your data set. Our team's arguments for the DFA set are Net.worth, Assets, and Liabilities")
  }
  
  if (!(primEdu %in% data[[2]]) || !(secEdu %in% data[[2]])) {
    stop("Either one or both education level arguments are invalid. Enter a valid education level argument from your data set")
  }
  
  #1 represents the column position of the date in the data set
  #2 represents the column position of the category (race in this case) in the data set
  
  data_primEdu <- data[data[[2]] == primEdu, c(1, which(names(data) == category))]
  data_secEdu <- data[data[[2]] == secEdu, c(1, which(names(data) == category))]
  
  data_primEdu <- renameColumn(data_primEdu, names(data_primEdu)[2], "Primary_Education_Level")
  data_secEdu <- renameColumn(data_secEdu, names(data_secEdu)[2], "Secondary_Education_Level")
  
  newData <- merge(data_primEdu, data_secEdu, by = names(data)[1])
  
  newData$Ratios <- ifelse(newData$Secondary_Education_Level == 0, NA, (newData$Primary_Education_Level / newData$Secondary_Education_Level))
  
  return (newData)
}


# shows specific columns and entries if reuqested. for example, if we wanted
# to only show entries from people who have gone to college and net worth,
# the arguments would be the processed edu table, the row entry "College", and
# the category "Net Worth"
showX <- function(data, rowEntry = NULL, categories) {
  if (!is.null(rowEntry) && !(rowEntry %in% data[[2]])) {
    stop("Enter a valid row entry from your data set")
  }
  if (is.null(rowEntry)) {
    shownData <- data
  } else {
    shownData <- data[data[[2]] == rowEntry, ]
  }
  
  if(!all(categories %in% names(data))) {
    stop("One or more of the category arguments are invalid. Input all valid category arguments.")
  }
  
  shownData <- shownData[, c(1, 2, which(names(shownData) %in% categories))]
  
  return (shownData)
  
}


#Siya's code:

#calculating quarterly, average household net worth 

dfa_levels_detail$Avg_Net_Worth <- (dfa_levels_detail$Net.worth * 1000000) / dfa_levels_detail$Household.count

dfa_education_detail$Avg_Net_Worth <- (dfa_education_detail$Net.worth * 1000000) / dfa_education_detail$Household.count

# functions to calculate racial wealth ratios 

# calculating annual average household income

dfa_levels_detail$Year <- as.numeric(substr(dfa_levels_detail$Date, 1, 4))

dfa_race_filtered <- subset(dfa_levels_detail, Year >= 1990 & Year <= 2025)

annual_race_networth <- aggregate(Avg_Net_Worth ~ Year + Category, data = dfa_race_filtered, FUN = mean)


calculateRatio <- function(data, numerator_race, denominator_race) {
  numerator <- subset(data, Category == numerator_race)          ##defining the numerator and denominator 
  denominator <- subset(data, Category == denominator_race)
  
  numerator <- numerator[, c("Year", "Avg_Net_Worth")]           ## only keeping necessary columns 
  denominator <- denominator[, c("Year", "Avg_Net_Worth")]
  
  names(numerator)[2] <- "Numerator"                             ## renaming
  names(denominator)[2] <- "Denominator"
  
  ratio_data <- merge(numerator, denominator, by = "Year")       ## combimng the two grops by year 
  
  ratio_data$Ratio <- ratio_data$Numerator / ratio_data$Denominator   ## caculating the ratio 
  
  ratio_data$Group <- paste(numerator_race, denominator_race, sep = "/")
  
  return(ratio_data)
}

white_black_ratio <- calculateRatio(annual_race_networth, "White", "Black")
white_black_ratio

#Mateo's code:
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


