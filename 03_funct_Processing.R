#Load datasets to be used here:
dfa_levels <- read.csv("Data/Raw/DFA/dfa-race-levels.csv")
dfa_levels_detail <- read.csv("Data/Raw/DFA/dfa-race-levels-detail.csv")
scf_mean <- read.csv("Data/Raw/SCF/interactive_bulletin_charts_racecl4_mean.csv")
dfa_education_detail <- read.csv("Data/Raw/DFA/dfa-education-levels-detail.csv") 
scf_education_mean <- read.csv("Data/Raw/SCF/interactive_bulletin_charts_edcl_mean.csv")


renameColumn <- function(dataset, nameOfCol, toRenameVec) {
  if (all(nameOfCol %in% names(dataset)) && (length(nameOfCol) == length(toRenameVec))) {
    names(dataset)[match(nameOfCol, names(dataset))] <- toRenameVec
    
    return(dataset)
  } else {
    stop("Input valid column name and identical length to replace.")
  }
}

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


# This function will be used to further filter by race in the following functions *
dfaRetrieveQuartersPerYearAvg <- function (data) {
    yrsOnly <- substring(data$Date, 1, 4)
    
    numYrsConv <- as.numeric(yrsOnly)
    
    logVecMin <- (numYrsConv >= 1990)
    logVecMax <- (numYrsConv <= 2025)
    logVecRange <- (logVecMin & logVecMax)
    filteredData <- data[logVecRange, ]
    filteredData$Date <- numYrsConv[logVecRange]
    

    
    qYearsFiltered <- aggregate(. ~ Date + Category, data = filteredData, FUN = mean)
    
    return (qYearsFiltered)
    
}

dfaRetrieveAnnualAvgPerHousehold <- function(data) {
  
  dfaRetrieveQuartersPerYearAvg()
  
  numericCols <- names(newData)[sapply(newData, is.numeric)]
  
  financialCols <- setdiff(numericCols, c("Date", "Household count")) # <- removes date and household count columns
  
  for(cols in financialCols) {
    newData[[cols]]
  }
}


# Function will work similar to DFA functions, where it will retrieve a given category
# while keeping year and race in the table (simply removing every other column but year, race, and 
# given category)
scfYRCatSelection <- function (data, givenColName) { # *
  # ^^ (means scf Year-Race Category Selection)
  if (givenColName %in% names(data)) {
    data <- scfPrefixRemovable(data) # am aware that function is called with each call of this function (calls to filter again)
    raceCol <- data[[2]] #<- column location of "Category"
    yearCol <- data[[1]] # <- column location of "year"
    chosenCat <- data[[givenColName]]
  
    newData <- data.frame(Year = yearCol, Category = raceCol, Value = chosenCat) #can be renamed with renameColumn func
    return(newData)
  } else {
    stop("Enter valid column name argument (From your data column names)")
  }
}





lookup <- data.frame(
  args = c("Net Worth", "Liabilities", "Debt", "Retirement Account Value", "Financial Assets"),
  source  = c("DFA", "DFA", "SCF", "SCF", "DFA"),
  rawName  = c("Net.worth", "Liabilities", "Debt", "Retirement_Accounts", "Financial.assets"))
scfEduRenamed <- scfEduRename(scf_education_mean)

retrieveEduVsOf5Args <- function (eduLvl, arg) { 
  if (!(eduLvl %in% scfEduRenamed[["Education Level"]])) {
    stop("Input Valid of 4 Education Levels: No High School Diploma, High School Diploma, Some College, College Degree for first argument")
    
  }
  
  if (!(arg %in% lookup$args)) {
    stop("Input Valid of 5 Arguments: Net Worth, Liabilities, Debt, 
         Retirement Account Value, 
         or Financial Assets for second argument.")
  }
  
  lookupVar <- match(arg, lookup$args)
  sourceVar <- lookup$source[lookupVar]
  rawNameVar <- lookup$rawName[lookupVar]

  
  if (sourceVar == "DFA") {
    argTable <- dfaEduRename(dfa_education_detail, rawNameVar)

    corrVal <- (argTable$`Education Level` == as.character(eduLvl))
    
    argTable <- argTable[corrVal, ]
    
    argTable <- renameColumn(argTable, rawNameVar, arg)

    
    argTable <- argTable[(order(argTable$Year, decreasing= TRUE)), ]
    
    
    return(finalArgTable)
    
  } else if (sourceVar == "SCF") {
    argTable <- scfEduRenamed
    
    
    yearCol <- argTable[["Year"]] 
    eduCol <- argTable[["Education Level"]]
    argCol <- argTable[[rawNameVar]]
    
    corrVal <- (argTable$`Education Level` == as.character(eduLvl))
    
    
    
    finalArgTable <- data.frame(Year = yearCol, Edu = eduCol, argu = argCol)
    
    finalArgTable <- finalArgTable[corrVal, ]
    
    finalArgTable <- renameColumn(finalArgTable, "Edu", "Education Level")
    finalArgTable <- renameColumn(finalArgTable, "argu", arg)
    
    finalArgTable <- finalArgTable[(order(finalArgTable$Year, decreasing = TRUE)), ]
    
    return(finalArgTable)
    
  } else {
    stop("Ran into error")
  }

}

retrieveRaceVsOf55Args(race, arg){
  
  if (!(race %in% dfa_levels[["Category"]])) {
    stop("Input Valid Race Argument: White, Black, Hispanic, Other")
  }
  
  if (!(arg %in% lookup$args)) {
    stop("Input Valid of 5 Arguments: Net Worth, Liabilities, Debt, 
         Retirement Account Value, 
         or Financial Assets for second argument.")
  }
  
  lookupVar <- match(arg, lookup$args)
  sourceVar <- lookup$source[lookupVar]
  rawNameVar <- lookup$rawName[lookupVar]
  
  if (sourceVar == "DFA") {
    newdata <- dfa_levels_detail
    

  } else if (sourceVar == "SCF") {
    newData <- scfPrefixRemovable(scf_mean)
    
    yearCol <- newData[["Year"]] 
    eduCol <- newData[["Race"]]
    argCol <- newData[[rawNameVar]]
  }
}

newData <- scfPrefixRemovable(scf_mean)

View(newData)

newData <- 





# This function will order by which category in the processed datasets, descending, For example,
# if the function calls to be ordered by net worth, the function will return a dataset
# that shall be ordered by net worth, descending. This will overwrite the default ordered by date, descending.
orderBy <- function(data, category) {
  if (category %in% names(data)) {
    newOrder <- order(data[[category]], decreasing = TRUE)
    data <- data[newOrder, ]
    return(data)
  } else {
    stop("Enter a valid category for your data to order by")
  }
}

showX <- fuction (data, category1 = NA, category2 = NA, category3 = NA, category4 = NA, category5 = NA) {
  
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

#' Functions marked with a star will most likely have to be removed
#' as they are only used once, which defeats the purpose of the function
#' and should be used for general data cleaning.

# List all functions and their uses. Then, list any new functions
# that may be added to the code.
# renameColumn(): renames a column based on 3 arguments: 
# - a given dataset
# - the original column name in vector form
# - the new column name in vector form
#
#
# dfaRetrieveQuartersPerYearAvg(): 
# this can only work with datasets prefixed with DFA, as only those datasets
# report quarters in years rather than whole years. This function takes in 
# two arguments:
# - a given dfa dataset,
# - a given category in the dataset. for example, if the argument is
# "Networth", it will take all rows in the Networth column and add up each
# quarter within that year, so networth reported quarterly in 2000 will be 
# averaged into one year, and so on.


# *dfaEduRename(): this can only work with datasets prefixed DFA, as only those
# datasets can report quarters in years rather whole years. This function takes
# in two arguments:
# - a given dfa education dataset
# - a category (column name) found in the dfa Education dataset
# reuses the renameColumn() and dfaRetrieveQuartersPerYearAvg() functions



# *scfPrefixRemovable(): only works with datasets prefixed SCF
# This function takes in one argument:
# - a given scf dataset
# removes the prefix "Non-hispanic" from data entries in the SCF dataset.


# *scfEduRename(): only works with datasets prefixed SCF
# This function takes in one argument:
# - a given scf dataset
# renames entried in the column named "education" in the SCF dataset


# scfYRCatSelection(): only works with datasets prefixed SCF
# This functions takes in two arguments:
# - a given scf dataset
# - a given column name within the scf dataset
# # retrieves a new dataframe filtered from the original SCF dataset, containing 
# the year, race, and the given category. This does not change anything in the dataset,
# but rather grabs columns from the original SCF dataset and outputs it into a new dataframe
# for the purpose of easier readability

# im not entirely sure if this function should be removed entirely and be added
# into data cleaning or to keep this function instead. Can't this be performed by a filter
# function with null/ NA preset arguments? im not sure.


# *retrieveRaceVs function series.
# the retrieveRaceVs series will retrieve a given category based on the variables 
# we as a team decided on before beginning the project. It is split into 5 functions
# that retrieve Net worth, financial assets, debt, liabilities, and retirement account
# worth. These functions only take in one argument:
# - a race category found in the DFA and SCF rows. 

# However, I believe these functions can be collapsed into one function, reducing the amount
# of code needed and repetitiveness in the data processing section of the project.
# This will be the most likely course of action and be completed before monday.

# lookup variable:
# a dataframe created that is used as a reference for the retrieveEduVsOf5Args().
# this variable is mainly used to differentiate between SCF and DFA levels, as
# they both contain different categories that need to be retrieved at once and merged
# into one dataframe

# retrieveEduVsOf5Args()
# education levels is used as a common variable for each of the 5 variables.
# so if a bachelor education level is requested, the function will return
# the 5 variables our time decided on beforehand, which includes:
# Net worth, financial assets, debt, liabilities, and retirement account
# worth. 




# Functions to be added based on plan made:



#' "functions regarding ratios". Create a function that takes in any dataset
#' based on the DFA data sets. ENSURE TO SPECICIFY THE DATASET USED
#' IN THE FUNCTION'S DESCRIPTION
#' 
#' overall revision of the data processing rmd





