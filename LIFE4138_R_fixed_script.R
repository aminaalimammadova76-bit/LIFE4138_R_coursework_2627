##############
# Description of code function:
#This script loads an insect growth dataset,reshapes and cleans it,calculates summary statistics and percentage growth over time,reshapes the summary into wide and transposed formats,and exports all results to CSV files.

# Suggested improvements:
#Fixed missing column references,corrected typo in counting function(n()),fixed percentage growth formula multiplier(100),removed redundant filter logic, and aligned row names for export consistency

##############

library(dplyr)
library(tidyr)
#input and output filenames
INPUT_CSV <- "insect_growth.csv"

OUTPUT_LONG <- "insect_growth_long.csv"
OUTPUT_SUMMARY <- "growth_summary.csv"
OUTPUT_GROWTH <- "percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY <- "percentage_growth_summary.csv"
OUTPUT_WIDE <- "growth_summary_wide.csv"
OUTPUT_TRANSPOSED <- "growth_summary_transposed.csv"
#Valid treatment names and measurement days
TREATMENTS <- c("Low", "Moderate", "High")
MEASUREMENT_DAYS <- c(0, 7, 14, 21)
#reading the input file and checking that it has the required structure 
load_data <- function(filename) {
  
  df <- read.csv(filename)
    
  required_columns <- c(
    "individual",
    "treatment",
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
 ) 
 #stop with a specific message if any required columns are missing
  missing <- setdiff(required_columns, names(df))
  
  if (length(missing) > 0) {
    stop(
      paste(
        "Missing required columns:",
        paste(missing, collapse = ", ")
      )
    )
  }
 #each individual should have one row in the original wide-format data 
  if (any(duplicated(df$individual))) {
    stop("Duplicate individual identifiers found")
  }
  #verify that all mass measurement columns contain numeric data
  mass_columns <- c(
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )
  
  if (!all(sapply(df[mass_columns], is.numeric))) {
    stop("Body mass columns must contain numeric values")
  }
  
  return(df)
}

#function to convert wide mass columns into long format
reshape_data <- function(df) {
  
  long_data <- df %>%
    pivot_longer(
      cols = starts_with("mass_day"),
      names_to = "day",
#Error1(LOUD)Fixed:Changed values_to from 'mass' to 'mass_mg'so downstream functions find the expected column name
      values_to = "mass_mg"
    )
 #Exact numeric day values from column names(e.g.,'mass_day14'->14)
  long_data$day <- as.numeric(
    sub("mass_day", "", long_data$day)
  )
  
  return(long_data)
}
#Function to filter valid treatments, days, and positive non-missing mass values
clean_data <- function(df) {
 #keep only valid treatment groups defined in TREATMENTS 
  df <- df %>%
    filter(treatment %in% TREATMENTS)
 #Error2 Fixed : Removed 'filter(treatment != "High")'which erroneously excluded the "High" treatment group and caused reshape_summary()to fail later  

#Keep only valid measurement days  
  df <- df %>%
    filter(day %in% MEASUREMENT_DAYS)
 #Remove rows with missing mass values 
  df <- df %>%
    filter(!is.na(mass_mg))
 #remove biologically impossible zero or negative mass values 
  df <- df %>%
    filter(mass_mg > 0)
 #sort data cleanly by treatment, individual, and day 
  df <- df %>%
    arrange(treatment, individual, day)
  
  return(df)
}
#function to calculate mean, standard deviation,sample size and SEM by treatment and day
calculate_summary <- function(df) {
  
  summary <- df %>%
    group_by(treatment, day) %>%
    summarise(
      mean_mass = mean(mass_mg),
      sd_mass = sd(mass_mg),
      n = n(),
      .groups = "drop"
    )
#compute standard error of the mean(SEM)  
  summary$sem <- summary$sd_mass / sqrt(summary$n)
 #order summary table by treatment and day 
  summary <- summary %>%
    arrange(treatment, day)
  
  return(summary)
}

#function to calculate percentage growth from day 0 to day 21 for each individual
calculate_growth <- function(df) {
  ##filter dataset to baseline(day0) and final(day21)measurements
    growth_data <- df %>%
    filter(day %in% c(0, 21))
 #Pivot back to wide format to place day0 and day21 side by side 
  growth_data <- growth_data %>%
    pivot_wider(
      id_cols = c(individual, treatment),
      names_from = day,
      values_from = mass_mg,
      names_prefix = "day"
    )
  #retain only individuals with valid measurements at both day 0 and day 21
  growth_data <- growth_data %>%
    filter(!is.na(day0) & !is.na(day21))
  #calculate growth percentage 
  growth_data <- growth_data %>%
    mutate(
      #Error3 (SILENT) Fixed : Changed multiplier from 1000 to 100 to calculate true percentage growth
      percentage_growth = ((day21 - day0) / day0) * 100
    )
 #sort output by treatment and individual 
  growth_data <- growth_data %>%
    arrange(treatment, individual)
  
  return(growth_data)
}

#Function to summarise percentage growth across treatment groups
summarise_growth <- function(df) {
  
  growth_summary <- df %>%
    group_by(treatment) %>%
    summarise(
      mean_growth = mean(percentage_growth),
      sd_growth = sd(percentage_growth),
     ## ERROR 4 (LOUD) FIXED: Corrected typo `nn()` to `n()` to count observations per group
      n = n(),
      .groups = "drop"
    )
 ## Calculate SEM for percentage growth
  growth_summary$sem <- growth_summary$sd_growth /
    sqrt(growth_summary$n)
  
  return(growth_summary)
}


#Function to reshape mean mass summary into wide and transposed formats
reshape_summary <- function(summary) {
  #Select relevant columns for reshaping
  mean_data <- summary %>%
    select(treatment, day, mean_mass)
 #Pivot so each treatment group is a separate column 
  wide_summary <- mean_data %>%
    pivot_wider(
      names_from = treatment,
      values_from = mean_mass
    )
 #Ensure rows are ordered chronologically by day 
  wide_summary <- wide_summary %>%
    arrange(day)
#Convert treatment columns to a matrix and transpose so rows are treatments and columns are days  
  mass_matrix <- as.matrix(
    wide_summary[, TREATMENTS]
  )
  
  transposed <- t(mass_matrix)
  
  transposed <- as.data.frame(transposed)
 #Label transposed columns as day0, day7, etc 
  names(transposed) <- paste0(
    "day",
    wide_summary$day
  )
 #Add treatment names as the first column 
  transposed$treatment <- rownames(transposed)
  
  transposed <- transposed %>%
    select(treatment, everything())
  
  return(
    list(
      wide = wide_summary,
      transposed = transposed
    )
  )
}
#Function to export all generated data frames to CSV files
export_results <- function(long_data,
                           summary,
                           growth_data,
                           growth_summary,
                           reshaped) {
  
  write.csv(
    long_data,
    OUTPUT_LONG,
    row.names = FALSE
  )
 #Error 5 (SILENT) Fixed: Changed row.names from TRUE to FALSE for consistent CSV formatting without extra index column 
  write.csv(
    summary,
    OUTPUT_SUMMARY,
    row.names = FALSE
  )
  
  write.csv(
    growth_data,
    OUTPUT_GROWTH,
    row.names = FALSE
  )
  
  write.csv(
    growth_summary,
    OUTPUT_GROWTH_SUMMARY,
    row.names = FALSE
  )
  
  write.csv(
    reshaped$wide,
    OUTPUT_WIDE,
    row.names = FALSE
  )
  
  write.csv(
    reshaped$transposed,
    OUTPUT_TRANSPOSED,
    row.names = FALSE
  )
  
  cat("All results exported successfully.\n")
}

#Main execution pipeline

      
#Load and validate input dataset
df <- load_data(INPUT_CSV)
#Reshape from wide to long format
long_data <- reshape_data(df)
#Clean and filter data
long_data <- clean_data(long_data)
#Generate summary statistics by treatment and day
summary <- calculate_summary(long_data)
#Calculate individual percentage growth (day 0 to day 21)
growth_data <- calculate_growth(long_data)
#Summarise percentage growth by treatment
growth_summary <- summarise_growth(growth_data)
#Reshape summary tables into wide and transposed views
reshaped <- reshape_summary(summary)
#Print summary tables to console
cat("\nBody mass summary:\n")
print(summary)

cat("\nPercentage growth summary:\n")
print(growth_summary)

#Error 6 (SILENT) Fixed: Added missing call to export_results() so that all output CSV files are actually saved
export_results(long_data, summary, growth_data, growth_summary, reshaped)