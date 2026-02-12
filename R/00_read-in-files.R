# this is a script that reads in public use mortality files from the existing FTP page
# datasets: https://ftp.cdc.gov/pub/Health_Statistics/NCHS/datalinkage/linked_mortality/
# data documentation: https://www.cdc.gov/nchs/linked-data/mortality-files/index.html 
# date: 2026-02-12

## RUN ONLY ONCE to obtain data

# setup ----

library(tidyverse)

# read in files ----

# this function takes in the following parameters:
## survey (NHANES or NHIS)
## survey year range (covers all years from start_year (e.g. 2005) to end year (e.g. 2008))

read_in_files <- function(survey, start_year, end_year){
  
  start_year_num <- as.numeric(start_year)
  end_year_num <- as.numeric(end_year)
  
  # Read in the files_available CSV
  files_df <- read.csv("data/files_available.csv", stringsAsFactors = FALSE)
  
  # Filter for the specified survey
  survey_files <- files_df[files_df$survey == survey, ]
  
  if(nrow(survey_files) == 0){
    print(paste("No files found for survey:", survey))
    return(NULL)
  }
  
  # Filter files where the survey period is fully bounded within the user's year range
  matching_files <- survey_files[
    survey_files$survey_start_year >= start_year_num & 
      survey_files$survey_end_year <= end_year_num, 
  ]
  
  if(nrow(matching_files) == 0){
    print(paste("No files found for", survey, "between", start_year, "and", end_year))
    return(NULL)
  }
  
  print(paste("Found", nrow(matching_files), "file(s) to process"))
  print(matching_files$filename)
  
  # Initialize empty list to store dataframes
  all_data <- list()
  
  # Process each file
  for (i in 1:nrow(matching_files)){
    
    filename <- matching_files$filename[i]
    file_start_year <- matching_files$survey_start_year[i]
    file_end_year <- matching_files$survey_end_year[i]
    
    print(paste("Processing:", filename))
    
    srvyin <- paste0("https://ftp.cdc.gov/pub/Health_Statistics/NCHS/datalinkage/linked_mortality/", filename)
    
    tryCatch({
      dsn <- read_fwf(file=srvyin,
                      col_types = "ciiiiiiidd",
                      fwf_cols(publicid = c(1,14),
                               eligstat = c(15,15),
                               mortstat = c(16,16),
                               ucod_leading = c(17,19),
                               diabetes = c(20,20),
                               hyperten = c(21,21),
                               dodqtr = c(22,22),
                               dodyear = c(23,26),
                               wgt_new = c(27,34),
                               sa_wgt_new = c(35,42)
                      ),
                      na = c("", ".")
      )
      
      print(paste("Successfully read", nrow(dsn), "rows"))
      
      # Add to list
      all_data[[i]] <- dsn
      
    }, error = function(e) {
      print(paste("Error processing", filename, ":", e$message))
    })
    
  }
  
  # Bind all dataframes together
  if(length(all_data) > 0){
    combined_data <- do.call(rbind, all_data)
    
    print(paste("Combined dataset has", nrow(combined_data), "total rows"))
    
    # Save as .Rda
    rda_filename <- paste0("data/", survey, "-NDI_", start_year, "-", end_year, ".Rda")
    save(combined_data, file = rda_filename)
    print(paste("Saved combined R dataframe to:", rda_filename))
    
    # Save as CSV
    csv_filename <- paste0("data/", survey, "-NDI_", start_year, "-", end_year, ".csv")
    write.csv(combined_data, file = csv_filename, row.names = FALSE)
    print(paste("Saved combined CSV to:", csv_filename))
    
    return(combined_data)
  } else {
    print("No data was successfully read")
    return(NULL)
  }
  
}

# Example usage:
 nhis_data <- read_in_files("NHIS", 2008, 2010)  
# Creates: 
#   - data/NHIS-NDI_2001-2010.Rda
#   - data/NHIS-NDI_2001-2010.csv
 

# quick summary stats ----
 
 
 # Variable frequencies
 
 #ELIGSTAT: Eligibility Status for Mortality Follow-up
 table(combined_data$eligstat)
 #1 = "Eligible"
 #2 = "Under age 18, not available for public release"
 #3 = "Ineligible"
 
 #MORTSTAT: Final Mortality Status
 table(combined_data$mortstat, useNA="ifany")
 # 0 = Assumed alive
 # 1 = Assumed deceased
 # <NA> = Ineligible or under age 18
 
 #UCOD_LEADING: Underlying Cause of Death: Recode
 table(combined_data$ucod_leading, useNA="ifany")
 # 1 = Diseases of heart (I00-I09, I11, I13, I20-I51)
 # 2 = Malignant neoplasms (C00-C97)
 # 3 = Chronic lower respiratory diseases (J40-J47)
 # 4 = Accidents (unintentional injuries) (V01-X59, Y85-Y86)
 # 5 = Cerebrovascular diseases (I60-I69)
 # 6 = Alzheimer's disease (G30)
 # 7 = Diabetes mellitus (E10-E14)
 # 8 = Influenza and pneumonia (J09-J18)
 # 9 = Nephritis, nephrotic syndrome and nephrosis (N00-N07, N17-N19, N25-N27)
 # 10 = All other causes (residual)
 # <NA> = Ineligible, under age 18, assumed alive, or no cause of death data available
 
 #DIABETES: Diabetes Flag from Multiple Cause of Death (MCOD)
 table(combined_data$diabetes, useNA="ifany")
 # 0 = No - Condition not listed as a multiple cause of death
 # 1 = Yes - Condition listed as a multiple cause of death
 # <NA> = Assumed alive, under age 18, ineligible for mortality follow-up, or MCOD not available
 
 #HYPERTEN: Hypertension Flag from Multiple Cause of Death (MCOD)
 table(combined_data$hyperten, useNA="ifany")
 # 0 = No - Condition not listed as a multiple cause of death
 # 1 = Yes - Condition listed as a multiple cause of death
 # <NA> = Assumed alive, under age 18, ineligible for mortality follow-up, or MCOD not available
 

 # end ---- 
 