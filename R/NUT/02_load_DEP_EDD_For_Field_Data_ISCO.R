# load libraries and data files 
# uncomment below if necessary
# source('R/00_loadpackages_AEL.R')

# 01 load data --------------------------------------------------
## load Lab data file
## this file should be in the 'data/2026' folder
## script needs to be edited to match Eurofins lab file name
## EDIT and/or REVIEW file prior to loading it
## if new parameters are added or removed the code will need to be edited
## code is currently based on the 2026 Eurofins lab file format
## DO NOT include field data. Field data are input into WIN using the DEP WIN files

## Load Exported EDD file from LIMS for field data
field <- readxl::read_xlsx(here::here('data', 
                                      '2026',
                                      'NERR-2026-09-18-01_11-11-2026_ISCO_KP.xlsx'))
field <- readxl::read_xlsx(here::here('data', 
                                      '2026',
                                      'NERR-2026-09-18-01_11-11-2026_ISCO_KP.xlsx'))

## Load Exported the migrated file from LIMS for Activity Depth. It is required for PO4F data
field <- read.csv(here::here('data', 
                             '2026',
                             '_21FLGTM_NERR-2026-09-18-01_11-11-2026_ISCO_KP_WIN_Migrated_Records_20261111.csv'))

# inspect the data
glimpse(field)

field <- field %>%
  dplyr::rename_with(~ gsub(".", "_", .x, fixed = TRUE)) 

# 02 wrangle-tidy data ------------------------------------------------------
## populated a bunch of columns with "blanket" information
## replacing analysis method for Orthophosphate to match WIN

# Filter out field data from field file, change date/time columns to character, and add Statistical Base column

field2 <- field %>%
  dplyr::filter(Activity_Type == 'Field') %>%
  dplyr::mutate(Lab_Sample_ID = as.character(Lab_Sample_ID),
              Start_Date_Time = format(Start_Date_Time, format = "%m/%d/%Y %H:%M"),
              End_Date_Time = format(End_Date_Time, format = "%m/%d/%Y %H:%M"),
              Analysis_Date_Time = format(Analysis_Date_Time, format = "%m/%d/%Y %H:%M"),
              Percent_Recovery = as.integer(Percent_Recovery),
              RPD = as.integer(RPD),
              Statistical_Base = "")

# inspect the data to check formats
glimpse(field2)  

# Rename some of the columns
field3 <- field2 %>%
  dplyr::rename(Monitoring_Location_ID = Monitoring_Location,
                Activity_Start_Date_Time = Start_Date_Time,
                Activity_End_Date_Time = End_Date_Time,
                Activity_Time_Zone = Time_Zone,
                Sample_Collection_Type = Collection_Type,
                Sampling_Agency_Name = Sampling_Agency,
                Sample_Collection_Equip_Name = Collection_Equipment,
                DEP_Analyte_ID = Analyte_ID,
                Org_Analyte_Name = Analyte_Name,
                Org_Detection_Unit = Detection_Unit,
                Preparation_Date_Time = Prep_Date_Time,
                Preparation_Time_Zone = Prep_Time_Zone,
                Result_Value_Type_Name = Result_Value_Type)

# Change Activity ID to just station names
field4 <- field3 %>%
  dplyr::mutate(Activity_ID = str_extract(Activity_ID, "^.*?(?=-)"))

## Select columns for final table
#Get column names and numbers for sorting
column_info <- setNames(seq_along(colnames(field4)), colnames(field4))
print(column_info)

#Reorder columns for final output
field5<- field4 %>%
  dplyr::select(2:54) 

#Double check new order against format skeleton file
#Get column names and numbers for sorting
column_info_check <- setNames(seq_along(colnames(field5)), colnames(field5))
print(column_info_check)

# inspect the data to check formats
glimpse(field5)  


