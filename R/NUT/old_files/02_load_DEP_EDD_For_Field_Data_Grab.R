# load libraries and data files 
# uncomment below if necessary
# source('R/00_loadpackages_AEL.R')

# 01 load data --------------------------------------------------
## load Lab data file
## this file should be in the 'data/2026' folder
## script needs to be renamed to Eurofins lab file name
## EDIT and/or REVIEW file prior to loading it
## if new parameters are added or removed the code will need to be edited
## code is currently based on the 2026 Eurofins file format
## DO NOT include field data. Field data are input into WIN using the DEP WIN files

## Load Exported EDD file from LIMS for Activity Depth
field <- readxl::read_xlsx(here::here('data', 
                                      '2026',
                                      '2026_Aug_Grab_EDD.xlsx'))
Depth <- read.csv(here::here('data', 
                              '2026',
                              'NERR-2026-08-13-01_10-07-2026_Grab_KP.csv'))
# inspect the data
glimpse(field)

# 02 wrangle-tidy data ------------------------------------------------------
## use `` around each column name to preserve WIN format (includes spaces)
## populated a bunch of columns with "blanket" information
## replacing analysis method for Orthophosphate to match WIN

# Get Activity Depth and Total Depth from Grab samples
Depth <- field %>%
  dplyr::distinct(Activity_ID, .keep_all = TRUE) %>%
  dplyr::mutate(Activity_Start_Date_Time = format(Start_Date_Time, format = "%m/%d/%Y %H:%M"))
  
# Add depth data to Eurofins file
Euro_Grab7 <- Euro_Grab6 %>%
  left_join(Depth %>% select(Activity_Start_Date_Time, Activity_Depth, Total_Depth), by = "Activity_Start_Date_Time")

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


## Select columns for final table
#Get column names and numbers for sorting
column_info <- setNames(seq_along(colnames(field3)), colnames(field3))
print(column_info)

#Reorder columns for final output
field4<- field3 %>%
  dplyr::select(2:54) 

#Double check new order against format skeleton file
#Get column names and numbers for sorting
column_info_check <- setNames(seq_along(colnames(field4)), colnames(field4))
print(column_info_check)

# inspect the data to check formats
glimpse(field4)  


