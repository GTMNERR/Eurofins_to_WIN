# load libraries and data files 
# uncomment below if necessary
# source('R/00_loadpackages_AEL.R')

# 01 load data --------------------------------------------------
## load Lab data file
## this file should be in the 'data/2026' folder
## script needs to be edited to match lab file name
## EDIT and/or REVIEW file prior to loading it
## if new parameters are added or removed the code will need to be edited
## code is currently based on the 2026 Eurofins file format
## DO NOT include field data. Field data are input into Euro_Isco using the DEP EDD files

## Load Eurofins Lab file
Euro_Isco <- read.csv(here::here('data', 
                           '2026',
                           '670-98073-1_Std_Tal.csv'))

## Load Exported the migrated file from LIMS for Activity Depth. It is required for PO4F data
field <- read.csv(here::here('data', 
                             '2026',
                             '_21FLGTM_NERR-2026-09-18-01_11-11-2026_ISCO_KP_WIN_Migrated_Records_20261111.csv'))

# inspect the data
glimpse(Euro_Isco)

# 02 wrangle-tidy data ------------------------------------------------------
## modifying project ID to include no spaces
## populated a bunch of columns with "blanket" information
## replacing analysis method for Orthophosphate to match Euro_Isco

# Replace . from column names and replace with blank underscore to match LIMS field data file and Filter out matrix spikes, and recovery data from Europhins file
Euro_Isco2 <- Euro_Isco %>% 
  rename_with(~ str_replace_all(.x, fixed("."), "_")) %>%
  filter(!Sample_Type %in% c("MS", "MSD", "LCS", "MB")) %>%
  filter(Result_Status == "PRIMARY")

# double check column names
names(Euro_Isco2)

#Rename some of the columns and populate fields
Euro_Isco3 <- Euro_Isco2 %>%
  dplyr::rename(Monitoring_Location = Client_Sample_ID,
                Activity_Start_Date_Time = Collection_Date,
                Result_Value = Result,
                Result_Unit = Unit,
                MDL = Low_Limit,
                PQL = High_Limit,
                Value_Qualifier = Flag,
                Sample_Fraction = Prep_Type,
                Preparation_Date_Time = Prep_Date,
                Analysis_Date_Time = Analysis_Date,
                Method_Batch_ID = Prep_Batch,
                Analytical_Batch_ID = Analysis_Batch,
                Dilution = Dilution_Factor) %>%
  dplyr::mutate(Project_ID = "NERR-SWMP",
                Activity_Time_Zone = "EST",
                Sampling_Agency_Name = "FDEP GUANA TOLOMATO MATANZAS NATIONAL ESTUARINE RESEARCH RESERVE",
                Activity_Depth_Unit = "m",
                Total_Depth_Unit = "m",
                # Preparation_Time_Zone = "EST", # Do not populate this if there is no Prep Date/Time
                Analysis_Time_Zone = "EST",
                Lab_Accreditation_Authority = "NELAC",
                Sampler_Name = "Megan Howkins") %>%
  dplyr::mutate(Analysis_Method = as.character(Analysis_Method), 
                Result_Value = as.character(Result_Value),
                Activity_ID = Lab_Sample_ID,    # Duplicate columns
                Activity_End_Date_Time = Activity_Start_Date_Time, 
                Monitoring_Location = if_else(row_number() == 1, Monitoring_Location, gsub(" ", "", Monitoring_Location))) # Removing spaces in between station names and keeping row 1 which is field blank
                #May need to change == 1 if field blank is in a different row

## Populate columns

Euro_Isco4 <- Euro_Isco3 %>%
  dplyr::mutate(Activity_Type = case_when(
    str_detect(Monitoring_Location, "gtmpcnut") ~ "Sample",
    str_detect(Monitoring_Location, "Field Blank") ~ "Field Blank")) %>%
  dplyr::mutate(Monitoring_Location_ID = case_when(
    str_detect(Monitoring_Location, "pc") ~ "GTMPCNUT")) %>%
  dplyr::mutate(Matrix = case_when(Activity_Type == "Sample" ~ "AQUEOUS-Surface Water",
                                   Activity_Type == "Field Blank" ~ "QCMatrix-Water")) %>%
  dplyr::mutate(Sample_Collection_Type = case_when(Activity_Type == "Sample" ~ "Intermediate Grab-Time Series")) %>%
  dplyr::mutate(Sample_Collection_Equip_Name = case_when(Sample_Collection_Type == "Intermediate Grab-Time Series" ~ "Autosampler")) %>%
  dplyr::mutate(Org_Analyte_Name = case_when(Analyte == "Orthophosphate as P" ~ "Orthophosphate (P)")) %>%
  dplyr::mutate(Analysis_Method = case_when(Analysis_Method == "365.1" ~ "EPA 365.1 (48 hour hold time)")) %>%
  dplyr::mutate(Lab_ID = case_when(Analysis_Lab == "Eurofins Orlando" ~ "E83018")) %>%
  dplyr::mutate(Field_Blank_Batch_ID = Activity_ID[1]) %>%  #### IMPT: CHANGE THIS # TO THE FIELD BLANK NUMBER 
  dplyr::mutate(DEP_Analyte_ID = case_when(Org_Analyte_Name == "Orthophosphate (P)" ~ "1870" )) %>%
  dplyr::mutate(Org_Detection_Unit = Result_Unit) %>%
  dplyr::mutate(Result_Value_Type_Name = case_when(Value_Qualifier == "J" | Value_Qualifier == "J3" ~ "Estimated",
                Value_Qualifier == "A" ~ "Calculated",
                TRUE ~ "Actual")) %>% 
  dplyr::mutate(across(c(Activity_Depth_Unit, Total_Depth_Unit), ~ if_else(Activity_Type == "Field Blank", NA_character_, .x)))

# Check column formats
glimpse(Euro_Isco4)

## Select columns for final table
#Get column names and numbers for sorting
column_info <- setNames(seq_along(colnames(Euro_Isco4)), colnames(Euro_Isco4))
print(column_info)

#Reorder columns for final output
Euro_Isco5<- Euro_Isco4 %>%
  dplyr::select(62, 73, 70, 72, 5, 71, 63, 3, 74, 64, 75, 65, 66, 69, 78, 79, 80, 76, 12, 13, 17, 15, 81,
                14, 39, 37, 38, 7, 9, 67, 77, 68, 1, 36, 45, 8, 6, 19, 22, 81) 

#Double check new order against format skeleton file
#Get column names and numbers for sorting
column_info_check <- setNames(seq_along(colnames(Euro_Isco5)), colnames(Euro_Isco5))
print(column_info_check)

