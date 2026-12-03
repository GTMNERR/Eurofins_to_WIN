# load libraries and data files 
# uncomment below if necessary
# source('R/00_loadpackages_AEL.R')

# 01 load data --------------------------------------------------
## load Lab data file
## this file should be in the 'data/2025' folder
## file needs to be renamed to AEL lab file name
## EDIT and/or REVIEW file prior to loading it
## if new parameters are added or removed the code will need to be edited
## code is currently based on the 2025 lab file format
## DO NOT include field data. Field data are input into WIN using the DEP WIN files
##Remember to manually enter chlorophyll prep date and time to AEL file prior to loading

## Load Europhins Lab file
Euro_Grab <- read.csv(here::here('data', 
                           '2026',
                           '670-92547-1_Std_Tal.csv'))
# inspect the data
glimpse(Euro_Grab)

# 02 wrangle-tidy data ------------------------------------------------------
## modifying project ID to include no spaces
## populated a bunch of columns with "blanket" information
## replacing analysis method for Orthophosphate to match Euro_Grab

# Replace . from column names and replace with blank underscore to match LIMS field data file and Filter out matrix spikes, and recovery data from Europhins file
Euro_Grab2 <- Euro_Grab %>% 
  rename_with(~ str_replace_all(.x, fixed("."), "_")) %>%
  filter(!Sample_Type %in% c("MS", "MSD", "LCS", "MB"))

# double check column names
names(Euro_Grab2)

#Rename some of the columns and populate fields
Euro_Grab3 <- Euro_Grab2 %>%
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
                #   toupper(`Project ID`),
                # (across(.cols = 1, str_remove_all, pattern = fixed(" "))),
                Activity_Time_Zone = "EST",
                Sampling_Agency_Name = "FDEP GUANA TOLOMATO MATANZAS NATIONAL ESTUARINE RESEARCH RESERVE",
                Activity_Depth_Unit = "m",
                Total_Depth_Unit = "m",
                # Preparation_Time_Zone = "EST", # Do not populate this if there is no Prep Date/Time
                Analysis_Time_Zone = "EST",
                Lab_Accreditation_Authority = "NELAC",
                Sampler_Name = "Megan Howkins") %>%
  dplyr::mutate(Analysis_Method = as.character(Analysis_Method)) %>%
  # dplyr::mutate(Analysis_Date_Time = mdy_hm(Analysis_Date_Time)) %>%
  dplyr::mutate(Activity_ID = Lab_Sample_ID) %>%   # Duplicate columns
  dplyr::mutate(Activity_End_Date_Time = Activity_Start_Date_Time)
  # May need to add/populate method blank ID here. See what happens during WIN upload

## Populate columns

Euro_Grab4 <- Euro_Grab3 %>%
  dplyr::mutate(Activity_Type = case_when(
    str_detect(Monitoring_Location, "dup") ~ "Field Replicate",
    str_detect(Monitoring_Location, "1.1") ~ "Sample",
    str_detect(Monitoring_Location, "Field Blank") ~ "Field Blank")) %>%
  dplyr::mutate(Monitoring_Location_ID = case_when(
    str_detect(Monitoring_Location, "PC") ~ "GTMPCNUT",
    str_detect(Monitoring_Location, "PI") ~ "GTMPINUT",
    str_detect(Monitoring_Location, "FM") ~ "GTMFMNUT",
    str_detect(Monitoring_Location, "SS") ~ "GTMSSNUT")) %>%
  dplyr::mutate(Matrix = case_when(Activity_Type == "Sample" | Activity_Type == "Field Replicate" ~ "AQUEOUS-Surface Water",
                                   Activity_Type == "Field Blank" ~ "QCMatrix-Water")) %>%
  dplyr::mutate(Sample_Collection_Type = case_when(Activity_Type == "Sample" | Activity_Type == "Field Replicate" ~ "Intermediate Grab")) %>%
  dplyr::mutate(Sample_Collection_Equip_Name = case_when(Sample_Collection_Type == "Intermediate Grab" ~ "Water Sampler (Other)")) %>%
  dplyr::mutate(Org_Analyte_Name = case_when(Analyte == "Orthophosphate as P" ~ "Orthophosphate (P)")) %>%
  dplyr::mutate(Analysis_Method = case_when(Analysis_Method == "365.1" ~ "EPA 365.1 (48 hour hold time)")) %>%
  dplyr::mutate(Lab_ID = case_when(Analysis_Lab == "Eurofins Orlando" ~ "E83018")) %>%
  dplyr::mutate(Field_Blank_Batch_ID = Activity_ID[9]) %>%  #### IMPT: CHANGE THIS # TO THE FIELD BLANK NUMBER 
  dplyr::mutate(Master_Activity_ID = case_when(
    Monitoring_Location_ID == "GTMPCNUT" & Activity_Type == "Field Replicate" ~ Activity_ID[1],
    Monitoring_Location_ID == "GTMPINUT" & Activity_Type == "Field Replicate" ~ Activity_ID[3],
    Monitoring_Location_ID == "GTMFMNUT" & Activity_Type == "Field Replicate" ~ Activity_ID[5],
    Monitoring_Location_ID == "GTMSSNUT" & Activity_Type == "Field Replicate" ~ Activity_ID[7])) %>%
  dplyr::mutate(DEP_Analyte_ID = case_when(Org_Analyte_Name == "Orthophosphate (P)" ~ "1870" )) %>%
  dplyr::mutate(Org_Detection_Unit = Result_Unit) %>%
  dplyr::mutate(Result_Value_Type_Name = case_when(Value_Qualifier == "J" ~ "Estimated",
                Value_Qualifier == "A" ~ "Calculated",
                TRUE ~ "Actual")) %>% 
  dplyr::mutate(across(c(Activity_Depth_Unit, Total_Depth_Unit), ~ if_else(Activity_Type == "Field Blank", NA_character_, .x)))

# Create a field data Activity_ID to be used later
Euro_Grab5 <- Euro_Grab4 %>%
  dplyr::mutate(Activity_ID_FD = Activity_ID,
                Activity_ID_FD = str_c(Activity_ID_FD, "-FP1")) %>%
  dplyr::mutate(Activity_ID_FD = if_else(Matrix != "AQUEOUS-Surface Water", "", Activity_ID_FD))
                
# Check column formats
glimpse(Euro_Grab5)

## Select columns for final table
#Get column names and numbers for sorting
column_info <- setNames(seq_along(colnames(Euro_Grab5)), colnames(Euro_Grab5))
print(column_info)

#Reorder columns for final output
Euro_Grab6<- Euro_Grab5 %>%
  dplyr::select(62, 73, 70, 83, 74, 72, 5, 71, 63, 3, 74, 64, 75, 65, 66, 69, 78, 79, 80, 76, 12, 13, 17, 15, 81,
                14, 39, 37, 38, 7, 9, 67, 77, 68, 1, 36, 45, 8, 6, 19, 22, 82) 


##dplyr::select(62, 74, 71, 73, 5, 72, 63, 3, 75, 64, 76, 65, 66, 70, 79, 80, 81, 77, 12, 13, 17, 
   ##               15, 82, 14, 39, 37, 38, 67, 7, 9, 68, 78, 69, 1, 36, 45, 8, 6, 19, 22, 83) 

#Double check new order against format skeleton file
#Get column names and numbers for sorting
column_info_check <- setNames(seq_along(colnames(Euro_Grab5)), colnames(Euro_Grab5))
print(column_info_check)

