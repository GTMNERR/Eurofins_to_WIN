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
                           '670-99909-1_Std_Tal.csv'))


## Load Exported EDD file from LIMS for Activity Depth. It is required for PO4F data
Depth <- read.csv(here::here('data', 
                             '2026',
                             'NERR-2026-10-09-01_11-30-2026_Grab_KP.csv'))
# inspect the data
glimpse(Depth)

# inspect the data
glimpse(Euro_Grab)

# 02 wrangle-tidy data ------------------------------------------------------
## modifying project ID to include no spaces
## populated a bunch of columns with "blanket" information
## replacing analysis method for Orthophosphate to match Euro_Grab

# Replace . from column names and replace with blank underscore to match LIMS field data file
# Filter out matrix spikes, and recovery data from Europhins file
# Filter out field blank
Euro_Grab2 <- Euro_Grab %>% 
  rename_with(~ str_replace_all(.x, fixed("."), "_")) %>%
  filter(!Sample_Type %in% c("MS", "MSD", "LCS", "MB")) %>%
  filter(Client_Sample_ID != "Field Blank") %>%
  filter(Result_Status == "PRIMARY")

# double check column names
names(Euro_Grab2)

# Remove spaces from sample ID's
Euro_Grab2 <- Euro_Grab2 %>% 
dplyr::mutate(Client_Sample_ID = str_remove_all(Client_Sample_ID, " "))

# replace dup. in station_code
Euro_Grab2<-Euro_Grab2 %>% 
  dplyr::mutate(across(.cols = 2, str_replace_all, pattern = fixed("dup."), "dup"))# remove spaces in between station_codes to make them all the same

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
  dplyr::mutate(Analysis_Method = as.character(Analysis_Method),
               Activity_End_Date_Time = Activity_Start_Date_Time)
  # May need to add/populate method blank ID here. See what happens during WIN upload

## Populate columns

Euro_Grab4 <- Euro_Grab3 %>%
  dplyr::mutate(Activity_Type = case_when(str_detect(Monitoring_Location, "dup") ~ "Field Replicate",
                                          str_detect(Monitoring_Location, "1.1") ~ "Sample"),
               Monitoring_Location_ID = case_when(str_detect(Monitoring_Location, "pc") ~ "GTMPCNUT",
                                                   str_detect(Monitoring_Location, "pi") ~ "GTMPINUT",
                                                   str_detect(Monitoring_Location, "fm") ~ "GTMFMNUT",
                                                   str_detect(Monitoring_Location, "ss") ~ "GTMSSNUT"),
               Matrix = case_when(Activity_Type == "Sample" | Activity_Type == "Field Replicate" ~ "AQUEOUS-Surface Water"),
               Sample_Collection_Type = case_when(Activity_Type == "Sample" | Activity_Type == "Field Replicate" ~ "Direct Grab"),
               Sample_Collection_Equip_Name = case_when(Sample_Collection_Type == "Intermediate Grab" ~ "Water Sampler (Other)"),
               Org_Analyte_Name = case_when(Analyte == "Orthophosphate as P" ~ "Orthophosphate (P)"),
               Analysis_Method = case_when(Analysis_Method == "365.1" ~ "EPA 365.1 (48 hour hold time)"),
               Lab_ID = case_when(Analysis_Lab == "Eurofins Orlando" ~ "E83018"),
               Activity_ID_Date = paste0(str_sub(Activity_Start_Date_Time, 1, 6), str_sub(Activity_Start_Date_Time, 9, 10))) %>%
  tidyr::unite(Activity_ID, c("Monitoring_Location", "Activity_ID_Date"), sep="-", na.rm = FALSE, remove = FALSE) %>%  # Create Activity ID column by merging Monitoring_Location with Activity_ID_Date
  # dplyr::mutate(Master_Activity_ID = case_when(Monitoring_Location_ID == "GTMPCNUT" & Activity_Type == "Field Replicate" ~ Activity_ID,
  #              Monitoring_Location_ID == "GTMPINUT" & Activity_Type == "Field Replicate" ~ Activity_ID,
  #              Monitoring_Location_ID == "GTMFMNUT" & Activity_Type == "Field Replicate" ~ Activity_ID,
  #              Monitoring_Location_ID == "GTMSSNUT" & Activity_Type == "Field Replicate" ~ Activity_ID),
  dplyr::mutate(Value_Qualifier = if_else(Value_Qualifier == "J3", "J", Value_Qualifier),
  dplyr::mutate(DEP_Analyte_ID = case_when(Org_Analyte_Name == "Orthophosphate (P)" ~ "1870"),
               Org_Detection_Unit = Result_Unit,
               Result_Value_Type_Name = case_when(Value_Qualifier == "J" ~ "Estimated",
                                                  Value_Qualifier == "A" ~ "Calculated", 
                                                  TRUE ~ "Actual"),  
               across(c(Activity_Depth_Unit, Total_Depth_Unit), ~ if_else(Activity_Type == "Field Blank", NA_character_, .x))))

# Add missing columns needed for upload into WIN. Exclude Activity_Depth and Total_Depth. They will come from merged file
Euro_Grab5 <- Euro_Grab4 %>% 
  dplyr::mutate(Activity_Top_Depth = "",
                Activity_Bottom_Depth = "",
                Activity_Top_Bottom_Depth_Unit = "",
                Relative_Depth = "",
                Activity_Representative_Ind = "",
                Activity_Comments = "",
                # Field_Blank_Batch_ID = "",
                Equipment_Blank_Batch_ID = "",
                Trip_Blank_Batch_ID = "",
                Preparation_Time_Zone = "",
                Result_Comments = "",
                Error = "",
                Target_Species = "",
                Finfish_Size = "",
                Finfish_Size_Unit = "",
                Statistical_Base = "") %>%
  dplyr::rename(Org_Result_Value = Result_Value,
                Org_Result_Unit = Result_Unit,
                Org_MDL = MDL,
                Org_PQL = PQL,
                Relative_Percent_Difference = RPD)

# Check column formats
glimpse(Euro_Grab5)

# Get Activity Depth and Total Depth from Grab samples
Depth2 <- Depth %>%
    dplyr::distinct(Activity_ID, .keep_all = TRUE) %>%
    dplyr::filter(Activity_Type == "Sample" | Activity_Type == "Field Replicate") %>%
    dplyr::rename(Activity_Start_Date_Time = Start_Date_Time)
    
# Add depth data to Eurofins file
Euro_Grab6 <- Euro_Grab5 %>%
  left_join(Depth2 %>% select(Activity_ID, Activity_Depth, Total_Depth, Field_Blank_Batch_ID, Master_Activity_ID), by = "Activity_ID")

## Select columns for final table
#Get column names and numbers for sorting
column_info <- setNames(seq_along(colnames(Euro_Grab6)), colnames(Euro_Grab6))
print(column_info)

#Reorder columns for final output
final_grab_output<- Euro_Grab6 %>%
  dplyr::select(Project_ID, Monitoring_Location_ID, Activity_ID, Activity_Type, Activity_Start_Date_Time, 
                Activity_End_Date_Time, Activity_Time_Zone, Matrix, Sample_Collection_Type, Sampling_Agency_Name, 
                Sample_Collection_Equip_Name, Activity_Depth, Activity_Depth_Unit, Activity_Top_Depth, 
                Activity_Bottom_Depth, Activity_Top_Bottom_Depth_Unit, Relative_Depth, Total_Depth, Total_Depth_Unit, 
                Activity_Representative_Ind, Activity_Comments, Sampler_Name, Field_Blank_Batch_ID, Equipment_Blank_Batch_ID, 
                Trip_Blank_Batch_ID, Master_Activity_ID, DEP_Analyte_ID, Org_Analyte_Name, Org_Result_Value,  Org_Result_Unit, 
                Org_MDL, Org_PQL, Org_Detection_Unit, Value_Qualifier, Sample_Fraction, Prep_Method, Preparation_Date_Time, 
                Preparation_Time_Zone , Analysis_Method, Analysis_Date_Time, Analysis_Time_Zone, Lab_ID, Lab_Accreditation_Authority, 
                Result_Comments, Lab_Sample_ID, Method_Batch_ID, Analytical_Batch_ID, Dilution, Percent_Moisture, Percent_Recovery, 
                Relative_Percent_Difference, Error, Target_Species, Finfish_Size, Finfish_Size_Unit, Result_Value_Type_Name, Statistical_Base) 

# Remove NAs from the data set
final_grab_output <- sapply(final_grab_output, as.character)
final_grab_output[is.na(final_grab_output)] <- ""
final_grab_output <- as.data.frame(final_grab_output)

# Remove underscore from the column names
colnames(final_grab_output) <- gsub("_", " ", colnames(final_grab_output))

# 03 export data ------------------------------------------------------
#WIN requires file that is pipe delimited
#Export as pipe delimited .csv and .txt file without field data
#You will use the final .txt file for WIN upload
#Remember to rename file prior to export
write.table(final_grab_output, here::here('output', 'Eurofins_Grab_Oct_2026_KP.csv'), row.names = FALSE,
            quote = FALSE,
            sep = "|")
write.table(final_grab_output, here::here('output', 'Eurofins_Grab_Oct_2026_KP.txt'), row.names = FALSE,
            quote = FALSE,
            sep = "|")