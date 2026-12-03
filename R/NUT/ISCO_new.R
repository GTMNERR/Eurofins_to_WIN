## Load Europhins Lab file
Euro_Isco <- read.csv(here::here('data', 
                                 '2026',
                                 '670-101920-1_Std_Tal.csv'))


## Load Exported EDD file from LIMS for Activity Depth. It is required for PO4F data
Depth <- read.csv(here::here('data', 
                             '2026',
                             'NERR-2026-10-30-01_11-30-2026_ISCO_KP.csv'))

Depth <- read.csv(here::here('data', 
                             '2026',
                             '_21FLGTM_NERR-2026-09-18-01_11-11-2026_ISCO_KP_WIN_Migrated_Records_20261111.csv'))

# inspect the data
glimpse(Depth)

# inspect the data
glimpse(Euro_Isco)

# 02 wrangle-tidy data ------------------------------------------------------
## modifying project ID to include no spaces
## populated a bunch of columns with "blanket" information
## replacing analysis method for Orthophosphate to match Euro_Isco

# Replace . from column names and replace with blank underscore to match LIMS field data file
# Filter out matrix spikes, and recovery data from Europhins file
# Filter out field blank
Euro_Isco2 <- Euro_Isco %>% 
  rename_with(~ str_replace_all(.x, fixed("."), "_")) %>%
  filter(!Sample_Type %in% c("MS", "MSD", "LCS", "MB")) %>%
  filter(Client_Sample_ID != "Field Blank") %>%
  filter(Result_Status == "PRIMARY")

Depth2 <- Depth %>% 
  rename_with(~ str_replace_all(.x, fixed("."), "_"))

# double check column names
names(Euro_Isco2)
names(Depth2)

# Remove spaces from sample ID's
Euro_Isco2 <- Euro_Isco2 %>% 
  dplyr::mutate(Client_Sample_ID = str_remove_all(Client_Sample_ID, " "))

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
  dplyr::mutate(Activity_ID_Date = paste0(str_sub(Activity_Start_Date_Time, 1, 6), str_sub(Activity_Start_Date_Time, 9, 10))) %>%
  tidyr::unite(Activity_ID, c("Monitoring_Location", "Activity_ID_Date"), sep="-", na.rm = FALSE, remove = FALSE) %>%  
  dplyr::mutate(Value_Qualifier = if_else(Value_Qualifier == "J3", "J", Value_Qualifier),
  dplyr::mutate(DEP_Analyte_ID = case_when(Org_Analyte_Name == "Orthophosphate (P)" ~ "1870"),
                Org_Detection_Unit = Result_Unit,
                Result_Value_Type_Name = case_when(Value_Qualifier == "J" ~ "Estimated",
                Value_Qualifier == "A" ~ "Calculated", 
               TRUE ~ "Actual"),  
               across(c(Activity_Depth_Unit, Total_Depth_Unit), ~ if_else(Activity_Type == "Field Blank", NA_character_, .x)))) #%>%
#  dplyr::mutate(Activity_ID_2 = Monitoring_Location)))
# Add missing columns needed for upload into WIN. Exclude Activity_Depth and Total_Depth. They will come from merged file

Euro_Isco5 <- Euro_Isco4 %>% 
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
glimpse(Euro_Isco5)

# Change Activity ID to just station names
Depth3<- Depth2 %>%
  dplyr::mutate(Activity_ID_2 = str_extract(Activity_ID, "^.*?(?=-)"))

# Get Activity Depth from WIN EDD file
Depth3 <- Depth2 %>%
  dplyr::distinct(Activity_ID, .keep_all = TRUE) %>%
  dplyr::filter(Activity_Type == "Sample") #%>%
 # dplyr::rename(Activity_Start_Date_Time = Start_Date_Time)

# Add depth data to Eurofins file
Euro_Isco6 <- Euro_Isco5 %>%
  left_join(Depth3 %>% select(Activity_ID, Activity_Depth, Total_Depth, Field_Blank_Batch_ID, Master_Activity_ID), by = "Activity_ID")

## Select columns for final table
#Get column names and numbers for sorting
column_info <- setNames(seq_along(colnames(Euro_Isco6)), colnames(Euro_Isco6))
print(column_info)

#Reorder columns for final output
final_Isco_output<- Euro_Isco6 %>%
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
final_Isco_output <- sapply(final_Isco_output, as.character)
final_Isco_output[is.na(final_Isco_output)] <- ""
final_Isco_output <- as.data.frame(final_Isco_output)

# Remove underscore from the column names
colnames(final_Isco_output) <- gsub("_", " ", colnames(final_Isco_output))

# 03 export data ------------------------------------------------------
#WIN requires file that is pipe delimited
#Export as pipe delimited .csv and .txt file without field data
#You will use the final .txt file for WIN upload
#Remember to rename file prior to export
write.table(final_Isco_output, here::here('output', 'Eurofins_ISCO_Oct_2026_KP.csv'), row.names = FALSE,
            quote = FALSE,
            sep = "|")
write.table(final_Isco_output, here::here('output', 'Eurofins_ISCO_Oct_2026_KP.txt'), row.names = FALSE,
            quote = FALSE,
            sep = "|")