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
                           '762-10445-1_Std_Tal.csv'))

##DEPparameters <- read_delim(here::here('data', 
                                    # '2026',
                                     # 'NERR-2026-08-27-01_10-07-2026_ISCO_KP.txt'), delim = "|")

DEPparameters <- read.csv(here::here('data', 
                                 '2026',
                                 'NERR-2026-08-27-01_10-07-2026_ISCO_KP.csv'))

# inspect the data
glimpse(DEPparameters)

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
  filter(Client_Sample_ID != "Field Blank") %>%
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
                Activity_End_Date_Time = Activity_Start_Date_Time) 
                ##Result_Value = as.character(Result_Value),
                ##Activity_ID = Lab_Sample_ID,    # Duplicate columns
                ##Monitoring_Location = if_else(row_number() == 1, Monitoring_Location, gsub(" ", "", Monitoring_Location))) # Removing spaces in between station names and keeping row 1 which is field blank
                #May need to change == 1 if field blank is in a different row

## Populate columns

Euro_Isco4 <- Euro_Isco3 %>%
  dplyr::mutate(Activity_Type = case_when(
    str_detect(Monitoring_Location, "gtmpcnut") ~ "Sample")) %>%
    ##str_detect(Monitoring_Location, "Field Blank") ~ "Field Blank")) %>%
  dplyr::mutate(Monitoring_Location_ID = case_when(
    str_detect(Monitoring_Location, "pc") ~ "GTMPCNUT")) %>%
  dplyr::mutate(Matrix = case_when(Activity_Type == "Sample" ~ "AQUEOUS-Surface Water")) %>%
                                  ## Activity_Type == "Field Blank" ~ "QCMatrix-Water")) %>%
  dplyr::mutate(Sample_Collection_Type = case_when(Activity_Type == "Sample" ~ "Intermediate Grab-Time Series")) %>%
  dplyr::mutate(Sample_Collection_Equip_Name = case_when(Sample_Collection_Type == "Intermediate Grab-Time Series" ~ "Autosampler")) %>%
  dplyr::mutate(Org_Analyte_Name = case_when(Analyte == "Orthophosphate as P" ~ "Orthophosphate (P)")) %>%
  dplyr::mutate(Analysis_Method = case_when(Analysis_Method == "365.1" ~ "EPA 365.1 (48 hour hold time)")) %>%
  dplyr::mutate(Lab_ID = case_when(Analysis_Lab == "Eurofins Orlando" ~ "E83018")) %>%
  
  #May need to edit date below!!!!
  dplyr::mutate(Activity_ID_Date = "08/25/26") %>% #paste0(str_sub(Activity_Start_Date_Time, 1, 6), str_sub(Activity_Start_Date_Time, 9, 10))) %>%
  tidyr::unite(Activity_ID, c("Monitoring_Location", "Activity_ID_Date"), sep="-", na.rm = FALSE, remove = FALSE) %>%  # Create Activity ID column by merging Monitoring_Location with Activity_ID_Date
  dplyr:: mutate(Activity_ID = str_replace_all(Activity_ID, " ", "")) %>% # remove spaces
  ##dplyr::mutate(Field_Blank_Batch_ID = Activity_ID[1]) %>%  #### IMPT: CHANGE THIS # TO THE FIELD BLANK NUMBER 
  dplyr::mutate(DEP_Analyte_ID = case_when(Org_Analyte_Name == "Orthophosphate (P)" ~ "1870" )) %>%
  dplyr::mutate(Org_Detection_Unit = Result_Unit) %>%
  dplyr::mutate(Result_Value_Type_Name = case_when(Value_Qualifier == "J" | Value_Qualifier == "J3" ~ "Estimated",
                Value_Qualifier == "A" ~ "Calculated",
                TRUE ~ "Actual")) %>% 
  dplyr::mutate(across(c(Activity_Depth_Unit, Total_Depth_Unit), ~ if_else(Activity_Type == "Field Blank", NA_character_, .x)))

# Check column formats
glimpse(Euro_Isco4)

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

glimpse(Euro_Isco5)

# Get Field Blank information from Grab samples

DEPparameters2 <- DEPparameters %>%
  dplyr::distinct(Activity_ID, .keep_all = TRUE) %>%
  dplyr::filter(Activity_Type == "Sample") %>%
  dplyr::rename(Activity_Start_Date_Time = Start_Date_Time) 


glimpse(DEPparameters2)

# Add depth data to Eurofins file
Euro_Isco6<- Euro_Isco5 %>%
  left_join(DEPparameters2 %>% select(Activity_ID, Activity_Depth, Total_Depth, Field_Blank_Batch_ID, Master_Activity_ID), by = "Activity_ID")


## Select columns for final table
#Get column names and numbers for sorting
column_info <- setNames(seq_along(colnames(Euro_Isco6)), colnames(Euro_Isco6))
print(column_info)

#Reorder columns for final output
final_isco_output<- Euro_Isco6 %>%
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

## Remove NAs from the data set
final_isco_output <- sapply(final_isco_output, as.character)
final_isco_output[is.na(final_isco_output)] <- ""
final_isco_output <- as.data.frame(final_isco_output)

# Remove underscore from the column names
colnames(final_isco_output) <- gsub("_", " ", colnames(final_isco_output))

# 03 export data ------------------------------------------------------
#WIN requires file that is pipe delimited
#Export as pipe delimited .csv and .txt file without field data
#You will use the final .txt file for WIN upload
#Remember to rename file prior to export
write.table(final_isco_output, here::here('output', 'Eurofins_ISCO_Aug_2026.csv'), row.names = FALSE,
            quote = FALSE,
            sep = "|")
write.table(final_isco_output, here::here('output', 'Eurofins_ISCO_Aug_2026.txt'), row.names = FALSE,
            quote = FALSE,
            sep = "|")