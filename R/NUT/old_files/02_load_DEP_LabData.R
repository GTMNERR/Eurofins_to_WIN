# load libraries and data files 
# uncomment below if necessary
# source('R/00_loadpackages_AEL.R')

# 01 load data --------------------------------------------------
## load DEP lab data file
## this file should be in the 'data/2025' folder
## output file needs to be renamed to DEP lab file name
## EDIT and/or REVIEW file prior to loading it
## if new parameters are added or removed the code will need to be edited
## code is currently based on the 2025 lab file format
## Field data are included already in the DEP WIN files
options(scipen = 999) #this prevents input and output of scientific notation. scipen = 0 to remove
win_dep <- readxl::read_excel(here::here("data",
                                         "2025",
                                         "NERR-2025-05-09-01_06-25-2025_WIN.xlsx"), #change name here
                              1) 

glimpse(win_dep)
# DO NOT USE YET. Load component names
# names <- readxl::read_xlsx(here::here('Data', 
#                                       'Input',
#                                       'component_names.xlsx'),
#                            sheet = "combined_list") 

#Creates a new column called Value_Qualifier2 and adds Y Qualifer to analytes that were filtered >15 minutes from collection
#Separate column is needed otherwise Y qualifiers and NAs were overwriting existing qualifiers
#Orthophospate (P) is filtered at the lab but reported as total not dissolved
#Check one month TP should be included
win_dep2 <- win_dep %>%
  dplyr::mutate(Value_Qualifier2 = case_when(Analyte_Name == "Nitrite (N)" & Sample_Fraction == "Dissolved" ~ "Y",
                                            Analyte_Name == "Carbon- Organic" & Sample_Fraction == "Dissolved" ~ "Y",
                                            Analyte_Name == "Nitrogen, ammonia as N" & Sample_Fraction == "Dissolved" ~ "Y",
                                            Analyte_Name == "Nitrogen, Kjeldahl" & Sample_Fraction == "Dissolved" ~ "Y",
                                            Analyte_Name == "Nitrogen, Nitrite (NO2) + Nitrate (NO3) as N" & Sample_Fraction == "Dissolved" ~ "Y",
                                            Analyte_Name == "Phosphorus- Total" & Sample_Fraction == "Dissolved" ~  "Y"
                                            Analyte_Name == "Orthophosphate (P)" & Sample_Fraction == "Dissolved" ~  "Y")
  )

#Remove NAs before merging Value_Qualifier and Value_Qualifier columns
win_dep2 <- sapply(win_dep2, as.character)
win_dep2[is.na(win_dep2)] <- ""
win_dep2 <- as.data.frame(win_dep2) 

#Rename Value_Qualifer column
win_dep3<- win_dep2 %>%
  dplyr::rename(Value_Qualifier1 = "Value_Qualifier")

#Merge Value_Qualifier columns
win_dep3 <- win_dep3 %>%
  unite(col = "Value_Qualifier", Value_Qualifier1, Value_Qualifier2, sep = "")

#Reorder parameters and add missing depth columns
#New column on left, old column on right
win_dep4<- win_dep3 %>%
  dplyr::rename(Monitoring_Location_ID = "Monitoring_Location",
                Activity_Start_Date_Time = "Start_Date_Time",
                Activity_End_Date_Time = "End_Date_Time",
                Activity_Time_Zone = "Time_Zone",
                Sample_Collection_Type = "Collection_Type",
                Sampling_Agency_Name = "Sampling_Agency",
                Sample_Collection_Equip_Name =  "Collection_Equipment",
                Activity_Representative_Ind = "Representative_Indicator",
                DEP_Analyte_ID = "Analyte_ID",
                Org_Analyte_Name = "Analyte_Name",
                Org_Result_Value = "Result_Value",
                Org_Result_Unit = "Result_Unit",
                Org_MDL = "MDL",
                Org_PQL = "PQL",
                Org_Detection_Unit = "Detection_Unit",
                Preparation_Date_Time = "Prep_Date_Time",
                Preparation_Time_Zone = "Prep_Time_Zone",
                Relative_Percent_Difference = "RPD",
                Result_Value_Type_Name = "Result_Value_Type") %>%
  dplyr::mutate(Org_ID = "21FLGTM",
                Activity_Top_Depth = "",
                Activity_Bottom_Depth = "",
                Activity_Top_Bottom_Depth_Unit = "",
                Relative_Depth = "Surface",
                Finfish_Size = "",
                Finfish_Size_Unit = "",
                Statistical_Base = "")

#Get column names and numbers for sorting
column_info <- setNames(seq_along(colnames(win_dep4)), colnames(win_dep4))
print(column_info)

#Reorder columns for final output
# win_dep5<- win_dep4 %>%
#   dplyr::select(54, 2:4, 6:15, 55:58, 16:23, 5, 24:53, 59)
#use this one if you do not want to export Org_ID
win_dep5<- win_dep4 %>%
  dplyr::select(2:4, 6:15, 55:58, 16:23, 5, 24:53, 59)

#Double check new order against format skeleton file
#Get column names and numbers for sorting
column_info_check <- setNames(seq_along(colnames(win_dep5)), colnames(win_dep5))
print(column_info_check)
  
#Remove _ (underscores) in header names and replace with spaces
#View original column names
print("Original column names:")
print(colnames(win_dep5))

#Remove underscores from column names
colnames(win_dep5) <- gsub("_", " ", colnames(win_dep5))

#View updated column names
print("Updated column names:")
print(colnames(win_dep5))

#Filter out just sample and field data
win_dep6 <- win_dep5 %>%
  dplyr::filter(`Activity Type` == "Sample" | `Activity Type` == "Field" )
 
#Output the table
write.table(win_dep6, here::here('output', 'data', 'DEP_WIN_Ready_0525_KP3.csv'), row.names = FALSE,
            quote = FALSE,
            sep = "|")
write.table(win_dep6, here::here('output', 'data', 'DEP_WIN_Ready_0525_KP3.txt'), row.names = FALSE,
            quote = FALSE,
            sep = "|")

write.xlsx(win_dep6, here::here('output', 'data', 'DEP_WIN_Ready_0525_KP3.xlsx'), row.names = FALSE)