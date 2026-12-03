##
## Merge win and field datasets
combined_df <- full_join(field5, Euro_Isco5)

#Rename Activity ID for field data
#This will need to be changed all of the time. Very important!!!!!

combined_df2 <- combined_df %>%   
  dplyr::mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.1", "670-93812-2-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.2", "670-93812-3-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.3", "670-93812-4-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.4", "670-93812-5-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.5", "670-93812-6-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.6", "670-93812-7-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.7", "670-93812-8-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.8", "670-93812-9-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.9", "670-93812-10-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.10","670-93812-11-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(Activity_ID == "gtmpcnut2.11", "670-93812-12-FP1", Activity_ID)) %>%
         mutate(Activity_ID = if_else(Activity_Type == "Field Blank", paste0(Activity_ID, "-FB"), Activity_ID))

# Add missing columns needed for upload into WIN
combined_df3 <- combined_df2 %>% 
  dplyr::mutate(Activity_Top_Depth = "",
                Activity_Bottom_Depth = "",
                Activity_Top_Bottom_Depth_Unit = "",
                Relative_Depth = "") %>%
  dplyr::rename(Activity_Representative_Ind = Representative_Indicator,
                Org_Result_Value = Result_Value,
                Org_Result_Unit = Result_Unit,
                Org_MDL = MDL,
                Org_PQL = PQL,
                Relative_Percent_Difference = RPD)
                

# Get column info for final output
column_info2 <- setNames(seq_along(colnames(combined_df3)), colnames(combined_df3))
print(column_info2)

#Reorder columns for final output
final_grab_output<- combined_df3 %>%
  dplyr::select(1:3, 5:14, 54:57, 15:22, 4, 23:53) 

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
write.table(final_grab_output, here::here('output', 'Eurofins_ISCO_July_2026.csv'), row.names = FALSE,
            quote = FALSE,
            sep = "|")
write.table(final_grab_output, here::here('output', 'Eurofins_ISCO_July_2026.txt'), row.names = FALSE,
            quote = FALSE,
            sep = "|")