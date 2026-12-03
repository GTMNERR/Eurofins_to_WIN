##
## Merge Eurofins/WIN ready and field datasets
combined_df <- full_join(field4, win7)

#Rename Activity ID for field data
#Will need to edit Activity ID's. Very important to double check these!!!!
combined_df2 <- combined_df %>% 
  dplyr::mutate(Activity_ID = ifelse(grepl("gtmpcnut1.1", Activity_ID), "670-92547-1-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(grepl("gtmpcnut1.2", Activity_ID), "670-92547-2-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(grepl("gtmpinut1.1", Activity_ID), "670-92547-3-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(grepl("gtmpinut1.2", Activity_ID), "670-92547-4-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(grepl("gtmfmnut1.1", Activity_ID), "670-92547-5-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(grepl("gtmfmnut1.2", Activity_ID), "670-92547-6-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(grepl("gtmssnut1.1", Activity_ID), "670-92547-7-FP1", Activity_ID)) %>%
         mutate(Activity_ID = ifelse(grepl("gtmssnut1.2", Activity_ID), "670-92547-8-FP1", Activity_ID)) %>%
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
  dplyr::select(1:13, 55:58, 14:21, 54, 22:52) 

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
write.table(final_grab_output, here::here('output', 'Eurofins_Grab_July_2026.csv'), row.names = FALSE,
            quote = FALSE,
            sep = "|")
write.table(final_grab_output, here::here('output', 'Eurofins_Grab_July_2026.txt'), row.names = FALSE,
            quote = FALSE,
            sep = "|")