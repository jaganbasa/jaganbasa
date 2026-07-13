# Load required libraries
library(dplyr)
library(writexl)

# Function to split long strings into chunks
split_long_string <- function(str, max_length = 32000) {
  if (nchar(str) <= max_length) {
    return(str)
  }
  
  # Split the string at commas
  parts <- strsplit(str, ", ")[[1]]
  chunks <- character()
  current_chunk <- parts[1]
  
  for (i in 2:length(parts)) {
    if (nchar(paste(current_chunk, parts[i], sep = ", ")) > max_length) {
      chunks <- c(chunks, current_chunk)
      current_chunk <- parts[i]
    } else {
      current_chunk <- paste(current_chunk, parts[i], sep = ", ")
    }
  }
  chunks <- c(chunks, current_chunk)
  return(chunks)
}

# Function to get levels and frequencies
get_levels_and_frequencies <- function(data_list) {
  # Create empty vectors to store results
  col_names <- character()
  level_freqs <- character()
  
  # Process each column in the list
  for (col_name in names(data_list)) {
    
    print(col_name)
    # Get frequency table
    freq_table <- table(data_list[[col_name]])
    
    # Sort frequency table in descending order
    freq_table <- sort(freq_table, decreasing = TRUE)
    
    # Create level-frequency pairs
    level_freq_pairs <- paste(
      names(freq_table),
      freq_table,
      sep = "-"
    )
    
    # Combine all pairs into one string
    combined_pairs <- paste(level_freq_pairs, collapse = ", ")
    
    # Split if too long
    split_pairs <- split_long_string(combined_pairs)
    
    # Add to vectors
    col_names <- c(col_names, rep(col_name, length(split_pairs)))
    level_freqs <- c(level_freqs, split_pairs)
  }
  
  # Create final data frame
  result_df <- data.frame(
    Column_Name = col_names,
    Levels_Frequency = level_freqs,
    stringsAsFactors = FALSE
  )
  
  # Add part numbers for split rows
  result_df <- result_df %>%
    group_by(Column_Name) %>%
    mutate(Part = if(n() > 1) paste("Part", 1:n()) else "") %>%
    ungroup()
  
  return(result_df)
}



data_input = read.csv('C:/databox/mci_project/comorbidities/data/comorbidities_data.csv',na.strings = "NA")


# Get levels and frequencies
result <- get_levels_and_frequencies(data_input[1:10,12:30])
#result <- get_levels_and_frequencies(data_input[30:100])
#result <- get_levels_and_frequencies(data_input[100:322])
# Print result to console
print(result)
View(result)
#write_xlsx(result, "C:/databox/mci_project/comorbidities/results/level_frequencies.xlsx")

diagnosed_cols <- grep("diagnosed_", names(data_input), value = TRUE)
