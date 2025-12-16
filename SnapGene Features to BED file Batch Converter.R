# Batch processing RStudio script to convert SnapGene features files into BED6 files
# In RStudio, set the working directory to where your "input" and "output" folders are located (Session > Set Working Directory)
# Make sure your "input" and "output" subfolders are created in the working directory before running the script.

#Installing necessary packages
install.packages("data.table")
library(data.table)
library(tools)

# Define input and output folder paths
input_folder <- "input"  # Folder with .txt files
output_folder <- "output"  # Folder where .bed files will be saved

# Get a list of all .txt files in the input folder
input_files <- list.files(path = input_folder, pattern = "\\.txt$", full.names = TRUE)

# Function to convert SnapGene features to BED6 format
convert_to_bed6 <- function(input_file, output_file) {
  # Read the input file
  data <- fread(input_file, header = FALSE, sep = "\t", fill = TRUE)
  
  # Trim possible leading/trailing spaces from V3
  data$V3 <- trimws(data$V3)
  
  # Convert to BED6 format
  bed6_data <- data[, .(
    # Chromosome is defined as the file name (without extension)
    chromosome = file_path_sans_ext(basename(input_file)),
    # Start uses the first number in the position range and subtracts 1
    start = as.integer(gsub(",", "", sub("[\\.\\^].*", "", V2))) - 1,
    # End uses the second number after ".." or "^" strings
    end = as.integer(gsub(",", "", sub(".*[\\.\\^]", "", V2))),
    # Feature is the first column in the SnapGene output
    feature = V1,
    score = 0,
    # Strand is determined by the arrows
    strand = ifelse(V3 == "=>", "+", ifelse(V3 == "<=", "-", "."))
  )]
  
  # Write to output file
  fwrite(bed6_data, output_file, sep = "\t", col.names = FALSE)
}

# Loop through all input files and process them
for (input_file in input_files) {
  # Define matching output file path
  output_file <- file.path(output_folder, paste0(file_path_sans_ext(basename(input_file)), ".bed"))
  
  # Execute the conversion function
  convert_to_bed6(input_file, output_file)
  
  cat("Processed:", input_file, "-> Output saved to", output_file, "\n")
}

cat("Batch conversion of SnapGene features to BED6 format completed.\n")