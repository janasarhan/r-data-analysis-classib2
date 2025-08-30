setwd("C:/Users/MCIT/Documents/AI_Omics_Internship_2025/Module_1")
dir.create("AI_Omics_Internship_2025")
dir.create("raw_data", showWarnings = FALSE)
dir.create("clean_data", showWarnings = FALSE)
dir.create("scripts", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)
dir.create("plots", showWarnings = FALSE)

deg_1 <-read.csv("DEGs_Data_1.csv")
deg_2 <- read.csv("DEGs_Data_2.csv")
deg_1$padj[is.na(deg_1$padj)]<-1
deg_2$padj[is.na(deg_2$padj)]<-1
classify_gene <-function(logFC,padj){if (log2FC > 1 & padj < 0.05)
{return("Upregulated")
}else if (log2FC < -1 & padj < 0.05){
  return("Downregulated")
}else {return("Not_Significant")}

status1 <- c()
for (i in 1:nrow(deg1)) {
  status1[i] <- classify_gene(deg1$logFC[i], deg1$padj[i])
}
for (i in 1:nrow(deg_2)) {status1[i] <- classify_gene(deg_2$padj[i],deg_2$logFC[i])
} 
deg1$status <- status1
deg2$status <- status1

table(deg1$status1)
table(deg2$status1) 

# Define input and output folders
input_dir <- "raw_Data" 
output_dir <- "results"


# create output folder if not already exist

if(!dir.exists(output_dir)){
  dir.create(output_dir)
}


# List which files to process
files_to_process <- c("DEGs_Data_1.csv", "DEGs_Data_2.csv") 
# These must match exactly with the names in your working folder,
# otherwise R will not find them.

# Prepare empty list to store results in R 
result_list <- list()



for (file_names in files_to_process) {
  cat("\nProcessing:", file_names, "\n")
  
  input_file_path <- file.path(input_dir, file_names)
  
  # Import dataset
  data <- read.csv(input_file_path, header = TRUE)
  cat("File imported. Checking for missing values...\n")
  
  # handling missing values
  
  if("padj" %in% names(data)){
    missing_count <- sum(is.na(data$padj))
    
    cat("Missing values in 'padj':", missing_count, "\n")
    data$padj[is.na(data$height)] <- mean(data$height, na.rm = TRUE)
  }
  
  if("logFC" %in% names(data)){
    missing_count <- sum(is.na(data$logFC))
    
    cat("Missing values in 'logFC':", missing_count, "\n")
    data$logFC[is.na(data$logFC)] <- mean(data$logFC, na.rm = TRUE)
  }
  
  # save results in R
  result_list[[file_names]] <- data 
  

# The loop repeats until all files are processed.

results_1 <- result_list[[1]] 
results_2 <- result_list[[2]]

write.csv(deg1, "Results/processed_DEGs_Data_1.csv", row.names = FALSE)
write.csv(deg2, "Results/processed_DEGs_Data_2.csv", row.names = FALSE)









