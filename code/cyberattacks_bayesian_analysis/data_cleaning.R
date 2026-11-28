#Retaining data with listed country labels (Ashley)
#Data should be a dataframe that has already been read from the CSV file
#Country col is the column that holds the victim country names in the dataset
retain_countries <- function(labels, data, country_col) {
  
  num_items = length(data[,country_col])
  
  i <- num_items
  while (i >= 1) {
    country <- data[i,country_col]
    
    #%in% function: https://stackoverflow.com/questions/1169248/test-if-a-vector-contains-a-given-element
    if (isFALSE(country %in% labels)) {
      #Remove the row if it was associated with a country that is not in our list of labels
      #Modifying dataframes in R:https://www.geeksforgeeks.org/r-language/how-to-create-index-and-modify-data-frame-in-r/
      data <- data[-i,]
    }
    
    i <- i - 1
  }
  
  return(data)
}

#TODO: reference isTRUE and isFALSE functions

# Extracting necessary feature columns (Samaira)
# datafame : the data in the form of a dataframe
# feature_columns : vector with names of columns to retain
retain_features <- function(dataframe) {
  features <- c("country", "motive", "event_subtype", "organization")
  cols <- matrix(nrow=1, ncol=length(features))
                 
  i <- length(features)
  while (i >= 1) {
    #Which function: https://stackoverflow.com/questions/5577727/is-there-an-r-function-for-finding-the-index-of-an-element-in-a-vector
    #Get indices of columns that are needed and store them in cols
    cols[1,i] <- which(colnames(dataframe) == features[i])
    i <- i - 1
  }
  
  i <- length(dataframe[1,])
  while (i >= 1) {
    if (isFALSE(i %in% cols[1,])) {
      #Remove i, the unneeded column
      dataframe <- dataframe[,-i]
    }
    i <- i - 1
  }
  
  
  return(dataframe)
}

#Function for cleaning the original data (Ashley)
#Precondition: data is a dataframe containing information that has already been read by a CSV
clean_data <- function(data, country_labels, country_col) {
  #Clean the data
  data <- retain_countries(country_labels, data, country_col)
  data <- retain_features(data)
  return(data)
}

#Now, run clean data (Ashley)
#The countries we will be considering for this analysis. These are the country labels with the greatest number of data points.
country_labels <- c("United States of America", "United Kingdom of Great Britain and Northern Ireland", "Undetermined", "Russian Federation", 
                    "Italy", "Ukraine", "Canada", "India", "France", "Australia", "Germany")

country_col <- 23

in_location <- "/Users/ashleygrice/full_cyberattacks_bayesian_analysis/code/cyberattacks_bayesian_analysis/cyber_events_2026-11-17.csv"
out_location <- "/Users/ashleygrice/full_cyberattacks_bayesian_analysis/code/cyberattacks_bayesian_analysis/cleaned_cyber_data.csv"

#Reading CSV file into a dataframe in R: https://www.geeksforgeeks.org/r-language/reading-the-csv-file-into-dataframes-in-r/
#Reading text files to dataframe: https://www.geeksforgeeks.org/r-language/r-read-text-file-to-dataframe/
data <- read.csv(in_location)
data <- clean_data(data, country_labels, country_col)

#separate vectors (Emily)
#Extract the four variables from the cleaned data set
country = data[["country"]]
motive = data[["motive"]]
event_subtype = data[["event_subtype"]]
organization = data[["organization"]]

#Saving a dataframe to a file
#Writing data to a CSV:https://www.geeksforgeeks.org/r-language/how-to-export-dataframe-to-csv-in-r/
write.csv(data, out_location)

