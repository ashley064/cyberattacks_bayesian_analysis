#Retaining data with listed country labels (Ashley)

retain_countries <- function(labels, dataset, country_col) {
  #Reading CSV file into a dataframe in R: https://www.geeksforgeeks.org/r-language/reading-the-csv-file-into-dataframes-in-r/
  #Reading text files to dataframe: https://www.geeksforgeeks.org/r-language/r-read-text-file-to-dataframe/
  data <- read.csv(dataset)
  
  #The country data is listed in country_col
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


