#Read the data (precondition: data has already been cleaned)
#Reading CSV file into a dataframe in R: https://www.geeksforgeeks.org/r-language/reading-the-csv-file-into-dataframes-in-r/
#Reading text files to dataframe: https://www.geeksforgeeks.org/r-language/r-read-text-file-to-dataframe/
cleaned_data_path <- "cleaned_cyber_data.csv"
data <- read.csv(cleaned_data_path)

features <- c("country", "motive", "event_subtype", "organization")

# Finding theta for each type of attack for each country (Ashley)
get_event_subtype_thetas <- function(labels, data, country_col, event_subtype_col) {
  
  
  attack_subtypes <- c("Message Manipulation", "External Denial of Services", "Internal Denial of Services", "Data Attack", "Physical Attack",
                    "Exploitation of Sensors", "Exploitation of End Host", "Exploitation of Network Infrastructure", "Exploitation of Application Server",
                    "Exploitation of Data in Transit", "Undetermined")
  
  # A column for each country, and a row for each attack sub-type
  mat <- matrix(0, nrow = length(attack_subtypes), ncol = length(labels))
  
  i <- 1
  while (i <= length(data[,event_subtype_col])){
    
    #Which function: https://stackoverflow.com/questions/5577727/is-there-an-r-function-for-finding-the-index-of-an-element-in-a-vector
    country_idx <- which(labels == data[i, country_col])
    
    #An attack can have multiple subtypes. Count the occurrence of each subtype.
    for (k in 1:length(attack_subtypes)) {
      #grepl command: https://www.r-bloggers.com/2024/08/how-to-check-if-a-string-contains-specific-characters-in-r-a-comprehensive-guide-with-base-r-string-stringi/
      if (isTRUE(grepl(attack_subtypes[k], data[i, event_subtype_col], ignore.case = FALSE))) {
        event_subtype_idx <- k
        mat[event_subtype_idx, country_idx] <-  mat[event_subtype_idx, country_idx] + 1
      }
    }
  
    i <- i + 1
  }
  
  # save as csv
  country_subtype_counts <- data.frame(mat)
  write.csv(country_subtype_counts, file="country_event_subtype_counts.csv")
  
  #Turn counts into proportions for each country
  j <- 1
  while (j <=  length(mat[1,])) {
    mat[,j] <- mat[,j] / sum(mat[,j])
    j <- j + 1
  }
  
  return(mat)
}

# Finding theta for each motive of attack for each country (Ashley)
get_motive_thetas <- function(labels, data, country_col, motives_col) {
  
  motive_types <- c("Protest", "Sabotage", "Political-Espionage", "Industrial-Espionage", "Financial", "Reputation",
                    "Personal Attack", "Undetermined")
  
  # A column for each country, and a row for each attack sub-type
  mat = matrix(0, nrow = length(motive_types), ncol = length(labels))
  
  i <- 1
  while (i <= length(data[,motives_col])){
    
    # Which function: https://stackoverflow.com/questions/5577727/is-there-an-r-function-for-finding-the-index-of-an-element-in-a-vector
    country_idx <- which(labels == data[i, country_col])
    
    #An attack can have multiple motives Count the occurrence of each motive.
    for (k in 1:length(motive_types)) {
      if (isTRUE(grepl(motive_types[k], data[i, motives_col], ignore.case = FALSE))) {
        motive_idx <- k
        mat[motive_idx, country_idx] <-  mat[motive_idx, country_idx] + 1
      }
    }
  
    i <- i + 1
  }
  
  # save as csv
  country_motive_counts <- data.frame(mat)
  write.csv(country_motive_counts, file="country_motive_counts.csv")
  
  # Turn counts into proportions for each country
  j <- 1
  while (j <=  length(mat[1,])) {
    mat[,j] <- mat[,j] / sum(mat[,j])
    j <- j + 1
  }
  
  return(mat)
}

# gets the mu across countries given a matrix of thetas (Samaira)
# thetas :  matrix where each column is different country and each row
# is proportion of a particular motive or subtype
get_mu_tau2 <- function(thetas) {
  mu_tau2 <- matrix(0, nrow(thetas), ncol=2)
  mu_tau2[, 1] <- rowMeans(thetas)
  i <- 1
  # go through each motive/subtype proportion and get variance
  while(i <= nrow(thetas)) {
    mu_tau2[i, 2] <- var(thetas[i,])
    i <- i + 1
  }
  return(mu_tau2)
}

#Tables and Visualizations
#The countries we will be considering for this analysis. These are the country labels with the greatest number of data points.
labels <- c("United States of America", "United Kingdom of Great Britain and Northern Ireland", "Undetermined", "Russian Federation", 
                    "Italy", "Ukraine", "Canada", "India", "France", "Australia", "Germany")

#labels
attack_subtypes_full <- c("Message Manipulation", "External Denial of Services", "Internal Denial of Services", "Data Attack", "Physical Attack",
                          "Exploitation of Sensors", "Exploitation of End Host", "Exploitation of Network Infrastructure", "Exploitation of Application Server",
                          "Exploitation of Data in Transit", "Undetermined")

attack_subtypes <- c("MM", "EDoS", "IDoS", "DA", "PA","EoS", "EoEH", "EoNI", "EoAS","EoDT", "Udt")

#labels
motive_types_full <- c("Protest", "Sabotage", "Political-Espionage", "Industrial-Espionage", "Financial", "Reputation",
                       "Personal Attack", "Undetermined")
motive_types <- c("P", "S", "PE", "IE", "F","R", "PAk", "Udt")

#Which function: https://stackoverflow.com/questions/5577727/is-there-an-r-function-for-finding-the-index-of-an-element-in-a-vectors
country_col <- which(colnames(data) == "country")
event_subtype_col <- which(colnames(data) == "event_subtype")
motives_col <- which(colnames(data) == "motive")
event_subtype_thetas <- get_event_subtype_thetas(labels, data, country_col, event_subtype_col)
event_motive_thetas <- get_motive_thetas(labels, data, country_col, motives_col)

#Print the event subtype thetas table (matrix)
print(event_subtype_thetas)
#Print the motive thetas table (matrix)
print(event_motive_thetas)

# Visualize event_subtype thetas
#Create a barplot for each country's event subtypes
colors_subtype <- c("red3", "steelblue", "seagreen", "yellow", "plum", "orange2", "violetred", "springgreen", "turquoise3", "tan", "slateblue")
col <- 1
while (col <= length(event_subtype_thetas[1,])) {
  barplot(event_subtype_thetas[,col], main=paste("Event subtypes for", labels[col], "\n"), xlab="Event subtype", ylab="Proportion", names.arg=attack_subtypes, col=colors_subtype)
  col <- col + 1
}

# Visualize motive thetas
#Create a barplot for each country's motives
colors_motive <- c("red3", "steelblue", "seagreen", "yellow","plum","orange2","violetred","coral")
col <- 1
while (col <= length(event_motive_thetas[1,])) {
  barplot(event_motive_thetas[,col], main=paste("Attack motives for",labels[col], "\n"), xlab="Motive", ylab="Proportion", names.arg=motive_types, , col=colors_motive)
  col <- col + 1
}

motive_mu_tau2 <- get_mu_tau2(event_motive_thetas)
subtype_mu_tau2 <- get_mu_tau2(event_subtype_thetas)

motive_mu_sigma_table <- data.frame(motive_types_full, motive_mu = motive_mu_tau2[, 1], motive_tau2 = motive_mu_tau2[,2])
subtype_mu_sigma_table <- data.frame(attack_subtypes_full, subtype_mu = subtype_mu_tau2[, 1], subtype_tau2 = subtype_mu_tau2[,2])

# bar plots of motives
colors <- c("red", "blue")
legend_labels <- c(expression(mu), expression(tau^2))
barplot(t(data.matrix(motive_mu_tau2)), main="Motives distribution", 
        names.arg=motive_types, xlab="Motives", ylab="value", col=colors, beside=TRUE)
legend("topright", legend_labels, fill=colors)

# bar plot of subtypes
barplot(t(data.matrix(subtype_mu_tau2)), main="Subtype distribution", 
        names.arg=attack_subtypes, xlab="Subtypes", ylab="value", col=colors, beside=TRUE)
legend("topright", legend_labels, fill=colors)

# Find kappa for motive and type of attack (Emily)
# Country proportions for the motive and attack-type analyses
valid_motives = c(
  "Protest", "Sabotage", "Political-Espionage", "Industrial-Espionage",
  "Financial", "Reputation", "Personal Attack"
)

valid_subtypes = c(
  "Message Manipulation", "External Denial of Services",
  "Internal Denial of Services", "Data Attack", "Physical Attack",
  "Exploitation of Sensors", "Exploitation of End Host",
  "Exploitation of Network Infrastructure", "Exploitation of Application Server",
  "Exploitation of Data in Transit"
)

# Use the same country labels and the same order as theta matrices
country_group = factor(data$country, levels = labels)

motive_counts = table(country_group[data$motive %in% valid_motives])
subtype_counts = table(country_group[data$event_subtype %in% valid_subtypes])

kappa_table = data.frame(
  country = labels,
  motive_n = as.integer(motive_counts),
  motive_kappa = as.numeric(prop.table(motive_counts)),
  subtype_n = as.integer(subtype_counts),
  subtype_kappa = as.numeric(prop.table(subtype_counts))
)

print(kappa_table, digits = 4, row.names = FALSE)
colSums(kappa_table[c("motive_kappa", "subtype_kappa")])

# Visualize kappa for motive and attack type 
country_names = as.character(kappa_table$country)
country_names[country_names == "United States of America"] = "US"
country_names[country_names == "United Kingdom of Great Britain and Northern Ireland"] = "UK"
country_names[country_names == "Russian Federation"] = "Russia"

kappa_percent = 100 * rbind(
  "Motive" = kappa_table$motive_kappa,
  "Attack type" = kappa_table$subtype_kappa
)

old_par = par(mar = c(4, 10, 3, 1))
barplot(
  kappa_percent,
  beside = TRUE, 
  names.arg = country_names, las = 1, cex.names = 0.8, ylim = c(0, 70),
  col = c("steelblue", "tan"),
  legend.text = rownames(kappa_percent),
  args.legend = list(x = "topright", bty = "n"),
  xlab = "Share of eligible records (%)",
  main = "Proportion of Target country by analysis"
)

par(old_par)
