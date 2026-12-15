#File for deriving Bayesian findings 
#install.packages("MCMCpack")
library(MCMCpack)

# Posterior for theta_j conditioned on y_i and alpha (which has its own dirichlet distribution)

# country_count_mat : matrix where each row is motive/subtype and columns are country.
# prior_a : matrix of a's for the prior dirichlet distribution for each country.
get_posterior_parameters <- function(country_count_mat, prior_a) {
  prior_matrix <- matrix(nrow=dim(prior_a)[2], ncol=11)
  
  for (i in 1:11) {
    prior_matrix[,i] =  prior_a
  }
  
  posterior <- country_count_mat + prior_matrix
  return(posterior)
}
labels <- c("USA", "UK", "Undetermined", "Russia", "Italy", "Ukraine", "Canada", "India", "France", "Australia", "Germany")
motive_legend_labels <- c("Protest", "Sabotage", "Political-Espionage", "Industrial-Espionage", "Financial", "Reputation",
                          "Personal Attack", "Undetermined")
#Example using rdirichlet from MCMC pack (https://www.geeksforgeeks.org/r-language/dirichlet-distribution-in-r/)
#a <- c(1,2,3,4,5,6,7,8,9)
#vals <- rdirichlet(10, a)
#print(vals)

motive_counts_mat <- read.csv("country_motive_counts.csv")
event_subtype_counts_mat <- read.csv("country_event_subtype_counts.csv")

# remove first column of indices from matrix
motive_sample <- motive_counts_mat[, 2:12]
event_subtype_sample <- event_subtype_counts_mat[, 2:12]

# Priors

s <- 1 #A scalar indicating the pull of the posterior mean towards values of mu
#prior_motive_alphas <- matrix(data=0, ncol=length(motive_sample[1,]),nrow=length(motive_sample[,1]))
#prior_subtype_alphas <- matrix(data=0, ncol=length(event_subtype_sample[1,]),nrow=length(event_subtype_sample[,1]))
#prior_motive_alphas[,i] <- mu_motives
#prior_subtype_alphas[,i] <- mu_subtypes

mu_motives <- rdirichlet(1, matrix(data=1, nrow=length(motive_sample[,1])))
mu_subtypes <- rdirichlet(1, matrix(data=1, nrow=length(event_subtype_sample[,1])))

prior_motive_alphas <- s * mu_motives
prior_subtype_alphas <- s * mu_subtypes

motive_posterior_parameters <- get_posterior_parameters(data.matrix(motive_sample), prior_motive_alphas)
event_subtype_posterior_parameters <- get_posterior_parameters(data.matrix(event_subtype_sample), prior_subtype_alphas)
num_countries <- length(motive_sample[1,])
num_motives <- length(motive_sample[,1])
num_subtypes <- length(event_subtype_sample[,1])

mat_motive_thetas <- matrix(1, nrow=num_motives, ncol=num_countries) #Hold theta for each motive calculated by MC
mat_motive_vars <- matrix(1, nrow=num_motives, ncol=num_countries)  #Hold variance for each motive calculated by MC  
mat_subtype_thetas <- matrix(1, nrow=num_subtypes, ncol=num_countries) #Hold theta for each subtype calculated by MC
mat_subtype_vars <- matrix(1, nrow=num_subtypes, ncol=num_countries)  #Hold variance for each subtype calculated by MC  

#Sample from posterior distributions to approximate them
i <- 1
while (i <= num_countries) {
  
  #Get 1000 posterior motive samples from this country
  motive_posterior_samples <- rdirichlet(1000, motive_posterior_parameters[,i])
  subtype_posterior_samples <- rdirichlet(1000, event_subtype_posterior_parameters[,i])
  
  # make bloxplots for this country
  motive_post_samples_dataframe <- data.frame(motive_posterior_samples)
  motive_abbreviations <- c("P", "S", "PE", "IE", "F", "R", "PAk", "Udt")
  boxplot(motive_post_samples_dataframe, main=paste("Motive distribution", labels[i]), names = motive_abbreviations)
  
  subtype_post_samples_dataframe <- data.frame(subtype_posterior_samples)
  attack_subtypes_abbreviations <- c("MM", "EDoS", "IDoS", "DA", "PA","EoS", "EoEH", "EoNI", "EoAS","EoDT", "Udt")
  boxplot(subtype_post_samples_dataframe, main=paste("Subtype distribution", labels[i]), names = attack_subtypes_abbreviations)
  
  j <- 1
  while (j <= num_motives) {
    mat_motive_thetas[j,i] = mean(motive_posterior_samples[,j])
    mat_motive_vars[j,i] = var(motive_posterior_samples[,j])
    j <- j + 1
  }
  
  #Get 1000 posterior subtype samples from this country
  subtype_posterior_samples <- rdirichlet(1000, event_subtype_posterior_parameters[,i])
  
  k <- 1
  while (k <= num_subtypes) {
    mat_subtype_thetas[k,i] = mean(subtype_posterior_samples[,k])
    mat_subtype_vars[k,i] = var(subtype_posterior_samples[,k])
    k <- k + 1
  }
  
  i <- i + 1
}

#Tables
print("MC - Posterior expected Proportions for Attack Motives")
print(mat_motive_thetas)

print("MC - Posterior variance of Proportions for Attack Motives")
print(mat_motive_vars)

print("MC - Posterior expected Proportions for Attack Subtypes")
print(mat_subtype_thetas)

print("MC - Posterior variance of Proportions for Attack Sybtypes")
print(mat_subtype_vars)

#Plots
colors_motive <- c("red3", "steelblue", "seagreen", "yellow", "plum", "orange2", "violetred","pink")
colors_subtype <- c("red3", "steelblue", "seagreen", "yellow", "plum", "orange2", "violetred","springgreen", "turquoise3", "tan","pink")

subtype_legend_labels <-  c("Message Manipulation", "External Denial of Services", "Internal Denial of Services", "Data Attack", "Physical Attack",
                              "Exploitation of Sensors", "Exploitation of End Host", "Exploitation of Network Infrastructure", "Exploitation of Application Server",
                              "Exploitation of Data in Transit", "Undetermined")
barplot(mat_motive_thetas, main=expression(paste("Posterior expected motive ", theta, " by country")), xlab="Country", ylab="Proportion", names.arg=labels, col=colors_motive, cex.names = 0.8)
legend(x = 0, y = 0.7, motive_legend_labels, fill=colors_motive, cex=0.7)

barplot(mat_motive_vars, main=expression(paste("Posterior variance of motive ", theta, " by country")), xlab="Country", ylab="Proportion", names.arg=labels, col=colors_motive, cex.axis = 0.8)
legend("topleft", motive_legend_labels, fill=colors_motive, cex=0.7)

barplot(mat_subtype_thetas, main=expression(paste("Posterior expected event subtype ", theta, " by country")), xlab="Country", ylab="Proportion", names.arg=labels, col=colors_subtype, cex.axis = 0.8)

legend(x = 0, y = 0.95, subtype_legend_labels, fill=colors_subtype, cex=0.5)
barplot(mat_subtype_vars, main=expression(paste("Posterior variance of event subtype ", theta, " by country")), xlab="Country", ylab="Proportion", names.arg=labels, col=colors_subtype, cex.axis = 0.8)
legend("topleft", subtype_legend_labels, fill=colors_subtype, cex=0.4)

#Get the expected value of theta for each country

#--------------------------------------------------------------------------------------Predictive distributions------------------------------------------------------------------------------------------------------------------
# These predictive distributions help to answer questions Q1-a, Q1-b, Q1-c, Q2-a, Q2-b, Q2-c as listed in the report.

# Given an array of predicted numbers of each motive or subtype, transforms the vector into a vector of probabilities of 
# each motive or subtype
# Precondition: quantities_arr is an array 
transform_quantities_to_thetas <- function(quantities_arr) {
  total <- sum(quantities_arr)
  quantities_arr <- quantities_arr / total
  return(quantities_arr)
}

#Predictive distributions for attack motives
#Sample from the predictive motive distribution for Russia
russia_posterior_motive_thetas <- mat_motive_thetas[,4]
russia_n_attacks <- sum(motive_sample[,4])
russia_posterior_motives_prediction <- rmultinom(1, russia_n_attacks, russia_posterior_motive_thetas)
print("Predicted proportion of attacks associated with each motive for Russia")
russia_motive_thetas_prediction <- transform_quantities_to_thetas(russia_posterior_motives_prediction)
print(russia_motive_thetas_prediction)

#Sample from the predictive motive distribution for the United States
usa_posterior_motive_thetas <- mat_motive_thetas[,1]
usa_n_attacks <- sum(motive_sample[,1])
usa_posterior_motives_prediction <- rmultinom(1, usa_n_attacks, usa_posterior_motive_thetas)
print("Predicted proportion of attacks associated with each motive for the United States")
usa_motive_thetas_prediction <- transform_quantities_to_thetas(usa_posterior_motives_prediction)
print(usa_motive_thetas_prediction)

#Sample from the predictive motive distribution for Ukraine
ukraine_posterior_motive_thetas <- mat_motive_thetas[,6]
ukraine_n_attacks <- sum(motive_sample[,6])
ukraine_posterior_motives_prediction <- rmultinom(1, ukraine_n_attacks, ukraine_posterior_motive_thetas)
print("Predicted proportion of attacks associated with each motive for Ukraine")
ukraine_motive_thetas_prediction <- transform_quantities_to_thetas(ukraine_posterior_motives_prediction)
print(ukraine_motive_thetas_prediction)

#Predictive distributions for attack subtypes
#Sample from the predictive subtype distribution for Russia
russia_posterior_subtype_thetas <- mat_subtype_thetas[,4]
russia_n_attacks <- sum(event_subtype_sample[,4])
russia_posterior_subtypes_prediction <- rmultinom(1, russia_n_attacks, russia_posterior_subtype_thetas)
print("Predicted proportion of attacks associated with each event subtype for Russia")
russia_subtype_thetas_prediction <- transform_quantities_to_thetas(russia_posterior_subtypes_prediction)
print(russia_subtype_thetas_prediction)

#Sample from the predictive subtype distribution for the United States
usa_posterior_subtype_thetas <- mat_subtype_thetas[,1]
usa_n_attacks <- sum(event_subtype_sample[,1])
usa_posterior_subtypes_prediction <- rmultinom(1, usa_n_attacks, usa_posterior_subtype_thetas)
print("Predicted proportion of attacks associated with each event subtype for the United States")
usa_subtype_thetas_prediction <- transform_quantities_to_thetas(usa_posterior_subtypes_prediction)
print(usa_subtype_thetas_prediction)

#Sample from the predictive subtype distribution for Ukraine
ukraine_posterior_subtype_thetas <- mat_subtype_thetas[,6]
ukraine_n_attacks <- sum(event_subtype_sample[,6])
ukraine_posterior_subtypes_prediction <- rmultinom(1, ukraine_n_attacks, ukraine_posterior_subtype_thetas)
print("Predicted proportion of attacks associated with each event subtype for Ukraine")
ukraine_subtype_thetas_prediction <- transform_quantities_to_thetas(ukraine_posterior_subtypes_prediction)
print(ukraine_subtype_thetas_prediction)

# comparing undetermined country (index 3 in matrix)

# motive
# labels <- c("USA", "UK", "Undetermined", "Russia", "Italy", "Ukraine", "Canada", "India", "France", "Australia", "Germany")

mat_confidence <- matrix(nrow=16, ncol=11)
motive_index <- c(1, 3, 5, 7, 9, 11, 13, 15)
for(i in 1:8) {
  for(j in 1:11) {
    mat_confidence[motive_index[i], j] <- mat_motive_thetas[i, j] - 1.96*mat_motive_vars[i, j]
    mat_confidence[motive_index[i] + 1, j] <- mat_motive_thetas[i, j] + 1.96*mat_motive_vars[i, j]
  }
}

mat_confidence1 <- matrix(nrow=22, ncol=11)
subtype_index <- c(1, 3, 5, 7, 9, 11, 13, 15, 17, 19, 21)
for(i in 1:11) {
  for(j in 1:11) {
    mat_confidence1[subtype_index[i], j] <- mat_subtype_thetas[i, j] - 1.96*mat_subtype_vars[i, j]
    mat_confidence1[subtype_index[i] + 1, j] <- mat_subtype_thetas[i, j] + 1.96*mat_subtype_vars[i, j]
  }
}

write.csv(mat_confidence, file="motive_confidence_intervals.csv")
write.csv(mat_confidence1, file="subtype_confidence_intervals.csv")
