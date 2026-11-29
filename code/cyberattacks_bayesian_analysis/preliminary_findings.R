#File for deriving Bayesian findings 
#install.packages("MCMCpack")
library(MCMCpack)

#Dirichlet distribution implementation (Ashley) 
#Preconditions:
# 1) a is a vector containing the expected quantity of each label (i.e. 
#for the case of attack motives, a_i is the prior number of attacks with motive i)
# 2) thetas is an array of thetas for the labels we are working with (differs 
#depending on the model being discussed).

#Purpose: Find the probability of a given theta vector given the parameter vector a (conditioning on a)
#Note: The dirichlet distribution is a conjugate prior for the multinomial distribution 
dirichlet <- function(thetas, a) {
  
  if (length(thetas) != length(a)) {
    print("Error running dirichlet. Length of thetas array and a array must be equal")
    return()
  }
  
  gamma_a_sums <- gamma(sum(a))
  a_product <- 1
  theta_product <- 1
  
  i <- 1
  while (i <= length(a)) {
    a_product <- a_product * gamma(a[i])
    theta_product <- theta_product * (thetas[i] ^ (a[i] - 1))
    i <- i + 1
  }
  
  probability <- (gamma_a_sums / a_product) * theta_product
  return(probability)
}

# country_count_mat : matrix where each row is motive/subtype and columns are country.
# prior_a : matrix of a's for the prior dirichlet distribution for each country.
get_posterior_parameters <- function(country_count_mat, prior_a) {
  posterior <- country_count_mat + prior_a
  return(posterior)
}

#Example using rdirichlet from MCMC pack (https://www.geeksforgeeks.org/r-language/dirichlet-distribution-in-r/)
#a <- c(1,2,3,4,5,6,7,8,9)
#vals <- rdirichlet(10, a)
#print(vals)

motive_counts_mat <- read.csv("country_motive_counts.csv")
event_subtype_counts_mat <- read.csv("country_event_subtype_counts.csv")

# remove first column of indices from matrix
motive_sample <- motive_counts_mat[, 2:12]
event_subtype_sample <- event_subtype_counts_mat[, 2:12]

# flat priors
motive_flat_a <- matrix(1, nrow=nrow(motive_counts_mat), ncol=ncol(motive_sample))
event_subtype_flat_a <- matrix(1, nrow=nrow(event_subtype_counts_mat), ncol=ncol(event_subtype_sample))

motive_posterior_parameters <- get_posterior_parameters(data.matrix(motive_sample), motive_flat_a)
event_subtype_posterior_parameters <- get_posterior_parameters(data.matrix(event_subtype_sample), event_subtype_flat_a)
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
<<<<<<< Updated upstream
labels <- c("United States of America", "United Kingdom of Great Britain and Northern Ireland", "Undetermined", "Russian Federation", "Italy", "Ukraine", "Canada", "India", "France", "Australia", "Germany")
barplot(mat_motive_thetas, 
        main=paste("Posterior expected motive thetas by country"), 
        xlab="Country", ylab="Proportion", 
        names.arg=labels,
        col=hcl.colors(nrow(mat_motive_thetas),"Set2"))

barplot(mat_motive_vars, 
        main=paste("Posterior variance of motive thetas by country"), 
        xlab="Country", ylab="Proportion", 
        names.arg=labels,
        col=hcl.colors(nrow(mat_motive_vars),"Set2"))

barplot(mat_subtype_thetas, 
        main=paste("Posterior expected event subtype thetas by country"), 
        xlab="Country", 
        ylab="Proportion", 
        names.arg=labels,
        col=hcl.colors(nrow(mat_subtype_thetas),"Set2"))

barplot(mat_subtype_vars, 
        main=paste("Posterior variance of event subtype thetas by country"), 
        xlab="Country", 
        ylab="Proportion", 
        names.arg=labels,
        col=hcl.colors(nrow(mat_subtype_vars),"Set2"))
=======
colors_motive <- c("red3", "steelblue", "seagreen", "yellow", "plum", "orange2", "violetred")
colors_subtype <- c("red3", "steelblue", "seagreen", "yellow", "plum", "orange2", "violetred", "springgreen", "turquoise3", "tan", "slateblue")
labels <- c("USA", "UK", "Undetermined", "Russia", "Italy", "Ukraine", "Canada", "India", "France", "Australia", "Germany")
motive_legend_labels <- c("Protest", "Sabotage", "Political-Espionage", "Industrial-Espionage", "Financial", "Reputation",
                          "Personal Attack")
subtype_legend_labels <-  c("Message Manipulation", "External Denial of Services", "Internal Denial of Services", "Data Attack", "Physical Attack",
                              "Exploitation of Sensors", "Exploitation of End Host", "Exploitation of Network Infrastructure", "Exploitation of Application Server",
                              "Exploitation of Data in Transit")
barplot(mat_motive_thetas, main=expression(paste("Posterior expected motive", theta, "by country")), xlab="Country", ylab="Proportion", names.arg=labels, col=colors_motive, cex.names = 0.8)
legend(x = 0, y = 0.7, motive_legend_labels, fill=colors_motive, cex=0.7)

barplot(mat_motive_vars, main=paste("Posterior variance of motive thetas by country"), xlab="Country", ylab="Proportion", names.arg=labels, col=colors_motive, cex.axis = 0.8)
legend("topleft", motive_legend_labels, fill=colors_motive, cex=0.7)

barplot(mat_subtype_thetas, main=paste("Posterior expected event subtype thetas by country"), xlab="Country", ylab="Proportion", names.arg=labels, col=colors_subtype, cex.axis = 0.8)
>>>>>>> Stashed changes

legend(x = 0, y = 0.9, subtype_legend_labels, fill=colors_subtype, cex=0.6)
barplot(mat_subtype_vars, main=paste("Posterior variance of event subtype thetas by country"), xlab="Country", ylab="Proportion", names.arg=labels, col=colors_subtype, cex.axis = 0.8)
legend("topleft", subtype_legend_labels, fill=colors_subtype, cex=0.5)
