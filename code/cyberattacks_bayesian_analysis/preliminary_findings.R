#File for deriving Bayesian findings 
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
a <- c(1,2,3,4,5,6,7,8,9)
vals <- rdirichlet(10, a)
print(vals)

motive_counts_mat <- read.csv("country_motive_counts.csv")
attack_subtype_counts_mat <- read.csv("country_event_subtype_counts.csv")

# remove first column of indices from matrix
motive_sample <- motive_counts_mat[, 2:12]

# flat prior
motive_flat_a <- matrix(1, nrow=nrow(motive_counts_mat), ncol=ncol(motive_sample))

motive_posterior_parameters <- get_posterior_parameters(data.matrix(motive_sample), motive_flat_a)
