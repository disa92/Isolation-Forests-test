source("Credit_fraud.R")
CreditDS <- prep_credit_fraud()

tree <- function(subsample, depth, maxheight = 8){
  set.seed(42)
  lefttree = tree(leftsample, depth + 1, maxheight)
  righttree = tree(rightsample,depth + 1, maxheight)
}

c_factor <- function(n) {
  if (n <= 1) return(0)
  if (n == 2) return(1)
  h <- sum(1 / seq_len(n - 1)) # H(n - 1) harmonic series
  2 * h - (2 * (n - 1) / n)
}

path_length <- function(point, T, e = 0) {
  
}

 
isolation_forests <- function(dataset, num_trees = 100, sample_size = 256) {
  set.seed(42)
  for (i in 1:num_trees){
    subsamp = sample(dataset, sample_size)
    tree(subsamp,depth=0)
  }
}

results <- isolation_forests(dataset)
