# Section 1A
create_population <- function(n) {
  # Create a data frame with n rows and two columns representing the two gene copies
  population <- data.frame(
    gene1 = rep("A1", n),  # First copy of the gene (allele A1)
    gene2 = rep("A2", n)   # Second copy of the gene (allele A2)
  )
  
  return(population)
}

# Section 1B
inherit_allele <- function(p) {
  # Use the sample function to randomly select between "A1" and "A2" based on probability p
  allele <- sample(c("A1", "A2"), size = 1, prob = c(p, 1 - p))
  
  return(allele)
}

