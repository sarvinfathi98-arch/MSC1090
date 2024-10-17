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

# Section 1C

# Function to determine the probability of inheriting allele A1 based on the parent's genotype
get_inheritance_probability <- function(parent) {
  if (parent$gene1 == "A1" && parent$gene2 == "A1") {
    return(1)  # Probability of inheriting A1 is 1
  } else if (parent$gene1 == "A2" && parent$gene2 == "A2") {
    return(0)  # Probability of inheriting A1 is 0
  } else {
    return(0.5)  # Probability of inheriting A1 is 0.5
  }
}

next_generation <- function(population) {
  # Get the number of individuals in the current population
  n <- nrow(population)
  
  # Initialize an empty data frame to store the next generation
  next_gen <- data.frame(gene1 = character(), gene2 = character(), stringsAsFactors = FALSE)
  # Loop through the population, picking pairs of parents to produce children
  for (i in seq(1, n, by = 2)) {
    # Pick two parents
    parent1 <- population[i, ]
    parent2 <- population[i + 1, ]
    
    # Each pair of parents produces two children
    for (j in 1:2) {
      # Determine the probability of inheriting A1 from parent1
      p_A1_parent1 <- get_inheritance_probability(parent1)
      # Inherit allele from parent1 based on the probability
      child_gene1 <- inherit_allele(p_A1_parent1)
      
      # Determine the probability of inheriting A1 from parent2
      p_A1_parent2 <- get_inheritance_probability(parent2)
      # Inherit allele from parent2 based on the probability
      child_gene2 <- inherit_allele(p_A1_parent2)
      
      # Add the child's genes to the next generation data frame
      next_gen <- rbind(next_gen, data.frame(gene1 = child_gene1, gene2 = child_gene2, stringsAsFactors = FALSE))
    }
  }
  
  # Randomize the order of individuals in the new population
  next_gen <- next_gen[sample(nrow(next_gen)), ]
  
  return(next_gen)
}
