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
inherit_allele <- function(parent_row, p) {
  # parent_row should be a row of the data frame generated in 1A
  # parent_row$gene1 and parent_row$gene2 contain the alleles
  
  allele <- sample(c(parent_row$gene1, parent_row$gene2), size = 1, prob = c(p, 1 - p))
  
  return(allele)
}

