# BDA400 Assignment 5 | AI-assisted reference implementation
crossover <- function(arr1, arr2) {
  if (length(arr1)!=length(arr2)) stop("Both arrays should have the same length")
  out <- rep("None",length(arr1))
  if (length(arr1)>1) for (i in 2:length(arr1)) {
    if (anyNA(c(arr1[i-1],arr1[i],arr2[i-1],arr2[i]))) next
    if (arr1[i]>arr2[i] && arr1[i-1]<=arr2[i-1]) out[i] <- "Up"
    else if (arr1[i]<arr2[i] && arr1[i-1]>=arr2[i-1]) out[i] <- "Down"
  }
  out
}
