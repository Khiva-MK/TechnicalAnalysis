# BDA400 Assignment 5 | AI-assisted reference implementation
crossunder <- function(arr1, arr2) {
  if (length(arr1)!=length(arr2)) stop("Both arrays should have the same length")
  out <- rep("False",length(arr1))
  if (length(out)) out[1] <- "None"
  if (length(arr1)>1) for (i in 2:length(arr1)) {
    if (anyNA(c(arr1[i-1],arr1[i],arr2[i-1],arr2[i]))) next
    if (arr1[i]<arr2[i] && arr1[i-1]>=arr2[i-1]) out[i] <- "True"
  }
  out
}
