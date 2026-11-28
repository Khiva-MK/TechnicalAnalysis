# Install required packages (run once).
packages <- c("quantmod", "TTR")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
stopifnot(all(vapply(packages, requireNamespace, logical(1), quietly = TRUE)))
print(R.version.string)
print(sapply(packages, function(x) as.character(packageVersion(x))))
