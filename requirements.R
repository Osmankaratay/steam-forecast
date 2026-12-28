# Minimal dependencies for refit.R. Run from the project root.
if (!requireNamespace("forecast", quietly = TRUE)) {
  install.packages("forecast", repos="https://cloud.r-project.org")
}
