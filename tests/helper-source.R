# testthat sources helper-*.R before the tests; load every project function.
for (f in list.files(file.path("..", "R"), pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}
