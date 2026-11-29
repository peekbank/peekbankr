# R CMD check runs the tests on a copy of the package without data-raw (it is
# in .Rbuildignore), so there this skips. It runs with devtools::test() and in
# the extra step in check.yml.

test_that("cdi_norms.csv is what data-raw builds", {
  data_raw <- test_path("..", "..", "data-raw")
  skip_if_not(dir.exists(data_raw), "data-raw is only in contexts where data-raw is available")
  source(file.path(data_raw, "cdi-norms.R"), local = TRUE)

  shipped <- utils::read.csv(system.file("extdata", "cdi_norms.csv",
                                         package = "peekbankr"))
  expect_equal(as.data.frame(read_cdi_norms(data_raw)), shipped)
})
