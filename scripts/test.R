# Run from repository root. Tests intentionally use the checked-in snapshot.
testthat::test_dir("tests/testthat", reporter="summary", stop_on_failure=TRUE,
  env = new.env(parent = globalenv()), load_package="none")
