context("assert_utils")

test_that("assert_utils", {

  # real data
  td1 <- get_test_data()
  ref_tbl <- data.table::fread(td1@ref_t1)
  expect_equal(standardize_record_values(ref_tbl$Gnumber), ref_tbl$Gnumber)

  # toyset
  test_v <- c(letters[seq_len(4)], names(DICTIONARY))
  names(test_v) <- test_v
  res_v <- c(letters[seq_len(4)], as.character(DICTIONARY))
  names(res_v) <- names(test_v)
  expect_equal(standardize_record_values(test_v), res_v)
})

test_that("detect_file_format works as expected", {
  envision_path <- list.files(system.file(package = "gDRimport", "extdata", "data1"),
                           "^RawData", full.names = TRUE)
  expect_equal(unique(unlist(lapply(envision_path, detect_file_format))), "EnVision")

  tecan_path <- list.files(system.file(package = "gDRimport", "extdata", "data2"),
                              "^RawData", full.names = TRUE)
  expect_equal(unique(unlist(lapply(tecan_path, detect_file_format))), "Tecan")

  tsv_path <- list.files(system.file(package = "gDRimport", "extdata", "data1"),
                           "ref_RawData", full.names = TRUE)
  expect_equal(unique(unlist(lapply(tsv_path, detect_file_format))), "long_tsv")

  # Incucyte exports: a "Date Time", "Elapsed" row under a header block, in csv or xlsx
  incucyte_dir <- tempfile("incucyte_")
  dir.create(incucyte_dir)
  on.exit(unlink(incucyte_dir, recursive = TRUE))
  results <- data.table::data.table(Barcode = "P1", WellRow = "A", WellColumn = 1:2, ReadoutValue = c(10, 20))
  data.table::setnames(results, c("Barcode", "WellRow", "WellColumn"),
                       c(gDRutils::get_env_identifiers("barcode")[1],
                         gDRutils::get_env_identifiers("well_position")))
  incucyte_csv <- write_incucyte_results(results, incucyte_dir)
  expect_equal(detect_file_format(incucyte_csv), "Incucyte")

  incucyte_xlsx <- file.path(incucyte_dir, "incucyte.xlsx")
  openxlsx::write.xlsx(data.frame(
    V1 = c("Vessel Name: P2", "Metric: Phase Area Confluence (Percent)", "Barcode:", "Date Time", "1/1/26 0:00"),
    V2 = c(NA, NA, "P2", "Elapsed", "0"),
    V3 = c(NA, NA, NA, "B2", "12.5")
  ), incucyte_xlsx, colNames = FALSE)
  expect_equal(detect_file_format(incucyte_xlsx), "Incucyte")

  # a table that only mentions the columns elsewhere is not an export
  other_csv <- file.path(incucyte_dir, "other.csv")
  writeLines(c("Elapsed,Date Time,Value", "0,1/1/26 0:00,1"), other_csv)
  expect_equal(detect_file_format(other_csv), "long_tsv")
})

test_that(".assert_suggested_packages works as expected", {
  # The PharmacoSet entry points are guarded by this, and on any machine where
  # CoreGx and PharmacoGx are installed the guard never runs - so exercise it
  # directly against a package that cannot exist.
  expect_null(.assert_suggested_packages("checkmate", "Testing"))

  expect_error(
    .assert_suggested_packages("notAnInstalledPackage", "Testing"),
    "notAnInstalledPackage"
  )
  expect_error(
    .assert_suggested_packages("notAnInstalledPackage", "Testing"),
    "suggests rather than imports"
  )
  # A missing package among installed ones is still reported, and only that one.
  expect_error(
    .assert_suggested_packages(c("checkmate", "notAnInstalledPackage"), "Testing"),
    "Testing requires notAnInstalledPackage"
  )
})

test_that("read_excel_to_dt works as expected", {
  datasets <- readxl::readxl_example("datasets.xlsx")
  dt <- read_excel_to_dt(datasets)
  expect_s3_class(dt, "data.table")
})
