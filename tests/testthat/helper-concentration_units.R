# Helpers for test-concentration_units.R. The example plates of inst/extdata are copied into a
# temporary directory and given a unit at the level the test needs.

# TRUE for a name that carries a unit (Unit, Unit_2, ...), in any case.
is_unit_name <- function(nms) grepl("^unit(_[0-9]+)?$", nms, ignore.case = TRUE)

# A new, empty temporary directory.
new_units_dir <- function() {
  dir <- tempfile("gdr_units_")
  dir.create(dir)
  dir
}

# The combination plate of data5 (tsv manifest, tsv templates), as input paths. `unit` and `unit_2`
# are named vectors drug -> unit (given on the wells of the drug in Gnumber and in Gnumber_2; wells
# of other drugs and of controls get NA), `manifest_unit` a named vector barcode -> unit.
tsv_unit_fixture <- function(unit = NULL, unit_2 = NULL, manifest_unit = NULL,
                             rename = c(Unit = "Unit", Unit_2 = "Unit_2")) {
  td <- get_test_tsv_data()
  dir <- new_units_dir()
  file.copy(c(td$r_files, grep("untrt", td$t_files, value = TRUE)), dir)
  tpl <- data.table::fread(grep("Template_trt", td$t_files, value = TRUE), sep = "\t")
  if (!is.null(unit)) {
    data.table::set(tpl, j = rename[["Unit"]], value = unname(unit[tpl$Gnumber]))
  }
  if (!is.null(unit_2)) {
    data.table::set(tpl, j = rename[["Unit_2"]], value = unname(unit_2[tpl$Gnumber_2]))
  }
  data.table::fwrite(tpl, file.path(dir, "Template_trt.tsv"), sep = "\t", na = "")
  mf <- data.table::fread(td$m_file, sep = "\t")
  if (!is.null(manifest_unit)) {
    data.table::set(mf, j = "Unit", value = unname(manifest_unit[mf$Barcode]))
  }
  data.table::fwrite(mf, file.path(dir, "Manifest.tsv"), sep = "\t", na = "")
  list(
    m_file = file.path(dir, "Manifest.tsv"),
    t_files = file.path(dir, c("Template_trt.tsv", "Template_untrt.tsv")),
    r_files = file.path(dir, basename(td$r_files)),
    dir = dir
  )
}

# The plate of data1 (xlsx manifest, xlsx templates), as input paths. `unit` and `unit_2` are named
# vectors drug -> unit; they become the sheets Unit and Unit_2 of the treated template, on the
# grid of the sheets Gnumber and Gnumber_2 (controls and other drugs stay empty). `manifest_unit`
# is a named vector barcode -> unit for a column Unit of the manifest. `unit_sheet_names` renames
# the sheets, for the tests of the sheet-name traps.
xlsx_unit_fixture <- function(unit = NULL, unit_2 = NULL, manifest_unit = NULL,
                              unit_sheet_names = c(Unit = "Unit", Unit_2 = "Unit_2")) {
  td <- get_test_data()
  dir <- new_units_dir()
  tpl <- file.path(dir, "Template_7daytreated.xlsx")
  file.copy(template_path(td), dir)
  file.copy(result_path(td), dir)
  file.copy(manifest_path(td), dir)
  add_unit_sheet <- function(wb, drug_sheet, sheet_name, units) {
    grid <- as.matrix(readxl::read_excel(tpl, sheet = drug_sheet, col_names = FALSE, col_types = "text",
                                         .name_repair = "minimal"))
    cells <- matrix(unname(units[grid]), nrow = NROW(grid), ncol = NCOL(grid))
    openxlsx::addWorksheet(wb, sheet_name)
    openxlsx::writeData(wb, sheet_name, cells, colNames = FALSE)
  }
  if (!is.null(unit) || !is.null(unit_2)) {
    wb <- openxlsx::loadWorkbook(tpl)
    if (!is.null(unit)) add_unit_sheet(wb, "Gnumber", unit_sheet_names[["Unit"]], unit)
    if (!is.null(unit_2)) add_unit_sheet(wb, "Gnumber_2", unit_sheet_names[["Unit_2"]], unit_2)
    openxlsx::saveWorkbook(wb, tpl, overwrite = TRUE)
  }
  man <- file.path(dir, basename(manifest_path(td)))
  if (!is.null(manifest_unit)) {
    wb <- openxlsx::loadWorkbook(man)
    mf <- readxl::read_excel(man, col_types = "text")
    openxlsx::writeData(wb, 1, c("Unit", unname(manifest_unit[mf$Barcode])), startCol = NCOL(mf) + 1L,
                        startRow = 1L, colNames = FALSE)
    openxlsx::saveWorkbook(wb, man, overwrite = TRUE)
  }
  list(
    m_file = man,
    t_files = file.path(dir, basename(template_path(td))),
    r_files = file.path(dir, basename(result_path(td))),
    dir = dir
  )
}

load_fixture <- function(fx, ...) {
  suppressMessages(load_data(fx$m_file, fx$t_files, fx$r_files, ...))
}

# The value of `expr` and the warnings it gave, as list(value, warnings); the messages are muffled.
with_warnings <- function(expr) {
  warns <- character()
  value <- withCallingHandlers(
    suppressMessages(expr),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = warns)
}

# A small table of template wells, for the tests of the resolver alone.
wells_table <- function(template = "T1.tsv", ...) {
  dt <- data.table::data.table(
    Template = template,
    WellRow = c("A", "A", "A", "A"),
    WellColumn = as.character(1:4),
    Gnumber = c("vehicle", "G1", "G1", "G2"),
    Concentration = c(0, 1, 2, 1),
    Gnumber_2 = c("vehicle", "vehicle", "G3", "vehicle"),
    Concentration_2 = c(0, 0, 1, 0)
  )
  extra <- list(...)
  for (nm in names(extra)) data.table::set(dt, j = nm, value = extra[[nm]])
  dt
}

# A small manifest of plates P1 (template T1.tsv), P2 (T1.tsv), P3 (T2.tsv).
plates_table <- function(...) {
  dt <- data.table::data.table(
    Barcode = c("P1", "P2", "P3"),
    Template = c("T1.tsv", "T1.tsv", "T2.tsv"),
    Duration = 72, clid = "CL1"
  )
  extra <- list(...)
  for (nm in names(extra)) data.table::set(dt, j = nm, value = extra[[nm]])
  dt
}
