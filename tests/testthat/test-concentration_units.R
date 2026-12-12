# The concentration unit on the input side: resolve_concentration_units() and the readers that
# hand the unit columns to it. The measured catastrophe behind most of these tests: a unit column
# on the drug wells and NA on the controls turns every normalized value NA with no error
# (gDRcore identify_keys() builds the control-matching keys from every column that is not a
# concentration or a drug identifier), so no unit column or sheet may remain in a returned table.

unit_of <- function(res, which_drug) res$units[res$units$drug %in% which_drug, ]

# the raw data carry the paths of the files in their import record; the tables are compared without it
no_record <- function(x) data.table::setattr(data.table::copy(x), "gDR_import", NULL)


# ---- the resolver alone -------------------------------------------------------------------------

test_that("the unit of the wells is read per drug, from the column of the drug's own slot", {
  micro <- "\u00b5M"
  tpl <- wells_table(Unit = c(NA, "nM", "nM", "UM"), Unit_2 = c(NA, NA, micro, NA))
  res <- resolve_concentration_units(templates = tpl)

  expect_named(res, c("manifest", "templates", "long_table", "units"))
  expect_named(res$units, c("drug", "unit", "source", "level"))
  expect_equal(res$units$drug, c("G1", "G2", "G3"))
  expect_equal(res$units$unit, c("nM", "uM", "uM"))
  expect_equal(res$units$source, rep("declared", 3))
  expect_equal(res$units$level, rep("well", 3))
  # controls give no row, and the unit leaves the table
  expect_false("vehicle" %in% res$units$drug)
  expect_equal(res$templates, wells_table())
  expect_null(res$manifest)
  expect_null(res$long_table)
})

test_that("a unit follows its slot when the drugs of a combination change places", {
  tpl <- rbind(
    wells_table(Unit = c(NA, "nM", "nM", NA), Unit_2 = c(NA, NA, "uM", NA)),
    data.table::data.table(
      Template = "T1.tsv", WellRow = "B", WellColumn = "1", Gnumber = "G3", Concentration = 1,
      Gnumber_2 = "G1", Concentration_2 = 1, Unit = "uM", Unit_2 = "nM"
    )
  )
  res <- resolve_concentration_units(templates = tpl)
  expect_equal(unit_of(res, "G1")$unit, "nM")
  expect_equal(unit_of(res, "G3")$unit, "uM")

  # the same wells with the units not swapped with the drugs: G1 is in nM and in uM
  tpl$Unit[tpl$WellRow == "B"] <- "nM"
  tpl$Unit_2[tpl$WellRow == "B"] <- "uM"
  expect_error(resolve_concentration_units(templates = tpl),
               "The drug G3 has more than one concentration unit on its wells in template 'T1.tsv'")
})

test_that("the unit of a drug table, of the manifest and of the run argument is read alone", {
  tpl <- wells_table()
  by_table <- resolve_concentration_units(
    templates = tpl, drug_units = data.frame(drug = c("G1", "G3"), unit = c("nM", "ng/mL"))
  )
  expect_equal(by_table$units$unit, c("nM", "uM", "ng/mL"))
  expect_equal(by_table$units$level, c("drug_table", "assumed", "drug_table"))
  expect_equal(by_table$units$source, c("declared", "assumed", "declared"))

  by_plate <- resolve_concentration_units(
    manifest = plates_table(Unit = c("pM", "pM", "pM")), templates = tpl
  )
  expect_equal(by_plate$units$unit, rep("pM", 3))
  expect_equal(by_plate$units$level, rep("plate", 3))
  expect_false(any(is_unit_name(names(by_plate$manifest))))
  expect_equal(by_plate$manifest, plates_table())

  by_run <- resolve_concentration_units(templates = tpl, concentration_unit = "nM")
  expect_equal(by_run$units$unit, rep("nM", 3))
  expect_equal(by_run$units$level, rep("run", 3))
  expect_equal(by_run$units$source, rep("declared", 3))
})

test_that("a drug without any unit is assumed to be in uM and never recorded as declared", {
  res <- resolve_concentration_units(manifest = plates_table(), templates = wells_table())
  expect_equal(res$units$unit, rep("uM", 3))
  expect_equal(res$units$source, rep("assumed", 3))
  expect_equal(res$units$level, rep("assumed", 3))
  # a declared uM is not an assumed one
  declared <- resolve_concentration_units(templates = wells_table(), concentration_unit = "uM")
  expect_equal(declared$units$source, rep("declared", 3))
})

test_that("the most specific level wins: well, drug table, plate, run, assumed", {
  t1 <- data.table::data.table(
    Template = "T1.tsv", WellRow = "A", WellColumn = as.character(1:4),
    Gnumber = c("vehicle", "Ga", "Gb", "Gc"), Concentration = c(0, 1, 1, 1),
    Unit = c(NA, "nM", NA, NA)
  )
  t2 <- data.table::data.table(
    Template = "T2.tsv", WellRow = "A", WellColumn = as.character(1:2),
    Gnumber = c("vehicle", "Gd"), Concentration = c(0, 1)
  )
  tpl <- rbind(t1, t2, fill = TRUE)
  man <- data.table::data.table(Barcode = c("P1", "P2"), Template = c("T1.tsv", "T2.tsv"), Unit = c("mM", NA))
  tab <- data.frame(drug = c("Ga", "Gb"), unit = c("pM", "uM"))

  full <- resolve_concentration_units(man, tpl, drug_units = tab, concentration_unit = "fM")
  expect_equal(full$units$drug, c("Ga", "Gb", "Gc", "Gd"))
  expect_equal(full$units$unit, c("nM", "uM", "mM", "fM"))
  expect_equal(full$units$level, c("well", "drug_table", "plate", "run"))

  no_run <- resolve_concentration_units(man, tpl, drug_units = tab)
  expect_equal(no_run$units$unit, c("nM", "uM", "mM", "uM"))
  expect_equal(no_run$units$level, c("well", "drug_table", "plate", "assumed"))
  expect_equal(no_run$units$source, c("declared", "declared", "declared", "assumed"))

  no_table <- resolve_concentration_units(man, tpl, concentration_unit = "fM")
  expect_equal(no_table$units$unit, c("nM", "mM", "mM", "fM"))

  no_man <- resolve_concentration_units(templates = tpl, concentration_unit = "fM")
  expect_equal(no_man$units$unit, c("nM", "fM", "fM", "fM"))
  expect_equal(no_man$units$level, c("well", "run", "run", "run"))
})

test_that("the spelling goes through gDRutils::normalize_unit and an unknown unit is refused", {
  res <- resolve_concentration_units(
    templates = wells_table(),
    drug_units = data.frame(drug = c("G1", "G2", "G3"), unit = c("\u03bcM", "um", "NG/ML"))
  )
  expect_equal(res$units$unit, c("uM", "uM", "ng/mL"))

  expect_error(
    resolve_concentration_units(templates = wells_table(Unit = c(NA, "furlong", NA, NA))),
    "templates, column 'Unit': unknown concentration unit: 'furlong'; known units are: M, mM, uM"
  )
  expect_error(
    resolve_concentration_units(templates = wells_table(), concentration_unit = "mm"),
    "'concentration_unit': unknown concentration unit"
  )
  expect_error(
    resolve_concentration_units(manifest = plates_table(Unit = c("uM", "mg", "uM")), templates = wells_table()),
    "manifest, column 'Unit': unknown concentration unit: 'mg'"
  )
})

test_that("a drug with two units is refused with the drug, both units and where each came from", {
  tpl <- rbind(
    wells_table("T1.tsv", Unit = c(NA, "nM", "nM", NA)),
    wells_table("T2.tsv", Unit = c(NA, "uM", "uM", NA))
  )
  expect_error(
    resolve_concentration_units(templates = tpl),
    paste0("The drug G1 has more than one unit: nM \\(from the wells of template 'T1.tsv'\\) and ",
           "uM \\(from the wells of template 'T2.tsv'\\)")
  )

  # two units on the wells of one drug in one template
  tpl <- wells_table(Unit = c(NA, "nM", "uM", NA))
  expect_error(
    resolve_concentration_units(templates = tpl),
    paste0("G1.*more than one concentration unit on its wells in template 'T1.tsv': ",
           "nM \\(column Unit\\) and uM \\(column Unit\\)")
  )

  # two plates of one template with two units in the manifest
  tpl <- wells_table()
  expect_error(
    resolve_concentration_units(plates_table(Unit = c("nM", "uM", "uM")), tpl),
    paste0("G1.*nM \\(from the manifest column Unit \\(plate P1\\)\\) and ",
           "uM \\(from the manifest column Unit \\(plate P2\\)\\)")
  )

  # the drug table against the wells, on another template
  tpl <- rbind(wells_table("T1.tsv", Unit = c(NA, "nM", "nM", NA)), wells_table("T2.tsv"), fill = TRUE)
  expect_error(
    resolve_concentration_units(templates = tpl, drug_units = data.frame(drug = "G1", unit = "uM")),
    "G1.*nM \\(from the wells of template 'T1.tsv'\\) and uM \\(from the drug table\\)"
  )
  # the remedy named in the message works
  res <- resolve_concentration_units(templates = tpl, concentration_unit = "nM")
  expect_equal(unit_of(res, "G1")$unit, "nM")
})

test_that("a unit given on one plate and nothing on another plate of the same drug is a conflict", {
  tpl <- wells_table()
  # nM against the assumed uM
  expect_error(
    resolve_concentration_units(plates_table(Unit = c("nM", NA, NA)), tpl),
    paste0("G1.*nM \\(from the manifest column Unit \\(plate P1\\)\\) and ",
           "uM \\(from nothing given for template 'T1.tsv' \\(assumed\\)\\)")
  )
  # uM against the assumed uM is the same unit; the drug stays assumed
  res <- resolve_concentration_units(plates_table(Unit = c("uM", NA, NA)), tpl)
  expect_equal(unit_of(res, "G1")$unit, "uM")
  expect_equal(unit_of(res, "G1")$source, "assumed")
  # a plate of another template does not matter for the drugs of this one
  res <- resolve_concentration_units(plates_table(Unit = c("nM", "nM", NA)), tpl)
  expect_equal(res$units$unit, rep("nM", 3))
})

test_that("a manifest without a unit, with empty units, or for plates of no template changes nothing", {
  tpl <- wells_table()
  res <- resolve_concentration_units(plates_table(Unit = NA_character_), tpl)
  expect_equal(res$units$source, rep("assumed", 3))
  expect_false(any(is_unit_name(names(res$manifest))))

  res <- resolve_concentration_units(plates_table(Unit = c("nM", "nM", "pM")), tpl)
  expect_equal(res$units$unit, rep("nM", 3))

  expect_error(
    resolve_concentration_units(manifest = plates_table(Unit = "nM")),
    "the templates are needed"
  )
  expect_error(
    resolve_concentration_units(plates_table(Unit = "nM", Unit_2 = "nM"), tpl),
    "manifest: the column 'Unit_2' is not allowed"
  )
})

test_that("an untreated plate and an empty input give an empty table of units", {
  tpl <- data.table::data.table(
    Template = "U.tsv", WellRow = "A", WellColumn = as.character(1:3),
    Gnumber = c("vehicle", "untreated", "Vehicle"), Concentration = 0, Unit = c(NA, "nM", "uM")
  )
  res <- resolve_concentration_units(templates = tpl, concentration_unit = "nM")
  expect_equal(NROW(res$units), 0L)
  expect_named(res$units, c("drug", "unit", "source", "level"))
  expect_false(any(is_unit_name(names(res$templates))))

  empty <- resolve_concentration_units()
  expect_equal(NROW(empty$units), 0L)
  expect_named(empty$units, c("drug", "unit", "source", "level"))
})

test_that("a long table with Unit and Unit_2 is resolved and keeps its import record", {
  lt <- data.table::data.table(
    Gnumber = c("vehicle", "G1", "G1", "G2"), Gnumber_2 = c("vehicle", "vehicle", "G3", "vehicle"),
    clid = "CL1", Duration = 72, Concentration = c(0, 1, 2, 1), Concentration_2 = c(0, 0, 1, 0),
    ReadoutValue = 100, Unit = c(NA, "nM", "nM", "ug/mL"), Unit_2 = c(NA, NA, "pM", NA)
  )
  path <- tempfile(fileext = ".csv")
  data.table::fwrite(lt, path)
  loaded <- load_long_table(path, keep_units = TRUE)
  expect_true(all(c("Unit", "Unit_2") %in% names(loaded)))

  res <- resolve_concentration_units(long_table = loaded)
  expect_equal(res$units$drug, c("G1", "G2", "G3"))
  expect_equal(res$units$unit, c("nM", "ug/mL", "pM"))
  expect_equal(res$units$level, rep("well", 3))
  expect_false(any(is_unit_name(names(res$long_table))))
  expect_equal(NROW(res$long_table), 4L)
  expect_identical(attr(res$long_table, "gDR_import"), attr(loaded, "gDR_import"))
  # the table that was given keeps its columns
  expect_true("Unit" %in% names(loaded))

  # a unit column on every row (a plate level unit) is the same
  lt_all <- data.table::copy(lt)
  lt_all[, Unit := "nM"]
  lt_all[, Unit_2 := "nM"]
  res <- resolve_concentration_units(long_table = lt_all)
  expect_equal(res$units$unit, rep("nM", 3))

  # the run argument for a long table without a unit column
  res <- resolve_concentration_units(long_table = lt[, !c("Unit", "Unit_2")], concentration_unit = "pM")
  expect_equal(res$units$unit, rep("pM", 3))
  expect_equal(res$units$level, rep("run", 3))
})

test_that("a unit column without the drug column of its slot is refused", {
  lt <- data.table::data.table(Gnumber = c("vehicle", "G1"), Concentration = c(0, 1), Unit_2 = c(NA, "nM"))
  expect_error(
    resolve_concentration_units(long_table = lt),
    "long table: the column 'Unit_2' gives the unit of the drug in the column 'Gnumber_2', which is not in the table"
  )
  expect_error(
    resolve_concentration_units(templates = wells_table(Unit_1 = c(NA, "nM", "nM", NA))),
    "'Unit_1' is not a unit column"
  )
})

test_that("a name with Concentration in it that is not a concentration is refused", {
  msg <- "name it Unit"
  expect_error(resolve_concentration_units(templates = wells_table(Concentration_Unit = "nM")), msg)
  expect_error(resolve_concentration_units(templates = wells_table(ConcentrationUnit = "nM")), msg)
  expect_error(resolve_concentration_units(manifest = plates_table(Concentration_Unit = "nM"),
                                           templates = wells_table()), msg)
  expect_error(resolve_concentration_units(long_table = data.table::data.table(
    Gnumber = "G1", Concentration = 1, Concentration_Unit = "nM")), msg)
  expect_error(resolve_concentration_units(templates = wells_table(Concentration_Unit = "nM")),
               "templates: the name 'Concentration_Unit' contains the word 'Concentration'")
  # the real concentration names are not touched
  expect_no_error(resolve_concentration_units(templates = wells_table(Concentration_3 = 0)))
})

test_that("the drug table is checked", {
  tpl <- wells_table()
  expect_error(resolve_concentration_units(templates = tpl, drug_units = data.frame(drug = "G1")),
               "must be a table with the columns 'drug' and 'unit'")
  expect_error(resolve_concentration_units(templates = tpl, drug_units = data.frame(drug = c("G1", "G1"),
                                                                                      unit = c("nM", "uM"))),
               "more than one unit for: G1")
  expect_error(resolve_concentration_units(templates = tpl, drug_units = data.frame(drug = "G1", unit = NA)),
               "gives no unit for: G1")
  # a drug of the table that is not in the data is left out of the result
  res <- resolve_concentration_units(templates = tpl, drug_units = data.frame(Drug = "G99", Unit = "nM"))
  expect_false("G99" %in% res$units$drug)
})

test_that("the tables that were given are not changed, and tables without units come back as they were", {
  tpl <- wells_table(Unit = c(NA, "nM", "nM", NA))
  keep <- data.table::copy(tpl)
  resolve_concentration_units(templates = tpl)
  expect_equal(tpl, keep)

  plain <- wells_table()
  man <- plates_table()
  res <- resolve_concentration_units(man, plain)
  expect_identical(res$templates, plain)
  expect_identical(res$manifest, man)
})

test_that("only the drugs of the treated slots are listed, and a background drug has a unit", {
  # G9 is in every well of the second slot, controls included
  tpl <- data.table::data.table(
    Template = "T1.tsv", WellRow = "A", WellColumn = as.character(1:3),
    Gnumber = c("vehicle", "G1", "G1"), Concentration = c(0, 1, 2),
    Gnumber_2 = "G9", Concentration_2 = 1, Unit = c(NA, "nM", "nM"), Unit_2 = "pM"
  )
  res <- resolve_concentration_units(templates = tpl)
  expect_equal(res$units$drug, c("G1", "G9"))
  expect_equal(res$units$unit, c("nM", "pM"))
})


# ---- the readers --------------------------------------------------------------------------------

test_that("TSV templates with a unit column keep the wells of controls, and the tables come back clean", {
  base <- load_fixture(tsv_unit_fixture())
  fx <- tsv_unit_fixture(unit = c(G01 = "nM", G02 = "nM"), unit_2 = c(G03 = "uM", G04 = "uM", G05 = "pM"))

  # the wells of controls have no unit: they must not be dropped by the reader
  tpl <- suppressMessages(load_templates(fx$t_files, keep_units = TRUE))
  expect_true(all(c("Unit", "Unit_2") %in% names(tpl)))
  expect_equal(NROW(tpl), NROW(base$treatments))
  expect_true(anyNA(tpl$Unit))

  ld <- load_fixture(fx)
  expect_named(ld, c("manifest", "treatments", "data", "units"))
  expect_false(any(is_unit_name(names(ld$treatments))))
  expect_false(any(is_unit_name(names(ld$manifest))))
  expect_equal(ld$treatments, base$treatments)
  expect_equal(ld$manifest, base$manifest)
  expect_equal(no_record(ld$data), no_record(base$data))
  expect_equal(ld$units$drug, c("G01", "G02", "G03", "G04", "G05"))
  expect_equal(ld$units$unit, c("nM", "nM", "uM", "uM", "pM"))
  expect_equal(ld$units$level, rep("well", 5))
  expect_equal(ld$units$source, rep("declared", 5))
})

test_that("a combination plate takes two units, one for each drug, in either order", {
  base <- load_fixture(tsv_unit_fixture())
  fx <- tsv_unit_fixture(unit = c(G01 = "ng/mL", G02 = "ng/mL"), unit_2 = c(G03 = "nM", G04 = "nM", G05 = "nM"))
  ld <- load_fixture(fx)
  expect_equal(ld$units$unit, c("ng/mL", "ng/mL", "nM", "nM", "nM"))
  expect_equal(ld$treatments, base$treatments)
})

test_that("the readers refuse a unit column named Concentration_Unit with the message to name it Unit", {
  fx <- tsv_unit_fixture(unit = c(G01 = "nM"), rename = c(Unit = "Concentration_Unit", Unit_2 = "Unit_2"))
  expect_error(suppressMessages(load_templates(fx$t_files)), "name it Unit")
  expect_error(load_fixture(fx), "name it Unit")

  fx <- xlsx_unit_fixture(unit = c(G00002 = "nM"), unit_sheet_names = c(Unit = "Concentration_Unit",
                                                                        Unit_2 = "Unit_2"))
  expect_error(suppressMessages(load_templates(fx$t_files)), "name it Unit")
  expect_error(load_fixture(fx), "name it Unit")
})

test_that("a sheet named Unit is not counted as a concentration sheet, and Unit columns pass the name checks", {
  sheets <- c("Gnumber", "Concentration", "Gnumber_2", "Concentration_2", "Unit", "Unit_2")
  expect_no_error(validate_template_xlsx("t.xlsx", "t.xlsx", list(sheets), 1L))
  # the fuzzy match of check_metadata_req_col_names() counts the drugs and the concentrations
  expect_no_error(check_metadata_req_col_names(sheets, "t.xlsx", "template_treatment"))
  expect_no_error(check_metadata_req_col_names(c("Gnumber", "Concentration", "Unit"), "t.xlsx",
                                               "template_treatment"))
  expect_error(check_metadata_req_col_names(c("Gnumber", "Concentration", "Concentration_Unit"), "t.xlsx",
                                            "template_treatment"), "name it Unit")
  expect_error(validate_template_xlsx("t.xlsx", "t.xlsx", list(c("Gnumber", "Concentration_Unit")), 1L),
               "name it Unit")
})

test_that("XLSX templates with Unit sheets are read per drug and the tables come back clean", {
  base <- load_fixture(xlsx_unit_fixture())
  slot1 <- setdiff(unique(base$treatments$Gnumber), c(NA, "vehicle"))
  slot2 <- setdiff(unique(base$treatments$Gnumber_2), c(NA, "vehicle"))
  unit <- stats::setNames(rep(c("nM", "uM"), length.out = length(slot1)), slot1)
  unit_2 <- stats::setNames(rep("pM", length(slot2)), slot2)
  fx <- xlsx_unit_fixture(unit = unit, unit_2 = unit_2)

  tpl <- suppressMessages(load_templates(fx$t_files, keep_units = TRUE))
  expect_true(all(c("Unit", "Unit_2") %in% names(tpl)))
  expect_equal(NROW(tpl), NROW(base$treatments))

  ld <- load_fixture(fx)
  expect_named(ld, c("manifest", "treatments", "data", "units"))
  expect_false(any(is_unit_name(names(ld$treatments))))
  expect_equal(ld$treatments, base$treatments)
  expect_equal(ld$manifest, base$manifest)
  expect_equal(no_record(ld$data), no_record(base$data))
  expect_equal(ld$units$drug, sort(c(slot1, slot2), method = "radix"))
  expect_equal(ld$units$unit[match(slot1, ld$units$drug)], unname(unit))
  expect_equal(ld$units$unit[match(slot2, ld$units$drug)], rep("pM", length(slot2)))
  expect_equal(ld$units$level, rep("well", NROW(ld$units)))
})

test_that("an XLSX template with the Unit sheet only for the first drug leaves the second one assumed", {
  base <- load_fixture(xlsx_unit_fixture())
  slot1 <- setdiff(unique(base$treatments$Gnumber), c(NA, "vehicle"))
  fx <- xlsx_unit_fixture(unit = stats::setNames(rep("nM", length(slot1)), slot1))
  ld <- load_fixture(fx)
  expect_equal(ld$units$unit[ld$units$drug %in% slot1], rep("nM", length(slot1)))
  expect_true(all(ld$units$source[!ld$units$drug %in% slot1] == "assumed"))
  expect_equal(ld$treatments, base$treatments)
})

test_that("a TSV manifest with a unit for some plates keeps all plates, and the plate unit applies to its drugs", {
  base <- load_fixture(tsv_unit_fixture())
  fx <- tsv_unit_fixture(manifest_unit = c(
    Plate1 = "nM", Plate2 = "nM", Plate3 = "nM", Plate4 = "nM", Plate5 = "nM", Plate6 = "nM"
  ))
  mf <- suppressMessages(load_manifest(fx$m_file, keep_units = TRUE))
  # the plates without a unit (the untreated ones) are not dropped by the reader
  expect_equal(NROW(mf$data), 8L)
  expect_true("Unit" %in% names(mf$data))
  ld <- load_fixture(fx)
  expect_false(any(is_unit_name(names(ld$manifest))))
  expect_equal(ld$manifest, base$manifest)
  expect_equal(ld$treatments, base$treatments)
  expect_equal(ld$units$unit, rep("nM", 5))
  expect_equal(ld$units$level, rep("plate", 5))
  expect_equal(ld$units$source, rep("declared", 5))
})

test_that("an XLSX manifest with a unit is read the same way, with xlsx and with tsv templates", {
  base <- load_fixture(xlsx_unit_fixture())
  fx <- xlsx_unit_fixture(manifest_unit = stats::setNames(rep("ug/mL", NROW(base$manifest)),
                                                          base$manifest$Barcode))
  mf <- suppressMessages(load_manifest(fx$m_file, keep_units = TRUE))
  expect_true("Unit" %in% names(mf$data))
  ld <- load_fixture(fx)
  expect_false(any(is_unit_name(names(ld$manifest))))
  expect_equal(ld$manifest, base$manifest)
  expect_equal(ld$units$unit, rep("ug/mL", NROW(ld$units)))
  expect_equal(ld$units$level, rep("plate", NROW(ld$units)))
})

test_that("manifests with and without a unit column can be read together", {
  fx_with <- tsv_unit_fixture(manifest_unit = c(Plate1 = "nM", Plate2 = "nM", Plate3 = "nM", Plate4 = "nM",
                                                Plate5 = "nM", Plate6 = "nM", Plate7 = "nM", Plate8 = "nM"))
  fx_without <- tsv_unit_fixture()
  # two manifests with different plates: one with the column Unit, one without
  m1 <- data.table::fread(fx_with$m_file)[Barcode %in% c("Plate1", "Plate2")]
  m2 <- data.table::fread(fx_without$m_file)[Barcode %in% c("Plate3", "Plate4")]
  f1 <- tempfile(fileext = ".tsv")
  f2 <- tempfile(fileext = ".tsv")
  data.table::fwrite(m1, f1, sep = "\t")
  data.table::fwrite(m2, f2, sep = "\t")
  mf <- suppressMessages(load_manifest(c(f1, f2), keep_units = TRUE))
  expect_equal(NROW(mf$data), 4L)
  expect_equal(mf$data$Unit, c("nM", "nM", NA, NA))
})

test_that("templates with and without a unit column can be read together", {
  fx <- tsv_unit_fixture(unit = c(G01 = "nM", G02 = "nM"))
  # Template_untrt.tsv has no Unit column; neither have the XLSX templates
  fx_x <- xlsx_unit_fixture()
  tpl <- suppressMessages(load_templates(c(fx$t_files, fx_x$t_files), keep_units = TRUE))
  expect_true("Unit" %in% names(tpl))
  expect_true(all(is.na(tpl$Unit[tpl$Template %in% c("Template_untrt.tsv", basename(fx_x$t_files))])))
  expect_true(any(tpl$Unit %in% "nM"))
  expect_false("Unit_2" %in% names(tpl))
})

# ---- the paths that do not go through load_data() ----------------------------------------------
# A caller can read the manifest, the templates and the results with the readers on their own and
# call gDRcore::merge_data() on them, or load a long table: the resolver is never called, and a
# unit column that is empty on the controls would turn every normalized value NA. The readers do
# not return the unit columns unless asked to (keep_units = TRUE, for the resolver), and warn when
# a unit that was given is taken out. What a caller gets from them is what load_data() returns.

test_that("templates with a Unit on some rows come back from load_templates without it, with a warning", {
  base <- load_fixture(tsv_unit_fixture())
  fx <- tsv_unit_fixture(unit = c(G01 = "nM", G02 = "nM"), unit_2 = c(G03 = "uM", G04 = "uM", G05 = "pM"))

  res <- with_warnings(load_templates(fx$t_files))
  # no unit column is left, and the wells of the controls, where the unit is empty, are kept
  expect_false(any(is_unit_name(names(res$value))))
  expect_equal(NROW(res$value), NROW(base$treatments))
  expect_equal(res$value, base$treatments)
  # the table is the one of load_data(), which does not warn
  ld <- with_warnings(load_fixture(fx))
  expect_length(ld$warnings, 0L)
  expect_equal(res$value, ld$value$treatments)
  # one warning: what was taken out, from which reader, and how to keep it
  expect_length(res$warnings, 1L)
  expect_match(res$warnings, "templates: the unit column(s) 'Unit', 'Unit_2'", fixed = TRUE)
  expect_match(res$warnings, "load_templates(..., keep_units = TRUE)", fixed = TRUE)
  expect_match(res$warnings, "resolve_concentration_units()", fixed = TRUE)

  # with keep_units the columns are returned, nothing warns, and the resolver gives the same units
  # as the call of load_data above
  kept <- with_warnings(load_templates(fx$t_files, keep_units = TRUE))
  expect_length(kept$warnings, 0L)
  expect_true(all(c("Unit", "Unit_2") %in% names(kept$value)))
  resolved <- resolve_concentration_units(templates = kept$value)
  expect_equal(resolved$templates, res$value)
  expect_equal(resolved$units[, c("drug", "unit")], ld$value$units[, c("drug", "unit")])
})

test_that("XLSX templates with Unit sheets come back from load_templates without them, with a warning", {
  base <- load_fixture(xlsx_unit_fixture())
  slot1 <- setdiff(unique(base$treatments$Gnumber), c(NA, "vehicle"))
  fx <- xlsx_unit_fixture(unit = stats::setNames(rep("nM", length(slot1)), slot1))
  res <- with_warnings(load_templates(fx$t_files))
  expect_false(any(is_unit_name(names(res$value))))
  expect_equal(res$value, base$treatments)
  expect_length(res$warnings, 1L)
  expect_match(res$warnings, "templates: the unit column(s) 'Unit'", fixed = TRUE)
  expect_true("Unit" %in% names(load_templates(fx$t_files, keep_units = TRUE)))
})

test_that("a manifest with a Unit comes back from load_manifest without it, with a warning", {
  base <- load_fixture(tsv_unit_fixture())
  base_headers <- suppressMessages(load_manifest(tsv_unit_fixture()$m_file))$headers
  fx <- tsv_unit_fixture(manifest_unit = c(Plate1 = "nM", Plate2 = "nM", Plate3 = "nM", Plate4 = "nM",
                                           Plate5 = "nM", Plate6 = "nM"))
  res <- with_warnings(load_manifest(fx$m_file))
  expect_false(any(is_unit_name(names(res$value$data))))
  # the plates that give no unit are kept, and the table is the one of load_data()
  expect_equal(NROW(res$value$data), 8L)
  expect_equal(res$value$data, base$manifest)
  expect_equal(res$value$data, load_fixture(fx)$manifest)
  expect_equal(res$value$headers, base_headers)
  expect_length(res$warnings, 1L)
  expect_match(res$warnings, "manifest: the unit column(s) 'Unit'", fixed = TRUE)
  expect_match(res$warnings, "load_manifest(..., keep_units = TRUE)", fixed = TRUE)

  # an XLSX manifest is the same
  base_x <- load_fixture(xlsx_unit_fixture())
  fx_x <- xlsx_unit_fixture(manifest_unit = stats::setNames(rep("nM", NROW(base_x$manifest)),
                                                            base_x$manifest$Barcode))
  res_x <- with_warnings(load_manifest(fx_x$m_file))
  expect_false(any(is_unit_name(names(res_x$value$data))))
  expect_equal(res_x$value$data, base_x$manifest)
  expect_length(res_x$warnings, 1L)

  kept <- with_warnings(load_manifest(fx$m_file, keep_units = TRUE))
  expect_length(kept$warnings, 0L)
  expect_true("Unit" %in% names(kept$value$data))
})

test_that("a long table with Unit and Unit_2 comes back from load_long_table without them, with a warning", {
  lt <- data.table::data.table(
    Gnumber = c("vehicle", "G1", "G1", "G2"), Gnumber_2 = c("vehicle", "vehicle", "G3", "vehicle"),
    clid = "CL1", Duration = 72, Concentration = c(0, 1, 2, 1), Concentration_2 = c(0, 0, 1, 0),
    ReadoutValue = 100, Unit = c(NA, "nM", "nM", "ug/mL"), Unit_2 = c(NA, NA, "pM", NA)
  )
  path <- tempfile(fileext = ".csv")
  data.table::fwrite(lt, path)

  res <- with_warnings(load_long_table(path))
  expect_false(any(is_unit_name(names(res$value))))
  expect_equal(names(res$value), setdiff(names(lt), c("Unit", "Unit_2")))
  expect_equal(NROW(res$value), 4L)
  # the import record is kept
  expect_false(is.null(get_import_provenance(res$value)))
  expect_length(res$warnings, 1L)
  expect_match(res$warnings, "long table: the unit column(s) 'Unit', 'Unit_2'", fixed = TRUE)
  expect_match(res$warnings, "load_long_table(..., keep_units = TRUE)", fixed = TRUE)

  # for the resolver: the columns are returned, nothing warns, and the table that comes back from
  # the resolver is the one that the reader hands out by default
  kept <- with_warnings(load_long_table(path, keep_units = TRUE))
  expect_length(kept$warnings, 0L)
  expect_true(all(c("Unit", "Unit_2") %in% names(kept$value)))
  resolved <- resolve_concentration_units(long_table = kept$value)
  expect_equal(no_record(resolved$long_table), no_record(res$value))
  expect_equal(resolved$units$unit, c("nM", "ug/mL", "pM"))
  expect_error(load_long_table(path, keep_units = "yes"), "keep_units")
})

test_that("the readers take out a unit column that is empty without a warning", {
  fx <- tsv_unit_fixture()
  # a template and a manifest with the column Unit and no value in it
  tpl_file <- fx$t_files[[1L]]
  tpl <- data.table::fread(tpl_file, sep = "\t")
  data.table::set(tpl, j = "Unit", value = NA_character_)
  data.table::fwrite(tpl, tpl_file, sep = "\t", na = "")
  mf <- data.table::fread(fx$m_file, sep = "\t")
  data.table::set(mf, j = "Unit", value = NA_character_)
  data.table::fwrite(mf, fx$m_file, sep = "\t", na = "")
  base <- load_fixture(tsv_unit_fixture())

  res <- with_warnings(load_templates(fx$t_files))
  expect_length(res$warnings, 0L)
  expect_equal(res$value, base$treatments)
  res <- with_warnings(load_manifest(fx$m_file))
  expect_length(res$warnings, 0L)
  expect_equal(res$value$data, base$manifest)

  # and tables without any unit column are what they were
  plain <- tsv_unit_fixture()
  expect_length(with_warnings(load_templates(plain$t_files))$warnings, 0L)
  expect_length(with_warnings(load_manifest(plain$m_file))$warnings, 0L)
})

test_that("the tables of the separate readers are the tables of load_data(), results included", {
  fx <- tsv_unit_fixture(
    unit = c(G01 = "nM", G02 = "nM"), unit_2 = c(G03 = "uM", G04 = "uM", G05 = "pM"),
    manifest_unit = c(Plate1 = "nM", Plate2 = "nM", Plate3 = "nM", Plate4 = "nM", Plate5 = "nM", Plate6 = "nM")
  )
  ld <- load_fixture(fx)
  mf <- suppressWarnings(suppressMessages(load_manifest(fx$m_file)))
  tpl <- suppressWarnings(suppressMessages(load_templates(fx$t_files)))
  res <- suppressMessages(load_results(fx$r_files, "EnVision", headers = mf$headers))
  expect_equal(mf$data, ld$manifest)
  expect_equal(tpl, ld$treatments)
  expect_equal(no_record(res), no_record(ld$data))
})

test_that("load_manifest and load_long_table refuse a unit column named Concentration_Unit", {
  fx <- tsv_unit_fixture()
  mf <- data.table::fread(fx$m_file, sep = "\t")
  data.table::set(mf, j = "Concentration_Unit", value = "nM")
  data.table::fwrite(mf, fx$m_file, sep = "\t", na = "")
  expect_error(suppressMessages(load_manifest(fx$m_file)), "name it Unit")
  expect_error(suppressMessages(load_manifest(fx$m_file, keep_units = TRUE)), "name it Unit")

  lt <- data.table::data.table(Gnumber = "G1", clid = "CL1", Duration = 72, Concentration = 1,
                               ReadoutValue = 100, Concentration_Unit = "nM")
  path <- tempfile(fileext = ".csv")
  data.table::fwrite(lt, path)
  expect_error(load_long_table(path), "name it Unit")
  expect_error(load_long_table(path, keep_units = TRUE), "name it Unit")
})

test_that("keep_units is a flag in the readers", {
  fx <- tsv_unit_fixture()
  expect_error(load_templates(fx$t_files, keep_units = NA), "keep_units")
  expect_error(suppressMessages(load_manifest(fx$m_file, keep_units = "TRUE")), "keep_units")
})

test_that("the run argument and the drug table pass through load_data", {
  fx <- tsv_unit_fixture()
  ld <- load_fixture(fx, concentration_unit = "nM", drug_units = data.frame(drug = "G03", unit = "ug/mL"))
  expect_equal(ld$units$unit, c("nM", "nM", "ug/mL", "nM", "nM"))
  expect_equal(ld$units$level, c("run", "run", "drug_table", "run", "run"))
  expect_error(load_fixture(fx, concentration_unit = 5), "concentration_unit")
  expect_error(load_fixture(fx, drug_units = "G1"), "drug_units")
})

test_that("load_data without any unit assumes uM and returns the tables it always returned", {
  fx <- tsv_unit_fixture()
  ld <- load_fixture(fx)
  expect_equal(ld$units$drug, c("G01", "G02", "G03", "G04", "G05"))
  expect_equal(ld$units$unit, rep("uM", 5))
  expect_equal(ld$units$source, rep("assumed", 5))
  expect_equal(ld$units$level, rep("assumed", 5))
  # the same tables as the reader and the resolver give for the reference data
  td5 <- get_test_tsv_data()
  ref <- qs2::qs_read(td5$ref_l_path)
  ld5 <- suppressMessages(load_data(td5$m_file, td5$t_files, td5$r_files))
  expect_equal(ref$manifest, ld5$manifest)
  expect_equal(ref$treatments, ld5$treatments)
})

test_that("a plate of the manifest that has no data does not take part in the units", {
  # Plate9 is in the manifest, uses the treated template with another unit, and has no raw data
  fx <- tsv_unit_fixture(manifest_unit = c(Plate1 = "nM", Plate2 = "nM", Plate3 = "nM", Plate4 = "nM",
                                           Plate5 = "nM", Plate6 = "nM"))
  mf <- data.table::fread(fx$m_file)
  mf <- rbind(mf, data.table::data.table(Barcode = "Plate9", Template = "Template_trt.tsv", Duration = 72,
                                         clid = "CL_A", Unit = "uM"))
  data.table::fwrite(mf, fx$m_file, sep = "\t", na = "")
  ld <- load_fixture(fx)
  expect_equal(ld$units$unit, rep("nM", 5))
})

test_that("validate_gdr_input does not take a unit sheet or column for an error", {
  compare <- function(plain, with_units) {
    base <- validate_gdr_input(c(plain$m_file, plain$t_files, plain$r_files))
    res <- validate_gdr_input(c(with_units$m_file, with_units$t_files, with_units$r_files))
    expect_equal(res$verdict, base$verdict)
    expect_equal(res$findings[, c("check", "severity"), with = FALSE],
                 base$findings[, c("check", "severity"), with = FALSE])
  }
  compare(
    tsv_unit_fixture(),
    tsv_unit_fixture(unit = c(G01 = "nM", G02 = "nM"), unit_2 = c(G03 = "nM", G04 = "nM", G05 = "nM"))
  )
  slot1 <- setdiff(unique(load_fixture(xlsx_unit_fixture())$treatments$Gnumber), c(NA, "vehicle"))
  compare(xlsx_unit_fixture(), xlsx_unit_fixture(unit = stats::setNames(rep("nM", length(slot1)), slot1)))
})
