# Concentration units on the input side: where a unit can be given and how it becomes one unit
# per drug.
#
# The unit is given at four levels (most specific first):
#   well        a column Unit, Unit_2, Unit_3 of a TSV template or of a long table, a sheet with
#               the same name in an XLSX template (same plate grid as the Concentration sheets)
#   drug table  a table drug -> unit passed as an argument
#   plate       a column Unit of the manifest, one value per barcode, for all drugs on the plate
#   run         the argument concentration_unit
# When none of them speaks for a drug, uM is assumed.
#
# The unit columns are consumed here and removed from every table that is returned. A unit that
# stays on the drug wells and is empty on the controls turns every normalized value NA (gDRcore
# identify_keys() builds the keys that match the controls from every column that is neither a
# concentration nor a drug identifier), so the resolver returns the tables without them and the
# units as a separate table.
#
# The same holds for every public path from the files to the data processing. load_data() resolves.
# load_manifest(), load_templates() and load_long_table() are also called on their own, with no
# resolver after them, so they hand out their tables without the unit columns (and warn when a
# unit was given) unless keep_units = TRUE, which is what load_data() and the callers that go on to
# resolve_concentration_units() use (.hand_out()). A column named Unit is a reserved name.
#
# The names must not contain the word "Concentration": the template readers pattern-match it
# (grepl in the TSV and XLSX readers, agrep in check_metadata_req_col_names()).

# The levels, most specific first.
.UNIT_LEVELS <- c("well", "drug_table", "plate", "run", "assumed")

# The unit that is assumed when nothing gives one.
.ASSUMED_UNIT <- "uM"

# A column that carries a unit: Unit, Unit_2, Unit_3, ... (any case).
.UNIT_COL_PATTERN <- "^unit(_[0-9]+)?$"

# A name that is a concentration: Concentration, Concentration_2, ... (any case).
.CONC_NAME_PATTERN <- "^concentration([ _]?[0-9]+)?$"


# The names in `nms` that carry a unit.
#' @keywords internal
.unit_columns <- function(nms) {
  nms[grepl(.UNIT_COL_PATTERN, nms, ignore.case = TRUE)]
}


# The drug slot a unit column belongs to: 1 for Unit, 2 for Unit_2, ... Unit_0 and Unit_1 are
# not unit columns of any slot.
#' @keywords internal
.unit_slot <- function(nm) {
  suffix <- sub("^unit_?", "", nm, ignore.case = TRUE)
  if (!nzchar(suffix)) 1L else as.integer(suffix)
}


# A value that states no unit: NA, empty, white space.
#' @keywords internal
.no_unit <- function(x) {
  x <- as.character(x)
  is.na(x) | !nzchar(trimws(x))
}


# The first name in `nms` equal to one of `targets`, ignoring case; NULL when there is none.
#' @keywords internal
.find_name <- function(nms, targets) {
  for (target in targets) {
    hit <- which(tolower(nms) == tolower(target))
    if (length(hit)) {
      return(nms[[hit[[1L]]]])
    }
  }
  NULL
}


# A short list for a message: at most `n` items, then "and k more".
#' @keywords internal
.short_list <- function(x, n = 3L) {
  x <- unique(as.character(x))
  if (length(x) > n) {
    paste0(toString(x[seq_len(n)]), sprintf(" and %d more", length(x) - n))
  } else {
    toString(x)
  }
}


# The names in `nms` that contain the word "Concentration" without being a concentration.
# With `unit_like_only`, only those that also contain the word "unit".
#' @keywords internal
.concentration_lookalikes <- function(nms, unit_like_only = FALSE) {
  nms <- as.character(nms)
  hit <- grepl("concentration", nms, ignore.case = TRUE) &
    !grepl(.CONC_NAME_PATTERN, nms, ignore.case = TRUE)
  if (unit_like_only) {
    hit <- hit & grepl("unit", nms, ignore.case = TRUE)
  }
  nms[hit]
}


# Stop on a column or sheet whose name contains the word "Concentration" without being a
# concentration. The template readers count every such name as a concentration (grepl in the TSV
# and XLSX readers, agrep in check_metadata_req_col_names()), so a unit given as
# "Concentration_Unit" would be counted as a drug concentration. `what` describes the table.
#' @keywords internal
.refuse_concentration_lookalikes <- function(nms, what, unit_like_only = FALSE) {
  bad <- .concentration_lookalikes(nms, unit_like_only)
  if (length(bad)) {
    stop(sprintf(
      paste0("%s: the name %s contains the word 'Concentration' but is not a concentration, and ",
             "gDR counts every such name as one. A unit is given in a column or sheet named Unit ",
             "(Unit_2 and Unit_3 for the second and third drug): name it Unit."),
      what, toString(sprintf("'%s'", bad))
    ), call. = FALSE)
  }
  invisible(NULL)
}


# Normalize unit spellings; a spelling that is not known stops with the place it was found.
#' @keywords internal
.normalize_units <- function(x, what) {
  x <- as.character(x)
  u <- unique(x)
  mapped <- tryCatch(
    gDRutils::normalize_unit(u),
    error = function(e) stop(sprintf("%s: %s", what, conditionMessage(e)), call. = FALSE)
  )
  unname(stats::setNames(mapped, u)[x])
}


# The drug columns of a table of wells: data.table(col, slot), ordered by slot. Gnumber is
# slot 1, Gnumber_2 slot 2, ...; matched ignoring case.
#' @keywords internal
.drug_columns <- function(tbl, what) {
  base <- gDRutils::get_env_identifiers("drug")
  nms <- names(tbl)
  rest <- substring(nms, nchar(base) + 1L)
  is_drug <- tolower(substr(nms, 1L, nchar(base))) == tolower(base) & grepl("^(_[0-9]+)?$", rest)
  slot <- ifelse(rest == "", 1L, suppressWarnings(as.integer(sub("^_", "", rest))))
  out <- data.table::data.table(col = nms[is_drug], slot = slot[is_drug])
  if (anyDuplicated(out$slot)) {
    stop(sprintf("%s: more than one column for the drug %s", what, out$slot[anyDuplicated(out$slot)]),
         call. = FALSE)
  }
  out[order(out$slot)]
}


# The treated drugs of a table of wells, and the unit given on the wells of each, by place
# (the template of the wells, or "the long table"). The drug in slot k takes the unit of the
# column Unit (k = 1) or Unit_k, so a unit follows the drug of its own slot. Wells without a drug,
# with an untreated tag or without a unit give nothing.
# Returns list(drugs = data.table(place, drug), units = data.table(place, drug, unit, column)).
#' @keywords internal
.collect_wells <- function(tbl, place_col, default_place, what) {
  slots <- .drug_columns(tbl, what)
  ucols <- .unit_columns(names(tbl))
  uslot <- vapply(ucols, .unit_slot, integer(1))
  no_slot <- ucols[uslot < 2L & !grepl("^unit$", ucols, ignore.case = TRUE)]
  if (length(no_slot)) {
    stop(sprintf("%s: the column '%s' is not a unit column. The unit of the first drug is in 'Unit'; ",
                 what, no_slot[[1L]]),
         "the unit of the second and third drug in 'Unit_2' and 'Unit_3'.", call. = FALSE)
  }
  orphan <- ucols[!uslot %in% slots$slot]
  if (length(orphan)) {
    k <- uslot[ucols == orphan[[1L]]]
    drug_col <- gDRutils::get_env_identifiers("drug")
    stop(sprintf(
      paste0("%s: the column '%s' gives the unit of the drug in the column '%s', which is not in the ",
             "table. Unit is the unit of %s, Unit_2 of %s_2 and Unit_3 of %s_3."),
      what, orphan[[1L]], if (k == 1L) drug_col else paste0(drug_col, "_", k),
      drug_col, drug_col, drug_col
    ), call. = FALSE)
  }
  if (anyDuplicated(uslot)) {
    stop(sprintf("%s: more than one unit column for the same drug: %s", what,
                 toString(sprintf("'%s'", ucols[uslot == uslot[anyDuplicated(uslot)]]))), call. = FALSE)
  }
  place <- if (is.null(place_col)) rep(default_place, NROW(tbl)) else as.character(tbl[[place_col]])
  untreated <- toupper(unlist(gDRutils::get_env_identifiers("untreated_tag")))

  drugs <- list()
  units <- list()
  for (i in seq_len(NROW(slots))) {
    d <- as.character(tbl[[slots$col[[i]]]])
    treated <- !is.na(d) & nzchar(trimws(d)) & !toupper(trimws(d)) %in% untreated
    if (!any(treated)) {
      next
    }
    drugs[[length(drugs) + 1L]] <- unique(data.table::data.table(place = place[treated], drug = d[treated]))
    uc <- ucols[uslot == slots$slot[[i]]]
    if (!length(uc)) {
      next
    }
    raw <- as.character(tbl[[uc]])
    has <- treated & !.no_unit(raw)
    if (any(has)) {
      w <- unique(data.table::data.table(place = place[has], drug = d[has], raw = trimws(raw[has])))
      units[[length(units) + 1L]] <- data.table::data.table(
        place = w$place, drug = w$drug,
        unit = .normalize_units(w$raw, sprintf("%s, column '%s'", what, uc)),
        column = uc
      )
    }
  }
  empty_drugs <- data.table::data.table(place = character(), drug = character())
  empty_units <- data.table::data.table(place = character(), drug = character(),
                                        unit = character(), column = character())
  list(
    drugs = unique(data.table::rbindlist(c(list(empty_drugs), drugs))),
    units = unique(data.table::rbindlist(c(list(empty_units), units)))
  )
}


# The drug table argument as data.table(drug, unit) with canonical units; NULL gives an empty one.
#' @keywords internal
.check_drug_table <- function(drug_units) {
  empty <- data.table::data.table(drug = character(), unit = character())
  if (is.null(drug_units)) {
    return(empty)
  }
  drug_units <- data.table::as.data.table(drug_units)
  drug_col <- .find_name(names(drug_units), "drug")
  unit_col <- .find_name(names(drug_units), "unit")
  if (is.null(drug_col) || is.null(unit_col)) {
    stop("'drug_units' must be a table with the columns 'drug' and 'unit'", call. = FALSE)
  }
  drug <- trimws(as.character(drug_units[[drug_col]]))
  raw <- as.character(drug_units[[unit_col]])
  if (any(is.na(drug) | !nzchar(drug))) {
    stop("'drug_units' has a row without a drug", call. = FALSE)
  }
  if (any(.no_unit(raw))) {
    stop(sprintf("'drug_units' gives no unit for: %s", .short_list(drug[.no_unit(raw)], 10L)),
         call. = FALSE)
  }
  tab <- unique(data.table::data.table(drug = drug, unit = .normalize_units(trimws(raw), "'drug_units'")))
  dup <- tab$drug[duplicated(tab$drug)]
  if (length(dup)) {
    stop(sprintf("'drug_units' gives more than one unit for: %s", .short_list(dup, 10L)), call. = FALSE)
  }
  tab
}


# The plates of the manifest: data.table(barcode, template, unit), with the unit of the manifest
# column Unit (NA when a plate gives none). NULL when the manifest gives no unit at all.
#' @keywords internal
.manifest_plates <- function(manifest) {
  if (is.null(manifest)) {
    return(NULL)
  }
  ucols <- .unit_columns(names(manifest))
  if (!length(ucols)) {
    return(NULL)
  }
  if (length(ucols) > 1L && all(grepl("^unit$", ucols, ignore.case = TRUE))) {
    stop(sprintf("manifest: more than one column for the unit: %s", toString(sprintf("'%s'", ucols))),
         call. = FALSE)
  }
  extra <- ucols[!grepl("^unit$", ucols, ignore.case = TRUE)]
  if (length(extra)) {
    stop(sprintf(
      paste0("manifest: the column %s is not allowed. The unit of the manifest is one value per ",
             "barcode, for every drug on the plate, in the column 'Unit'. The unit of one drug is ",
             "given in the template (columns Unit, Unit_2, Unit_3) or in a drug table."),
      toString(sprintf("'%s'", extra))), call. = FALSE)
  }
  raw <- as.character(manifest[[ucols[[1L]]]])
  has <- !.no_unit(raw)
  if (!any(has)) {
    return(NULL)
  }
  barcode <- .find_name(names(manifest), gDRutils::get_env_identifiers("barcode"))
  template <- .find_name(names(manifest), gDRutils::get_env_identifiers("template"))
  if (is.null(barcode) || is.null(template)) {
    stop(paste0("manifest: the column 'Unit' is given, but the manifest has no barcode and template ",
                "columns that tie a plate to the drugs of its template"), call. = FALSE)
  }
  unit <- rep(NA_character_, length(raw))
  unit[has] <- .normalize_units(trimws(raw[has]), "manifest, column 'Unit'")
  data.table::data.table(
    barcode = as.character(manifest[[barcode]]),
    template = basename(as.character(manifest[[template]])),
    unit = unit
  )
}


# A copy of a table without the given columns; the table itself when there are none (so the
# default path returns the very same object). Attributes, such as the import record, are kept.
#' @keywords internal
.drop_unit_columns <- function(tbl) {
  if (is.null(tbl)) {
    return(NULL)
  }
  ucols <- .unit_columns(names(tbl))
  if (!length(ucols)) {
    return(tbl)
  }
  out <- data.table::copy(tbl)
  data.table::set(out, j = ucols, value = NULL)
  out
}


# The table a reader hands out. Unless `keep_units`, the unit columns do not leave the reader. A
# caller that reads the manifest, the templates and the long table on its own and then builds the
# keys (gDRcore merge_data() and everything after it) never calls the resolver, and a unit column
# that is empty on the controls turns every normalized value NA. The units that were given are not
# used on that path, so they are reported. `reader` is the exported function that was called and
# `what` describes the table.
#' @keywords internal
.hand_out <- function(tbl, what, reader, keep_units) {
  if (isTRUE(keep_units)) {
    return(tbl)
  }
  ucols <- .unit_columns(names(tbl))
  given <- ucols[vapply(ucols, function(j) any(!.no_unit(tbl[[j]])), logical(1))]
  if (length(given)) {
    warning(sprintf(
      paste0("%s: the unit column(s) %s give a concentration unit and are taken out of the table, ",
             "because nothing here uses them: the concentrations count as uM from here on. To use ",
             "the units, read with %s(..., keep_units = TRUE) and pass the tables to ",
             "resolve_concentration_units(), or use load_data()."),
      what, toString(sprintf("'%s'", given)), reader
    ), call. = FALSE)
  }
  .drop_unit_columns(tbl)
}


# Where a unit came from, for the messages: the cells of one drug that got the same unit.
#' @keywords internal
.where_text <- function(cells) {
  parts <- character()
  for (lv in .UNIT_LEVELS) {
    sub <- cells[which(cells$level == lv)]
    if (!NROW(sub)) {
      next
    }
    labels <- ifelse(sub$kind == "long_table", "the long table", sprintf("template '%s'", sub$place))
    parts <- c(parts, switch(
      lv,
      well = sprintf("the wells of %s", .short_list(labels)),
      drug_table = "the drug table",
      plate = sprintf("the manifest column Unit (plate%s %s)", if (data.table::uniqueN(sub$barcode) > 1L) "s" else "",
                      .short_list(sub$barcode)),
      run = "the argument concentration_unit",
      assumed = sprintf("nothing given for %s (assumed)", .short_list(labels))
    ))
  }
  paste(parts, collapse = " and ")
}


# na.omit() of a table read from a delimited file, without letting an empty unit drop a row.
# The readers drop every row with an empty cell; a unit is empty on the wells of controls and
# of drugs that need none, so the unit columns are left out of that test (and read as text:
# a column that is empty throughout is read as logical).
#' @keywords internal
.na_omit_except_units <- function(dt) {
  ucols <- .unit_columns(names(dt))
  if (!length(ucols)) {
    return(stats::na.omit(dt))
  }
  for (j in ucols) {
    data.table::set(dt, j = j, value = as.character(dt[[j]]))
  }
  keep <- setdiff(names(dt), ucols)
  if (!length(keep)) {
    return(dt)
  }
  stats::na.omit(dt, cols = keep)
}


# Give every table of a list the unit columns of the others, empty, so that they can be bound
# (the binding functions need the same columns). Spellings of a name that differ in case only are
# renamed to the first one seen.
#' @keywords internal
.pad_unit_columns <- function(tables) {
  seen <- unique(unlist(lapply(tables, function(x) .unit_columns(names(x)))))
  canonical <- seen[!duplicated(tolower(seen))]
  if (!length(canonical)) {
    return(tables)
  }
  lapply(tables, function(x) {
    x <- data.table::copy(x)
    for (cn in canonical) {
      has <- names(x)[tolower(names(x)) == tolower(cn)]
      if (length(has) && !identical(has[[1L]], cn)) {
        data.table::setnames(x, has[[1L]], cn)
      } else if (!length(has)) {
        data.table::set(x, j = cn, value = rep(NA_character_, NROW(x)))
      }
    }
    x
  })
}


# The units of the plates that have data (load_data()): the manifest is cut to the barcodes in
# `data`, the treatments to the templates of those plates, and the tables are resolved.
#' @keywords internal
.resolve_units_of_plates <- function(manifest, treatments, data, headers, concentration_unit, drug_units) {
  used <- manifest[[headers[["barcode"]]]] %in% data[[headers[["barcode"]]]]
  plates <- manifest[used, ]
  in_use <- treatments[["Template"]] %in% plates[[headers[["template"]]]]
  resolve_concentration_units(
    manifest = plates, templates = treatments[in_use, ],
    drug_units = drug_units, concentration_unit = concentration_unit
  )$units
}


#' Resolve the concentration unit of each drug
#'
#' Reads the concentration unit at the four levels on which it can be given, resolves it to one
#' unit for each drug, and returns the input tables without any unit column. The unit is neither
#' stored in an object nor converted here.
#'
#' The unit can be given at four levels. The most specific one that speaks for a drug wins:
#' \enumerate{
#'   \item \strong{well}: the unit of the wells of the drug in the template, in the columns
#'     \code{Unit}, \code{Unit_2} and \code{Unit_3} of a TSV template or a long table, or in
#'     sheets with these names (same plate grid as the Concentration sheets) of an XLSX template.
#'     \code{Unit} belongs to the drug of \code{Gnumber}, \code{Unit_2} to \code{Gnumber_2} and
#'     \code{Unit_3} to \code{Gnumber_3}: a drug takes the unit of the column of the slot it is
#'     in. Wells of controls and vehicle need no unit.
#'   \item \strong{drug table}: the argument \code{drug_units}, a table with the columns
#'     \code{drug} and \code{unit}, for a drug that is always in one unit (an antibody in
#'     ug/mL).
#'   \item \strong{plate}: the column \code{Unit} of the manifest, one value per barcode, for
#'     every drug of the template of the plate.
#'   \item \strong{run}: the argument \code{concentration_unit}.
#' }
#' A drug that none of them speaks for is assumed to be in uM (\code{source = "assumed"}); an
#' assumed unit is never reported as declared. No warning is given here: the caller decides what
#' to do with assumed units.
#'
#' The levels are applied to each drug on each plate (a template, or the long table, when there
#' is no manifest). A drug that ends up with two different units, for example nM on the wells of
#' one template and uM given by the manifest for another plate, stops with a message that names
#' the drug, both units and where each came from. That includes a unit that is given for the
#' drug on one plate while nothing is given on another (uM is then assumed there): give the
#' unit for the drug in a drug table or by \code{concentration_unit}. A drug with the same unit
#' everywhere, but a unit that is only assumed on some plates, stays assumed.
#'
#' The unit spellings go through \code{gDRutils::normalize_unit()} (micro sign, Greek mu,
#' \code{um} and \code{UM} all give \code{uM}); a spelling that is not known is an error that
#' lists the known units. Missing, empty and blank values are no unit.
#'
#' The columns (or sheets) \code{Unit}, \code{Unit_2} and \code{Unit_3} (any case) are removed
#' from the returned tables, and none is left in them. A unit that stays on the drug wells and is
#' empty on the controls would turn all normalized values into NA, because the columns that are
#' not concentrations or drug identifiers build the keys that match the controls. A name that
#' contains the word \code{Concentration} without being a concentration, such as
#' \code{Concentration_Unit}, is refused with the message to name it \code{Unit}: gDRimport
#' counts every such name as a concentration.
#'
#' The readers \code{\link{load_manifest}}, \code{\link{load_templates}} and
#' \code{\link{load_long_table}} hand out their tables without the unit columns, with a warning
#' that the units were not used. A table that goes through this function has to be read with
#' \code{keep_units = TRUE}; \code{\link{load_data}} does both.
#'
#' @param manifest \code{data.table} of the manifest (\code{load_manifest(keep_units = TRUE)$data})
#'   or \code{NULL}.
#' @param templates \code{data.table} of the templates
#'   (\code{\link{load_templates}(keep_units = TRUE)}) or \code{NULL}.
#' @param long_table \code{data.table} of a long table
#'   (\code{\link{load_long_table}(keep_units = TRUE)}) or \code{NULL}.
#' @param drug_units \code{data.frame} with the columns \code{drug} and \code{unit} (the value of
#'   the drug identifier and its unit), or \code{NULL}.
#' @param concentration_unit string, the unit of every drug that no other level speaks for, or
#'   \code{NULL}.
#'
#' @return A list with the elements \code{manifest}, \code{templates} and \code{long_table}, the
#' tables that were given with every unit column removed (\code{NULL} for a table that was not
#' given; other attributes, such as the import record of a long table, are kept), and
#' \code{units}, a \code{data.table} with one row for each drug in the drug columns of the
#' templates and the long table (controls excluded), sorted by drug, with the columns
#' \itemize{
#'   \item \code{drug}: the value of the drug identifier;
#'   \item \code{unit}: the unit, in the canonical spelling;
#'   \item \code{source}: \code{"declared"}, or \code{"assumed"} when nothing gave a unit for
#'     the drug on at least one plate;
#'   \item \code{level}: where the unit came from: \code{"well"}, \code{"drug_table"},
#'     \code{"plate"}, \code{"run"} or \code{"assumed"}. A drug on several plates with the same
#'     unit from different levels gets the least specific one.
#' }
#'
#' @examples
#' templates <- data.table::data.table(
#'   Template = "t.tsv", Gnumber = c("vehicle", "G1", "G2"), Concentration = c(0, 1, 1),
#'   Unit = c(NA, "nM", NA)
#' )
#' res <- resolve_concentration_units(templates = templates, concentration_unit = "ug/mL")
#' res$units
#' names(res$templates)
#'
#' @keywords load_files
#' @export
resolve_concentration_units <- function(manifest = NULL,
                                        templates = NULL,
                                        long_table = NULL,
                                        drug_units = NULL,
                                        concentration_unit = NULL) {
  checkmate::assert_data_table(manifest, null.ok = TRUE)
  checkmate::assert_data_table(templates, null.ok = TRUE)
  checkmate::assert_data_table(long_table, null.ok = TRUE)
  checkmate::assert_string(concentration_unit, null.ok = TRUE, min.chars = 1L)

  if (!is.null(manifest)) .refuse_concentration_lookalikes(names(manifest), "manifest", TRUE)
  if (!is.null(templates)) .refuse_concentration_lookalikes(names(templates), "templates")
  if (!is.null(long_table)) .refuse_concentration_lookalikes(names(long_table), "long table", TRUE)

  run_unit <- if (is.null(concentration_unit)) {
    NA_character_
  } else {
    .normalize_units(trimws(concentration_unit), "'concentration_unit'")
  }
  drug_table <- .check_drug_table(drug_units)
  plates <- .manifest_plates(manifest)
  if (!is.null(plates) && is.null(templates)) {
    stop(paste0("manifest: the column 'Unit' gives the unit of a plate for the drugs of its ",
                "template, so the templates are needed to resolve it"), call. = FALSE)
  }

  # The treated drugs, and the unit given on their wells, by template and for the long table.
  from_templates <- from_long <- NULL
  if (!is.null(templates)) {
    template_col <- .find_name(names(templates), "Template")
    from_templates <- .collect_wells(templates, template_col, "templates", "templates")
  }
  if (!is.null(long_table)) {
    from_long <- .collect_wells(long_table, NULL, "long table", "long table")
  }
  tag <- function(x, kind) {
    if (is.null(x) || !NROW(x)) {
      return(NULL)
    }
    x <- data.table::copy(x)
    data.table::set(x, j = "kind", value = rep(kind, NROW(x)))
    x
  }
  cells <- data.table::rbindlist(list(
    data.table::data.table(place = character(), drug = character(), kind = character()),
    tag(from_templates$drugs, "template"),
    tag(from_long$drugs, "long_table")
  ), use.names = TRUE)
  well <- data.table::rbindlist(list(
    data.table::data.table(place = character(), drug = character(), unit = character(),
                           column = character(), kind = character()),
    tag(from_templates$units, "template"),
    tag(from_long$units, "long_table")
  ), use.names = TRUE)

  # One drug with two units on its wells in one place is a conflict already.
  well_key <- paste(well$kind, well$place, well$drug, sep = "\r")
  key_unit <- unique(data.frame(key = well_key, unit = well$unit, stringsAsFactors = FALSE))
  for (k in unique(key_unit$key[duplicated(key_unit$key)])) {
    w <- well[well_key == k, ]
    place <- if (w$kind[[1L]] == "long_table") "the long table" else sprintf("template '%s'", w$place[[1L]])
    stop(sprintf(
      paste0("The drug %s has more than one concentration unit on its wells in %s: %s. A drug has one ",
             "unit: give the same unit on all its wells."),
      w$drug[[1L]], place, paste(sprintf("%s (column %s)", w$unit, w$column), collapse = " and ")
    ), call. = FALSE)
  }

  # The cells: one for each drug on each plate of the manifest (a template that no plate of the
  # manifest uses, and the long table, count as one plate without a unit of its own).
  cells$barcode <- rep(NA_character_, NROW(cells))
  cells$plate_unit <- rep(NA_character_, NROW(cells))
  if (!is.null(plates) && NROW(cells)) {
    is_t <- cells$kind == "template"
    on_plates <- merge(cells[is_t, c("place", "drug", "kind")], plates, by.x = "place", by.y = "template",
                       all.x = TRUE, allow.cartesian = TRUE, sort = FALSE)
    cells <- data.table::rbindlist(list(
      data.table::data.table(place = on_plates$place, drug = on_plates$drug, kind = on_plates$kind,
                             barcode = on_plates$barcode, plate_unit = on_plates$unit),
      cells[!is_t, ]
    ), use.names = TRUE)
  }

  n <- NROW(cells)
  lookup <- function(tab_key, tab_unit, key) unname(stats::setNames(tab_unit, tab_key)[key])
  well_unit <- lookup(paste(well$kind, well$place, well$drug, sep = "\r"), well$unit,
                      paste(cells$kind, cells$place, cells$drug, sep = "\r"))
  table_unit <- lookup(drug_table$drug, drug_table$unit, cells$drug)
  unit <- rep(NA_character_, n)
  level <- rep(NA_character_, n)
  for (lv in c("well", "drug_table", "plate", "run")) {
    candidate <- switch(lv, well = well_unit, drug_table = table_unit, plate = cells$plate_unit,
                        run = rep(run_unit, n))
    take <- is.na(unit) & !is.na(candidate)
    unit[take] <- candidate[take]
    level[take] <- lv
  }
  assumed <- is.na(unit)
  unit[assumed] <- .ASSUMED_UNIT
  level[assumed] <- "assumed"
  cells$unit <- unit
  cells$level <- level

  drugs <- sort(unique(cells$drug), method = "radix")
  conflicts <- character()
  rows <- vector("list", length(drugs))
  for (i in seq_along(drugs)) {
    mine <- cells[which(cells$drug == drugs[[i]])]
    us <- unique(mine$unit)
    if (length(us) > 1L) {
      conflicts <- c(conflicts, sprintf(
        "The drug %s has more than one unit: %s",
        drugs[[i]],
        paste(vapply(us, function(u) {
          sprintf("%s (from %s)", u, .where_text(mine[which(mine$unit == u)]))
        }, character(1)), collapse = " and ")
      ))
      next
    }
    weakest <- .UNIT_LEVELS[max(match(mine$level, .UNIT_LEVELS))]
    rows[[i]] <- data.table::data.table(
      drug = drugs[[i]], unit = us, source = if (weakest == "assumed") "assumed" else "declared",
      level = weakest
    )
  }
  if (length(conflicts)) {
    stop(sprintf(
      paste0("%s%s. A drug has one concentration unit in an import: give the unit of the drug in the ",
             "drug table (drug_units) or by concentration_unit, give the same unit on every plate ",
             "that has the drug, or import the plates in separate calls."),
      paste(utils::head(conflicts, 5L), collapse = ". "),
      if (length(conflicts) > 5L) sprintf(". And %d more drugs", length(conflicts) - 5L) else ""
    ), call. = FALSE)
  }
  units <- data.table::rbindlist(c(
    list(data.table::data.table(drug = character(), unit = character(), source = character(),
                                level = character())),
    rows
  ), use.names = TRUE)

  unmatched <- setdiff(drug_table$drug, units$drug)
  if (NROW(drug_table) && length(unmatched) == NROW(drug_table)) {
    futile.logger::flog.warn("None of the drugs of 'drug_units' is in the data: %s",
                             .short_list(unmatched, 10L))
  } else if (length(unmatched)) {
    futile.logger::flog.info("%d drug(s) of 'drug_units' are not in the data: %s", length(unmatched),
                             .short_list(unmatched, 10L))
  }

  out <- list(
    manifest = .drop_unit_columns(manifest),
    templates = .drop_unit_columns(templates),
    long_table = .drop_unit_columns(long_table),
    units = units
  )
  for (nm in c("manifest", "templates", "long_table")) {
    if (!is.null(out[[nm]]) && length(.unit_columns(names(out[[nm]])))) {
      stop(sprintf("internal error: a unit column is left in the %s", nm), call. = FALSE)
    }
  }
  futile.logger::flog.info("Concentration units resolved for %d drug(s)", NROW(units))
  out
}
