#' Load data
#'
#' This functions loads and checks the data file(s)
#'
#' @param manifest_file character, file path(s) to manifest(s)
#' @param df_template_files data.table, with datapaths and names of results file(s)
#' or character with file path of templates file(s)
#' @param results_file  data.table, with datapaths and names of results file(s)
#' or character with file path of results file(s)
#' @param instrument character
#' @param concentration_unit string or \code{NULL}, the concentration unit of every drug that no
#'   more specific level gives a unit for; see \code{\link{resolve_concentration_units}}.
#' @param drug_units \code{NULL} or a \code{data.frame} with the columns \code{drug} and
#'   \code{unit}, the unit of the drugs it lists; see \code{\link{resolve_concentration_units}}.
#' @keywords load_files
#'
#' @details
#' The concentration unit can be given on the wells of the templates (columns or sheets
#' \code{Unit}, \code{Unit_2}, \code{Unit_3}), in a drug table, in the manifest column
#' \code{Unit} or by \code{concentration_unit}. \code{load_data()} resolves it to one unit for each
#' drug with \code{\link{resolve_concentration_units}}, which always runs: the unit columns are
#' removed from the returned manifest and treatments (a unit left on the drug wells, empty on the
#' controls, would turn every normalized value into NA), and the units are returned in
#' \code{units}. Nothing is converted and nothing warns here. The readers
#' \code{\link{load_manifest}}, \code{\link{load_templates}} and \code{\link{load_long_table}} do
#' not return the unit columns unless they are called with \code{keep_units = TRUE}, so a caller
#' that reads the files with them and then calls \code{gDRcore::merge_data()} gets tables that
#' are safe, and a warning that the units were not used.
#'
#' @examples
#'  td <- get_test_data()
#'  l_tbl <- load_data(manifest_path(td), template_path(td), result_path(td))
#'
#' @export
#'
#' @return a list with the data.tables \code{manifest}, \code{treatments} and \code{data}, and
#' \code{units}, the data.table of the unit of each drug (columns \code{drug}, \code{unit},
#' \code{source} and \code{level}, see \code{\link{resolve_concentration_units}}).
#'
load_data <-
  function(manifest_file,
           df_template_files,
           results_file,
           instrument = "EnVision",
           concentration_unit = NULL,
           drug_units = NULL) {

    assertthat::assert_that(is.character(manifest_file), msg = "'manifest_file' must be a character vector")
    assertthat::assert_that(assertthat::is.readable(manifest_file), msg = "'manifest_file' must be a readable path")
    assertthat::assert_that(is.character(df_template_files) || data.table::is.data.table(df_template_files),
                msg = "'df_template_files' must be a character vector or data.table")
    assertthat::assert_that(is.character(results_file) || data.table::is.data.table(results_file),
                msg = "'results_file' must be a character vector or data.table")
    assertthat::assert_that(assertthat::is.string(instrument), msg = "'instrument' must be a character vector")
    checkmate::assert_string(concentration_unit, null.ok = TRUE, min.chars = 1L)
    checkmate::assert_class(drug_units, "data.frame", null.ok = TRUE)

    if (data.table::is.data.table(df_template_files)) {
      template_file <- df_template_files$datapath # for the shiny app
      is_readable_v(template_file)
      template_filename <- df_template_files$name
    } else {
      template_filename <- df_template_files
      is_readable_v(template_filename)
    }

    # the corrections made while loading go to the import log (see import_provenance.R)
    loaded <- .with_import_log({
      manifest_list <- load_manifest(manifest_file, keep_units = TRUE)
      list(
        manifest_list = manifest_list,
        treatments = load_templates(df_template_files, keep_units = TRUE),
        data = load_results(results_file, instrument, headers = manifest_list$headers)
      )
    })
    manifest_list <- loaded$value$manifest_list
    manifest <- manifest_list$data
    headers <- manifest_list$headers
    treatments <- loaded$value$treatments
    data <- loaded$value$data

    # plates read without a barcode keep the one they got only when the manifest has it
    checked <- .drop_unconfirmed_barcodes(data, loaded$events, manifest[[headers[["barcode"]]]],
                                          headers[["barcode"]])
    data <- checked$data
    loaded$events <- checked$events

    # the unit of each drug; the unit columns leave the tables here, before anything builds keys
    # from them. Only the plates that have data, and their templates, take part.
    units <- .resolve_units_of_plates(manifest, treatments, data, headers, concentration_unit, drug_units)
    manifest <- .drop_unit_columns(manifest)
    treatments <- .drop_unit_columns(treatments)

    template_paths <- if (data.table::is.data.table(df_template_files)) template_file else template_filename
    results <- if (data.table::is.data.table(results_file)) {
      list(path = results_file$datapath, name = results_file$name)
    } else {
      list(path = results_file, name = basename(results_file))
    }
    instruments <- Filter(function(e) identical(e$type, "instrument"), loaded$events)
    data.table::setattr(data, "gDR_import", .import_record(
      files = list(
        .import_files("manifest", manifest_file),
        .import_files("template", template_paths, basename(template_filename)),
        .import_files("results", results$path, results$name)
      ),
      instrument = if (length(instruments) > 0L) instruments[[length(instruments)]]$value else instrument,
      events = loaded$events
    ))

    # check the all template files are available
    if (!all(unique(manifest[[headers[["template"]]]][manifest[[headers[["barcode"]]]] %in%
                                                      data[[headers[["barcode"]]]]])
             %in% basename(template_filename))) {
      exception_data <- get_exception_data(11)
      stop(sprintf(
        exception_data$sprintf_text,
        toString(setdiff(
          unique(manifest[[headers[["template"]]]][manifest[[headers[["barcode"]]]] %in%
                                                     data[[headers[["barcode"]]]]]),
          basename(template_filename)
        ))
      ))
    }
    return(list(
      manifest = manifest,
      treatments = treatments,
      data = data,
      units = units
    ))
  }


# A plate without a barcode in its header gets one from the Background section of the
# EnVision export, where some exports keep it in the Result cell, or keeps a placeholder
# such as "N/A". The Result cell usually holds a reading (often 0), so several plates
# can end up under one made-up barcode. Such a barcode is kept only when the manifest
# has it; otherwise its rows are left out and the plate is recorded as skipped. Nothing
# downstream changes: merge_data() drops plates the manifest does not list.
#' @keywords internal
.drop_unconfirmed_barcodes <- function(data, events, manifest_barcodes, barcode_col) {
  dropped <- character(0)
  for (i in seq_along(events)) {
    e <- events[[i]]
    if (!identical(e$type, "plate_barcode_missing") || is.na(e$used) || e$used %in% manifest_barcodes) next
    dropped <- c(dropped, e$used)
    events[[i]]$used <- NA_character_
  }
  dropped <- unique(dropped)
  if (length(dropped) > 0L && barcode_col %in% names(data)) {
    keep <- !data[[barcode_col]] %in% dropped
    data <- data[keep]
    futile.logger::flog.warn("Plates without a barcode left out; the barcode they got is not in the manifest: %s",
                             toString(dropped))
  }
  list(data = data, events = events)
}


#' Load long table
#'
#' Loads a long/tidy \code{data.table} from a delimited text file (CSV/TSV) and
#' checks that it contains the columns required by the gDR pipeline. This offers
#' an input path that does not rely on GeneDataScreeneR: the data can come from a
#' custom export or be provided directly by the user in tabular form, matching
#' the shape of the \code{data_imported} object used downstream.
#'
#' Required columns follow the current gDR identifiers: \code{Gnumber},
#' \code{clid}, \code{Duration} and \code{Concentration}. The readout column is
#' the fixed header \code{ReadoutValue}: there is no \code{"readout"} identifier
#' in \code{gDRutils}, so this name is not customisable via
#' \code{get_env_identifiers()}, matching how \code{ReadoutValue} is used across
#' the rest of gDRimport.
#' Combination data may add \code{Gnumber_2} and \code{Concentration_2}.
#' \code{Duration}, \code{Concentration} and \code{ReadoutValue} must be numeric.
#'
#' The concentration unit can be given in the columns \code{Unit} (the unit of
#' \code{Gnumber}) and \code{Unit_2} (the unit of \code{Gnumber_2}). A unit column that is empty
#' on the control wells must not reach the data processing, so the columns are not returned:
#' they are taken out of the table, with a warning that the units are not used. With
#' \code{keep_units = TRUE} they are returned as they are, and the table has to go through
#' \code{\link{resolve_concentration_units}}, which resolves the unit of each drug and removes
#' the columns.
#'
#' @param long_table_file character, path to a single CSV/TSV file with the long
#' table. The field separator is detected automatically.
#' @param keep_units flag, whether to return the unit columns (\code{FALSE} by default). Use
#'   \code{TRUE} only to pass the table to \code{\link{resolve_concentration_units}}.
#' @keywords load_files
#'
#' @examples
#'  path <- tempfile(fileext = ".csv")
#'  dt <- data.table::data.table(Gnumber = "G1", clid = "CL1", Duration = 72,
#'                               Concentration = 1, ReadoutValue = 1000)
#'  data.table::fwrite(dt, path)
#'  load_long_table(path)
#'
#' @export
#'
#' @return a \code{data.table} with the validated long table
#'
load_long_table <- function(long_table_file, keep_units = FALSE) {
  checkmate::assert_character(long_table_file, len = 1L, any.missing = FALSE)
  checkmate::assert_flag(keep_units)
  # is_readable_v: gDRimport helper asserting each path exists and is readable
  is_readable_v(long_table_file)

  # ReadoutValue is a fixed gDR header, not a customisable identifier (see @details)
  readout_col <- "ReadoutValue"

  dt <- tryCatch(
    data.table::fread(long_table_file),
    error = function(e) {
      exception_data <- get_exception_data(39)
      stop(sprintf(exception_data$sprintf_text, conditionMessage(e)))
    }
  )

  if (NROW(dt) == 0L) {
    stop(sprintf("The long table read from '%s' is empty.", long_table_file))
  }

  req_cols <- c(
    gDRutils::get_env_identifiers("drug"),
    gDRutils::get_env_identifiers("cellline"),
    gDRutils::get_env_identifiers("duration"),
    gDRutils::get_env_identifiers("concentration"),
    readout_col
  )
  missing_cols <- setdiff(req_cols, colnames(dt))
  if (length(missing_cols) > 0L) {
    exception_data <- get_exception_data(38)
    stop(sprintf(exception_data$sprintf_text, toString(missing_cols)))
  }

  numeric_cols <- c(
    gDRutils::get_env_identifiers("duration"),
    gDRutils::get_env_identifiers("concentration"),
    readout_col
  )
  # combo concentration is optional; validate it as numeric only when present
  combo_conc_col <- gDRutils::get_env_identifiers("concentration2")
  if (combo_conc_col %in% colnames(dt)) {
    numeric_cols <- c(numeric_cols, combo_conc_col)
  }
  for (col in numeric_cols) {
    original <- dt[[col]]
    coerced <- suppressWarnings(as.numeric(original))
    bad <- is.na(coerced) & !is.na(original) & trimws(as.character(original)) != ""
    if (any(bad)) {
      stop(sprintf("Column '%s' must be numeric; non-numeric value(s) found in row(s): %s",
                   col, toString(utils::head(which(bad), 5))))
    }
    data.table::set(dt, j = col, value = coerced)
  }

  .refuse_concentration_lookalikes(names(dt), "long table", unit_like_only = TRUE)
  dt <- .hand_out(dt, "long table", "load_long_table", keep_units)
  data.table::setattr(dt, "gDR_import", .import_record(
    files = list(.import_files("long_table", long_table_file)),
    instrument = "long_table",
    events = list()
  ))
  dt
}


#' Load manifest
#'
#' This functions loads and checks the manifest file(s)
#'
#' @param manifest_file character, file path(s) to manifest(s)
#' @param keep_units flag, whether to return the column \code{Unit} when the manifest has one
#'   (\code{FALSE} by default, when the column is taken out of the table, with a warning if it
#'   gave a unit). Use \code{TRUE} only to pass the table to
#'   \code{\link{resolve_concentration_units}}: a unit column must not reach
#'   \code{gDRcore::merge_data()}.
#' @keywords load_files
#'
#' @examples
#'  td <- get_test_data()
#'  ml <- load_manifest(manifest_path(td))
#'
#' @export
#'
#' @return list with manifest data.table and headers
#'
load_manifest <- function(manifest_file, keep_units = FALSE) {
  # manifest_file is a string or a vector of strings
  available_formats <- c("text/tsv",
                         "text/tab-separated-values",
                         "xlsx",
                         "tsv")
  assertthat::assert_that(is.character(manifest_file), msg = "'manifest_file' must be a character vector")
  checkmate::assert_file_exists(manifest_file)
  checkmate::assert_flag(keep_units)


  manifest_data <- read_in_manifest_file(manifest_file, available_formats)
  # manifests that give a unit and manifests that do not can be read together
  manifest_data <- .pad_unit_columns(manifest_data)
  headers <- gDRutils::validate_identifiers(do.call(rbind, manifest_data), req_ids = "barcode")

  # Set character type to barcode
  manifest_data <- lapply(manifest_data, function(x) {
    x[, (headers[["barcode"]]) := lapply(.SD, as.character), .SDcols = headers[["barcode"]]]
  })


  # check default headers are in each df
  dump <- lapply(seq_along(manifest_file),
                 function(i) {
                   check_metadata_names(
                     colnames(manifest_data[[i]]),
                     df_name = manifest_file[[i]],
                     df_type = "manifest"
                   )})

  cat_manifest_data <- data.table::rbindlist(manifest_data)
  colnames(cat_manifest_data) <-
    check_metadata_names(colnames(cat_manifest_data), "manifest")

  # check that barcodes are unique
  exception_data <- get_exception_data(14)
  if (dim(cat_manifest_data)[1] != length(unique(cat_manifest_data[[headers[["barcode"]]]])))
    stop(exception_data$sprintf_text)

  cat_manifest_data[[headers[["template"]]]] <- basename(cat_manifest_data[[headers[["template"]]]])

  .refuse_concentration_lookalikes(names(cat_manifest_data), "manifest", unit_like_only = TRUE)
  cat_manifest_data <- .hand_out(cat_manifest_data, "manifest", "load_manifest", keep_units)

  futile.logger::flog.info("Manifest loaded successfully")
  return(list(data = cat_manifest_data,
              headers = headers))
}

#' read manifest files
#'
#' @param manifest_file character, file path(s) to manifest(s)
#' @param available_formats charvec with available file formats
#' @keywords load_files
#'
#' @return a data.table with manifest data
#'
#' @keywords internal
read_in_manifest_file <- function(manifest_file, available_formats) {

  manifest_data <- lapply(manifest_file, function(x) {
    manifest_ext <- tools::file_ext(x)
    if (manifest_ext == "xlsx") {
      df <- tryCatch({
        read_excel_to_dt(x, col_names = TRUE)
      }, error = function(e) {
        exception_data <- get_exception_data(12)
        stop(sprintf(
          exception_data$sprintf_text,
          e
        ))
      })
    } else if (manifest_ext %in% c("text/tsv",
                                   "text/tab-separated-values",
                                   "tsv")) {

      df <- tryCatch({
        .na_omit_except_units(data.table::fread(
          x, sep = "\t", header = TRUE, na.strings = c("", "NA")))
      }, error = function(e) {
        exception_data <- get_exception_data(12)
        stop(sprintf(
          exception_data$sprintf_text,
          e
        ))
      })
    } else {
      exception_data <- get_exception_data(13)
      stop(
        sprintf(
          exception_data$sprintf_text,
          manifest_ext,
          stringi::stri_flatten(available_formats, collapse = ", ")
        )
      )
    }
  })

  # replace synonyms, e.g. 'time => Duration' (backwards compatibility)
  manifest_data <- lapply(manifest_data, function(x) {
    colnames(x) <- gDRutils::update_idfs_synonyms(colnames(x))
    x
  })
  manifest_data
}

#' Load templates
#'
#' This functions loads and checks the template file(s)
#'
#' @param df_template_files data.table, with datapaths and names of results file(s)
#' or character with file path of templates file(s)
#' @param keep_units flag, whether to return the columns \code{Unit}, \code{Unit_2} and
#'   \code{Unit_3} of the templates that have them (\code{FALSE} by default, when the columns are
#'   taken out of the table, with a warning if they gave a unit). Use \code{TRUE} only to pass
#'   the table to \code{\link{resolve_concentration_units}}: a unit column must not reach
#'   \code{gDRcore::merge_data()}.
#' @keywords load_files
#'
#' @examples
#'  td <- get_test_data()
#'  t_df <- load_templates(template_path(td))
#'
#' @export
#'
#' @return data.table with templates data
#'
load_templates <- function(df_template_files, keep_units = FALSE) {
  # Assertions:
  stopifnot(any(inherits(df_template_files, "data.table"), checkmate::test_character(df_template_files)))
  checkmate::assert_flag(keep_units)

  # template_file is a string or a vector of strings
  if (data.table::is.data.table(df_template_files)) {
    # for the shiny app
    template_file <- df_template_files$datapath
    template_filename <- df_template_files$name
  } else {
    template_file <- df_template_files
    template_filename <- basename(template_file)
  }

  checkmate::assert_file_exists(template_file)

  all_templates <- data.table::data.table()
  if (any(grepl("\\.xlsx?$", template_filename))) {
    idx <- grepl("\\.xlsx?$", template_filename)
    futile.logger::flog.info("Reading %s with load_templates_xlsx", template_filename[idx])
    all_templates_1 <-
      load_templates_xlsx(template_file[idx], template_filename[idx])
    all_templates <- rbind(all_templates, all_templates_1)
  }
  if (any(grepl("\\.[ct]sv$", template_filename))) {
    idx <- grepl("\\.[ct]sv$", template_filename)
    futile.logger::flog.info("Reading %s with load_templates_tsv", template_filename[idx])
    all_templates_2 <-
      load_templates_tsv(template_file[idx], template_filename[idx])
    if (NROW(all_templates) > 0L) {
      padded <- .pad_unit_columns(list(all_templates, all_templates_2))
      all_templates <- padded[[1L]]
      all_templates_2 <- padded[[2L]]
    }
    all_templates <- rbind(all_templates, all_templates_2)
  }

  all_templates[[gDRutils::get_env_identifiers("drug")]] <-
    standardize_record_values(all_templates[[gDRutils::get_env_identifiers("drug")]], dictionary = DICTIONARY)

  if (all(!gDRutils::get_env_identifiers("untreated_tag") %in% unlist(all_templates))) {
    exception_data <- get_exception_data(15)
    stop(exception_data$sprintf_text)
  }

  return(.hand_out(all_templates, "templates", "load_templates", keep_units))

}


#' Load results
#'
#' This functions loads and checks the results file(s)
#'
#' @param df_results_files  data.table, with datapaths and names of results file(s)
#' or character with file path of results file(s)
#' @param instrument character; \code{.tsv} files with \code{"EnVision"} are read
#' as \code{"long_tsv"}, whether it is passed or left as the default
#' @param headers list of headers identified in the manifest file
#' @keywords load_files
#'
#' @examples
#'  td <- get_test_data()
#'  r_df <- load_results(result_path(td))
#'
#' @export
#'
#' @return data.table with results' data
#'
load_results <-
  function(df_results_files, instrument = "EnVision", headers = gDRutils::get_env_identifiers()) {

    stopifnot(any(inherits(df_results_files, "data.table"), checkmate::test_character(df_results_files)))
    checkmate::assert_string(instrument, pattern = "^EnVision$|^long_tsv$|^Tecan$|^EnVision_new$|^Incucyte$")
    checkmate::assert_list(headers, null.ok = TRUE)

    if (data.table::is.data.table(df_results_files)) {
      # for the shiny app
      results_file <- df_results_files$datapath
      results_filename <- df_results_files$name
    } else {
      results_file <- df_results_files
      results_filename <- basename(results_file)
    }
    checkmate::assert_file_exists(results_file)

    # auto-detect long_tsv only when instrument is left at its default
    if (instrument == "EnVision" && all(endsWith(results_file, ".tsv"))) {
      instrument <- "long_tsv"
    }
    .note_import("instrument", value = instrument)

    if (instrument == "EnVision") {
      all_results <-
        load_results_EnVision(results_file, headers = headers)
    } else if (instrument == "long_tsv") {
      all_results <-
        load_results_tsv(results_file, headers = headers)
    } else if (instrument == "Tecan") {
      all_results <-
        load_results_Tecan(results_file, headers = headers)
    } else if (instrument == "Incucyte") {
      all_results <-
        load_results_Incucyte(results_file, headers = headers)
    } else if (instrument == "EnVision_new") {
      all_results <-
        load_results_EnVision_new(results_file, headers = headers)
    } else {
      exception_data <- get_exception_data(16)
      stop(exception_data$sprintf_text)
    }
    return(unique(all_results))
  }


# individual functions

#' Load templates from tsv
#'
#' This functions loads and checks the template file(s)
#'
#' @param template_file character, file path(s) to template(s)
#' @param template_filename character, file name(s)
#' @keywords load_files
#'
#' @return data.table with template data
#'
load_templates_tsv <-
  function(template_file,
           template_filename = NULL) {
    # Assertions:
    checkmate::assert_character(template_file)
    checkmate::assert_character(template_filename, null.ok = TRUE)


    if (is.null(template_filename))
      template_filename <- basename(template_file)

    # read columns in files
    templates <- lapply(template_file, function(x) {
      .na_omit_except_units(data.table::fread(x,
                                              sep = "\t",
                                              header = TRUE,
                                              na.strings = c("", "NA")))
    })
    names(templates) <- template_filename
    # check WellRow/WellColumn is present in each df
    dump <- lapply(seq_along(template_file),
                   function(i) {
                     if (!(all(
                       gDRutils::get_env_identifiers("well_position") %in% colnames(templates[[i]])
                     ))) {
                       futile.logger::flog.info("%s missing, %s as header",
                                                template_filename[[i]],
                                                gDRutils::get_env_identifiers("well_position"))
                     }})
    # check drug_identifier is present in each df
    dump <- lapply(seq_along(template_file),
                   function(i) {
                     check_metadata_names(
                       setdiff(colnames(templates[[i]]), gDRutils::get_env_identifiers("well_position")),
                       df_name = template_filename[[i]],
                       df_type = "template"
                     )})

    all_templates <- read_in_tsv_template_files(template_file, template_filename, templates)
    futile.logger::flog.info("Templates loaded successfully!")
    all_templates
  }

#' read in tsv template files
#'
#' @param template_file character, file path(s) to template(s)
#' @param template_filename character, file name(s)
#' @param templates list with templates data
#' @keywords load_files
#'
#' @return data.table with templates data
#'
#' @keywords internal
read_in_tsv_template_files <- function(template_file, template_filename, templates) {
    metadata_fields <- NULL
    tmpl_l <- lapply(seq_along(template_file), function(iF) {
      futile.logger::flog.info("Loading %s", template_filename[iF])
      # 1) check that the sheet names are ok and 2) identify drug_identifier sheet (case insensitive)
      Gnumber_idx <- grep(paste0(gDRutils::get_env_identifiers("drug"), "$"),
                          colnames(templates[[iF]]), ignore.case = TRUE)
      # a unit column is named Unit: a name with 'Concentration' in it would be counted as one
      .refuse_concentration_lookalikes(colnames(templates[[iF]]), template_filename[iF])
      Conc_idx <-
        grepl("Concentration", colnames(templates[[iF]]), ignore.case = TRUE)
      # case of untreated plate
      if (sum(Conc_idx) == 0) {
        if (length(Gnumber_idx) == 0) {
          exception_data <- get_exception_data(17)
          stop(sprintf(exception_data$sprintf_text, template_file[[iF]], gDRutils::get_env_identifiers("drug")))
        }
        drugs <- templates[[iF]][[Gnumber_idx[1]]]
        drugs <- toupper(drugs[!is.na(drugs)])
        if (!all(drugs %in% toupper(gDRutils::get_env_identifiers("untreated_tag")))) {
          exception_data <- get_exception_data(18)
          stop(sprintf(exception_data$sprintf_text, template_file[[iF]],
            paste(gDRutils::get_env_identifiers("untreated_tag"), collapse = " or ")))
        }
      } else {
        # normal case
        check_metadata_names(colnames(templates[[iF]]),
                             df_name = template_filename[iF],
                             df_type = "template_treatment")
      }
      df_template <- templates[[iF]]
      for (iS in colnames(df_template)) {
        # check if metadata field already exist and correct capitalization if needed
        if (!(iS %in% metadata_fields)) {
          if (!is.null(metadata_fields) &&
              toupper(iS) %in% toupper(metadata_fields)) {
            oldiS <- iS
            iS <-
              metadata_fields[toupper(iS) == toupper(metadata_fields)]
            futile.logger::flog.info("%s corrected to match case with %s", oldiS, iS)
            colnames(df_template)[colnames(df_template) == oldiS] <-
              iS
          } else {
            metadata_fields <- c(metadata_fields, iS)
          }
        }
      }
      df_template$Template <- template_filename[iF]
      colnames(df_template) <-
        check_metadata_names(colnames(df_template), df_name = template_filename[iF])
      df_template
    })
    # templates that give a unit and templates that do not can be bound
    do.call(rbind, .pad_unit_columns(tmpl_l))
}

#' Load templates from xlsx
#'
#' This functions loads and checks the template file(s)
#'
#' @param template_file character, file path(s) to template(s)
#' @param template_filename character, file name(s)
#' @keywords load_files
#'
#' @return data.table with templates data
#'
load_templates_xlsx <-
  function(template_file,
           template_filename = NULL) {
    # Assertions:
    checkmate::assert_character(template_file)
    checkmate::assert_character(template_filename, null.ok = TRUE)

    if (is.null(template_filename))
      template_filename <- basename(template_file)

    # validate template sheets
    template_sheets <- correct_template_sheets(template_file)
    # check drug_identifier is present in each df
    dump <- lapply(seq_along(template_file),
                   function(i) {
                     check_metadata_names(
                       template_sheets[[i]],
                       df_name = template_file[[i]],
                       df_type = "template"
                     )})

    all_templates <- read_in_template_xlsx(template_file, template_filename, template_sheets)

    # standardize untreated values
    all_templates <- .standardize_untreated_values(all_templates)
    futile.logger::flog.info("Templates loaded successfully!")
    return(all_templates)
  }

#' Read in xlsx template files
#'
#' @param template_file character, file path(s) to template(s)
#' @param template_filename character, file name(s)
#' @param template_sheets template sheet names
#' @keywords load_files
#'
#' @return data.table with templates data
#'
#' @keywords internal
read_in_template_xlsx <- function(template_file, template_filename, template_sheets) {

    metadata_fields <- NULL
    all_templates <- data.table::data.table()
    for (iF in seq_along(template_file)) {
      futile.logger::flog.info("Loading %s", template_filename[iF])
      Gnumber_idx <- which(template_sheets[[iF]] %in% gDRutils::get_env_identifiers("drug"))

      # first check that the sheet names are ok
      # identify drug_identifier sheet
      validate_template_xlsx(template_file, template_filename, template_sheets, iF)

      # read the different sheets and check for plate size
      # enforce range to avoid skipping empty rows at the beginning
      plate_info <- get_plate_info_from_template_xlsx(template_file, Gnumber_idx, iF)
      df_template <-
        read_in_template_sheet_xlsx(template_file,
                                    template_sheets,
                                    iF,
                                    plate_info)
      df_template$Template <- template_filename[iF]
      colnames(df_template) <-
        check_metadata_names(colnames(df_template),
                             df_name = template_filename[iF])

      all_templates <- data.table::rbindlist(list(all_templates, df_template), fill = TRUE)

    }
    all_templates
}

#' Read in data from xlsx template sheet
#'
#' @param template_file character, file path(s) to template(s)
#' @param template_sheets template sheet names
#' @param idx template file index
#' @param plate_info list with plate info
#' @keywords load_files
#'
#' @return data.table with template data
#'
#' @keywords internal
read_in_template_sheet_xlsx <- function(template_file, template_sheets, idx, plate_info) {
  metadata_fields <- NULL
  # need to adapt for 1536 well plates
  df_template <- data.table::CJ(WellRow = LETTERS[seq_len(plate_info$n_row)],
                                WellColumn = as.character(seq_len(plate_info$n_col)))
  for (iS in seq_along(template_sheets[[idx]])) {
    sheetName <- template_sheets[[idx]][[iS]]
    tryCatch({
      df <- read_excel_to_dt(
          template_file[[idx]],
          sheet = iS,
          col_names = paste0("x", seq_len(plate_info$n_col)),
          range = plate_info$plate_range
        )
    }, error = function(e) {
      exception_data <- get_exception_data(20)
      stop(sprintf(exception_data$sprintf_text,
                   template_file[[idx]],
                   e))
    })
    df$WellRow <- LETTERS[seq_len(plate_info$n_row)]
    nonCharvecCols <- df[, colnames(.SD), .SDcols = !is.character]
    df[, (nonCharvecCols) := lapply(.SD, as.character), .SDcols = nonCharvecCols]
    df_melted <- data.table::melt(df, id.vars = "WellRow")
    # check if metadata field already exist and correct capitalization if needed
    if (!(sheetName %in% metadata_fields)) {
      if (!is.null(metadata_fields) &&
          toupper(sheetName) %in% toupper(metadata_fields)) {
        oldiS <- sheetName
        sheetName <-
          metadata_fields[toupper(sheetName) == toupper(metadata_fields)]
        futile.logger::flog.info("%s corrected to match case with %s", oldiS, sheetName)
      } else {
        metadata_fields <- c(metadata_fields, sheetName)
      }
    }
    colnames(df_melted)[3] <- sheetName
    colnames(df_melted)[colnames(df_melted) == "variable"] <-
      "WellColumn"
    df_melted$WellColumn <-
      gsub("x", "", df_melted$WellColumn)
    df_template <-
      df_template[df_melted, on = c("WellRow", "WellColumn")]
  }
  data.table::setorder(df_template)
  df_template
}

#' Get plate info from template xlsx
#'
#' @param template_file character, file path(s) to template(s)
#' @param Gnumber_idx index with Gnumber data
#' @param idx template file index
#' @keywords load_files
#'
#' @return list with plate info
#'
#' @keywords internal
get_plate_info_from_template_xlsx <- function(template_file, Gnumber_idx, idx) {

      tryCatch({
        df <-
          read_excel_to_dt(
            template_file[[idx]],
            sheet = Gnumber_idx,
            col_names = paste0("x", seq_len(48)),
            range = "A1:AV32", # 32x48 plate (largest plate size)
            col_types = "text"
          )
      }, error = function(e) {
        exception_data <- get_exception_data(5)
        stop(sprintf(exception_data$sprintf_text, e))
      })

      # get the plate size
      n_row <-
        2 ^ ceiling(log2(max(which(
          apply(!is.na(df), 1, any)
        ))))
      n_col <-
        1.5 * 2 ^ ceiling(log2(max(which(
          apply(!is.na(df), 2, any)
        )) / 1.5))
      n_row <- max(n_row, n_col / 1.5)
      n_col <- max(1.5 * n_row, n_col)
      plate_range_val <- if (n_col < 26) {
        paste0("A1:", LETTERS[n_col], n_row)
      } else {
        "A1:AV32"
      }
      list(
        plate_range = plate_range_val,
        n_row = n_row,
        n_col = n_col
      )
}

#' Validate template xlsx data
#'
#' @param template_file character, file path(s) to template(s)
#' @param template_filename character, file name(s)
#' @param template_sheets template sheet names
#' @param idx template file index
#' @keywords load_files
#'
#' @return \code{NULL} invisibly.
#'
#' @keywords internal
validate_template_xlsx <- function(template_file, template_filename, template_sheets, idx) {

      # first check that the sheet names are ok
      # identify drug_identifier sheet
      Gnumber_idx <- which(template_sheets[[idx]] %in% gDRutils::get_env_identifiers("drug"))
      # a unit sheet is named Unit: a name with 'Concentration' in it would be counted as one
      .refuse_concentration_lookalikes(template_sheets[[idx]], template_filename[[idx]])
      Conc_idx <-
        grepl("Concentration", template_sheets[[idx]], ignore.case = TRUE)
      # case of untreated plate
      if (sum(Conc_idx) == 0) {
        if (length(Gnumber_idx) == 0) {
          exception_data <- get_exception_data(17)
          stop(sprintf(
            exception_data$sprintf_text,
            template_file[[idx]],
            gDRutils::get_env_identifiers("drug")
          ))
        }
        tryCatch({
          df <-
            read_excel_to_dt(
              template_file[[idx]],
              sheet = Gnumber_idx,
              col_names = paste0("x", seq_len(48)),
              range = "A1:AV32"
            )
        }, error = function(e) {
          exception_data <- get_exception_data(5)
          stop(sprintf(exception_data$sprintf_text, e))
        })
        if (!(all(toupper(unlist(df)[!is.na(unlist(df))]) %in%
                  toupper(gDRutils::get_env_identifiers(
                    "untreated_tag"
                  ))))) {
          exception_data <- get_exception_data(18)
          stop(sprintf(
            exception_data$sprintf_text,
            template_file[[idx]],
            paste(gDRutils::get_env_identifiers("untreated_tag"), collapse = " or ")
          ))
        }
      } else {
        # normal case
        dump <- check_metadata_names(template_sheets[[idx]],
                                     df_name = template_filename[idx],
                                     df_type = "template_treatment")
      }
}

#' Load results from tsv
#'
#' This functions loads and checks the results file(s)
#'
#' @param results_file character, file path(s) to template(s)
#' @param headers list of headers identified in the manifest
#' @keywords load_files
#'
#' @return data.table with results data
#'
load_results_tsv <-
  function(results_file, headers) {

    # results_file is a string or a vector of strings
    results_filename <- basename(results_file)

    all_results <- read_in_result_files(results_file, results_filename, headers)

    cols_subset <- intersect(c(headers[["barcode"]], gDRutils::get_env_identifiers("well_position")),
                             names(all_results))

    if (dim(unique(all_results[, cols_subset, with = FALSE]))[1] !=
        dim(all_results[, cols_subset, with = FALSE])[1]) {
      futile.logger::flog.error("Multiple rows with the same Barcode and Well across all files")
    }

    return(all_results)
  }

#' Read in results files
#'
#' @param results_file  data.table, with datapaths and names of results file(s)
#' or character with file path of results file(s)
#' @param results_filename charvect with file names
#' @param headers list of headers identified in the result files
#' @keywords load_files
#'
#' @return data.table with results data
#'
#' @keywords internal
read_in_result_files <- function(results_file, results_filename, headers) {

    # read all files
    res_l <- lapply(seq_along(results_file), function(iF) {
      futile.logger::flog.info("Reading file %s", results_file[iF])
      tryCatch({
        df <-
        stats::na.omit(data.table::fread(
          results_file[iF], sep = "\t", header = TRUE, na.strings = c("", "NA")))
      }, error = function(e) {
        exception_data <- get_exception_data(21)
        stop(sprintf(exception_data$sprintf_text, results_file[[iF]]))
      })
      # skip_empty_rows flag needs to be TRUE even if it ends up not skipping empty rows
      if (NCOL(df) == 1) {
        tryCatch({
          # likely a csv file
          df <-
            stats::na.omit(data.table::fread(
              results_file[iF], header = TRUE, na.strings = c("", "NA")))
        }, error = function(e) {
          exception_data <- get_exception_data(21)
          stop(sprintf(exception_data$sprintf_text, results_file[[iF]]))
        })
      }
      for (coln in c(headers[["barcode"]],
                     gDRutils::get_env_identifiers("well_position"),
                     "ReadoutValue")) {
        if (!(coln %in% colnames(df))) {
          futile.logger::flog.error("%s needs to be a column of %s", coln, results_filename[iF])
        }
      }

      cols_subset <- intersect(c(headers[["barcode"]], gDRutils::get_env_identifiers("well_position")),
                               names(df))
      if (dim(unique(df[, cols_subset, with = FALSE]))[1] !=
          dim(df[, cols_subset, with = FALSE])[1]) {
        futile.logger::flog.error("Multiple rows with the same Barcode and Well in %s",
                                  results_filename[iF])
      }
      if (!("BackgroundValue" %in% colnames(df))) {
        df$BackgroundValue <- 0
        futile.logger::flog.info("File %s read; %d wells", results_filename[iF], NROW(df))
        futile.logger::flog.info("File done")
      }
      df
    })
    all_results <- do.call(rbind, res_l)
}

#' Load EnVision results from xlsx
#'
#' This functions loads and checks the results file(s)
#'
#' @param results_file character vector containing file path(s) to results file(s)
#' @param headers list of headers identified in the manifest
#' @keywords load_files
#'
#' @return data.table with results data
#'
load_results_EnVision <-
  function(results_file,
           headers = gDRutils::get_env_identifiers()) {
    checkmate::assert_character(results_file)

    # read all files and sheets
    results_sheets <- get_excel_sheet_names(results_file)
    all_results <- data.table::data.table()

    for (iF in seq_along(results_file)) {
      for (iS in results_sheets[[iF]]) {

        futile.logger::flog.info("Reading file %s, sheet %s", results_file[[iF]], iS)
        is_XLSX <- iS != 0L
        if (!is_XLSX) {
          fInfo <- read_EnVision_delim(results_file[[iF]])
          df <- fInfo$df
          isEdited <- fInfo$isEdited
        } else {
          isEdited <- TRUE
          df <- read_EnVision_xlsx(results_file[[iF]], iS)
        }

        barcode <- .envision_barcode_col(df, headers)
        barcode_col <- barcode$col
        # the export's own name for the barcode column, which the manifest may not use
        raw_headers <- headers
        raw_headers[["barcode"]] <- barcode$header

        if (isEdited) {
          # get the expected plate size
          plate_dim <- .get_plate_size(df)
          n_row <- plate_dim[1]
          n_col <- plate_dim[2]

          df <- enhance_raw_edited_EnVision_df(df, barcode_col, raw_headers)
          barcode_idx <- which(unlist(df[, barcode_col, with = FALSE])
                               %in% barcode$header)
          df_results <-
            get_df_from_raw_edited_EnVision_df(df,
                                               barcode_idx,
                                               barcode_col,
                                               n_row,
                                               n_col,
                                               results_file[[iF]],
                                               iS,
                                               headers)
          all_results <- rbind(all_results, df_results)
        } else {
          # proper original EnVision file
          header_barcode <- as.character(unlist(df[3, barcode_col, with = FALSE]))
          if (.is_missing_barcode(header_barcode)) {
            .note_import("plate_barcode_missing", file = basename(results_file[[iF]]),
                         plate = as.character(unlist(df[3, 1, with = FALSE])),
                         header = header_barcode, used = header_barcode)
          }
          df_results <- get_df_from_raw_unedited_EnVision_df(df, fInfo$n_row, fInfo$n_col, barcode_col)
          # named like the manifest's barcode column, as in the edited case
          names(df_results)[1] <- headers[["barcode"]][1]
          all_results <- rbind(all_results, df_results)
        }
      }
      futile.logger::flog.info("File done")
    }

    all_results
  }


# The column of the plate barcode in an EnVision export, and its header. The export
# calls it "Barcode" whatever the manifest calls its barcode column. Searching for any
# barcode identifier matched "Plate" in column 1 first, which holds the plate number,
# so "Barcode" is looked for first, as an exact cell value.
#' @keywords internal
.envision_barcode_col <- function(df, headers) {
  for (name in unique(c("Barcode", headers[["barcode"]]))) {
    hit <- which(vapply(df, function(col) any(trimws(as.character(col)) %in% name), logical(1)))
    if (length(hit) > 0L) return(list(col = hit[[1]], header = name))
  }
  list(col = grep(paste(headers[["barcode"]], collapse = "|"), df)[1], header = headers[["barcode"]])
}

#' Load results from EnVision_new (CSV and XLSX)
#'
#' This functions loads and checks the results file(s) from a new Envision instrument
#' in the CSV or XLSX format. Supports multiple plates in a single file or multiple
#' sheets in an Excel file by robustly checking the file structure.
#'
#' @param results_file character, file path(s) to result file(s)
#' @param headers list of headers identified in the manifest
#' @keywords load_files
#'
#' @return data.table with results data
#'
#' @keywords internal
load_results_EnVision_new <- function(results_file, headers = gDRutils::get_env_identifiers()) {

  checkmate::assert_character(results_file)
  checkmate::assert_list(headers, null.ok = TRUE)

  all_results <- data.table::data.table()

  for (iF in seq_along(results_file)) {
    current_file <- results_file[iF]
    is_excel <- grepl("\\.xlsx?$", current_file, ignore.case = TRUE)

    lines_list <- list()

    if (is_excel) {
      futile.logger::flog.info("Reading EnVision_new Excel file %s", current_file)
      sheets <- readxl::excel_sheets(current_file)

      for (sheet in sheets) {
        dt <- read_excel_to_dt(current_file, sheet = sheet, col_names = FALSE)
        dt_char <- dt[, lapply(.SD, function(x) {
          char_x <- as.character(x)
          char_x[is.na(char_x)] <- ""
          char_x
        })]
        lines_list[[sheet]] <- do.call(paste, c(dt_char, sep = ","))
      }
    } else {
      futile.logger::flog.info("Reading EnVision_new CSV file %s", current_file)
      lines_list[["csv"]] <- readLines(current_file, warn = FALSE)
    }

    for (sheet_name in names(lines_list)) {
      lines <- lines_list[[sheet_name]]

      if (is_excel) {
        futile.logger::flog.info("Processing sheet '%s' from %s", sheet_name, current_file)
      }

      clean_lines <- gsub("^\"|\"$", "", lines)
      clean_lines <- gsub("\"", "", clean_lines)

      data_header_idx <- grep("^[;, \t]*1[;, \t]+2[;, \t]+3", clean_lines)

      if (length(data_header_idx) == 0) {
        if (is_excel) {
          futile.logger::flog.warn("Could not find data matrix header in file: %s, sheet: '%s'. Skipping.",
                                   current_file, sheet_name)
          next
        } else {
          stop(sprintf("Could not find data matrix header (e.g., ';1;2;3...') in file: %s", current_file))
        }
      }

      for (idx in seq_along(data_header_idx)) {
        data_start_line <- data_header_idx[idx]

        if (data_start_line > 1 && grepl("Plate Map", clean_lines[data_start_line - 1], ignore.case = TRUE)) {
          futile.logger::flog.info("Skipping 'Plate Map' matrix at line %d in file '%s'", data_start_line, current_file)
          next
        }

        barcode <- NA
        search_limit <- max(1, data_start_line - 15)

        for (r in seq(data_start_line - 1, search_limit, by = -1)) {
          if (grepl("^Plate Barcode[;,]Loop", clean_lines[r], ignore.case = TRUE)) {
            barcode_line <- clean_lines[r + 1]
            barcode <- strsplit(barcode_line, ";|,")[[1]][1]
            break
          }
        }

        if (is.na(barcode) || barcode == "") {
          for (r in seq(data_start_line - 1, search_limit, by = -1)) {
            if (grepl("^Plate Barcode[;,]", clean_lines[r], ignore.case = TRUE)) {
              parts <- strsplit(clean_lines[r], ";|,")[[1]]
              vals <- parts[parts != "" & toupper(parts) != "PLATE BARCODE"]
              if (length(vals) > 0) {
                barcode <- vals[1]
                break
              }
            }
          }
        }

        if (is.na(barcode) || barcode == "") {
          futile.logger::flog.info("Skipping matrix at line %d in file '%s':
                                   no associated 'Plate Barcode' found within 15 lines.",
                                   data_start_line, current_file)
          next
        }

        n_rows <- 0
        for (r in (data_start_line + 1):length(clean_lines)) {
          if (grepl("^[A-Za-z]+[;,]", clean_lines[r])) {
            n_rows <- n_rows + 1
          } else {
            break
          }
        }

        if (n_rows == 0) n_rows <- 16

        data_lines <- lines[data_start_line:(data_start_line + n_rows)]

        tryCatch({
          raw_data <- data.table::fread(
            text = data_lines,
            header = TRUE,
            colClasses = "character",
            blank.lines.skip = FALSE
          )
        }, error = function(e) {
          exception_data <- get_exception_data(21)
          stop(sprintf(exception_data$sprintf_text, current_file))
        })

        data.table::setnames(raw_data, old = names(raw_data)[1], new = "WellRow")
        raw_data <- raw_data[, lapply(.SD, as.character)]

        melted_data <- data.table::melt(
          raw_data,
          id.vars = "WellRow",
          variable.name = "WellColumn",
          value.name = "ReadoutValue"
        )

        melted_data[, WellColumn := gsub("^\"|\"$", "", WellColumn)]
        invalid_cols <- !grepl("^[0-9]+$", melted_data$WellColumn)
        melted_data <- melted_data[!invalid_cols]

        melted_data[, WellColumn := as.integer(WellColumn)]

        melted_data[, (headers[["barcode"]]) := barcode]
        melted_data[, BackgroundValue := 0]

        melted_data[, ReadoutValue := trimws(ReadoutValue)]

        is_empty_or_na <- is.na(melted_data$ReadoutValue) |
          melted_data$ReadoutValue == "" |
          toupper(melted_data$ReadoutValue) %in% c("NA", "NAN", "INF", "-INF")

        num_regex <- "^[-+]?([0-9]+(\\.[0-9]*)?|\\.[0-9]+)([eE][-+]?[0-9]+)?$"
        valid_num_idx <- grepl(num_regex, melted_data$ReadoutValue)

        invalid_idx <- !valid_num_idx & !is_empty_or_na

        if (any(invalid_idx)) {
          futile.logger::flog.warn("Non-numeric readout values found and coerced to NA in plate %s of %s",
                                   barcode, current_file)
          melted_data[invalid_idx, ReadoutValue := NA_character_]
        }

        melted_data[is_empty_or_na, ReadoutValue := NA_character_]
        melted_data[, ReadoutValue := as.numeric(ReadoutValue)]

        futile.logger::flog.info("Plate %s read; %d wells", barcode, NROW(melted_data))

        all_results <- rbind(all_results, melted_data)
      }
    }
  }

  std_cols <- c(headers[["barcode"]], "WellRow", "WellColumn", "ReadoutValue", "BackgroundValue")
  data.table::setcolorder(all_results, intersect(std_cols, names(all_results)))

  return(unique(all_results))
}


#' Read in single xlsx data from EnVision
#'
#' @param results_file character, file path(s) to results file(s)
#' @param results_sheet results sheet names
#' @keywords load_files
#'
#' @return data.table with results data
#'
#' @keywords internal
read_EnVision_xlsx <- function(results_file, results_sheet) {

  # expect an Excel spreadsheet
  exception_data <- get_exception_data(22)
  if (length(results_sheet) > 1) {
    # if multiple sheets, assume 1 plate per sheet
    tryCatch({
      df <-
        read_excel_to_dt(
          results_file,
          sheet = results_sheet,
          col_names = paste0("x", seq_len(48)),
          range = "A1:AV32"
        )
    }, error = function(e) {
      stop(sprintf(exception_data$sprintf_text, results_file, results_sheet))
    })
  } else {
    tryCatch({
      df <- read_excel_to_dt(results_file,
                             sheet = results_sheet,
                             col_names = FALSE)
    }, error = function(e) {
      stop(sprintf(exception_data$sprintf_text, results_file, results_sheet))
    })
    colnames(df) <-
      col_names <- paste0("x", seq_len(NCOL(df)))
  }
  # Find rows with data and drop empty columns
  colsRange <-
    grep("Plate information", unlist(df[, 1]))[1] + 10
  colsToKeep <- which(colSums(is.na(df[seq_len(colsRange), ])) != colsRange)
  df <-
    df[, colsToKeep, with = FALSE]
}

#' get Excel sheets names for a charvec of files
#' for non-Excel files return 0
#'
#' @param fls charvec with file pathsa
#' @keywords load_files
#'
#' @return list with one element per file with
#' sheet names or 0 (for non-Excel file)
#'
#' @keywords internal
get_excel_sheet_names <- function(fls) {

  # results_file is a string or a vector of strings
  # test if the result files are .tsv or .xls(x) files
  isExcel <- vapply(fls, function(x) {
    return(tools::file_ext(x) == "xlsx")
  },
  logical(1))

  # read sheets in files; warning if more than one sheet (unexpected but can be handled)
  e_sheets <- vector("list", length(fls))
  e_sheets[!isExcel] <- 0
  e_sheets[isExcel] <-
    lapply(fls[isExcel], readxl::excel_sheets)
  if (any(lapply(e_sheets, length) > 1)) {
    futile.logger::flog.warn("Multiple sheets in result file: %s",
                             fls[lapply(e_sheets, length) > 1])
  }
  e_sheets
}

#' Get final results (as a data.table)
#' from raw edited EnVision data.table
#'
#' @param df raw data.table
#' @param barcode_idx numeric vector with barcode indices
#' @param barcode_col column number for barcode data
#' @param n_row number of rows
#' @param n_col number of columns
#' @param fname file name
#' @param sheet_name name of the Excel sheet
#' @param headers list with the headersa
#' @keywords load_files
#'
#' @return data.table derived from EnVision data
#'
get_df_from_raw_edited_EnVision_df <-
  function(df, barcode_idx, barcode_col, n_row, n_col, fname, sheet_name, headers) {

    res_l <- lapply(barcode_idx, function(iB) {
      # two type of format depending on where Background information is placed

      if (any(unlist(df[iB + (seq_len(4)), 1]) %in% "Background information")) {
        ref_bckgrd <- which(unlist(df[iB + (seq_len(4)), 1]) %in% "Background information")
        readout_offset <- 1 + ref_bckgrd
        stopifnot(as.character(df[iB + ref_bckgrd, 4]) %in% "Signal")
        BackgroundValue <- as.numeric(df[iB + ref_bckgrd + 1, 4])
      } else {
        # export without background, case with: " Exported with EnVision Workstation version 1.13.3009.1409 "
        ref_bckgrd <- 0
        readout_offset <- 1
        BackgroundValue <- 0
      }
      # check the structure of file is ok
      .check_file_structure(df, fname, sheet_name, readout_offset, n_row, n_col, iB, barcode_col)

      header_barcode <- as.character(df[iB + 1, barcode_col, with = FALSE])
      Barcode <- header_barcode
      if (is.na(Barcode) && ref_bckgrd > 0) {
        bg_row <- iB + ref_bckgrd + 1
        Barcode <- as.character(df[bg_row, barcode_col, with = FALSE])
      }
      if (.is_missing_barcode(header_barcode)) {
        .note_import("plate_barcode_missing", file = basename(fname),
                     plate = as.character(df[iB + 1, 1, with = FALSE]),
                     header = header_barcode, used = Barcode)
      }
      if (is.na(Barcode)) return(NULL)
      readout <- as.matrix(df[iB + ref_bckgrd + seq_len(n_row) + 1,
                              seq_len(n_col), with = FALSE])
      stopifnot(dim(readout) == c(n_row, n_col))

      # check that the plate size is consistent and contains values
      if (any(is.na(readout))) {
        exception_data <- get_exception_data(23)
        stop(sprintf(
          exception_data$sprintf_text,
          basename(fname),
          sheet_name,
          as.character(df[iB + 1, barcode_col, with = FALSE])
        ))
      }

      df_results <- data.table::data.table(
        Barcode = Barcode,
        WellRow = LETTERS[seq_len(n_row)],
        WellColumn = as.vector(t(matrix(seq_len(n_col), n_col, n_row))),
        ReadoutValue = as.numeric(as.vector(readout)),
        BackgroundValue = BackgroundValue
      )
      names(df_results)[1] <- headers[["barcode"]][1]
      futile.logger::flog.info("Plate %s read; %d wells",
                               as.character(df[iB + 1, barcode_col, with = FALSE]),
                               dim(df_results)[1])
      df_results
    })
    data.table::rbindlist(res_l)
  }

#' Enhance raw edited EnVision data.table
#'
#' @param df raw data.table
#' @param barcode_col column number for barcode data
#' @param headers list with the headersa
#' @keywords load_files
#'
#' @return data.table derived from EnVision data
#'
#' @keywords internal
enhance_raw_edited_EnVision_df <- function(df, barcode_col, headers) {

  # not empty rows; before discarding the rows: move ''Background information'' in the next row

  bckd_info_idx <- which(unlist(df[, 1]) %in% "Background information")
  if (length(bckd_info_idx) > 0) {
    df[bckd_info_idx + 1, 1] <- df[bckd_info_idx, 1]
    df[bckd_info_idx, 1] <- ""
  }

  # get the expected plate size
  plate_dim <- .get_plate_size(df)
  n_row <- plate_dim[1]
  n_col <- plate_dim[2]

  # manually add full rows
  plate_rows <- which(do.call(paste, df[, c(2, 3)]) %in% "Repeat Barcode") - 1
  spacer_rows <- grep("[[:alpha:]]", unlist(df[, 1]))
  standardized_bckd_info <-
    if (length(bckd_info_idx) == 0) {
      0
    } else {
      bckd_info_idx
    }
  actual_plate_rows <- pmax(plate_rows, standardized_bckd_info)
  data_rows <- unlist(lapply(actual_plate_rows,
                             function(x) {
                               (x + 4):(x + 4 + n_row - 1)}))
  # find full numeric rows
  df <- .fill_empty_wells(df, plate_rows, data_rows, n_row, n_col)

  # need to do some heuristic to find where the data is
  df_to_check <- df[, -6:-1]
  full_rows <- Reduce(union, lapply(df, function(x) grep("^\\d+$", x)))
  Barcode_idx <- which(unlist(df[, barcode_col, with = FALSE])
                       %in% headers[["barcode"]])
  additional_rows <- c(Barcode_idx, bckd_info_idx + 1)
  full_rows_index <-
    unique(sort(c(
      additional_rows,
      additional_rows + 1,
      setdiff(full_rows, spacer_rows))))

  # don't consider the first columns as these may be metadata
  # if big gap, delete what is at the bottom (Protocol information)
  gaps <- min(max(data_rows), NROW(df))
  df <- df[full_rows_index[full_rows_index <= gaps], ]

  # add empty column to complete plate (assume left column is #1)
  if (NCOL(df) < n_col) df[, (NCOL(df) + 1):n_col] <- NA
  df
}

#' Get final results (as a data.table)
#' from raw unedited EnVision data.table
#'
#' @param df raw data.table
#' @param barcode_col column number for barcode data
#' @param n_row number of rows
#' @param n_col number of columns
#' @keywords load_files
#'
#' @return data.table derived from EnVision data
#'
get_df_from_raw_unedited_EnVision_df <-
  function(df, n_row, n_col, barcode_col) {

    # proper original EnVision file
    Barcode <- df[3, barcode_col, with = FALSE]
    selected_cols <- seq_len(n_col)
    readout <-
      as.matrix(df[4 + seq_len(n_row), selected_cols, with = FALSE])

    if (any(df[, 1] %in% "Background information")) {
      ref_bckgrd <-
        which(df[, 1] %in% "Background information")
      BackgroundValue <-
        as.numeric(df[ref_bckgrd + 1, 4])
    } else {
      # export without background information
      BackgroundValue <- 0
    }

    df_results <- data.table::data.table(
      Barcode = unlist(Barcode),
      WellRow = LETTERS[seq_len(n_row)],
      WellColumn = as.vector(t(matrix(
        seq_len(n_col), n_col, n_row
      ))),
      ReadoutValue = as.numeric(as.vector(readout)),
      BackgroundValue = BackgroundValue
    )
    futile.logger::flog.info("Plate %s read; %d wells",
                             as.character(Barcode),
                             dim(df_results)[1])
    df_results
  }

#' Load tecan results from xlsx
#'
#' This functions loads and checks the results file
#'
#' @param results_file string, file path to a result file
#' @param headers list of headers identified in the manifest
#' @keywords load_files
#'
#' @return data.table derived from Tecan data
#'
load_results_Tecan <-
  function(results_file, headers = gDRutils::get_env_identifiers()) {
    # Assertions:
    checkmate::assert_string(results_file)
    # check the result files is a .xls(x) file
    isExcel <- tools::file_ext(results_file) == "xlsx"
    if (!isExcel) {
      futile.logger::flog.error("Results file for Tecan importer must be a 'xls(x)' file: %s",
                                results_file)
    }
    # read sheets in files; in the Tecan format each sheet is a plate
    results_sheets <- readxl::excel_sheets(results_file)
    if (length(results_sheets) < 1) {
      futile.logger::flog.error("No data sheet found in: %s",
                                results_file)
    }
    # # read all plates
    all_results <- read_in_results_Tecan(results_file, results_sheets, headers)
    return(all_results)
  }

#' read in Tecan data
#'
#' @param results_file string, file path to a result file
#' @param results_sheets template sheet names
#' @param headers list of headers identified in the manifest
#' @keywords load_files
#'
#' @return data.table derived from Tecan data
#'
#' @keywords internal
read_in_results_Tecan <- function(results_file, results_sheets, headers) {
  all_results <- data.table::data.table()
  for (iS in seq_along(results_sheets)) {
    futile.logger::flog.info("Reading file %s, sheet %s", results_file, results_sheets[[iS]])
    # read the content of each plate
    tryCatch({
      df <- read_excel_to_dt(results_file,
                             sheet = results_sheets[[iS]],
                             col_names = FALSE)
    }, error = function(e) {
      exception_data <- get_exception_data(22)
      stop(sprintf(exception_data$sprintf_text, results_file, iS))
    })

    # find the indicator ("<>") that identifies where plate readings are
    ind <- which(df == "<>", arr.ind = TRUE)
    dfm <- df[(ind[1]):NROW(df), ind[2]:NCOL(df), with = FALSE] # remove text above "<>"
    # remove text after data matrix ends, as identified by first na value
    ind <- which(is.na(dfm), arr.ind = TRUE)[1]
    dfm <- dfm[seq_len(ind) - 1, seq_len(NCOL(dfm)), with = FALSE]

    # rows and columns in data matrix with row and col names
    n_row <- NROW(dfm)
    n_col <- NCOL(dfm)
    readout <- dfm[2:n_row, 2:n_col, with = FALSE]
    # get well identifiers (numbers and letters) from layout
    WellRow <- as.character(t(dfm[2:n_row, 1]))
    WellColumn <- strtoi(as.character(dfm[1, 2:n_col]))
    # results data table for plate
    df_results <- data.table::data.table(
      Barcode = results_sheets[iS],
      WellRow = WellRow,
      WellColumn = as.vector(t(matrix(
        WellColumn, NCOL(readout), NROW(readout)
      ))),
      ReadoutValue = as.numeric(as.vector(as.matrix(readout))),
      BackgroundValue = 0 ## Tecan users report negligible background readings, usually background is not recorded
    )
    names(df_results)[1] <- headers[["barcode"]]
    all_results <- rbind(all_results, df_results)
  }
  all_results
}

.find_header <- function(header_dt, header_name, error_msg) {
  idx <- which(header_dt[[1]] %in% header_name)
  if (length(idx) == 0) {
    exception_data <- get_exception_data(37)
    stop(sprintf(exception_data$sprintf_text, error_msg))
  }
  idx
}

#' Load incucyte results from plain text
#'
#' This functions loads incucyte time-course cell count file
#'
#' @param results_file list of strings: file paths to result paths from individual plates
#' @param headers list of headers identified in the manifest
#' @keywords load_files
#'
#' @return data.table derived from Incucyte data
#'
load_results_Incucyte <-
  function(results_file,
           headers = gDRutils::get_env_identifiers()) {

    # identifiers
    bcode_name <- headers$barcode[1]
    bcode_names <- c(bcode_name, paste0(bcode_name, ":"))
    dur_name <- headers$duration

    # Use lapply instead of for loop for better performance and idiomatic R style
    all_data_list <- lapply(results_file, function(iP) {

      header_dt <- if (grepl(".xlsx$", iP)) {
        tryCatch({
          read_excel_to_dt(iP, n_max = 20)
        }, error = function(e) {
          exception_data <- get_exception_data(22)
          stop(sprintf(exception_data$sprintf_text, iP))
        })
      } else {
        tryCatch({
          data.table::fread(iP, nrows = 20, header = TRUE)
        }, error = function(e) {
          exception_data <- get_exception_data(21)
          stop(sprintf(exception_data$sprintf_text, iP))
        })
      }

      dstart_idx <- .find_header(header_dt, "Date Time", "missing 'Date Time' column")
      barcode_idx <- .find_header(header_dt, bcode_names, sprintf("missing '%s' column", bcode_name))
      barcode <- header_dt[barcode_idx, 2][[1]]

      dt_input <- if (grepl(".xlsx$", iP)) {
        read_excel_to_dt(iP, skip = dstart_idx)
      } else {
        data.table::fread(iP, skip = dstart_idx, header = TRUE)
      }

      dt_input <- data.table::melt(
        dt_input[, -1],
        id.vars = 1,
        variable.name = "Well",
        value.name = "ReadoutValue"
      )

      dt_input[[bcode_name]] <- barcode

      return(dt_input)
    })

    all_data <- data.table::rbindlist(all_data_list)

    all_data[, (dur_name) := as.numeric(Elapsed)]
    all_data[, ReadoutValue := as.numeric(ReadoutValue)]
    all_data <- all_data[!is.na(get(dur_name)) & !is.na(ReadoutValue)]

    well_rname <- headers$well_position[1]
    well_cname <- headers$well_position[2]
    all_data[[well_rname]] <- gsub("([A-Za-z]+).*", "\\1", all_data$Well)
    all_data[[well_cname]] <- gsub("[A-Za-z]+(.*)", "\\1", all_data$Well)

    # Cleanup intermediate columns
    cols_to_remove <- c("Well", "Elapsed")
    all_data[, (cols_to_remove) := NULL]

    return(all_data)
  }


#' check_metadata_names
#'
#' Check whether all metadata names are correct
#'
#' @param col_df a character with colnames of df
#' @param df_name a name of data.table ("" by default)
#' @param df_type a type of a data.table (NULL by default)
#' @keywords correction_exception
#'
#' @examples
#'  td <- get_test_data()
#'  m_file <- manifest_path(td)
#'  m_data <- read_excel_to_dt(m_file)
#'  result <- check_metadata_names(col_df = colnames(m_data))
#'
#' @return a charvec with corrected colnames of df
#'
#' @export
#'
check_metadata_names <-
  function(col_df,
           df_name = "",
           df_type = NULL) {
    # Assertions:
    checkmate::assert_character(col_df)
    checkmate::assert_character(df_name)
    checkmate::assert_character(df_type, null.ok = TRUE)

    check_metadata_req_col_names(col_df, df_name, df_type)
    corrected_names <- col_df
    corrected_names <- check_metadata_against_spaces(corrected_names, df_name)
    corrected_names <- check_metadata_field_names(corrected_names, df_name)
    corrected_names <- check_metadata_headers(corrected_names, df_name)
    corrected_names
  }

#' Check metadata for required column names
#
#' @param col_df a charvec with corrected colnames of df
#' @param df_name a name of data.table ("" by default)
#' @param df_type a type of a data.table (NULL by default)
#' @keywords correction_exception
#'
#'
#' @return \code{NULL} invisibly.
#'
#' @keywords internal
check_metadata_req_col_names <- function(col_df, df_name, df_type) {
  # first check for required column names
  if (!is.null(df_type)) {
    if (df_type == "manifest") {
      expected_headers <- gDRutils::get_header("manifest")
    } else if (df_type == "template") {
      expected_headers <- gDRutils::get_env_identifiers("drug")
    } else if (df_type == "template_treatment") {
      expected_headers <-
        c(gDRutils::get_env_identifiers("drug"),
          "Concentration")
    }
    upperHeaders <- lapply(expected_headers, toupper)
    headersOK <-
      vapply(upperHeaders, function(x) {
        any(x %in% toupper(col_df))}, FUN.VALUE = logical(1))
    if (any(!headersOK)) {
      exception_data <- get_exception_data(24)
      stop(sprintf(
        exception_data$sprintf_text, df_type,
        toString(expected_headers[!(expected_headers %in% col_df)])))
    }
    if (df_type == "template_treatment") {
      .refuse_concentration_lookalikes(col_df, df_name)
      # assess if multiple drugs and proper pairing
      n_drug <- agrep(gDRutils::get_env_identifiers("drug"), col_df, ignore.case = TRUE)
      n_conc <- agrep("Concentration", col_df, ignore.case = TRUE)
      if (length(n_drug) != length(n_conc)) {
        exception_data <- get_exception_data(32)
        stop(sprintf(exception_data$sprintf_text, df_name))
      }
      if (length(n_drug) > 1) {
        trt_sheets <- c(
          paste0(
            gDRutils::get_env_identifiers("drug"), "_", 2:length(n_drug)),
          paste0("Concentration_", 2:length(n_conc))
        )
        if (!(all(toupper(trt_sheets) %in% toupper(col_df)))) {
          exception_data <- get_exception_data(25)
          stop(sprintf(
            exception_data$sprintf_text, df_name,
            toString(trt_sheets[!(toupper(trt_sheets) %in% toupper(col_df))])))
        }
      }
    }
  }

}

#' Check metadata field names
#
#' @param corrected_names a charvec with corrected colnames of df
#' @param df_name a name of data.table ("" by default)
#' @keywords correction_exception
#'
#' @return a charvec with corrected colnames of df
#'
#' @keywords internal
check_metadata_field_names <- function(corrected_names, df_name) {
  # check for wrong metadata field names (including dash, starting with number, ... )
  bad_names <-
    regexpr("\\W", corrected_names) > 0 |
    regexpr("\\d", corrected_names) == 1
  if (any(bad_names)) {
    exception_data <- get_exception_data(26)
    stop(sprintf(
      exception_data$sprintf_text,
      df_name,
      toString(corrected_names[bad_names])
    ))
  }
  corrected_names
}

#' Check metadata against spaces
#
#' @param corrected_names a charvec with corrected colnames of df
#' @param df_name a name of data.table ("" by default)
#' @keywords correction_exception
#'
#' @return a charvec with corrected colnames of df
#'
#' @keywords internal
check_metadata_against_spaces <- function(corrected_names, df_name) {
  # remove spaces and convert to WordUppercase
  names_spaces <- regexpr("\\s", corrected_names) > 0
  if (any(names_spaces)) {
    for (i in which(names_spaces)) {
      s <- strsplit(corrected_names[i], " ")[[1]]
      corrected_names[i] <-
        paste0(toupper(substring(s, 1, 1)),
               substring(s, 2),
               collapse = "")
    }
    futile.logger::flog.warn(
      "Metadata field names for %s cannot contain spaces --> corrected to: %s",
      df_name,
      toString(corrected_names[names_spaces])
    )
  }
  corrected_names
}

#' Check whether metadata headers are correct and make fixes if needed
#
#' @param corrected_names a charvec with corrected colnames of df
#' @param df_name a name of data.table ("" by default)
#' @keywords correction_exception
#'
#' @return a charvec with corrected colnames of df
#'
#' @keywords internal
check_metadata_headers <- function(corrected_names, df_name) {

  # common headers that are written in a specific way
  # throw warning if close match and correct upper/lower case for consistency
  controlled_headers <- gDRutils::get_header("controlled")
  for (i in seq_along(controlled_headers)) {
    grep_pattern <- paste0(controlled_headers[[i]], "$", collapse = "|")
    exact_match_grep <- grep(grep_pattern, corrected_names)

    # To avoid cases when grep compare 'PLATE' to 'temPLATE'
    case_match <- setdiff(grep(grep_pattern, corrected_names, ignore.case = TRUE),
                          exact_match_grep)
    if (isTRUE(length(exact_match_grep) == 1 ||
               corrected_names[case_match] %in% unlist(controlled_headers)))
      next

    if (length(case_match) > 0) {
      corrected_names[case_match] <- controlled_headers[[i]]
      futile.logger::flog.warn("Header %s in %s corrected to %s",
                               corrected_names[case_match],
                               df_name,
                               controlled_headers[[i]])
    }
  }

  # check for headers that are reserved for downstream analyses
  check_headers <-
    setdiff(
      gDRutils::get_header("reserved"),
      gDRutils::get_env_identifiers("well_position")
    )
  if (any(corrected_names %in% check_headers)) {
    exception_data <- get_exception_data(27)
    stop(sprintf(
      exception_data$sprintf_text,
      toString(intersect(check_headers, corrected_names)),
      df_name
    ))
  }
  corrected_names
}

#' Read EnVision delimited text files
#'
#' This function reads file from the EnVision Workstation
#'
#' @param file string to path of input file from EnVision scanner
#' @param nrows maximum number of file rows to be processed
#' @param seps potential field separators of the input file
#' @keywords load_files
#'
#' @return a list containing the data table, n_col, n_row, and if is edited
#'
#' @keywords internal
read_EnVision_delim <- function(file,
                         nrows = 10000,
                         seps = c(",", "\t")) {
  # Assertions:
  checkmate::assert_string(file)
  checkmate::assert_number(nrows)
  checkmate::assert_character(seps)

  results.list <- read_in_EnVision_file(file, nrows, seps)

  if (which(vapply(results.list, function(x) {
    grepl("Plate information", x[1])}, logical(1))) != 1) {
    # fails if not the right header
    exception_data <- get_exception_data(29)
    stop(sprintf(exception_data$sprintf_text, file))
  }
  # identify if original csv file or not (isEdited + n_row/n_col)
  ep <- get_EnVision_properties(results.list, basename(file))

  # pad the lines with NA if not full before creating the data.table
  results.list <- lapply(results.list, function(x) {
    if (length(x) < ep[["n_col"]]) {
      x <- c(x, array(NA, ep[["n_col"]] - length(x)))
    } else if (length(x) > ep[["n_col"]]) {
      x <- x[seq_len(ep[["n_col"]])]
    }
    x[x == "" & !is.na(x)] <- NA
    as.list(x)
  })

  df_ <- data.table::rbindlist(results.list)
  data.table::setnames(df_, paste0("x", seq_len(ep[["n_col"]])))

  return(list(df = df_, n_col = ep[["n_col"]], n_row = ep[["n_row"]], isEdited = ep[["isEdited"]]))
}

#' Read EnVision file
#'
#' This function reads file from the EnVision Workstation
#'
#' @param file  input file from EnVision
#' @param nrows maximum number of file rows to be processed
#' @param seps potential field separators of the input file
#' @keywords load_files
#'
#' @return list with one element per EnVisoin input file
#'
#' @keywords internal
read_in_EnVision_file <- function(file, nrows, seps) {

  con <- file(file)
  open(con)

  results.list <- list()
  current.line <- 1

  while (length(line <- readLines(con, n = 1, warn = FALSE)) > 0 && current.line < nrows) {
    cleaned.line <- gsub("=\"([^\"]*)\"", "\\1", line)
    results.list[[current.line]] <- cleaned.line
    current.line <- current.line + 1
  }
  close(con)

  # Try to identify the delimiter.
  n_sep <- colSums(vapply(seps, function(sep) {
    vapply(results.list[seq_len(10)], function(line) {
      length(unlist(strsplit(line, split = sep)))},
      integer(length = 1))
  }, integer(length = 10)))
  sep <- n_sep[n_sep == max(n_sep)]
  if (sep < 30) {
    exception_data <- get_exception_data(28)
    stop(sprintf(exception_data$sprintf_text, file))
  }
  sep <- names(sep)
    lapply(results.list, function(line) {
      unlist(strsplit(line, split = sep))})
}

#' Get properties of EnVision data
#'
#' This function return properties of EnVision data
#'
#' @param results.list  list with EnVision data
#' @param fname name of the input file
#' @keywords load_files
#'
#' @return list with EnVision propertiesa
#'
#' @keywords internal
get_EnVision_properties <- function(results.list, fname) {

  # has been open/saved in a spreadsheet software --> first line is padded with empty columns
  isEdited <- (length(results.list[[1]]) > 1) |
    !any(vapply(results.list, function(x) {
      grepl("EnVision Workstation", x[1])}, logical(1)))

  if (isEdited) {
    # Identify closest larger plate size; may be altered and miss columns.
    n_col <- max(vapply(results.list[5:10], length, integer(length = 1))) # Assume first row of data lies in rows 5:10
    n_col <- 1.5 * 2 ^ ceiling(log2((n_col - 1) / 1.5))
    n_row <- which(vapply(results.list, function(x) {
               grepl("Basic assay information", x[1]) | grepl("Plate information", x[1])},
             logical(1)))
    if (length(n_row) == 1 && n_row == 1) {
      # only the top line with "Plate information" was found
      n_row <- length(results.list) - 4
    } else {
      # scrap a few rows above "Basic assay information"
      n_row <- min(n_row[n_row > 1]) - 7
    }
    if (length(n_row) != 1 ||
        abs(log2(1.5 * n_row / n_col)) > 0.5) {
      exception_data <- get_exception_data(30)
      stop(sprintf(exception_data$sprintf_text, fname))
    }
    n_row <- n_col / 1.5
  } else {
    n_col <- max(vapply(results.list[5:10], length, integer(length = 1)))
    n_row <- sum(vapply(results.list[5:which(vapply(results.list, function(x) {
      grepl("Basic assay information", x[1])}, logical(1)))],
      length, integer(1)) == n_col)
    if (log2(1.5 * n_row / n_col) != 0) {
      exception_data <- get_exception_data(30)
      stop(sprintf(exception_data$sprintf_text, fname))
    }
  }
  list(n_col = n_col, n_row = n_row, isEdited = isEdited)
}

#' Get plate size
#'
#' @details
#' All plate sizes assume 1.5x nrows = ncolumns.
#' @keywords internal
#'
#' @return charvec with plate dims
#'
.get_plate_size <- function(df) {
  n_col <- 1.5 * 2 ^ ceiling(log2((NCOL(df) - 2) / 1.5))
  n_row <- n_col / 1.5
  c(n_row, n_col)
}


#' Check the structure of raw data
#' @keywords internal
#'
#' @return \code{NULL} invisibly.
.check_file_structure <- function(df,
                                  filename,
                                  sheet_name,
                                  readout_offset,
                                  n_row,
                                  n_col,
                                  bcode_idx,
                                  bcode_col) {

  # check the structure of file is ok
  check_values <-
    as.matrix(df[bcode_idx + readout_offset + c(0, 1, n_row, n_row + 1),
                 n_col, with = FALSE])
  if (is.na(check_values[2])) {
    exception_data <- get_exception_data(31)
    stop(
      sprintf(
        exception_data$sprintf_text,
        filename,
        sheet_name,
        as.character(df[bcode_idx + 1, bcode_col])
      )
    )
  }
}


#' Correct plates with not fully filled readout values
#' @keywords internal
#'
#' @return data.table with corrected plates data
#'
.fill_empty_wells <- function(df, plate_rows, data_rows, exp_row, exp_col, numeric_regex = "^\\d+$") {
  all_rows <- Reduce(intersect, lapply(df, function(x) grep(numeric_regex, x)))
  if (NCOL(df) < exp_col) {
    new_cols <- exp_col - NCOL(df)
    df <- cbind(df, matrix("", ncol = new_cols))
    df[data_rows, rev(names(df))[seq_len(new_cols)]] <- NA
  }
  if (length(all_rows) / exp_row != length(plate_rows)) {
    fill_rows <- intersect(which(apply(df, 1, function(x) all(is.na(x)))), data_rows)
    n_filled <- length(fill_rows) * NCOL(df)
    df[fill_rows, ] <- "0"

    #fill up data_rows
    n_filled <- n_filled + sum(is.na(df[data_rows, ]))
    df[data_rows, ] <- lapply(df[data_rows, ], function(x) ifelse(is.na(x), "0", x))
    .note_import("cells_filled", n = n_filled)
  }
  df
}


#' Standardize untreated values to ignore cases
#' @keywords internal
#'
#' @return data.table with standardized untreated values
#'
.standardize_untreated_values <- function(df) {
  untreated_tags <- gDRutils::get_env_identifiers("untreated_tag")

  # values written differently from the first untreated tag (e.g. "dmso" for "DMSO")
  n_changed <- sum(vapply(df, function(x) {
    x <- as.character(x)
    sum(toupper(x) %in% toupper(untreated_tags) & x != untreated_tags[[1]], na.rm = TRUE)
  }, numeric(1)))
  if (n_changed > 0L) .note_import("untreated_standardized", n = n_changed)

  data.table::as.data.table(lapply(df, function(x) {
    if (is.factor(x)) x <- as.character(x)
    x[toupper(x) %in% toupper(untreated_tags)] <- untreated_tags[[1]]
    return(x)
    }))
}
