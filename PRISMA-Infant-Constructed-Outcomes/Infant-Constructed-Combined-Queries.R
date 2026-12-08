# Combine infant query workbooks by site ----
# install.packages(c("openxlsx2", "xml2", "zip")) # Run once if needed
library(openxlsx2)
if (!requireNamespace("xml2", quietly = TRUE) ||
    !requireNamespace("zip", quietly = TRUE)) {
  stop('Install the required packages: install.packages(c("xml2", "zip"))')
}

# Set the input folder ----
args <- commandArgs(trailingOnly = TRUE)
query_dir <- if (length(args)) {
  args[1]
} else if (exists("path_to_save_queries")) {
  path_to_save_queries
} else if (exists("path_to_queries")) {
  path_to_queries
} else {
  "~/Analysis/Infant-Constructed-Variables/queries/2026-09-18"
}
query_dir <- normalizePath(query_dir, mustWork = TRUE)
output_dir <- file.path(query_dir, "Combined_by_site")
query_date <- basename(query_dir)
overwrite <- TRUE # Replace previously consolidated site workbooks

sites <- c("Ghana", "India-CMC", "India-SAS", "Kenya", "Pakistan", "Zambia")
query_types <- c("Inf date of dth before dob", "Infant Anthropometry",
                 "Infant Mortality", "EBF Queries", "Birth Outcome Adjudication")

# Optional: specify actual tab names if they cannot be recognized automatically
# Example: adjudication_site_map <- c("Sheet 1" = "Ghana", "Sheet 2" = "Kenya")
adjudication_site_map <- setNames(character(0), character(0))
# Example: mortality_sheet_map <- c("Query 1" = "Inf date of dth before dob")
mortality_sheet_map <- setNames(character(0), character(0))

# Identify sites and query types ----
normalize <- function(x) {
  trimws(gsub("[^a-z0-9]+", " ", tolower(x)))
}

find_site <- function(x) {
  x <- normalize(x)
  patterns <- c("ghana", "(india ?)?cmc", "(india ?)?sas", "kenya", "pakistan", "zambia")
  hits <- sites[vapply(patterns, function(p) {
    grepl(paste0("(^| )", p, "($| )"), x)
  }, logical(1))]
  if (length(hits) == 1L) hits else NA_character_
}

is_death_before_dob <- function(x) {
  x <- normalize(x)
  grepl("death|dth|dod", x) && grepl("birth|dob", x)
}

find_query_type <- function(x) {
  x <- normalize(x)
  if (grepl("birth outcome adjudication", x)) return("Birth Outcome Adjudication")
  if (is_death_before_dob(x)) return("Inf date of dth before dob")
  if (grepl("anthro", x)) return("Infant Anthropometry")
  if (grepl("feeding|\\bebf\\b", x)) return("EBF Queries")
  if (grepl("mortality", x)) return("Infant Mortality")
  NA_character_
}

# The original date-first mortality files contain the death-before-DOB queries.
# The new MNH24 case-review exports use Infant_Mortality_Queries_<date>_<site>.
mortality_type <- function(file, sheet) {
  if (sheet %in% names(mortality_sheet_map)) return(unname(mortality_sheet_map[sheet]))
  if (is_death_before_dob(sheet) ||
      grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}[-_]infant[-_]mortality[-_]queries",
            basename(file), ignore.case = TRUE)) {
    return("Inf date of dth before dob")
  }
  "Infant Mortality"
}

# Never copy an all-site summary sheet into a single-site workbook.
is_aggregate_tab <- function(sheet) {
  x <- normalize(sheet)
  grepl("^(all|combined|overall)( |$)|^summary$", x)
}

# Recognize the previous all-site mortality export, which has no site suffix.
is_legacy_mortality_workbook <- function(file) {
  grepl("^infant_mortality_queries_[0-9]{4}-[0-9]{2}-[0-9]{2}\\.xlsx$",
        basename(file), ignore.case = TRUE)
}

# Move EBF and anthropometry dropdown options into the query sheet ----
lookup_types <- c("Infant Anthropometry", "EBF Queries")
lookup_lengths <- c("Infant Anthropometry" = 6L, "EBF Queries" = 5L)

query_source_sheets <- function(wb, type, file) {
  sheets <- unname(wb_get_sheet_names(wb))
  visible <- sheets[wb_get_sheet_visibility(wb) == "visible"]
  if (!type %in% lookup_types) return(visible)
  
  expected <- if (type == "EBF Queries") "Infant_Feeding_Queries" else "Infant_Anthro_Queries"
  query <- visible[normalize(visible) == normalize(expected)]
  if (length(query) != 1L) {
    stop("Expected ", expected, " in ", basename(file))
  }
  query
}

excel_column <- function(index) {
  index <- as.integer(index)
  if (is.na(index) || index < 1L || index > 16384L) stop("Invalid Excel column")
  result <- ""
  while (index > 0L) {
    index <- index - 1L
    result <- paste0(LETTERS[index %% 26L + 1L], result)
    index <- index %/% 26L
  }
  result
}

# Read all original cells, including hidden columns, without changing their values.
read_cells <- function(book, sheet, dims = NULL, skip_empty = TRUE) {
  args <- list(file = book, sheet = sheet, col_names = FALSE,
               skip_empty_rows = skip_empty, skip_empty_cols = skip_empty,
               skip_hidden_rows = FALSE, skip_hidden_cols = FALSE,
               convert = FALSE)
  if (!is.null(dims)) args$dims <- dims
  unname(as.matrix(do.call(wb_to_df, args)))
}

# Add a hidden, local lookup column to a cloned EBF or anthropometry query.
add_local_dropdown <- function(wb, source_book, source_sheet, output_sheet, type) {
  if (!"Dropdown_Options" %in% unname(wb_get_sheet_names(source_book))) {
    # Also accept future exports that already use a same-sheet lookup column.
    return(list(wb = wb, helper = NULL))
  }
  
  n_options <- unname(lookup_lengths[type])
  options <- as.character(read_cells(
    source_book, "Dropdown_Options",
    dims = paste0("A1:A", n_options), skip_empty = FALSE
  ))
  if (length(options) != n_options || anyNA(options) || any(!nzchar(options))) {
    stop("Missing original dropdown options for ", output_sheet)
  }
  
  source_cells <- read_cells(source_book, source_sheet, skip_empty = FALSE)
  original_cols <- ncol(source_cells)
  original_rows <- nrow(source_cells)
  if (!original_cols || !original_rows) stop("Empty original worksheet: ", output_sheet)
  
  final_col <- which(normalize(source_cells[1, ]) == "final determination")
  if (length(final_col) != 1L) stop("Cannot locate Final Determination in ", output_sheet)
  
  # Leave one blank column after the original query data.
  helper_col <- original_cols + 2L
  helper_letter <- excel_column(helper_col)
  helper_dims <- paste0(helper_letter, "1:", helper_letter, n_options)
  local_formula <- paste0("$", helper_letter, "$1:$", helper_letter, "$", n_options)
  
  wb <- wb_add_data(wb, sheet = output_sheet, x = data.frame(option = options),
                    start_col = helper_col, start_row = 1L,
                    col_names = FALSE, row_names = FALSE)
  wb <- wb_set_col_widths(wb, sheet = output_sheet, cols = helper_col,
                          widths = 40, hidden = TRUE)
  
  final_letter <- excel_column(final_col)
  helper <- list(
    options = options, col = helper_col, dims = helper_dims,
    formula = local_formula, original_dims = paste0("A1:", excel_column(original_cols),
                                                    original_rows),
    final_range = if (original_rows > 1L) {
      paste0(final_letter, "2:", final_letter, original_rows)
    } else NULL
  )
  list(wb = wb, helper = helper)
}

# Restore validation as standard Excel rules, rather than relying on cloned
# x14 extension rules. All dropdown formulas point to a range on their own sheet.
xlsx_package <- function(dir) {
  workbook_path <- file.path(dir, "xl", "workbook.xml")
  workbook <- xml2::read_xml(workbook_path)
  relationships <- xml2::read_xml(file.path(dir, "xl", "_rels", "workbook.xml.rels"))
  nodes <- xml2::xml_find_all(workbook, "//*[local-name()='sheets']/*[local-name()='sheet']")
  names <- xml2::xml_attr(nodes, "name")
  rel_ids <- xml2::xml_attr(
    nodes, "r:id",
    ns = c(r = "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
  )
  rel_nodes <- xml2::xml_find_all(relationships, "//*[local-name()='Relationship']")
  targets <- xml2::xml_attr(rel_nodes, "Target")
  target <- targets[match(rel_ids, xml2::xml_attr(rel_nodes, "Id"))]
  if (anyNA(target)) stop("Could not resolve worksheet XML paths.")
  paths <- vapply(target, function(x) {
    if (startsWith(x, "/")) file.path(dir, substring(x, 2)) else file.path(dir, "xl", x)
  }, character(1))
  list(workbook = workbook, workbook_path = workbook_path,
       paths = setNames(paths, names))
}

rename_formula_references <- function(x, mapping) {
  for (old in names(mapping)) {
    new <- unname(mapping[old])
    if (identical(old, new)) next
    old_quoted <- paste0("'", gsub("'", "''", old, fixed = TRUE), "'!")
    new_quoted <- paste0("'", gsub("'", "''", new, fixed = TRUE), "'!")
    x <- gsub(old_quoted, new_quoted, x, fixed = TRUE)
    
    # Also update a valid unquoted sheet reference, e.g. Sheet1!$A$1.
    if (grepl("^[A-Za-z0-9_.]+$", old)) {
      old_pattern <- gsub(".", "[.]", old, fixed = TRUE)
      x <- gsub(paste0("(?<![A-Za-z0-9_.'])", old_pattern, "!"),
                new_quoted, x, perl = TRUE)
    }
  }
  x
}

validation_signature <- function(doc, mapping = character(0)) {
  rules <- xml2::xml_find_all(doc, "//*[local-name()='dataValidation']")
  vapply(rules, function(rule) {
    range <- xml2::xml_attr(rule, "sqref")
    if (is.na(range)) {
      range <- paste(xml2::xml_text(xml2::xml_find_all(rule, ".//*[local-name()='sqref']")),
                     collapse = " ")
    }
    formulas <- vapply(c("formula1", "formula2"), function(tag) {
      value <- paste(xml2::xml_text(xml2::xml_find_all(
        rule, paste0(".//*[local-name()='", tag, "']")
      )), collapse = " ")
      sub("^=", "", trimws(rename_formula_references(value, mapping)))
    }, character(1))
    paste(xml2::xml_attr(rule, "type"), trimws(range), paste(formulas, collapse = "|"), sep = "|")
  }, character(1), USE.NAMES = FALSE)
}

hidden_columns <- function(doc) {
  nodes <- xml2::xml_find_all(doc,
                              "//*[local-name()='cols']/*[local-name()='col' and (@hidden='1' or @hidden='true')]"
  )
  if (!length(nodes)) return(integer(0))
  sort(unique(unlist(lapply(nodes, function(node) {
    seq.int(as.integer(xml2::xml_attr(node, "min")),
            as.integer(xml2::xml_attr(node, "max")))
  }))))
}

# Openxlsx writes list validations as x14 extension rules. Converting those to
# standard dataValidation rules avoids reliance on extension cloning support.
get_rule_range <- function(rule) {
  value <- xml2::xml_attr(rule, "sqref")
  if (is.na(value)) {
    value <- paste(xml2::xml_text(xml2::xml_find_all(
      rule, ".//*[local-name()='sqref']"
    )), collapse = " ")
  }
  trimws(value)
}

get_rule_formula <- function(rule, tag) {
  nodes <- xml2::xml_find_all(rule, paste0(".//*[local-name()='", tag, "']"))
  if (!length(nodes)) return("")
  sub("^=", "", trimws(paste(xml2::xml_text(nodes), collapse = " ")))
}

record_validation_rules <- function(source_doc, mapping, helper, label) {
  rules <- xml2::xml_find_all(source_doc, "//*[local-name()='dataValidation']")
  permitted_attrs <- c("type", "operator", "allowBlank", "showDropDown",
                       "showInputMessage", "showErrorMessage", "errorStyle",
                       "errorTitle", "error", "promptTitle", "prompt", "imeMode")
  records <- list()
  local_rule_found <- FALSE
  
  for (rule in rules) {
    attrs <- xml2::xml_attrs(rule)
    attrs <- attrs[names(attrs) %in% permitted_attrs]
    attrs["sqref"] <- get_rule_range(rule)
    if (!nzchar(attrs["sqref"])) stop("Invalid validation range: ", label)
    formula1 <- rename_formula_references(get_rule_formula(rule, "formula1"), mapping)
    formula2 <- rename_formula_references(get_rule_formula(rule, "formula2"), mapping)
    
    if (!is.null(helper) && identical(unname(attrs["type"]), "list") &&
        grepl("Dropdown_Options", formula1, fixed = TRUE)) {
      formula1 <- helper$formula
      attrs["showDropDown"] <- "0" # Show the dropdown arrow
      local_rule_found <- TRUE
    }
    if (identical(unname(attrs["type"]), "list") &&
        grepl("Dropdown_Options", formula1, fixed = TRUE)) {
      stop("A dropdown still references the removed lookup sheet: ", label)
    }
    
    records[[length(records) + 1L]] <- list(attrs = attrs, f1 = formula1, f2 = formula2)
  }
  
  # If the original query workbook has no usable validation, recreate the
  # Final Determination rule from its header and original data row count.
  if (!is.null(helper) && !local_rule_found && !is.null(helper$final_range)) {
    records[[length(records) + 1L]] <- list(
      attrs = c(type = "list", allowBlank = "1", showDropDown = "0",
                showInputMessage = "1", showErrorMessage = "1",
                sqref = helper$final_range),
      f1 = helper$formula, f2 = ""
    )
  }
  records
}

write_standard_validations <- function(output_doc, records) {
  root <- xml2::xml_root(output_doc)
  standard_xpath <- "/*[local-name()='worksheet']/*[local-name()='dataValidations']"
  extension_xpath <- "//*[local-name()='ext']/*[local-name()='dataValidations']"
  
  # Remove stale or duplicate rules from the cloned output sheet.
  xml2::xml_remove(xml2::xml_find_all(output_doc, standard_xpath))
  for (node in xml2::xml_find_all(output_doc, extension_xpath)) {
    parent <- xml2::xml_parent(node)
    xml2::xml_remove(node)
    if (!length(xml2::xml_children(parent))) xml2::xml_remove(parent)
  }
  if (!length(records)) return(invisible(NULL))
  
  ns <- "http://schemas.openxmlformats.org/spreadsheetml/2006/main"
  block <- xml2::read_xml(paste0('<dataValidations xmlns="', ns, '"/>'))
  xml2::xml_set_attr(block, "count", as.character(length(records)))
  for (record in records) {
    rule <- xml2::xml_add_child(block, xml2::read_xml(
      paste0('<dataValidation xmlns="', ns, '"/>')
    ))
    for (attr in names(record$attrs)) {
      xml2::xml_set_attr(rule, attr, unname(record$attrs[attr]))
    }
    for (i in seq_len(2L)) {
      value <- record[[paste0("f", i)]]
      if (nzchar(value)) {
        tag <- paste0("formula", i)
        formula <- xml2::xml_add_child(rule, xml2::read_xml(
          paste0("<", tag, ' xmlns="', ns, '"/>')
        ))
        xml2::xml_set_text(formula, value)
      }
    }
  }
  
  # Insert the block in the correct OOXML worksheet element order.
  later <- c("hyperlinks", "printOptions", "pageMargins", "pageSetup",
             "headerFooter", "rowBreaks", "colBreaks", "customProperties",
             "cellWatches", "ignoredErrors", "smartTags", "drawing",
             "legacyDrawing", "legacyDrawingHF", "picture", "oleObjects",
             "controls", "webPublishItems", "tableParts", "extLst")
  children <- xml2::xml_children(root)
  after <- which(xml2::xml_name(children) %in% later)
  if (length(after)) {
    xml2::xml_add_sibling(children[[after[1]]], xml2::xml_root(block), .where = "before")
  } else {
    xml2::xml_add_child(root, xml2::xml_root(block))
  }
}

restore_validations <- function(combined_file, rows, helpers) {
  out_dir <- tempfile("combined_xlsx_")
  dir.create(out_dir)
  source_dirs <- character(0)
  on.exit(unlink(c(out_dir, source_dirs), recursive = TRUE), add = TRUE)
  utils::unzip(combined_file, exdir = out_dir)
  dst <- xlsx_package(out_dir)
  
  original_packages <- list()
  for (file in unique(rows$file)) {
    src_dir <- tempfile("source_xlsx_")
    dir.create(src_dir)
    source_dirs <- c(source_dirs, src_dir)
    utils::unzip(file, exdir = src_dir)
    original_packages[[file]] <- xlsx_package(src_dir)
  }
  
  for (i in seq_len(nrow(rows))) {
    file <- rows$file[i]
    old <- rows$source_sheet[i]
    new <- rows$output_sheet[i]
    label <- paste(rows$site[i], new, sep = " / ")
    source_doc <- xml2::read_xml(original_packages[[file]]$paths[[old]])
    output_doc <- xml2::read_xml(dst$paths[[new]])
    helper <- helpers[[new]]
    
    records <- record_validation_rules(source_doc, setNames(new, old), helper, label)
    write_standard_validations(output_doc, records)
    
    expected <- vapply(records, function(record) {
      paste(record$attrs["type"], record$attrs["sqref"],
            paste(record$f1, record$f2, sep = "|"), sep = "|")
    }, character(1), USE.NAMES = FALSE)
    if (!identical(sort(expected), sort(validation_signature(output_doc)))) {
      stop("Validation verification failed: ", label)
    }
    if (!all(hidden_columns(source_doc) %in% hidden_columns(output_doc))) {
      stop("An original hidden lookup column was lost: ", label)
    }
    if (!is.null(helper) && !helper$col %in% hidden_columns(output_doc)) {
      stop("The new same-sheet lookup column is not hidden: ", label)
    }
    xml2::write_xml(output_doc, dst$paths[[new]])
  }
  
  # Repackage only the output; original workbooks remain untouched.
  repacked <- tempfile(fileext = ".xlsx")
  on.exit(unlink(repacked), add = TRUE)
  # Preserve Excel's full internal folder structure. zipr() defaults to
  # cherry-pick mode, which flattens individually supplied file paths.
  archive_files <- list.files(out_dir, recursive = TRUE, all.files = TRUE,
                              include.dirs = FALSE, no.. = TRUE)
  zip::zip(zipfile = repacked,
           files = archive_files,
           root = out_dir,
           mode = "mirror",
           include_directories = FALSE)
  
  # An XLSX is a ZIP package with these parts at their exact relative paths.
  archive_entries <- zip::zip_list(repacked)$filename
  required_parts <- c("[Content_Types].xml", "_rels/.rels",
                      "xl/workbook.xml", "xl/_rels/workbook.xml.rels")
  if (!all(required_parts %in% archive_entries) ||
      anyDuplicated(archive_entries) ||
      !setequal(archive_files, archive_entries)) {
    stop("Invalid reconstructed XLSX package: required internal paths are missing.")
  }
  if (!file.copy(repacked, combined_file, overwrite = TRUE)) {
    stop("Could not save the standard data-validation rules.")
  }
}

# Create a manifest of source worksheets ----
files <- list.files(query_dir, pattern = "\\.xlsx$", full.names = TRUE,
                    ignore.case = TRUE)
files <- files[!startsWith(basename(files), "~$")]
file_types <- vapply(basename(files), find_query_type, character(1))
files <- files[!is.na(file_types)]
file_types <- file_types[!is.na(file_types)]
if (!length(files)) stop("No matching infant query files found in: ", query_dir)

source_books <- setNames(vector("list", length(files)), files)
manifest <- list()

for (i in seq_along(files)) {
  file <- files[i]
  type <- file_types[i]
  
  # Use only the newer separate site-specific mortality files.
  if (is_legacy_mortality_workbook(file)) {
    warning("Skipping previous all-site mortality workbook: ", basename(file))
    next
  }
  
  file_site <- find_site(basename(file))
  source_books[[file]] <- wb_load(file)
  sheets <- query_source_sheets(source_books[[file]], type, file)
  
  for (sheet in sheets) {
    if (type == "Birth Outcome Adjudication") {
      # Copy only the corresponding site tab, never the all-site summary.
      if (is_aggregate_tab(sheet) && is.na(find_site(sheet)) &&
          !sheet %in% names(adjudication_site_map)) {
        message("Skipped aggregate adjudication tab: ", sheet)
        next
      }
      sheet_site <- if (sheet %in% names(adjudication_site_map)) {
        unname(adjudication_site_map[sheet])
      } else find_site(sheet)
      
      if (!is.na(file_site) && !is.na(sheet_site) && file_site != sheet_site) {
        stop("Filename and worksheet indicate different sites: ", basename(file), " / ", sheet)
      }
      site <- if (!is.na(sheet_site)) sheet_site else file_site
    } else {
      sheet_site <- find_site(sheet)
      if (!is.na(file_site) && !is.na(sheet_site) && file_site != sheet_site) {
        stop("Filename and worksheet indicate different sites: ", basename(file), " / ", sheet)
      }
      site <- file_site
    }
    
    if (is.na(site) || !site %in% sites) {
      stop("Cannot safely assign a site: ", basename(file), " / ", sheet,
           ". Check the site name or adjudication_site_map before continuing.")
    }
    
    tab <- if (type == "Infant Mortality") mortality_type(file, sheet) else type
    if (!tab %in% query_types) stop("Invalid query type: ", tab)
    
    manifest[[length(manifest) + 1L]] <- data.frame(
      site = site, query_type = tab, file = file, source_sheet = sheet,
      stringsAsFactors = FALSE
    )
  }
}

manifest <- do.call(rbind, manifest)
if (is.null(manifest) || !nrow(manifest)) stop("No worksheets found.")
manifest <- manifest[order(match(manifest$site, sites),
                           match(manifest$query_type, query_types)), ]

# Preserve multiple sheets of the same query type with numbered suffixes
manifest$output_sheet <- ave(manifest$query_type,
                             manifest$site, manifest$query_type,
                             FUN = function(x) {
                               if (length(x) == 1L) return(x)
                               c(x[1], paste0(substr(x[-1], 1, 27), " ", seq.int(2, length(x))))
                             })
print(data.frame(
  site = manifest$site,
  source_file = basename(manifest$file),
  source_sheet = manifest$source_sheet,
  output_sheet = manifest$output_sheet
), row.names = FALSE)

# Combine and save workbooks by site ----
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
output_files <- file.path(output_dir, paste0(sites, "_Infant_Queries_", query_date, ".xlsx"))
if (!overwrite && any(file.exists(output_files))) {
  stop("Output file(s) already exist. Set overwrite <- TRUE if you intend to replace them.")
}

for (site in sites) {
  rows <- manifest[manifest$site == site, ]
  if (!nrow(rows)) {
    message("No queries found for ", site, "; skipped.")
    next
  }
  
  # Clone the query worksheets (without exposing any hidden lookup tabs).
  wb <- wb_workbook()
  for (i in seq_len(nrow(rows))) {
    wb <- wb_clone_worksheet(
      wb,
      old = rows$source_sheet[i],
      new = rows$output_sheet[i],
      from = source_books[[rows$file[i]]]
    )
  }
  
  # Transfer the original EBF and anthropometry choices to each query sheet.
  helpers <- list()
  for (i in which(rows$query_type %in% lookup_types)) {
    result <- add_local_dropdown(
      wb, source_books[[rows$file[i]]], rows$source_sheet[i],
      rows$output_sheet[i], rows$query_type[i]
    )
    wb <- result$wb
    if (!is.null(result$helper)) helpers[[rows$output_sheet[i]]] <- result$helper
  }
  
  output_file <- file.path(output_dir, paste0(site, "_Infant_Queries_", query_date, ".xlsx"))
  staged_file <- tempfile(pattern = paste0(site, "_"), fileext = ".xlsx")
  wb_save(wb, staged_file, overwrite = TRUE)
  
  # Rebuild validation rules with the correct same-sheet cell ranges.
  restore_validations(staged_file, rows, helpers)
  
  # Verify the saved query sheets and hidden local lookup columns.
  saved_wb <- wb_load(staged_file)
  saved_sheets <- unname(wb_get_sheet_names(saved_wb))
  if (!identical(saved_sheets, unname(rows$output_sheet))) {
    stop("Worksheet verification failed for ", site)
  }
  
  for (i in seq_len(nrow(rows))) {
    new <- rows$output_sheet[i]
    helper <- helpers[[new]]
    source_values <- read_cells(source_books[[rows$file[i]]], rows$source_sheet[i])
    output_values <- read_cells(saved_wb, new,
                                dims = if (is.null(helper)) NULL else helper$original_dims)
    
    if (!identical(source_values, output_values)) {
      stop("Original query worksheet values changed: ", site, " / ", new)
    }
    
    if (!is.null(helper)) {
      saved_choices <- as.character(read_cells(saved_wb, new, dims = helper$dims,
                                               skip_empty = FALSE))
      if (!identical(helper$options, saved_choices)) {
        stop("Dropdown options changed: ", site, " / ", new)
      }
    }
  }
  if (!file.copy(staged_file, output_file, overwrite = overwrite)) {
    stop("Could not save ", output_file)
  }
  unlink(staged_file)
  
  message("Created: ", basename(output_file), " (", nrow(rows), " sheets)")
}

message("Done. Check the combined workbooks in: ", output_dir)
# Review the printed manifest and site contents before sending any workbook.
