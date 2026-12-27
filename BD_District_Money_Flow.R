# Bangladesh district flow mapping | standalone R project | 2026-12-21
# Open the .Rproj file, then run: source("BD_District_Money_Flow.R", encoding="UTF-8")
# Mapping Excel: Phone, District. One district per phone; Bengali names supported.
# Optional incoming Excel: Phone, Amount_BDT; one incoming principal event per row.
# Optional transaction fields: Transaction_ID, Transaction_Type, Direction.
# The included 64-district map works offline after package installation.

bd_flow_project_dir <- local({
  paths <- vapply(sys.frames(), function(x) {
    if (is.character(x$ofile) && length(x$ofile) == 1L) x$ofile else ""
  }, character(1))
  candidates <- unique(c(rev(dirname(paths[nzchar(paths)])), getwd()))
  good <- candidates[file.exists(file.path(candidates, "data", "district_reference.csv"))]
  if (length(good)) normalizePath(good[[1L]], winslash = "/") else getwd()
})

bd_install_packages <- function() {
  if (getRversion() < "4.1.0") stop("Please install R 4.1 or later.")
  packages <- c("readxl", "dplyr", "ggplot2", "ggrepel", "openxlsx", "stringi", "plotly", "htmlwidgets")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    message("Installing missing packages: ", paste(missing, collapse = ", "))
    options(timeout = max(300, getOption("timeout")))
    if (.Platform$OS.type == "windows") {
      install.packages(missing, repos = "https://cloud.r-project.org", type = "binary")
    } else {
      install.packages(missing, repos = "https://cloud.r-project.org")
    }
  }
  failed <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(failed)) stop("Package installation failed: ", paste(failed, collapse = ", "))
  if (packageVersion("ggplot2") < "3.4.0") {
    stop("Please update ggplot2: install.packages('ggplot2')")
  }
  invisible(packages)
}

bd_digits <- function(x) chartr("০১২৩৪৫৬৭৮৯", "0123456789", as.character(x))

bd_key <- function(x) {
  z <- stringi::stri_trans_toupper(stringi::stri_trans_nfc(bd_digits(x)))
  z <- stringi::stri_replace_all_regex(z, "[\\p{Z}\\p{P}\\p{Cf}\\s]+", "")
  z[is.na(z)] <- ""
  z
}

bd_phone <- function(x) {
  z <- trimws(bd_digits(x))
  z <- sub("^'", "", z)
  z <- gsub("[[:space:]()+-]", "", z)
  hit <- !is.na(z) & grepl("^008801[3-9][0-9]{8}$", z)
  z[hit] <- substring(z[hit], 5L)
  hit <- !is.na(z) & grepl("^8801[3-9][0-9]{8}$", z)
  z[hit] <- substring(z[hit], 3L)
  hit <- !is.na(z) & grepl("^1[3-9][0-9]{8}$", z)
  z[hit] <- paste0("0", z[hit])
  valid <- !is.na(z) & grepl("^01[3-9][0-9]{8}$", z)
  z[!valid] <- NA_character_
  z
}

bd_amount <- function(x) {
  z <- trimws(bd_digits(x))
  z <- gsub("BDT|TK\\.?|৳|,|[[:space:]]", "", z, ignore.case = TRUE)
  z <- sub("^\\((.*)\\)$", "-\\1", z)
  good <- !is.na(z) & grepl("^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?$", z)
  out <- rep(NA_real_, length(z))
  out[good] <- suppressWarnings(as.numeric(z[good]))
  out
}

bd_reason <- function(x, condition, reason) {
  at <- which(!is.na(condition) & condition)
  x[at] <- ifelse(nzchar(x[at]), paste(x[at], reason, sep = "; "), reason)
  x
}

bd_choose <- function(choices, title) {
  if (!interactive()) stop(title, ": supply this choice as a function argument.")
  pick <- utils::menu(choices, title = title)
  if (pick == 0L) stop("Selection cancelled.")
  choices[[pick]]
}

bd_file <- function(path, title) {
  if (is.null(path)) {
    if (!interactive()) stop("Supply a file path: ", title)
    message(title)
    path <- file.choose()
  }
  if (length(path) != 1L || !file.exists(path)) stop("Input file not found.")
  if (!tolower(tools::file_ext(path)) %in% c("xlsx", "xls", "xlsm")) {
    stop("Please select an Excel file (.xlsx, .xls, or .xlsm).")
  }
  normalizePath(path, winslash = "/")
}

bd_read_excel <- function(path, sheets = NULL, allow_all = FALSE) {
  available <- readxl::excel_sheets(path)
  if (is.null(sheets)) {
    if (length(available) == 1L) sheets <- available else {
      choices <- if (allow_all) c("ALL worksheets (identical columns)", available) else available
      pick <- bd_choose(choices, paste("Choose sheet(s) in", basename(path)))
      sheets <- if (identical(pick, "ALL worksheets (identical columns)")) available else pick
    }
  }
  if (!length(sheets) || any(!sheets %in% available)) stop("Selected worksheet not found.")
  items <- lapply(sheets, function(sheet) {
    d <- as.data.frame(readxl::read_excel(path, sheet = sheet, col_types = "text",
      trim_ws = TRUE, .name_repair = "unique"), stringsAsFactors = FALSE)
    if (!ncol(d)) stop("No header found in sheet ", sheet, ". Put column names in row 1.")
    d$.source_file <- rep(basename(path), nrow(d))
    d$.source_sheet <- rep(sheet, nrow(d))
    d$.source_row <- seq_len(nrow(d)) + 1L
    input_cols <- setdiff(names(d), c(".source_file", ".source_sheet", ".source_row"))
    populated <- Reduce(`|`, lapply(d[input_cols], function(z) {
      !is.na(z) & nzchar(trimws(z))
    }), init = rep(FALSE, nrow(d)))
    d[populated, , drop = FALSE]
  })
  headers <- lapply(items, names)
  if (length(headers) > 1L && !all(vapply(headers, identical, logical(1), headers[[1L]]))) {
    stop("The selected sheets have different columns. Select one data sheet per run.")
  }
  dplyr::bind_rows(items)
}

bd_column <- function(data, aliases, label, required = TRUE) {
  columns <- setdiff(names(data), c(".source_file", ".source_sheet", ".source_row"))
  hit <- columns[bd_key(columns) %in% bd_key(aliases)]
  if (length(hit) == 1L) return(hit)
  if (!length(hit) && !required) return(NULL)
  bd_choose(if (length(hit)) hit else columns, paste("Select column:", label))
}

bd_reference <- function(project_dir) {
  path <- file.path(project_dir, "data", "district_reference.csv")
  if (!file.exists(path)) stop("Map data not found. Extract the WHOLE project ZIP and open its .Rproj file.")
  d <- read.csv(path, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, check.names = FALSE)
  required <- c("district_en", "district_bn", "aliases", "longitude", "latitude", "boundary_name")
  if (!all(required %in% names(d)) || nrow(d) != 64L || anyDuplicated(d$district_en) ||
      any(!is.finite(d$longitude) | !is.finite(d$latitude))) stop("Invalid district reference data.")
  d
}

bd_district <- function(x, reference) {
  district_key <- function(z) sub("(DISTRICT|ZILA|জেলা)$", "", bd_key(z), perl = TRUE)
  lookup <- dplyr::bind_rows(lapply(seq_len(nrow(reference)), function(i) {
    names <- c(reference$district_en[i], reference$district_bn[i], reference$boundary_name[i],
      strsplit(ifelse(is.na(reference$aliases[i]), "", reference$aliases[i]), "|", fixed = TRUE)[[1L]])
    data.frame(key = district_key(names), district_en = reference$district_en[i], stringsAsFactors = FALSE)
  }))
  lookup <- unique(lookup[nzchar(lookup$key), , drop = FALSE])
  if (anyDuplicated(lookup$key)) stop("Conflicting district aliases in the project reference.")
  lookup$district_en[match(district_key(x), lookup$key)]
}

bd_prepare_mapping <- function(data, reference) {
  phone_col <- bd_column(data, c("Phone", "Mobile", "Mobile Number", "Mobile No", "Phone Number",
    "Sender", "Counterparty_Code", "মোবাইল নং", "মোবাইল নম্বর", "ফোন নম্বর"), "Phone / mobile number")
  district_col <- bd_column(data, c("District", "Sender District", "জেলা", "জেলার নাম"), "District")
  out <- data.frame(Phone_Raw = data[[phone_col]], District_Raw = data[[district_col]],
    Phone = bd_phone(data[[phone_col]]), District = bd_district(data[[district_col]], reference),
    Source_File = data$.source_file, Source_Sheet = data$.source_sheet,
    Source_Row = data$.source_row, Review_Reason = rep("", nrow(data)), stringsAsFactors = FALSE)
  out$Review_Reason <- bd_reason(out$Review_Reason, is.na(out$Phone), "Missing/invalid Bangladesh mobile number")
  out$Review_Reason <- bd_reason(out$Review_Reason, is.na(out$District), "Missing/unrecognised district")
  keys <- ifelse(is.na(out$District), paste0("UNRESOLVED:", bd_key(out$District_Raw)), out$District)
  groups <- split(keys[!is.na(out$Phone)], out$Phone[!is.na(out$Phone)])
  conflicts <- names(groups)[vapply(groups, function(z) length(unique(z)) > 1L, logical(1))]
  out$Review_Reason <- bd_reason(out$Review_Reason, out$Phone %in% conflicts,
    "Conflicting districts for the same phone; all its mappings excluded")
  valid <- unique(out[!nzchar(out$Review_Reason), c("Phone", "District"), drop = FALSE])
  list(valid = valid, review = out[nzchar(out$Review_Reason), , drop = FALSE], all = out,
       identical_duplicate_rows_collapsed = sum(!nzchar(out$Review_Reason)) - nrow(valid))
}

bd_prepare_transactions <- function(data, mapping) {
  if (all(c("SENDER", "RECEIVER") %in% bd_key(names(data))) &&
      !any(bd_key(names(data)) %in% bd_key(c("Direction", "Flow Direction", "লেনদেনের দিক")))) {
    stop("This looks like a raw sender/receiver statement. Use an incoming-only Phone/Amount_BDT export for one receiving account.")
  }
  phone_col <- bd_column(data, c("Phone", "Mobile", "Mobile Number", "Mobile No", "Phone Number",
    "Counterparty_Code", "Counterparty Identifier", "মোবাইল নং", "মোবাইল নম্বর", "ফোন নম্বর"), "Sending mobile number")
  amount_col <- bd_column(data, c("Amount_BDT", "Amount", "Incoming Amount", "টাকার পরিমাণ",
    "টাকার পরিমান", "টাকার পরিমাণ (BDT)", "টাকার পরিমান (BDT)"), "Incoming principal amount in BDT")
  id_col <- bd_column(data, c("Transaction_ID", "Transaction ID", "TrxID", "Txn ID"), "Transaction ID", FALSE)
  type_col <- bd_column(data, c("Transaction_Type", "Transaction Type", "লেনদেনের ধরন"), "Transaction type", FALSE)
  direction_col <- bd_column(data, c("Direction", "Flow Direction", "লেনদেনের দিক"), "Direction", FALSE)
  optional <- function(col) if (is.null(col)) rep(NA_character_, nrow(data)) else as.character(data[[col]])
  out <- data.frame(Phone_Raw = data[[phone_col]], Phone = bd_phone(data[[phone_col]]),
    Amount_Raw = data[[amount_col]], Amount_BDT = bd_amount(data[[amount_col]]),
    Transaction_ID = optional(id_col), Transaction_Type = optional(type_col),
    Direction = optional(direction_col), Source_File = data$.source_file,
    Source_Sheet = data$.source_sheet, Source_Row = data$.source_row,
    Review_Reason = rep("", nrow(data)), stringsAsFactors = FALSE)
  out$District <- mapping$District[match(out$Phone, mapping$Phone)]
  out$Review_Reason <- bd_reason(out$Review_Reason, is.na(out$Phone), "Missing/invalid mobile number")
  out$Review_Reason <- bd_reason(out$Review_Reason, !is.finite(out$Amount_BDT), "Unreadable/non-finite BDT amount")
  out$Review_Reason <- bd_reason(out$Review_Reason, is.finite(out$Amount_BDT) & out$Amount_BDT <= 0,
    "Non-positive amount; review separately")
  kind <- ifelse(is.na(out$Transaction_Type), "", toupper(out$Transaction_Type))
  reversal <- grepl("REVERS|REFUND|CANCEL|VOID|CHARGEBACK", kind)
  auxiliary <- reversal | grepl("COMMISSION|COMMISION|\\b(FEES?|CHARGES?|VAT|TAX)\\b", kind, perl = TRUE)
  out$Review_Reason <- bd_reason(out$Review_Reason, auxiliary, "Commission/fee/tax/refund/reversal entry")
  if (!is.null(direction_col)) {
    is_incoming <- bd_key(out$Direction) %in% bd_key(c("Incoming", "In", "Credit", "CR", "ইনকামিং"))
    out$Review_Reason <- bd_reason(out$Review_Reason, !is_incoming, "Direction is not explicitly Incoming/Credit")
  }
  ids <- toupper(trimws(ifelse(is.na(out$Transaction_ID), "", out$Transaction_ID)))
  principal_ids <- ids[!auxiliary & nzchar(ids)]
  duplicate_ids <- unique(principal_ids[duplicated(principal_ids)])
  reversed_ids <- unique(ids[reversal & nzchar(ids)])
  out$Review_Reason <- bd_reason(out$Review_Reason, !auxiliary & ids %in% duplicate_ids,
    "Ambiguous repeated principal transaction ID; all occurrences excluded")
  out$Review_Reason <- bd_reason(out$Review_Reason, !auxiliary & nzchar(ids) & ids %in% reversed_ids,
    "Principal transaction ID linked to refund/reversal")
  out$Eligible_Before_Mapping <- !nzchar(out$Review_Reason)
  out$Review_Reason <- bd_reason(out$Review_Reason, is.na(out$District), "No unambiguous phone-to-district mapping")
  out$Included <- !nzchar(out$Review_Reason)
  list(valid = out[out$Included, , drop = FALSE], review = out[!out$Included, , drop = FALSE], all = out)
}

bd_summarise <- function(reference, mapping, transactions = NULL) {
  if (is.null(transactions)) {
    active <- mapping |>
      dplyr::group_by(District) |>
      dplyr::summarise(Distinct_Phones = dplyr::n_distinct(Phone), .groups = "drop")
    active$Transactions <- NA_integer_
    active$Amount_BDT <- NA_real_
  } else {
    active <- transactions |>
      dplyr::group_by(District) |>
      dplyr::summarise(Distinct_Phones = dplyr::n_distinct(Phone),
        Transactions = dplyr::n(), Amount_BDT = sum(Amount_BDT), .groups = "drop")
  }
  result <- dplyr::left_join(reference[, c("district_en", "district_bn")], active,
    by = c("district_en" = "District"))
  result$Distinct_Phones[is.na(result$Distinct_Phones)] <- 0L
  if (!is.null(transactions)) {
    result$Transactions[is.na(result$Transactions)] <- 0L
    result$Amount_BDT[is.na(result$Amount_BDT)] <- 0
  }
  names(result)[1:2] <- c("District", "District_Bangla")
  result
}

bd_save_tables <- function(tables, folder) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  for (name in names(tables)) {
    write.csv(tables[[name]], file.path(folder, paste0(name, ".csv")), row.names = FALSE,
      na = "", fileEncoding = "UTF-8")
  }
  if (any(vapply(tables, nrow, integer(1)) > 1048575L)) {
    message("A table exceeds Excel's row limit; complete CSV tables were saved.")
    return(invisible(NULL))
  }
  wb <- openxlsx::createWorkbook()
  for (name in names(tables)) {
    d <- as.data.frame(tables[[name]], stringsAsFactors = FALSE)
    openxlsx::addWorksheet(wb, name)
    openxlsx::writeData(wb, name, d, withFilter = nrow(d) > 0,
      headerStyle = openxlsx::createStyle(textDecoration = "bold", fgFill = "#E7ECEF"))
    openxlsx::freezePane(wb, name, firstRow = TRUE)
    if (ncol(d)) openxlsx::setColWidths(wb, name, cols = seq_len(ncol(d)), widths = 24)
    id_cols <- which(grepl("Phone|Transaction_ID", names(d)))
    if (length(id_cols) && nrow(d)) openxlsx::addStyle(wb, name,
      openxlsx::createStyle(numFmt = "@"), rows = seq_len(nrow(d)) + 1L,
      cols = id_cols, gridExpand = TRUE, stack = TRUE)
    money_cols <- which(names(d) == "Amount_BDT")
    if (length(money_cols) && nrow(d)) openxlsx::addStyle(wb, name,
      openxlsx::createStyle(numFmt = "#,##0.00"), rows = seq_len(nrow(d)) + 1L,
      cols = money_cols, gridExpand = TRUE, stack = TRUE)
  }
  path <- file.path(folder, "District_Flow_Summary.xlsx")
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

bd_short <- function(x) {
  vapply(x, function(z) {
    if (!is.finite(z)) return("")
    if (abs(z) >= 1e6) paste0(format(round(z / 1e6, 2), trim = TRUE), "m")
    else if (abs(z) >= 1e3) paste0(format(round(z / 1e3, 1), trim = TRUE), "k")
    else format(round(z, 2), trim = TRUE, big.mark = ",", scientific = FALSE)
  }, character(1))
}

bd_make_plot <- function(summary, reference, polygons, receiving_district, mode,
                         review_rows = 0L, case_label = "", unmapped_bdt = 0) {
  project_xy <- function(d) {
    # Local equirectangular display centred on Bangladesh, in approximate km.
    d$x <- (d$longitude - 90) * cos(24 * pi / 180) * 111.32
    d$y <- (d$latitude - 24) * 111.32
    d
  }
  anchors <- project_xy(reference)
  metric <- if (mode == "money") "Amount_BDT" else "Distinct_Phones"
  stats <- summary
  stats$Metric <- stats[[metric]]
  polygons <- project_xy(dplyr::left_join(polygons,
    stats[, c("District", "Metric")], by = c("district_en" = "District")))
  polygons$Display_Value <- ifelse(polygons$Metric > 0, polygons$Metric, NA_real_)
  origins <- dplyr::left_join(anchors, stats[, c("District", "Metric")],
    by = c("district_en" = "District"))
  origins <- origins[origins$Metric > 0, , drop = FALSE]
  target <- anchors[anchors$district_en == receiving_district, , drop = FALSE]
  arrows <- origins[origins$district_en != receiving_district, , drop = FALSE]
  if (nrow(arrows)) {
    distance <- sqrt((arrows$x - target$x)^2 + (arrows$y - target$y)^2)
    end_fraction <- pmin(8 / distance, 0.25)
    arrows$xend <- target$x + (arrows$x - target$x) * end_fraction
    arrows$yend <- target$y + (arrows$y - target$y) * end_fraction
    arrows <- arrows[order(arrows$Metric), , drop = FALSE]
  }
  labels <- origins[origins$district_en != receiving_district, , drop = FALSE]
  labels$Label <- if (nrow(labels)) paste0(labels$district_en, "\n",
    if (mode == "money") "BDT " else "Phones: ", bd_short(labels$Metric)) else character()
  target_metric <- stats$Metric[match(receiving_district, stats$District)]
  target$Metric <- target_metric
  target$Label <- paste0(receiving_district, "\nRECEIVER",
    if (target_metric > 0) paste0(" | local ", if (mode == "money") "BDT " else "phones: ", bd_short(target_metric)) else "")
  labels <- dplyr::bind_rows(labels, target)
  legend <- if (mode == "money") "Mapped inflow (BDT)" else "Mapped phone numbers"
  total <- sum(stats$Metric)
  headline <- if (mode == "money") "Incoming money by recorded sender district" else "Recorded districts of mapped phone numbers"
  subtitle <- paste0("Receiver: ", receiving_district, "   |   ",
    if (mode == "money") "Mapped incoming: BDT " else "Distinct mapped phones: ",
    format(total, big.mark = ",", scientific = FALSE, trim = TRUE),
    "   |   Origin districts: ", nrow(origins))
  if (mode == "money") subtitle <- paste0(subtitle, "   |   Incoming records: ", sum(summary$Transactions))
  caption <- paste0(
    if (mode == "phones") "Lines show reference-file connections; no transaction amounts were supplied.\n" else "Arrow width and district shading follow mapped incoming BDT.\n",
    "Districts follow your reference file; routes are schematic. Receiver location is selected by you.\n",
    if (mode == "money") paste0("Eligible incoming without a mapped district: BDT ",
      format(unmapped_bdt, big.mark = ",", scientific = FALSE, trim = TRUE), " (excluded from map).\n") else "",
    "Review rows: ", review_rows, "; see exported tables. Local receiver-district records remain in the summary.\n",
    "Boundaries: Bangladesh Bureau of Statistics / OCHA, via geoBoundaries (2020 reference); CC BY 3.0 IGO.")
  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(data = polygons,
      ggplot2::aes(x, y, group = polygon_id, subgroup = ring_id, fill = Display_Value),
      rule = "evenodd", colour = "white", linewidth = 0.2) +
    ggplot2::scale_fill_gradient(low = "#CBE7E2", high = "#007C83", na.value = "#EDF0F2",
      labels = bd_short, name = legend) +
    ggplot2::coord_equal(clip = "off") +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.title = ggplot2::element_text(face = "bold", colour = "#173449", size = 19),
      plot.subtitle = ggplot2::element_text(colour = "#526A78", size = 11),
      plot.caption = ggplot2::element_text(hjust = 0, colour = "#526A78", size = 8.5, lineheight = 1.25),
      legend.position = "right", plot.margin = ggplot2::margin(18, 28, 18, 24)) +
    ggplot2::labs(title = paste0(if (nzchar(case_label)) paste0(case_label, "\n") else "", headline),
      subtitle = subtitle, caption = caption)
  if (nrow(arrows)) p <- p +
    ggplot2::geom_curve(data = arrows,
      ggplot2::aes(x, y, xend = xend, yend = yend, linewidth = Metric),
      curvature = 0.12, colour = "#214F67", alpha = 0.60,
      arrow = grid::arrow(length = grid::unit(0.10, "inches"), type = "closed"),
      show.legend = FALSE) + ggplot2::scale_linewidth_continuous(range = c(0.45, 2.5))
  if (nrow(origins)) p <- p + ggplot2::geom_point(data = origins,
    ggplot2::aes(x, y), shape = 21, size = 2.6, fill = "#087F85", colour = "white", stroke = 0.6)
  p + ggplot2::geom_point(data = target, ggplot2::aes(x, y), shape = 23,
      size = 5.2, fill = "#EDB549", colour = "#173449", stroke = 1) +
    ggrepel::geom_label_repel(data = labels, ggplot2::aes(x, y, label = Label),
      seed = 2026, max.overlaps = Inf, max.time = 2, max.iter = 20000,
      min.segment.length = 0, box.padding = 0.35, point.padding = 0.30,
      size = 3, colour = "#173449", fill = "white", label.size = 0.15,
      segment.colour = "#8B9CA5", segment.size = 0.3)
}

run_bd_district_flow <- function(mapping_file = NULL, transaction_file = NULL,
  receiving_district = NULL, mode = NULL, mapping_sheet = NULL,
  transaction_sheets = NULL, output_parent = NULL,
  project_dir = bd_flow_project_dir, show_plot = interactive(), case_label = "") {

  bd_install_packages()
  reference <- bd_reference(project_dir)
  mapping_file <- bd_file(mapping_file, "Select the Phone-District Excel file.")
  directory <- bd_prepare_mapping(bd_read_excel(mapping_file, mapping_sheet), reference)
  if (is.null(mode)) mode <- if (!is.null(transaction_file)) "money" else {
    pick <- bd_choose(c("Money flow: choose a second incoming-transactions Excel file",
      "Phone counts only: use the two-column reference file"), "Choose map mode")
    if (startsWith(pick, "Money")) "money" else "phones"
  }
  mode <- match.arg(mode, c("money", "phones"))
  if (is.null(receiving_district)) {
    pick <- bd_choose(paste(reference$district_en, reference$district_bn, sep = " | "),
      "Choose the receiving wallet/account's district")
    receiving_district <- reference$district_en[match(pick,
      paste(reference$district_en, reference$district_bn, sep = " | "))]
  } else receiving_district <- bd_district(receiving_district, reference)
  if (length(receiving_district) != 1L || is.na(receiving_district)) stop("Receiving district was not recognised.")
  if (is.null(output_parent)) output_parent <- dirname(mapping_file)
  if (!dir.exists(output_parent)) stop("Output parent folder does not exist.")
  folder <- tempfile(paste0("BD_District_Flow_", format(Sys.time(), "%Y%m%d_%H%M%S"), "_"), tmpdir = output_parent)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  if (!nrow(directory$valid)) {
    bd_save_tables(list(Mapping_Review = directory$review), folder)
    stop("No valid phone-district mapping. Review saved in: ", folder)
  }
  transactions <- NULL
  if (mode == "money") {
    message("Select an INCOMING-ONLY export for ONE receiving account: Phone and Amount_BDT. Cash In/Out labels alone do not determine direction.")
    transaction_file <- bd_file(transaction_file, "Select the incoming-transactions Excel file.")
    if (identical(mapping_file, transaction_file)) {
      stop("Use separate Phone-District and incoming-transactions files.")
    }
    transactions <- bd_prepare_transactions(
      bd_read_excel(transaction_file, transaction_sheets, allow_all = TRUE), directory$valid)
  }
  summary <- bd_summarise(reference, directory$valid,
    if (is.null(transactions)) NULL else transactions$valid)
  metric <- if (mode == "money") "Amount_BDT" else "Distinct_Phones"
  summary <- summary[order(-summary[[metric]], summary$District), , drop = FALSE]
  summary$Receiving_District <- receiving_district
  summary$Same_As_Receiver <- summary$District == receiving_district
  before_mapping_bdt <- if (is.null(transactions)) NA_real_ else
    sum(transactions$all$Amount_BDT[transactions$all$Eligible_Before_Mapping])
  unmapped_bdt <- if (is.null(transactions)) NA_real_ else
    sum(transactions$all$Amount_BDT[transactions$all$Eligible_Before_Mapping & !transactions$all$Included])
  controls <- data.frame(
    Setting = c("Mode", "Receiving district", "Mapping file", "Imported mapping rows",
      "Valid unique mapped phones", "Identical duplicate mappings collapsed", "Mapping review rows",
      "Transaction file", "Imported transaction rows", "Included incoming rows", "Transaction review rows",
      "Mapped incoming BDT", "Eligible incoming BDT before district matching", "Unmapped eligible incoming BDT",
      "Mapped share of eligible incoming BDT", "Meaning of district", "Route meaning", "Boundary reference", "Boundary license"),
    Value = c(mode, receiving_district, basename(mapping_file), nrow(directory$all),
      nrow(directory$valid), directory$identical_duplicate_rows_collapsed, nrow(directory$review),
      if (is.null(transactions)) "Not supplied" else basename(transaction_file),
      if (is.null(transactions)) "Not applicable" else nrow(transactions$all),
      if (is.null(transactions)) "Not applicable" else nrow(transactions$valid),
      if (is.null(transactions)) "Not applicable" else nrow(transactions$review),
      if (is.null(transactions)) "Unknown: no amounts supplied" else format(sum(transactions$valid$Amount_BDT), scientific = FALSE),
      if (is.null(transactions)) "Not applicable" else format(before_mapping_bdt, scientific = FALSE),
      if (is.null(transactions)) "Not applicable" else format(unmapped_bdt, scientific = FALSE),
      if (is.null(transactions) || before_mapping_bdt <= 0) "Not applicable" else
        paste0(round(100 * sum(transactions$valid$Amount_BDT) / before_mapping_bdt, 2), "%"),
      "Supplied phone reference; not live location", "Schematic district-to-selected-receiver connections",
      "geoBoundaries BGD ADM2; BBS/OCHA; reference year 2020; bundled geometry", "CC BY 3.0 IGO"),
    stringsAsFactors = FALSE)
  tables <- list(District_Summary = summary, Phone_District = directory$valid,
    Mapping_Review = directory$review, Run_Information = controls)
  if (!is.null(transactions)) {
    tables$Included_Incoming <- transactions$valid
    tables$Transaction_Review <- transactions$review
  }
  bd_save_tables(tables, folder)
  writeLines(capture.output(sessionInfo()), file.path(folder, "R_Session.txt"))
  if (mode == "money" && !nrow(transactions$valid)) {
    stop("No eligible mapped incoming transactions. Data/review tables saved; no money map created: ", folder)
  }
  polygon_path <- file.path(project_dir, "data", "bd_district_polygons.csv.gz")
  polygons <- read.csv(gzfile(polygon_path), stringsAsFactors = FALSE)
  if (!setequal(unique(polygons$district_en), reference$district_en)) stop("Incomplete district map geometry.")
  review_count <- nrow(directory$review) + if (is.null(transactions)) 0L else nrow(transactions$review)
  plot <- bd_make_plot(summary, reference, polygons, receiving_district, mode,
    review_count, case_label, unmapped_bdt)
  plot_error <- tryCatch({
    ggplot2::ggsave(file.path(folder, "District_Flow_Map.png"), plot,
      width = 13, height = 12, dpi = 260, bg = "white")
    ggplot2::ggsave(file.path(folder, "District_Flow_Map.pdf"), plot,
      width = 13, height = 12, bg = "white")
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(plot_error)) {
    writeLines(plot_error, file.path(folder, "Plot_Error.txt"))
    stop("Map export failed; all data tables are saved: ", folder, "\n", plot_error)
  }
  if (isTRUE(show_plot)) print(plot)
  message("Completed. Output folder: ", normalizePath(folder, winslash = "/"))
  message("Map PNG/PDF and district summary Excel/CSV were saved.")
  invisible(list(output_dir = folder, summary = summary, mapping = directory,
    transactions = transactions, controls = controls, plot = plot))
}

# RStudio: sourcing this complete file starts the file-selection workflow.
# For scripts/tests, source it first, then call run_bd_district_flow(...).
if (interactive() && !isTRUE(getOption("bd.flow.skip.autorun"))) {
  run_bd_district_flow()
}
