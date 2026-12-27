# Bangladesh district-to-destination flow map | add-on for BD_District_Money_Flow.R
# Keep this file in the SAME folder as BD_District_Money_Flow.R, then run:
#   source("BD_Destination_Flow.R", encoding = "UTF-8")
#
# Excel file, headings in row 1:
#   District             = district the money was sent FROM (one district per row)
#   Destination District = district where the money is deposited
# Each row is one district-to-destination flow.
# Amount is optional and is ignored by this map.
# Bengali or English district names are accepted. No phone numbers are needed.

# Load the helper functions of the original project (without starting its workflow).
bd_addon_original <- local({
  paths <- vapply(sys.frames(), function(x) {
    if (is.character(x$ofile) && length(x$ofile) == 1L) x$ofile else ""
  }, character(1))
  dirs <- unique(c(rev(dirname(paths[nzchar(paths)])), getwd()))
  hit <- file.path(dirs, "BD_District_Money_Flow.R")
  hit <- hit[file.exists(hit)]
  if (!length(hit)) stop("Put this file in the same folder as BD_District_Money_Flow.R.")
  normalizePath(hit[[1L]], winslash = "/")
})
if (!exists("bd_read_excel", mode = "function")) {
  old_option <- options(bd.flow.skip.autorun = TRUE)
  source(bd_addon_original, encoding = "UTF-8")
  options(old_option)
}

bd_prepare_pairs <- function(data, reference) {
  district_col <- bd_column(data, c("District", "Sender District", "Origin District",
    "Source District", "à¦œà§‡à¦²à¦¾", "à¦œà§‡à¦²à¦¾à¦° à¦¨à¦¾à¦®"), "District (sending district)")
  amount_col <- tryCatch(
    bd_column(data, c("Amount", "Amount_BDT", "Amount BDT", "à¦Ÿà¦¾à¦•à¦¾à¦° à¦ªà¦°à¦¿à¦®à¦¾à¦£",
      "à¦Ÿà¦¾à¦•à¦¾à¦° à¦ªà¦°à¦¿à¦®à¦¾à¦¨"), "Amount (optional; ignored)"),
    error = function(e) NULL)
  dest_col <- bd_column(data, c("Destination District", "Destination_District", "Destination",
    "Receiver District", "à¦—à¦¨à§à¦¤à¦¬à§à¦¯ à¦œà§‡à¦²à¦¾"), "Destination District")
  amount_raw <- if (!is.null(amount_col)) data[[amount_col]] else rep(NA_real_, nrow(data))
  out <- data.frame(District_Raw = data[[district_col]], Amount_Raw = amount_raw,
    Destination_Raw = data[[dest_col]], District = bd_district(data[[district_col]], reference),
    Amount_BDT = rep(1, nrow(data)),
    Destination = bd_district(data[[dest_col]], reference),
    Source_File = data$.source_file, Source_Sheet = data$.source_sheet,
    Source_Row = data$.source_row, Review_Reason = rep("", nrow(data)),
    stringsAsFactors = FALSE)
  # One named destination for the whole file: blank cells use it (and are flagged).
  blank <- is.na(out$Destination_Raw) | !nzchar(trimws(out$Destination_Raw))
  known <- unique(out$Destination[!is.na(out$Destination)])
  out$Destination_Filled <- FALSE
  if (length(known) == 1L && any(blank)) {
    out$Destination[blank] <- known
    out$Destination_Filled[blank] <- TRUE
  }
  out$Review_Reason <- bd_reason(out$Review_Reason, is.na(out$District),
    "Missing/unrecognised district")
  out$Review_Reason <- bd_reason(out$Review_Reason, !is.finite(out$Amount_BDT),
    "Unreadable/non-finite BDT amount")
  out$Review_Reason <- bd_reason(out$Review_Reason,
    is.finite(out$Amount_BDT) & out$Amount_BDT <= 0, "Non-positive amount; review separately")
  out$Review_Reason <- bd_reason(out$Review_Reason, is.na(out$Destination),
    "Missing/unrecognised destination district")
  out$Included <- !nzchar(out$Review_Reason)
  list(valid = out[out$Included, , drop = FALSE], review = out[!out$Included, , drop = FALSE],
       all = out)
}

bd_pair_tables <- function(valid, reference) {
  pairs <- valid |> dplyr::group_by(District, Destination) |>
    dplyr::summarise(Records = dplyr::n(), Amount_BDT = sum(Amount_BDT), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(Amount_BDT))
  names(pairs)[1:2] <- c("Origin_District", "Destination_District")
  sent <- valid |> dplyr::group_by(District) |>
    dplyr::summarise(Sent_Records = dplyr::n(), Sent_BDT = sum(Amount_BDT), .groups = "drop")
  got <- valid |> dplyr::group_by(Destination) |>
    dplyr::summarise(Received_Records = dplyr::n(), Received_BDT = sum(Amount_BDT), .groups = "drop")
  summary <- reference[, c("district_en", "district_bn")] |>
    dplyr::left_join(sent, by = c("district_en" = "District")) |>
    dplyr::left_join(got, by = c("district_en" = "Destination"))
  for (col in c("Sent_Records", "Sent_BDT", "Received_Records", "Received_BDT")) {
    summary[[col]][is.na(summary[[col]])] <- 0
  }
  names(summary)[1:2] <- c("District", "District_Bangla")
  summary <- summary[order(-summary$Sent_BDT, -summary$Received_BDT, summary$District), , drop = FALSE]
  list(pairs = as.data.frame(pairs), summary = summary)
}

bd_make_pairs_plot <- function(summary, pairs, reference, polygons, review_rows = 0L,
                               case_label = "", view_mode = "2d") {
  view_mode <- tolower(trimws(view_mode))
  if (!view_mode %in% c("2d", "3d")) stop("view_mode must be '2d' or '3d'.")
  project_xy <- function(d) {
    d$x <- (d$longitude - 90) * cos(24 * pi / 180) * 111.32
    d$y <- (d$latitude - 24) * 111.32
    d
  }
  anchors <- project_xy(reference)
  moves <- pairs[pairs$Origin_District != pairs$Destination_District, , drop = FALSE]
  sending_districts <- unique(moves$Origin_District)
  destination_districts <- unique(c(
    moves$Destination_District,
    summary$District[summary$Received_BDT > 0]))
  origin_colours <- grDevices::hcl.colors(
    length(sending_districts),
    palette = "Dark 3")
  names(origin_colours) <- sort(sending_districts)
  polygons <- project_xy(dplyr::left_join(polygons, summary[, c("District", "Sent_BDT")],
    by = c("district_en" = "District")))
  polygons$Display_Value <- ifelse(polygons$Sent_BDT > 0, polygons$Sent_BDT, NA_real_)
  polygons$District_Type <- dplyr::case_when(
    polygons$district_en %in% sending_districts & polygons$district_en %in% destination_districts ~ "Sending and destination",
    polygons$district_en %in% sending_districts ~ "Sending district",
    polygons$district_en %in% destination_districts ~ "Destination district",
    TRUE ~ "Other district")
  polygons$District_Fill <- dplyr::case_when(
    polygons$district_en %in% sending_districts ~ origin_colours[
      match(polygons$district_en, names(origin_colours))],
    polygons$district_en %in% destination_districts ~ "#EDB549",
    TRUE ~ "#EDF0F2")
  origin_points <- anchors[anchors$district_en %in% summary$District[summary$Sent_BDT > 0], ]
  dest_points <- anchors[anchors$district_en %in% summary$District[summary$Received_BDT > 0], ]

  arrows <- data.frame()
  if (nrow(moves)) {
    from <- anchors[match(moves$Origin_District, anchors$district_en), c("x", "y")]
    to <- anchors[match(moves$Destination_District, anchors$district_en), c("x", "y")]
    distance <- sqrt((from$x - to$x)^2 + (from$y - to$y)^2)
    end_fraction <- pmin(8 / distance, 0.25)
    arrows <- data.frame(x = from$x, y = from$y,
      xend = to$x + (from$x - to$x) * end_fraction,
      yend = to$y + (from$y - to$y) * end_fraction,
      Origin_District = moves$Origin_District,
      Destination_District = moves$Destination_District,
      Amount_BDT = moves$Amount_BDT)
  }

  concerned <- unique(c(
    moves$Origin_District,
    moves$Destination_District,
    summary$District[summary$Sent_BDT > 0],
    summary$District[summary$Received_BDT > 0]))
  labels <- anchors[match(concerned, anchors$district_en), c("district_en", "x", "y"),
    drop = FALSE]
  labels$Label <- labels$district_en
  labels$Label_Type <- ifelse(labels$district_en %in% moves$Origin_District,
    "Sending district", "Destination district")

  subtitle <- paste0("Sending districts: ", length(unique(moves$Origin_District)),
    "   |   Destination districts: ", nrow(dest_points),
    "   |   Concerned districts: ", nrow(labels),
    "   |   Routes: ", nrow(moves))
  caption <- paste0("Thin coloured lines show incoming routes from each sending district.\n",
    "Line colour matches the sending district. Gold diamonds mark destination districts. Routes are schematic, not actual transfer paths.\n",
    "Review rows: ", review_rows, "; see exported tables. Same-district flows stay in the summary (no arrow).\n",
    "Boundaries: Bangladesh Bureau of Statistics / OCHA, via geoBoundaries (2020 reference); CC BY 3.0 IGO.")

  if (identical(view_mode, "3d")) {
    max_sent <- max(summary$Sent_BDT, na.rm = TRUE)
    if (!is.finite(max_sent) || max_sent <= 0) max_sent <- 1
    summary_z <- summary
    summary_z$z <- ifelse(summary_z$Sent_BDT > 0,
      1 + 24 * (summary_z$Sent_BDT / max_sent) ^ 0.6, 1)

    base_points <- anchors
    base_points$z <- 0
    boundary <- polygons[, c("x", "y", "polygon_id", "ring_id")]
    boundary <- boundary[order(boundary$polygon_id, boundary$ring_id), , drop = FALSE]
    boundary$separator <- paste(boundary$polygon_id, boundary$ring_id, sep = ":")
    boundary_xy <- do.call(rbind, lapply(split(boundary, boundary$separator), function(part) {
      part <- part[, c("x", "y")]
      rbind(part, data.frame(x = NA_real_, y = NA_real_))
    }))
    boundary_xy$z <- 0

    bar_parts <- lapply(seq_len(nrow(anchors)), function(i) {
      row <- summary_z[summary_z$District == anchors$district_en[i], , drop = FALSE]
      if (!nrow(row) || row$Sent_BDT <= 0) return(NULL)
      data.frame(x = c(anchors$x[i], anchors$x[i]),
        y = c(anchors$y[i], anchors$y[i]), z = c(0, row$z),
        district = anchors$district_en[i], amount = row$Sent_BDT)
    })
    bars <- do.call(rbind, lapply(Filter(Negate(is.null), bar_parts), function(part) {
      rbind(part, data.frame(x = NA_real_, y = NA_real_, z = NA_real_,
        district = NA_character_, amount = NA_real_))
    }))

    route_parts <- list()
    if (nrow(arrows)) {
      for (i in seq_len(nrow(arrows))) {
        t <- seq(0, 1, length.out = 40)
        route_parts[[i]] <- data.frame(
          x = (1 - t) * arrows$x[i] + t * arrows$xend[i],
          y = (1 - t) * arrows$y[i] + t * arrows$yend[i],
          z = 2 + 8 * sin(pi * t),
          amount = arrows$Amount_BDT[i])
      }
    }
    routes <- if (length(route_parts)) do.call(rbind, route_parts) else data.frame()

    three_d <- plotly::plot_ly() |>
      plotly::add_trace(data = boundary_xy, x = ~x, y = ~y, z = ~z,
        type = "scatter3d", mode = "lines",
        line = list(color = "#C3CDD3", width = 2), hoverinfo = "skip",
        showlegend = FALSE)
    if (!is.null(bars) && nrow(bars)) {
      three_d <- three_d |>
        plotly::add_trace(data = bars, x = ~x, y = ~y, z = ~z,
          type = "scatter3d", mode = "lines",
          line = list(color = "#087F85", width = 7),
          text = ~paste0(district, "<br>Sent: BDT ", bd_short(amount)),
          hovertemplate = "%{text}<extra></extra>", showlegend = FALSE) |>
        plotly::add_markers(data = summary_z[summary_z$Sent_BDT > 0, , drop = FALSE],
          x = anchors$x[match(summary_z$District[summary_z$Sent_BDT > 0], anchors$district_en)],
          y = anchors$y[match(summary_z$District[summary_z$Sent_BDT > 0], anchors$district_en)],
          z = ~z, marker = list(color = "#087F85", size = 4),
          text = ~paste0(District, "<br>Sent: BDT ", bd_short(Sent_BDT)),
          hovertemplate = "%{text}<extra></extra>", showlegend = FALSE)
    }
    if (nrow(dest_points)) {
      three_d <- three_d |>
        plotly::add_markers(data = dest_points, x = ~x, y = ~y, z = 1,
          marker = list(symbol = "diamond", color = "#EDB549",
            line = list(color = "#173449", width = 1.5), size = 7),
          text = ~district_en, hovertemplate = "%{text}<extra></extra>",
          name = "Destination districts")
    }
    if (nrow(routes)) {
      three_d <- three_d |>
        plotly::add_trace(data = routes, x = ~x, y = ~y, z = ~z,
          type = "scatter3d", mode = "lines",
          line = list(color = "#214F67", width = 3), hoverinfo = "skip",
          showlegend = FALSE)
    }
    return(three_d |>
      plotly::layout(
        title = list(text = paste0(if (nzchar(case_label)) paste0(case_label, "<br>") else "",
          "Direction of Incoming Money from Districts - 3D View"),
          font = list(size = 20, color = "#173449")),
        scene = list(
          xaxis = list(title = "", showbackground = FALSE, showgrid = FALSE,
            showticklabels = FALSE),
          yaxis = list(title = "", showbackground = FALSE, showgrid = FALSE,
            showticklabels = FALSE),
          zaxis = list(title = "Money sent", showbackground = FALSE),
          camera = list(eye = list(x = 1.35, y = -1.25, z = 1.15)),
          aspectmode = "manual", aspectratio = list(x = 1.15, y = 1.15, z = 0.55)),
        margin = list(l = 20, r = 20, b = 20, t = 80),
        paper_bgcolor = "white", plot_bgcolor = "white",
        annotations = list(list(
          x = 0, y = 0, xref = "paper", yref = "paper",
          text = paste0(subtitle, "<br>", "Drag to rotate. Scroll to zoom. Routes are schematic."),
          showarrow = FALSE, align = "left", font = list(size = 11, color = "#526A78")))))
  }

  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(data = polygons,
      ggplot2::aes(x, y, group = polygon_id, subgroup = ring_id,
        fill = District_Fill),
      rule = "evenodd", colour = "white", linewidth = 0.2) +
    ggplot2::scale_fill_identity() +
    ggplot2::coord_equal(clip = "off") +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.title = ggplot2::element_text(face = "bold", colour = "#173449", size = 19),
      plot.subtitle = ggplot2::element_text(colour = "#526A78", size = 11),
      plot.caption = ggplot2::element_text(hjust = 0, colour = "#526A78", size = 8.5, lineheight = 1.25),
      legend.position = "right", plot.margin = ggplot2::margin(18, 28, 18, 24)) +
    ggplot2::labs(title = paste0(if (nzchar(case_label)) paste0(case_label, "\n") else "",
                                 "Direction of Incoming Money from Districts"),
      subtitle = subtitle, caption = caption)
  if (nrow(arrows)) {
    origin_colours <- grDevices::hcl.colors(
      length(unique(arrows$Origin_District)),
      palette = "Dark 3")
    names(origin_colours) <- sort(unique(arrows$Origin_District))
    p <- p +
      ggplot2::geom_curve(data = arrows,
        ggplot2::aes(x, y, xend = xend, yend = yend,
          colour = Origin_District),
        curvature = 0.12, linewidth = 0.55, alpha = 0.78,
        arrow = grid::arrow(length = grid::unit(0.08, "inches"), type = "closed"),
        show.legend = TRUE) +
      ggplot2::scale_colour_manual(
        values = origin_colours,
        name = "Sending districts",
        guide = ggplot2::guide_legend(
          ncol = 1, override.aes = list(linewidth = 1.1)))
  }
  if (nrow(origin_points)) p <- p + ggplot2::geom_point(data = origin_points,
    ggplot2::aes(x, y), shape = 21, size = 2.6, fill = "#087F85", colour = "white", stroke = 0.6)
  p + ggplot2::geom_point(data = dest_points, ggplot2::aes(x, y), shape = 23,
      size = 5.2, fill = "#EDB549", colour = "#173449", stroke = 1) +
    ggrepel::geom_label_repel(data = labels, ggplot2::aes(x, y, label = Label),
      seed = 2026, max.overlaps = Inf, max.time = 2, max.iter = 20000,
      min.segment.length = 0, box.padding = 0.35, point.padding = 0.30,
      size = 3, colour = "#173449", fill = "white", label.size = 0.15,
      segment.colour = "#8B9CA5", segment.size = 0.3)
}

run_bd_destination_flow <- function(flow_file = NULL, flow_sheets = NULL, output_parent = NULL,
  project_dir = bd_flow_project_dir, show_plot = interactive(), case_label = "",
  view_mode = "2d") {

  bd_install_packages()
  reference <- bd_reference(project_dir)
  flow_file <- bd_file(flow_file,
    "Select the Excel file with District and Destination District columns.")
  prepared <- bd_prepare_pairs(bd_read_excel(flow_file, flow_sheets, allow_all = TRUE), reference)
  if (is.null(output_parent)) output_parent <- dirname(flow_file)
  if (!dir.exists(output_parent)) stop("Output parent folder does not exist.")
  folder <- tempfile(paste0("BD_Destination_Flow_", format(Sys.time(), "%Y%m%d_%H%M%S"), "_"),
                     tmpdir = output_parent)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  if (!nrow(prepared$valid)) {
    bd_save_tables(list(Flow_Review = prepared$review), folder)
    stop("No valid District/Destination rows. Review saved in: ", folder)
  }
  built <- bd_pair_tables(prepared$valid, reference)
  filled <- sum(prepared$valid$Destination_Filled)
  controls <- data.frame(
    Setting = c("Mode", "Map view", "Input file", "Imported rows", "Included rows", "Review rows",
      "Destination filled from the single named destination", "Total mapped BDT",
      "Origin districts", "Destination districts", "Meaning of District",
      "Meaning of Destination District", "Route meaning", "Boundary reference", "Boundary license"),
    Value = c("District to destination", toupper(view_mode), basename(flow_file), nrow(prepared$all),
      nrow(prepared$valid), nrow(prepared$review), filled,
      format(sum(prepared$valid$Amount_BDT), scientific = FALSE),
      sum(built$summary$Sent_BDT > 0), sum(built$summary$Received_BDT > 0),
      "District the money was sent from, as written in your file",
      "District where the money is deposited, as written in your file",
      "Schematic origin-to-destination connections",
      "geoBoundaries BGD ADM2; BBS/OCHA; reference year 2020; bundled geometry", "CC BY 3.0 IGO"),
    stringsAsFactors = FALSE)
  tables <- list(District_Summary = built$summary, Origin_Destination = built$pairs,
    Included_Rows = prepared$valid, Flow_Review = prepared$review, Run_Information = controls)
  bd_save_tables(tables, folder)
  writeLines(capture.output(sessionInfo()), file.path(folder, "R_Session.txt"))
  polygons <- read.csv(gzfile(file.path(project_dir, "data", "bd_district_polygons.csv.gz")),
                       stringsAsFactors = FALSE)
  if (!setequal(unique(polygons$district_en), reference$district_en)) {
    stop("Incomplete district map geometry.")
  }
  plot <- bd_make_pairs_plot(built$summary, built$pairs, reference, polygons,
                             nrow(prepared$review), case_label, view_mode)
  plot_error <- tryCatch({
    if (tolower(view_mode) == "3d") {
      htmlwidgets::saveWidget(plot, file.path(folder, "District_Destination_Map_3D.html"),
        selfcontained = TRUE)
    } else {
      ggplot2::ggsave(file.path(folder, "District_Destination_Map.png"), plot,
        width = 13, height = 12, dpi = 260, bg = "white")
      ggplot2::ggsave(file.path(folder, "District_Destination_Map.pdf"), plot,
        width = 13, height = 12, bg = "white")
    }
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(plot_error)) {
    writeLines(plot_error, file.path(folder, "Plot_Error.txt"))
    stop("Map export failed; all data tables are saved: ", folder, "\n", plot_error)
  }
  if (isTRUE(show_plot)) print(plot)
  message("Completed. Output folder: ", normalizePath(folder, winslash = "/"))
  invisible(list(output_dir = folder, summary = built$summary, pairs = built$pairs,
    prepared = prepared, controls = controls, plot = plot))
}

# RStudio: sourcing this file starts the file-selection workflow.
# For scripts/tests: options(bd.flow.skip.autorun = TRUE), source it, then call
# run_bd_destination_flow(...).
if (interactive() && !isTRUE(getOption("bd.flow.skip.autorun"))) {
  run_bd_destination_flow()
}

