library(shiny)
library(officer)
library(flextable)
library(openxlsx)
library(jsonlite)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

safe_chr <- function(x, default = "") {
  if (is.null(x) || length(x) == 0) return(as.character(default))
  out <- suppressWarnings(as.character(x[[1]]))
  if (length(out) == 0 || is.na(out)) return(as.character(default))
  out
}

safe_num <- function(x, default = 0) {
  if (is.null(x) || length(x) == 0) return(as.numeric(default))
  out <- suppressWarnings(as.numeric(x[[1]]))
  if (length(out) == 0 || is.na(out) || !is.finite(out)) return(as.numeric(default))
  out
}

fmt_usd <- function(x) {
  val <- safe_num(x, 0)
  paste0("$", formatC(val, format = "f", digits = 2, big.mark = ","))
}

# Ensures every task displays as "Task N - <Name>" without double-prefixing
format_task_label <- function(idx, raw_name) {
  nm <- trimws(safe_chr(raw_name, ""))
  nm <- sub("^Task\\s+[0-9]+\\s*[-:]\\s*", "", nm, ignore.case = TRUE)
  if (!nzchar(nm)) nm <- "Untitled"
  paste0("Task ", idx, " - ", nm)
}

labor_rates <- c(
  "Program Manager"  = 226.26,
  "Project Manager"  = 188.65,
  "Technical Editor" = 104.33,
  "Sr. Engineer"     = 184.51,
  "Engineer"         = 123.23,
  "Jr. Eng"          = 92.90,
  "Sr. Scientist"    = 149.29,
  "Scientist"        = 102.47,
  "Jr. Scientist"    = 63.96,
  "Sr. CAD/GIS"      = 122.59,
  "CAD/GIS"          = 83.26,
  "Word Processing"  = 65.19
)
roles <- names(labor_rates)

travel_spec <- data.frame(
  id = paste0("TRAVEL_", 1:9),
  label = c(
    "Mileage (only for POC)",
    "Airport Parking",
    "Lodging",
    "Meals and Incidentals Expenses (M&IE)",
    "M&IE, First and Last Day Travel",
    "Hotel Tax (14.25%)",
    "Fuel (only for rental car)",
    "Rental Car",
    "Airfare, including baggage fee"
  ),
  rate_unit = c("/mi", "/day", "/night", "/day", "/day", "/nights", "/gal", "/day", "/ticket"),
  qty_unit  = c("mi", "nights", "nights", "days", "days", "nights", "gal", "days", "staff"),
  default_rate = c(0.725, 20.00, 110.00, 68.00, 51.00, 15.675, 4.50, 86.00, 780.00),
  stringsAsFactors = FALSE
)

odc_spec <- data.frame(
  id = paste0("ODC_", 3:11),
  label = c(
    "Reproduction, BW 8.5 x 11",
    "Reproduction, BW 11 x 17",
    "Reproduction, Color 8.5 x 11",
    "Reproduction, Color 11 x 17",
    "Binders/CDs",
    "Mail",
    "Dividers, 5-tab, pack of 25 sets",
    "Bubble Wrap",
    "CDs"
  ),
  rate_unit = rep("/unit", 9),
  qty_unit  = c("pages", "pages", "pages", "pages", "binder-CD", "packages", "divider sets", "wraps", "CDs"),
  default_rate = c(0.07, 0.10, 0.15, 0.75, 10.00, 22.50, 70.00, 15.00, 1.00),
  stringsAsFactors = FALSE
)

make_bucket <- function() {
  list(
    hrs = setNames(rep(0, length(roles)), roles),
    travel_qty = setNames(rep(0, nrow(travel_spec)), travel_spec$id),
    travel_rate = setNames(travel_spec$default_rate, travel_spec$id),
    odc_qty = setNames(rep(0, nrow(odc_spec)), odc_spec$id),
    odc_rate = setNames(odc_spec$default_rate, odc_spec$id),
    total_override = NA_real_
  )
}

extract_bucket_vec <- function(x, keys, defaults) {
  n <- length(keys)
  out <- as.numeric(defaults)
  names(out) <- keys
  if (is.null(x) || length(x) == 0) return(out)
  
  x_names <- names(x)
  if (!is.null(x_names) && any(nzchar(x_names))) {
    for (k in seq_len(n)) {
      key <- keys[k]
      if (!is.null(x[[key]])) {
        out[k] <- safe_num(x[[key]], defaults[k])
      }
    }
  } else {
    m <- min(n, length(x))
    for (k in seq_len(m)) {
      out[k] <- safe_num(x[[k]], defaults[k])
    }
  }
  out
}

copy_bucket <- function(src) {
  list(
    hrs = src$hrs,
    travel_qty = src$travel_qty,
    travel_rate = src$travel_rate,
    odc_qty = src$odc_qty,
    odc_rate = src$odc_rate,
    total_override = src$total_override
  )
}

make_task <- function(id) {
  id_int <- as.integer(safe_num(id, 1))
  list(
    id = id_int,
    name = "",
    ige = make_bucket(),
    cp = make_bucket()
  )
}

calc_bucket <- function(b, apply_labor_fee = TRUE) {
  hrs_num <- vapply(roles, function(r) safe_num(b$hrs[[r]], 0), numeric(1))
  tq_num  <- vapply(travel_spec$id, function(id) safe_num(b$travel_qty[[id]], 0), numeric(1))
  tr_num  <- vapply(travel_spec$id, function(id) safe_num(b$travel_rate[[id]], 0), numeric(1))
  oq_num  <- vapply(odc_spec$id, function(id) safe_num(b$odc_qty[[id]], 0), numeric(1))
  or_num  <- vapply(odc_spec$id, function(id) safe_num(b$odc_rate[[id]], 0), numeric(1))
  
  labor_raw  <- sum(hrs_num * labor_rates, na.rm = TRUE)
  labor_tot  <- if (isTRUE(apply_labor_fee)) labor_raw * 1.10 else labor_raw
  travel_ext <- tq_num * tr_num
  odc_ext    <- oq_num * or_num
  travel_tot <- sum(travel_ext, na.rm = TRUE)
  odc_tot    <- sum(odc_ext, na.rm = TRUE)
  calc_total <- labor_tot + travel_tot + odc_tot
  
  ov <- b$total_override
  final_total <- if (!is.null(ov) && length(ov) > 0 && !is.na(ov) && is.finite(ov) && ov > 0) {
    safe_num(ov, calc_total)
  } else {
    calc_total
  }
  
  list(
    hrs_num = hrs_num,
    tq_num = tq_num,
    tr_num = tr_num,
    oq_num = oq_num,
    or_num = or_num,
    labor_raw = labor_raw,
    labor_fee = labor_tot - labor_raw,
    labor_tot = labor_tot,
    travel_ext = travel_ext,
    travel_tot = travel_tot,
    odc_ext = odc_ext,
    odc_tot = odc_tot,
    calc_total = calc_total,
    final_total = final_total
  )
}

add_bold_line <- function(doc, text = "", size = 11, color = "#1F4E79") {
  txt <- safe_chr(text, "")
  fp <- officer::fpar(
    officer::ftext(
      txt,
      prop = officer::fp_text(
        bold = TRUE, font.size = size, color = color, font.family = "Times New Roman"
      )
    )
  )
  officer::body_add_fpar(doc, fp)
}

write_bucket_docx <- function(doc, label, b, apply_labor_fee = TRUE) {
  c_res <- calc_bucket(b, apply_labor_fee = apply_labor_fee)
  lbl <- safe_chr(label, "")
  amt <- fmt_usd(c_res$final_total)
  
  lead_fp <- officer::fpar(
    officer::ftext("The ", prop = officer::fp_text(font.size = 10, font.family = "Times New Roman")),
    officer::ftext(
      sprintf("%s included %s", lbl, amt),
      prop = officer::fp_text(
        font.size = 10, font.family = "Times New Roman", underlined = TRUE
      )
    ),
    officer::ftext(" based on -", prop = officer::fp_text(font.size = 11, font.family = "Times New Roman"))
  )
  doc <- officer::body_add_fpar(doc, lead_fp)
  doc <- add_bold_line(doc, "Labor", size = 10, color = "#2F3B4C")
  
  body_prop <- officer::fp_text(font.size = 10, font.family = "Times New Roman")
  for (r in seq_along(roles)) {
    role_nm <- roles[r]
    hrs_val <- safe_num(b$hrs[[role_nm]], 0)
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(officer::ftext(
        sprintf("%g hours for %s (%s)", hrs_val, role_nm, fmt_usd(hrs_val * labor_rates[[role_nm]])),
        prop = body_prop
      )),
      style = "List Paragraph"
    )
  }
  

  
  doc <- add_bold_line(doc, "Travel", size = 10, color = "#2F3B4C")
  for (i in seq_len(nrow(travel_spec))) {
    id   <- travel_spec$id[i]
    qty  <- safe_num(b$travel_qty[[id]], 0)
    rate <- safe_num(b$travel_rate[[id]], 0)
    ext  <- qty * rate
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(officer::ftext(
        sprintf(
          "%s (%s = $%.3f%s x %g %s)",
          travel_spec$label[i], fmt_usd(ext), rate,
          travel_spec$rate_unit[i], qty, travel_spec$qty_unit[i]
        ),
        prop = body_prop
      )),
      style = "List Paragraph"
    )
  }
  
  doc <- add_bold_line(doc, "Other Direct Costs", size = 10, color = "#2F3B4C")
  for (i in seq_len(nrow(odc_spec))) {
    id   <- odc_spec$id[i]
    qty  <- safe_num(b$odc_qty[[id]], 0)
    rate <- safe_num(b$odc_rate[[id]], 0)
    ext  <- qty * rate
    doc <- officer::body_add_fpar(
      doc,
      officer::fpar(officer::ftext(
        sprintf(
          "%s (%s = %s%s x %g %s)",
          odc_spec$label[i], fmt_usd(ext), fmt_usd(rate),
          odc_spec$rate_unit[i], qty, odc_spec$qty_unit[i]
        ),
        prop = body_prop
      )),
      style = "List Paragraph"
    )
  }
  doc
}

style_te_table <- function(df, bold_last = FALSE, right_cols = NULL, col_widths = NULL) {
  ft <- flextable::flextable(df) |>
    flextable::bg(part = "header", bg = "#1F4E79") |>
    flextable::color(part = "header", color = "white") |>
    flextable::bold(part = "header") |>
    flextable::fontsize(part = "all", size = 10) |>
    flextable::font(part = "all", fontname = "Times New Roman") |>
    flextable::padding(part = "all", padding.top = 5, padding.bottom = 5, padding.left = 8, padding.right = 8) |>
    flextable::border_outer(border = officer::fp_border(color = "#1F4E79", width = 1)) |>
    flextable::border_inner(border = officer::fp_border(color = "#BFBFBF", width = 0.5))
  
  if (isTRUE(bold_last) && nrow(df) > 0) {
    ft <- ft |>
      flextable::bold(i = nrow(df), part = "body") |>
      flextable::bg(i = nrow(df), bg = "#D9E2F3", part = "body")
  }
  if (!is.null(right_cols)) {
    ft <- flextable::align(ft, j = right_cols, align = "right", part = "all")
  }
  if (!is.null(col_widths) && length(col_widths) == ncol(df)) {
    for (k in seq_along(col_widths)) {
      ft <- flextable::width(ft, j = k, width = col_widths[k])
    }
    ft <- flextable::set_table_properties(ft, layout = "fixed", width = 1)
  } else {
    ft <- flextable::autofit(ft)
  }
  ft
}

replace_anchor_with_flextable <- function(doc, anchor, ft) {
  ds <- officer::docx_summary(doc)
  if (!is.null(ds$text) && any(grepl(anchor, ds$text, fixed = TRUE), na.rm = TRUE)) {
    doc <- officer::cursor_reach(doc, keyword = anchor)
    doc <- officer::body_remove(doc)
    doc <- flextable::body_add_flextable(doc, value = ft, pos = "before")
  }
  doc
}

build_excel_summary <- function(file, cur, meta, show_cp, fee_on) {
  wb <- openxlsx::createWorkbook()
  
  title_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 14, textDecoration = "bold", fontColour = "#1F4E79"
  )
  sec_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 11, textDecoration = "bold",
    fontColour = "#1F4E79", fgFill = "#E9EFF7",
    border = "TopBottom", borderColour = "#1F4E79"
  )
  hdr_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, textDecoration = "bold",
    fontColour = "#FFFFFF", fgFill = "#1F4E79",
    halign = "center", valign = "center",
    border = "TopBottomLeftRight", borderColour = "#1F4E79"
  )
  sub_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, textDecoration = "bold",
    fontColour = "#2F3B4C", fgFill = "#F2F4F8",
    border = "TopBottom", borderColour = "#BFBFBF"
  )
  tot_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, textDecoration = "bold",
    fgFill = "#D9E2F3", border = "TopBottom", borderColour = "#1F4E79",
    numFmt = "$#,##0.00"
  )
  tot_lbl_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, textDecoration = "bold",
    fgFill = "#D9E2F3", border = "TopBottom", borderColour = "#1F4E79"
  )
  pct_lbl_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, textDecoration = "italic",
    fontColour = "#1F4E79", fgFill = "#F7F9FC",
    border = "Bottom", borderColour = "#1F4E79"
  )
  pct_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, textDecoration = "italic",
    fontColour = "#1F4E79", fgFill = "#F7F9FC",
    halign = "right", border = "Bottom", borderColour = "#1F4E79",
    numFmt = "0.0%"
  )
  lbl_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, textDecoration = "bold",
    fontColour = "#2F3B4C", border = "Bottom", borderColour = "#E0E0E0"
  )
  txt_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10,
    border = "TopBottomLeftRight", borderColour = "#E0E0E0"
  )
  qty_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, numFmt = "#,##0.##",
    halign = "right", border = "TopBottomLeftRight", borderColour = "#E0E0E0"
  )
  rate_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, numFmt = "$#,##0.000",
    halign = "right", border = "TopBottomLeftRight", borderColour = "#E0E0E0"
  )
  curr_style <- openxlsx::createStyle(
    fontName = "Calibri", fontSize = 10, numFmt = "$#,##0.00",
    halign = "right", border = "TopBottomLeftRight", borderColour = "#E0E0E0"
  )
  
  # --- Sheet 1: Summary ---
  ws <- "Summary"
  openxlsx::addWorksheet(wb, ws)
  
  openxlsx::writeData(wb, ws, "Technical Evaluation - Cost Estimate Summary", startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, ws, title_style, rows = 1, cols = 1)
  
  meta_rows <- data.frame(
    Field = c(
      "Contract Project Title", "Contract Number", "TO", "PID#",
      "Type of Contract", "Contractor", "Proposal Date",
      "TE Prepared by", "Labor Fee / Profit Applied"
    ),
    Value = c(
      meta$project_title, meta$contract_number, meta$to_whom, meta$pid_number,
      meta$type_of_con, meta$company_name,
      if (nzchar(meta$proposal_date)) meta$proposal_date else "ADD",
      meta$prepared_by, if (fee_on) "Yes (10%)" else "No (0%)"
    ),
    stringsAsFactors = FALSE
  )
  openxlsx::writeData(wb, ws, meta_rows, startCol = 1, startRow = 3, colNames = FALSE)
  openxlsx::addStyle(wb, ws, lbl_style, rows = 3:11, cols = 1, gridExpand = TRUE)
  openxlsx::addStyle(wb, ws, txt_style, rows = 3:11, cols = 2, gridExpand = TRUE)
  
  ige_calcs <- lapply(cur, function(t) calc_bucket(t$ige, fee_on))
  cp_calcs  <- lapply(cur, function(t) calc_bucket(t$cp, fee_on))
  
  ige_lab <- sum(vapply(ige_calcs, `[[`, numeric(1), "labor_tot"))
  ige_trv <- sum(vapply(ige_calcs, `[[`, numeric(1), "travel_tot"))
  ige_odc <- sum(vapply(ige_calcs, `[[`, numeric(1), "odc_tot"))
  
  cp_lab <- if (show_cp) sum(vapply(cp_calcs, `[[`, numeric(1), "labor_tot")) else NA_real_
  cp_trv <- if (show_cp) sum(vapply(cp_calcs, `[[`, numeric(1), "travel_tot")) else NA_real_
  cp_odc <- if (show_cp) sum(vapply(cp_calcs, `[[`, numeric(1), "odc_tot")) else NA_real_
  
  # Section 1: Cost Summary by Cost Element
  r <- 13L
  openxlsx::writeData(wb, ws, "Cost Summary by Cost Element", startCol = 1, startRow = r)
  openxlsx::mergeCells(wb, ws, cols = 1:6, rows = r)
  openxlsx::addStyle(wb, ws, sec_style, rows = r, cols = 1:6, gridExpand = TRUE)
  r <- r + 1L
  
  openxlsx::writeData(
    wb, ws,
    data.frame(
      "Cost Element" = character(0), "IGE" = numeric(0),
      "Proposal (CP)" = numeric(0), "PNP" = numeric(0), check.names = FALSE
    ),
    startCol = 1, startRow = r, headerStyle = hdr_style
  )
  elem_start <- r + 1L
  elem_df <- data.frame(
    Element  = c("Negotiated CLINs - Labor", "Travel", "Other Direct Costs"),
    IGE      = c(ige_lab, ige_trv, ige_odc),
    Proposal = if (show_cp) c(cp_lab, cp_trv, cp_odc) else c(NA_real_, NA_real_, NA_real_),
    PNP      = c(NA_real_, NA_real_, NA_real_),
    stringsAsFactors = FALSE
  )
  openxlsx::writeData(wb, ws, elem_df, startCol = 1, startRow = elem_start, colNames = FALSE)
  openxlsx::addStyle(wb, ws, txt_style, rows = elem_start:(elem_start + 2L), cols = 1, gridExpand = TRUE)
  openxlsx::addStyle(wb, ws, curr_style, rows = elem_start:(elem_start + 2L), cols = 2:4, gridExpand = TRUE)
  
  tot_row <- elem_start + 3L
  openxlsx::writeData(wb, ws, "Total", startCol = 1, startRow = tot_row)
  openxlsx::writeFormula(wb, ws, sprintf("=SUM(B%d:B%d)", elem_start, elem_start + 2L), startCol = 2, startRow = tot_row)
  openxlsx::writeFormula(wb, ws, sprintf("=SUM(C%d:C%d)", elem_start, elem_start + 2L), startCol = 3, startRow = tot_row)
  openxlsx::writeFormula(wb, ws, sprintf("=SUM(D%d:D%d)", elem_start, elem_start + 2L), startCol = 4, startRow = tot_row)
  openxlsx::addStyle(wb, ws, tot_lbl_style, rows = tot_row, cols = 1)
  openxlsx::addStyle(wb, ws, tot_style, rows = tot_row, cols = 2:4, gridExpand = TRUE)
  
  pct_row <- tot_row + 1L
  openxlsx::writeData(wb, ws, "% Change (CP vs. IGE)", startCol = 1, startRow = pct_row)
  openxlsx::addStyle(wb, ws, pct_lbl_style, rows = pct_row, cols = 1)
  if (isTRUE(show_cp)) {
    openxlsx::writeFormula(wb, ws, sprintf("=IFERROR((C%d-B%d)/B%d, \"\")", tot_row, tot_row, tot_row), startCol = 3, startRow = pct_row)
    openxlsx::addStyle(wb, ws, pct_style, rows = pct_row, cols = 3)
  }
  openxlsx::addStyle(wb, ws, pct_style, rows = pct_row, cols = c(2, 4), gridExpand = TRUE)
  
  # Section 2: Cost Summary by Task
  r <- pct_row + 2L
  openxlsx::writeData(wb, ws, "Cost Summary by Task", startCol = 1, startRow = r)
  openxlsx::mergeCells(wb, ws, cols = 1:6, rows = r)
  openxlsx::addStyle(wb, ws, sec_style, rows = r, cols = 1:6, gridExpand = TRUE)
  r <- r + 1L
  
  openxlsx::writeData(
    wb, ws,
    data.frame(
      "Task" = character(0), "IGE Labor" = numeric(0), "IGE Travel" = numeric(0),
      "IGE ODC" = numeric(0), "IGE Total" = numeric(0), "CP Total" = numeric(0),
      check.names = FALSE
    ),
    startCol = 1, startRow = r, headerStyle = hdr_style
  )
  t_start <- r + 1L
  for (idx in seq_along(cur)) {
    rr <- t_start + idx - 1L
    openxlsx::writeData(wb, ws, format_task_label(idx, cur[[idx]]$name), startCol = 1, startRow = rr)
    openxlsx::writeData(wb, ws, ige_calcs[[idx]]$labor_tot, startCol = 2, startRow = rr)
    openxlsx::writeData(wb, ws, ige_calcs[[idx]]$travel_tot, startCol = 3, startRow = rr)
    openxlsx::writeData(wb, ws, ige_calcs[[idx]]$odc_tot, startCol = 4, startRow = rr)
    openxlsx::writeFormula(wb, ws, sprintf("=SUM(B%d:D%d)", rr, rr), startCol = 5, startRow = rr)
    openxlsx::writeData(wb, ws, if (show_cp) cp_calcs[[idx]]$final_total else NA_real_, startCol = 6, startRow = rr)
  }
  t_end <- t_start + length(cur) - 1L
  openxlsx::addStyle(wb, ws, txt_style, rows = t_start:t_end, cols = 1, gridExpand = TRUE)
  openxlsx::addStyle(wb, ws, curr_style, rows = t_start:t_end, cols = 2:6, gridExpand = TRUE)
  
  t_tot_r <- t_end + 1L
  openxlsx::writeData(wb, ws, "Total", startCol = 1, startRow = t_tot_r)
  for (col_i in 2:6) {
    col_ltr <- LETTERS[col_i]
    openxlsx::writeFormula(
      wb, ws, sprintf("=SUM(%s%d:%s%d)", col_ltr, t_start, col_ltr, t_end),
      startCol = col_i, startRow = t_tot_r
    )
  }
  openxlsx::addStyle(wb, ws, tot_lbl_style, rows = t_tot_r, cols = 1)
  openxlsx::addStyle(wb, ws, tot_style, rows = t_tot_r, cols = 2:6, gridExpand = TRUE)
  
  # Section 3: Step-by-Step Breakdown with Cost Type column
  r <- t_tot_r + 2L
  openxlsx::writeData(wb, ws, "Step-by-Step Cost Breakdown", startCol = 1, startRow = r)
  openxlsx::mergeCells(wb, ws, cols = 1:6, rows = r)
  openxlsx::addStyle(wb, ws, sec_style, rows = r, cols = 1:6, gridExpand = TRUE)
  r <- r + 1L
  
  write_step_block <- function(start_row, heading_txt, b_calc) {
    rr <- start_row
    openxlsx::writeData(wb, ws, heading_txt, startCol = 1, startRow = rr)
    openxlsx::mergeCells(wb, ws, cols = 1:6, rows = rr)
    openxlsx::addStyle(wb, ws, sub_style, rows = rr, cols = 1:6, gridExpand = TRUE)
    rr <- rr + 1L
    
    openxlsx::writeData(
      wb, ws,
      data.frame(
        "Cost Type" = character(0), "Item" = character(0), "Unit" = character(0),
        "Qty / Hours" = numeric(0), "Rate" = numeric(0), "Extended Cost" = numeric(0),
        check.names = FALSE
      ),
      startCol = 1, startRow = rr, headerStyle = hdr_style
    )
    rr <- rr + 1L
    block_start <- rr
    
    active_lab <- which(b_calc$hrs_num > 0)
    if (length(active_lab) > 0) {
      for (k in active_lab) {
        openxlsx::writeData(wb, ws, "Labor", startCol = 1, startRow = rr)
        openxlsx::writeData(wb, ws, roles[k], startCol = 2, startRow = rr)
        openxlsx::writeData(wb, ws, "hours", startCol = 3, startRow = rr)
        openxlsx::writeData(wb, ws, unname(b_calc$hrs_num[k]), startCol = 4, startRow = rr)
        openxlsx::writeData(wb, ws, unname(labor_rates[k]), startCol = 5, startRow = rr)
        openxlsx::writeFormula(wb, ws, sprintf("=D%d*E%d", rr, rr), startCol = 6, startRow = rr)
        openxlsx::addStyle(wb, ws, txt_style, rows = rr, cols = 1:3, gridExpand = TRUE)
        openxlsx::addStyle(wb, ws, qty_style, rows = rr, cols = 4)
        openxlsx::addStyle(wb, ws, rate_style, rows = rr, cols = 5)
        openxlsx::addStyle(wb, ws, curr_style, rows = rr, cols = 6)
        rr <- rr + 1L
      }
      if (isTRUE(fee_on)) {
        lab_end <- rr - 1L
        openxlsx::writeData(wb, ws, "Labor", startCol = 1, startRow = rr)
        openxlsx::writeData(wb, ws, "Labor Fee / Profit (10%)", startCol = 2, startRow = rr)
        openxlsx::writeData(wb, ws, "%", startCol = 3, startRow = rr)
        openxlsx::writeData(wb, ws, 0.10, startCol = 4, startRow = rr)
        openxlsx::writeFormula(wb, ws, sprintf("=SUM(F%d:F%d)", block_start, lab_end), startCol = 5, startRow = rr)
        openxlsx::writeFormula(wb, ws, sprintf("=D%d*E%d", rr, rr), startCol = 6, startRow = rr)
        openxlsx::addStyle(wb, ws, txt_style, rows = rr, cols = 1:3, gridExpand = TRUE)
        openxlsx::addStyle(wb, ws, qty_style, rows = rr, cols = 4)
        openxlsx::addStyle(wb, ws, curr_style, rows = rr, cols = 5:6, gridExpand = TRUE)
        rr <- rr + 1L
      }
    }
    
    active_trv <- which(b_calc$tq_num > 0)
    for (k in active_trv) {
      openxlsx::writeData(wb, ws, "Travel", startCol = 1, startRow = rr)
      openxlsx::writeData(wb, ws, travel_spec$label[k], startCol = 2, startRow = rr)
      openxlsx::writeData(wb, ws, travel_spec$qty_unit[k], startCol = 3, startRow = rr)
      openxlsx::writeData(wb, ws, unname(b_calc$tq_num[k]), startCol = 4, startRow = rr)
      openxlsx::writeData(wb, ws, unname(b_calc$tr_num[k]), startCol = 5, startRow = rr)
      openxlsx::writeFormula(wb, ws, sprintf("=D%d*E%d", rr, rr), startCol = 6, startRow = rr)
      openxlsx::addStyle(wb, ws, txt_style, rows = rr, cols = 1:3, gridExpand = TRUE)
      openxlsx::addStyle(wb, ws, qty_style, rows = rr, cols = 4)
      openxlsx::addStyle(wb, ws, rate_style, rows = rr, cols = 5)
      openxlsx::addStyle(wb, ws, curr_style, rows = rr, cols = 6)
      rr <- rr + 1L
    }
    
    active_odc <- which(b_calc$oq_num > 0)
    for (k in active_odc) {
      openxlsx::writeData(wb, ws, "ODC", startCol = 1, startRow = rr)
      openxlsx::writeData(wb, ws, odc_spec$label[k], startCol = 2, startRow = rr)
      openxlsx::writeData(wb, ws, odc_spec$qty_unit[k], startCol = 3, startRow = rr)
      openxlsx::writeData(wb, ws, unname(b_calc$oq_num[k]), startCol = 4, startRow = rr)
      openxlsx::writeData(wb, ws, unname(b_calc$or_num[k]), startCol = 5, startRow = rr)
      openxlsx::writeFormula(wb, ws, sprintf("=D%d*E%d", rr, rr), startCol = 6, startRow = rr)
      openxlsx::addStyle(wb, ws, txt_style, rows = rr, cols = 1:3, gridExpand = TRUE)
      openxlsx::addStyle(wb, ws, qty_style, rows = rr, cols = 4)
      openxlsx::addStyle(wb, ws, rate_style, rows = rr, cols = 5)
      openxlsx::addStyle(wb, ws, curr_style, rows = rr, cols = 6)
      rr <- rr + 1L
    }
    
    if (rr == block_start) {
      openxlsx::writeData(wb, ws, "", startCol = 1, startRow = rr)
      openxlsx::writeData(wb, ws, "No non-zero items entered", startCol = 2, startRow = rr)
      openxlsx::writeData(wb, ws, 0, startCol = 6, startRow = rr)
      openxlsx::addStyle(wb, ws, txt_style, rows = rr, cols = 1:5, gridExpand = TRUE)
      openxlsx::addStyle(wb, ws, curr_style, rows = rr, cols = 6)
      rr <- rr + 1L
    }
    
    block_end <- rr - 1L
    openxlsx::writeData(wb, ws, "Subtotal", startCol = 1, startRow = rr)
    openxlsx::writeFormula(wb, ws, sprintf("=SUM(F%d:F%d)", block_start, block_end), startCol = 6, startRow = rr)
    openxlsx::addStyle(wb, ws, tot_lbl_style, rows = rr, cols = 1:5, gridExpand = TRUE)
    openxlsx::addStyle(wb, ws, tot_style, rows = rr, cols = 6)
    rr + 2L
  }
  
  for (idx in seq_along(cur)) {
    t_lbl <- format_task_label(idx, cur[[idx]]$name)
    r <- write_step_block(r, paste0(t_lbl, " (IGE)"), ige_calcs[[idx]])
    if (show_cp) {
      r <- write_step_block(r, paste0(t_lbl, " (CP)"), cp_calcs[[idx]])
    }
  }
  
  openxlsx::setColWidths(wb, ws, cols = 1:6, widths = c(16, 36, 12, 14, 14, 16))
  openxlsx::freezePane(wb, ws, firstRow = TRUE)
  
  # --- Sheet 2: Intentionally blank ---
  openxlsx::addWorksheet(wb, "Sheet2")
  
  # --- Sheet 3: Assumptions ---
  ws_assump <- "Assumptions"
  openxlsx::addWorksheet(wb, ws_assump)
  openxlsx::writeData(wb, ws_assump, "Contract Year 2 Hourly Labor Rates (14 JAN 2026 - 13 JAN 2027)", startCol = 1, startRow = 1)
  openxlsx::addStyle(wb, ws_assump, title_style, rows = 1, cols = 1)
  rates_df <- data.frame(Role = roles, Hourly_Rate = unname(labor_rates), stringsAsFactors = FALSE)
  openxlsx::writeData(wb, ws_assump, rates_df, startCol = 1, startRow = 3, headerStyle = hdr_style)
  openxlsx::addStyle(wb, ws_assump, txt_style, rows = 4:(3 + nrow(rates_df)), cols = 1, gridExpand = TRUE)
  openxlsx::addStyle(wb, ws_assump, curr_style, rows = 4:(3 + nrow(rates_df)), cols = 2, gridExpand = TRUE)
  openxlsx::setColWidths(wb, ws_assump, cols = 1:2, widths = c(26, 16))
  
  openxlsx::saveWorkbook(wb, file = file, overwrite = TRUE)
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background-color: #f4f6f9;
        font-family: 'Segoe UI', Calibri, Arial, sans-serif;
        color: #2c3e50;
      }
      .app-header {
        background: #1F4E79;
        color: #ffffff;
        padding: 14px 20px;
        border-radius: 6px;
        margin: 12px 0 18px 0;
        box-shadow: 0 2px 4px rgba(0,0,0,0.08);
      }
      .app-header h2 { margin: 0; font-size: 20px; font-weight: 600; }
      .app-header p { margin: 4px 0 0 0; font-size: 12px; opacity: 0.9; }
      .well {
        background: #ffffff;
        border: 1px solid #d6dce5;
        border-radius: 6px;
        box-shadow: 0 1px 2px rgba(0,0,0,0.04);
      }
      .btn-primary { background-color: #1F4E79; border-color: #1F4E79; }
      .btn-primary:hover { background-color: #163a5c; border-color: #163a5c; }
      .btn-block-group .btn { margin-bottom: 6px; width: 100%; text-align: left; }
      .rollup-banner {
        background: #e9eff7;
        border-left: 4px solid #1F4E79;
        color: #1F4E79;
        padding: 12px 16px;
        border-radius: 4px;
        font-weight: 600;
        margin-bottom: 14px;
        font-size: 14px;
      }
      details.task-details {
        border: 1px solid #d0d7e2;
        border-radius: 6px;
        background: #ffffff;
        padding: 10px 16px;
        margin-bottom: 12px;
        box-shadow: 0 1px 2px rgba(0,0,0,0.03);
      }
      details.task-details > summary {
        cursor: pointer;
        font-weight: 600;
        font-size: 15px;
        color: #1F4E79;
        display: flex;
        justify-content: space-between;
        align-items: center;
        list-style: none;
        user-select: none;
      }
      details.task-details > summary::-webkit-details-marker { display: none; }
      .task-title-wrap { display: flex; align-items: center; gap: 8px; }
      .task-title-wrap::before {
        content: '\\25B6';
        display: inline-block;
        font-size: 11px;
        color: #1F4E79;
        transition: transform 0.15s ease-in-out;
      }
      details.task-details[open] > summary .task-title-wrap::before { transform: rotate(90deg); }
      .task-body { margin-top: 12px; padding-top: 10px; border-top: 1px solid #e6eaf0; }
      .section-subhdr {
        color: #1F4E79;
        font-weight: 600;
        margin: 14px 0 6px 0;
        border-bottom: 1px solid #e6eaf0;
        padding-bottom: 3px;
      }
    "))
  ),
  div(
    class = "app-header",
    h2("Technical Evaluation Generator"),
    p("Contract Year 2 Rates (14 JAN 2026 - 13 JAN 2027) | Word (.docx) & Excel Summary (.xlsx)")
  ),
  sidebarLayout(
    sidebarPanel(
      width = 4,
      tags$small(
        class = "text-muted",
        "Privacy note: Project metadata fields below are NOT saved in exported JSON files."
      ),
      br(), br(),
      textInput("project_title", "Contract Project Title", value = "NAS SPCC and SCP Plans"),
      fluidRow(
        column(6, textInput("contract_number", "Contract Number", value = "")),
        column(6, textInput("pid_number", "PID#", value = ""))
      ),
      fluidRow(
        column(6, textInput("to_whom", "TO", value = "")),
        column(6, textInput("type_of_con", "Type of Contract", value = ""))
      ),
      textInput("company_name", "Contractor", value = ""),
      textInput("prepared_by", "TE Prepared by", value = ""),
      checkboxInput("apply_labor_fee", "Apply 10% Labor Fee / Profit", value = TRUE),
      hr(),
      checkboxInput("has_cp", "Contractor Proposal (CP) Provided?", value = FALSE),
      conditionalPanel(
        condition = "input.has_cp == true",
        dateInput("proposal_date", "Proposal Date", value = Sys.Date()),
        actionButton("copy_all_ige_to_cp", "Copy All IGE to CP", icon = icon("copy"), class = "btn-default btn-sm")
      ),
      hr(),
      fluidRow(
        column(6, actionButton("add_task", "Add Task", icon = icon("plus"), class = "btn-primary", style = "width:100%;")),
        column(6, actionButton("remove_task", "Remove Last", icon = icon("minus"), style = "width:100%;"))
      ),
      hr(),
      div(
        class = "btn-block-group",
        downloadButton("dl_docx", "Download Word (.docx)", class = "btn-primary"),
        downloadButton("dl_xlsx", "Download Excel Summary (.xlsx)", class = "btn-default")
      ),
      hr(),
      div(
        class = "btn-block-group",
        downloadButton("save_json", "Save Progress (.json)", class = "btn-default")
      ),
      fileInput("load_json", "Resume from Saved JSON", accept = ".json")
    ),
    mainPanel(
      width = 8,
      uiOutput("rollup_summary"),
      uiOutput("task_cards")
    )
  )
)

server <- function(input, output, session) {
  tasks <- reactiveVal(list(make_task(1L)))
  ui_nonce <- reactiveVal(0L)
  registered_task_obs <- reactiveVal(integer(0))
  
  read_bucket_ui <- function(prefix, b, nonce = ui_nonce()) {
    tag_pref <- paste0(prefix, "_n", nonce)
    for (r in seq_along(roles)) {
      role_nm <- roles[r]
      val <- input[[paste0(tag_pref, "_hrs_", r)]]
      if (!is.null(val)) b$hrs[[role_nm]] <- safe_num(val, 0)
    }
    for (i in seq_len(nrow(travel_spec))) {
      id <- travel_spec$id[i]
      q  <- input[[paste0(tag_pref, "_tq_", id)]]
      rt <- input[[paste0(tag_pref, "_tr_", id)]]
      if (!is.null(q))  b$travel_qty[[id]]  <- safe_num(q, 0)
      if (!is.null(rt)) b$travel_rate[[id]] <- safe_num(rt, travel_spec$default_rate[i])
    }
    for (i in seq_len(nrow(odc_spec))) {
      id <- odc_spec$id[i]
      q  <- input[[paste0(tag_pref, "_oq_", id)]]
      rt <- input[[paste0(tag_pref, "_or_", id)]]
      if (!is.null(q))  b$odc_qty[[id]]  <- safe_num(q, 0)
      if (!is.null(rt)) b$odc_rate[[id]] <- safe_num(rt, odc_spec$default_rate[i])
    }
    ov <- input[[paste0(tag_pref, "_ov")]]
    if (!is.null(ov)) {
      ov_num <- safe_num(ov, 0)
      b$total_override <- if (ov_num > 0) ov_num else NA_real_
    }
    b
  }
  
  sync_tasks <- function(cur_tasks, nonce = ui_nonce()) {
    lapply(cur_tasks, function(t) {
      i <- as.integer(t$id)
      nm <- input[[paste0("t_name_", i, "_n", nonce)]]
      if (!is.null(nm)) t$name <- safe_chr(nm, "")
      t$ige <- read_bucket_ui(paste0("t_", i, "_ige"), t$ige, nonce = nonce)
      t$cp  <- read_bucket_ui(paste0("t_", i, "_cp"),  t$cp,  nonce = nonce)
      t
    })
  }
  
  observeEvent(input$has_cp, {
    tasks(sync_tasks(tasks(), nonce = ui_nonce()))
  }, ignoreInit = TRUE)
  
  observeEvent(input$add_task, {
    nonce <- ui_nonce()
    cur <- sync_tasks(tasks(), nonce = nonce)
    ids <- vapply(cur, function(t) as.integer(t$id), integer(1))
    next_id <- if (length(ids) == 0) 1L else max(ids) + 1L
    tasks(c(cur, list(make_task(next_id))))
  })
  
  observeEvent(input$remove_task, {
    nonce <- ui_nonce()
    cur <- sync_tasks(tasks(), nonce = nonce)
    if (length(cur) > 1) tasks(cur[-length(cur)])
  })
  
  observeEvent(input$copy_all_ige_to_cp, {
    nonce <- ui_nonce()
    cur <- sync_tasks(tasks(), nonce = nonce)
    cur <- lapply(cur, function(t) {
      t$cp <- copy_bucket(t$ige)
      t
    })
    tasks(cur)
    ui_nonce(nonce + 1L)
    showNotification("Copied IGE values to CP for all tasks.", type = "message")
  })
  
  observe({
    cur <- tasks()
    existing <- registered_task_obs()
    for (t in cur) {
      tid <- as.integer(t$id)
      if (!(tid %in% existing)) {
        local({
          my_id <- tid
          
          output[[paste0("hdr_name_", my_id)]] <- renderText({
            nonce <- ui_nonce()
            cur_list <- tasks()
            match_idx <- which(vapply(cur_list, function(tk) as.integer(tk$id), integer(1)) == my_id)
            pos <- if (length(match_idx) > 0) match_idx[1] else my_id
            nm <- input[[paste0("t_name_", my_id, "_n", nonce)]]
            if (is.null(nm) && length(match_idx) > 0) nm <- cur_list[[match_idx[1]]]$name
            format_task_label(pos, nm)
          })
          
          output[[paste0("hdr_amt_", my_id)]] <- renderText({
            nonce <- ui_nonce()
            cur_list <- tasks()
            match_idx <- which(vapply(cur_list, function(tk) as.integer(tk$id), integer(1)) == my_id)
            if (length(match_idx) == 0) return("")
            tk <- cur_list[[match_idx[1]]]
            fee_on <- isTRUE(input$apply_labor_fee)
            ige_live <- read_bucket_ui(paste0("t_", my_id, "_ige"), tk$ige, nonce = nonce)
            ige_amt  <- calc_bucket(ige_live, fee_on)$final_total
            if (isTRUE(input$has_cp)) {
              cp_live <- read_bucket_ui(paste0("t_", my_id, "_cp"), tk$cp, nonce = nonce)
              cp_amt  <- calc_bucket(cp_live, fee_on)$final_total
              sprintf("IGE: %s  |  CP: %s", fmt_usd(ige_amt), fmt_usd(cp_amt))
            } else {
              fmt_usd(ige_amt)
            }
          })
          
          for (side in c("ige", "cp")) {
            local({
              my_side <- side
              pref <- paste0("t_", my_id, "_", my_side)
              output[[paste0("subtot_", pref)]] <- renderText({
                nonce <- ui_nonce()
                cur_list <- tasks()
                match_idx <- which(vapply(cur_list, function(tk) as.integer(tk$id), integer(1)) == my_id)
                if (length(match_idx) == 0) return("")
                tk <- cur_list[[match_idx[1]]]
                b_live <- read_bucket_ui(pref, tk[[my_side]], nonce = nonce)
                c_res  <- calc_bucket(b_live, apply_labor_fee = isTRUE(input$apply_labor_fee))
                sprintf(
                  "Labor: %s  |  Travel: %s  |  ODC: %s  |  Calculated Total: %s",
                  fmt_usd(c_res$labor_tot), fmt_usd(c_res$travel_tot),
                  fmt_usd(c_res$odc_tot), fmt_usd(c_res$calc_total)
                )
              })
            })
          }
          
          observeEvent(input[[paste0("copy_ige_", my_id)]], {
            nonce <- ui_nonce()
            cur_list <- sync_tasks(tasks(), nonce = nonce)
            cur_list <- lapply(cur_list, function(tk) {
              if (as.integer(tk$id) == my_id) tk$cp <- copy_bucket(tk$ige)
              tk
            })
            tasks(cur_list)
            ui_nonce(nonce + 1L)
            showNotification(paste("Copied IGE to CP for Task", my_id), type = "message")
          }, ignoreInit = TRUE)
        })
        existing <- c(existing, tid)
      }
    }
    registered_task_obs(existing)
  })
  
  bucket_ui <- function(prefix, b, nonce = ui_nonce()) {
    tag_pref <- paste0(prefix, "_n", nonce)
    tagList(
      p(style = "margin-top:8px; color:#1F4E79;", strong(textOutput(paste0("subtot_", prefix), inline = TRUE))),
      numericInput(
        paste0(tag_pref, "_ov"),
        "Optional Total Override ($; 0 = use calculated)",
        value = if (is.na(b$total_override)) 0 else safe_num(b$total_override, 0),
        min = 0, step = 0.01
      ),
      div(class = "section-subhdr", "Labor Hours"),
      fluidRow(lapply(seq_along(roles), function(r) {
        role_nm <- roles[r]
        column(
          3,
          numericInput(
            paste0(tag_pref, "_hrs_", r),
            sprintf("%s ($%.2f)", role_nm, labor_rates[[role_nm]]),
            value = safe_num(b$hrs[[role_nm]], 0), min = 0, step = 0.5
          )
        )
      })),
      div(class = "section-subhdr", "Travel"),
      lapply(seq_len(nrow(travel_spec)), function(i) {
        id <- travel_spec$id[i]
        fluidRow(
          column(6, tags$small(travel_spec$label[i])),
          column(3, numericInput(
            paste0(tag_pref, "_tq_", id), paste0("Qty (", travel_spec$qty_unit[i], ")"),
            value = safe_num(b$travel_qty[[id]], 0), min = 0, step = 1
          )),
          column(3, numericInput(
            paste0(tag_pref, "_tr_", id), paste0("Rate (", travel_spec$rate_unit[i], ")"),
            value = safe_num(b$travel_rate[[id]], travel_spec$default_rate[i]), min = 0, step = 0.01
          ))
        )
      }),
      div(class = "section-subhdr", "Other Direct Costs"),
      lapply(seq_len(nrow(odc_spec)), function(i) {
        id <- odc_spec$id[i]
        fluidRow(
          column(6, tags$small(odc_spec$label[i])),
          column(3, numericInput(
            paste0(tag_pref, "_oq_", id), paste0("Qty (", odc_spec$qty_unit[i], ")"),
            value = safe_num(b$odc_qty[[id]], 0), min = 0, step = 1
          )),
          column(3, numericInput(
            paste0(tag_pref, "_or_", id), "Rate",
            value = safe_num(b$odc_rate[[id]], odc_spec$default_rate[i]), min = 0, step = 0.01
          ))
        )
      })
    )
  }
  
  output$rollup_summary <- renderUI({
    nonce <- ui_nonce()
    cur <- sync_tasks(tasks(), nonce = nonce)
    fee_on <- isTRUE(input$apply_labor_fee)
    ige_calcs <- lapply(cur, function(t) calc_bucket(t$ige, fee_on))
    ige_gt  <- sum(vapply(ige_calcs, `[[`, numeric(1), "final_total"))
    ige_lab <- sum(vapply(ige_calcs, `[[`, numeric(1), "labor_tot"))
    ige_trv <- sum(vapply(ige_calcs, `[[`, numeric(1), "travel_tot"))
    ige_odc <- sum(vapply(ige_calcs, `[[`, numeric(1), "odc_tot"))
    
    msg <- sprintf(
      "IGE Total: %s  (Labor: %s  |  Travel: %s  |  ODC: %s)",
      fmt_usd(ige_gt), fmt_usd(ige_lab), fmt_usd(ige_trv), fmt_usd(ige_odc)
    )
    if (isTRUE(input$has_cp)) {
      cp_calcs <- lapply(cur, function(t) calc_bucket(t$cp, fee_on))
      cp_gt  <- sum(vapply(cp_calcs, `[[`, numeric(1), "final_total"))
      cp_lab <- sum(vapply(cp_calcs, `[[`, numeric(1), "labor_tot"))
      cp_trv <- sum(vapply(cp_calcs, `[[`, numeric(1), "travel_tot"))
      cp_odc <- sum(vapply(cp_calcs, `[[`, numeric(1), "odc_tot"))
      msg <- paste0(
        msg,
        sprintf(
          "  —  CP Total: %s  (Labor: %s  |  Travel: %s  |  ODC: %s)",
          fmt_usd(cp_gt), fmt_usd(cp_lab), fmt_usd(cp_trv), fmt_usd(cp_odc)
        )
      )
    }
    div(class = "rollup-banner", msg)
  })
  
  output$task_cards <- renderUI({
    nonce <- ui_nonce()
    cur <- tasks()
    show_cp <- isTRUE(input$has_cp)
    
    lapply(seq_along(cur), function(idx) {
      t <- cur[[idx]]
      i <- as.integer(t$id)
      
      tags$details(
        class = "task-details",
        open = if (idx == 1L) "open" else NULL,
        tags$summary(
          tags$span(class = "task-title-wrap", textOutput(paste0("hdr_name_", i), inline = TRUE)),
          tags$span(textOutput(paste0("hdr_amt_", i), inline = TRUE))
        ),
        tags$div(
          class = "task-body",
          textInput(
            paste0("t_name_", i, "_n", nonce),
            paste0("Task ", idx, " Description"),
            value = safe_chr(t$name, ""), placeholder = "e.g., Site Visit"
          ),
          tabsetPanel(
            tabPanel("IGE", bucket_ui(paste0("t_", i, "_ige"), t$ige, nonce = nonce)),
            if (show_cp) {
              tabPanel(
                "Contractor Proposal (CP)",
                br(),
                actionButton(paste0("copy_ige_", i), "Copy IGE to CP for This Task", icon = icon("copy"), class = "btn-sm"),
                bucket_ui(paste0("t_", i, "_cp"), t$cp, nonce = nonce)
              )
            }
          )
        )
      )
    })
  })
  
  output$save_json <- downloadHandler(
    filename = function() {
      paste0("TechEval_state_", format(Sys.Date(), "%Y-%m-%d"), ".json")
    },
    content = function(file) {
      synced_tasks <- sync_tasks(tasks(), nonce = ui_nonce())
      serialized_tasks <- lapply(synced_tasks, function(t) {
        pack_bucket <- function(b) {
          list(
            hrs            = as.list(extract_bucket_vec(b$hrs, roles, rep(0, length(roles)))),
            travel_qty     = as.list(extract_bucket_vec(b$travel_qty, travel_spec$id, rep(0, nrow(travel_spec)))),
            travel_rate    = as.list(extract_bucket_vec(b$travel_rate, travel_spec$id, travel_spec$default_rate)),
            odc_qty        = as.list(extract_bucket_vec(b$odc_qty, odc_spec$id, rep(0, nrow(odc_spec)))),
            odc_rate       = as.list(extract_bucket_vec(b$odc_rate, odc_spec$id, odc_spec$default_rate)),
            total_override = if (is.na(b$total_override)) NULL else safe_num(b$total_override, NA_real_)
          )
        }
        list(
          id  = as.integer(t$id),
          name = safe_chr(t$name, ""),
          ige = pack_bucket(t$ige),
          cp  = pack_bucket(t$cp)
        )
      })
      state <- list(
        apply_labor_fee = isTRUE(input$apply_labor_fee),
        has_cp          = isTRUE(input$has_cp),
        proposal_date   = if (!is.null(input$proposal_date)) safe_chr(format(input$proposal_date, "%Y-%m-%d"), "") else NULL,
        tasks           = serialized_tasks
      )
      write_json(state, path = file, auto_unbox = TRUE, pretty = TRUE)
    }
  )
  
  observeEvent(input$load_json, {
    req(input$load_json$datapath)
    state <- tryCatch(
      fromJSON(input$load_json$datapath, simplifyVector = FALSE),
      error = function(e) {
        showNotification(paste("Invalid JSON file:", conditionMessage(e)), type = "error")
        NULL
      }
    )
    if (is.null(state) || is.null(state$tasks) || length(state$tasks) == 0) return()
    
    updateCheckboxInput(session, "apply_labor_fee", value = isTRUE(state$apply_labor_fee))
    updateCheckboxInput(session, "has_cp", value = isTRUE(state$has_cp))
    if (!is.null(state$proposal_date) && nzchar(safe_chr(state$proposal_date, ""))) {
      dt <- suppressWarnings(as.Date(safe_chr(state$proposal_date, "")))
      if (!is.na(dt)) updateDateInput(session, "proposal_date", value = dt)
    }
    
    restored <- lapply(seq_along(state$tasks), function(idx) {
      t <- state$tasks[[idx]]
      base <- make_task(as.integer(safe_num(t$id, idx)))
      base$name <- safe_chr(t$name, "")
      for (bucket_name in c("ige", "cp")) {
        b <- t[[bucket_name]]
        if (!is.null(b)) {
          base[[bucket_name]]$hrs <- extract_bucket_vec(
            b$hrs, roles, rep(0, length(roles))
          )
          base[[bucket_name]]$travel_qty <- extract_bucket_vec(
            b$travel_qty, travel_spec$id, rep(0, nrow(travel_spec))
          )
          base[[bucket_name]]$travel_rate <- extract_bucket_vec(
            b$travel_rate, travel_spec$id, travel_spec$default_rate
          )
          base[[bucket_name]]$odc_qty <- extract_bucket_vec(
            b$odc_qty, odc_spec$id, rep(0, nrow(odc_spec))
          )
          base[[bucket_name]]$odc_rate <- extract_bucket_vec(
            b$odc_rate, odc_spec$id, odc_spec$default_rate
          )
          ov <- suppressWarnings(as.numeric(b$total_override))
          base[[bucket_name]]$total_override <- if (length(ov) == 0 || is.na(ov) || !is.finite(ov) || ov <= 0) NA_real_ else ov
        }
      }
      base
    })
    
    tasks(restored)
    ui_nonce(ui_nonce() + 1L)
    showNotification("Loaded saved JSON (project metadata fields were not stored).", type = "message")
  })
  
  output$dl_docx <- downloadHandler(
    filename = function() {
      slug <- gsub("[^A-Za-z0-9_-]+", "_", safe_chr(input$contract_number, "contract"))
      if (!nzchar(slug)) slug <- "contract"
      paste0("Tech_Eval_", slug, ".docx")
    },
    content = function(file) {
      tryCatch({
        template_path <- file.path("templates", "_TE_templ.docx")
        if (!file.exists(template_path)) {
          stop(paste("Template not found:", template_path))
        }
        
        cur     <- sync_tasks(tasks(), nonce = ui_nonce())
        show_cp <- isTRUE(input$has_cp)
        fee_on  <- isTRUE(input$apply_labor_fee)
        
        ige_calcs <- lapply(cur, function(t) calc_bucket(t$ige, fee_on))
        ige_gt  <- sum(vapply(ige_calcs, `[[`, numeric(1), "final_total"))
        ige_lab <- sum(vapply(ige_calcs, `[[`, numeric(1), "labor_tot"))
        ige_trv <- sum(vapply(ige_calcs, `[[`, numeric(1), "travel_tot"))
        ige_odc <- sum(vapply(ige_calcs, `[[`, numeric(1), "odc_tot"))
        
        cp_calcs <- lapply(cur, function(t) calc_bucket(t$cp, fee_on))
        cp_lab_num <- if (show_cp) sum(vapply(cp_calcs, `[[`, numeric(1), "labor_tot")) else NA_real_
        cp_trv_num <- if (show_cp) sum(vapply(cp_calcs, `[[`, numeric(1), "travel_tot")) else NA_real_
        cp_odc_num <- if (show_cp) sum(vapply(cp_calcs, `[[`, numeric(1), "odc_tot")) else NA_real_
        cp_gt_num  <- if (show_cp) sum(vapply(cp_calcs, `[[`, numeric(1), "final_total")) else NA_real_
        
        prop_dt <- if (show_cp && !is.null(input$proposal_date)) {
          safe_chr(format(input$proposal_date, "%Y-%m-%d"), "ADD")
        } else {
          "ADD"
        }
        
        t1_df <- data.frame(
          IGE      = fmt_usd(ige_gt),
          Proposal = if (show_cp) fmt_usd(cp_gt_num) else "$",
          PNP      = "$",
          stringsAsFactors = FALSE, check.names = FALSE
        )
        ft1 <- style_te_table(t1_df, bold_last = FALSE, right_cols = 1:3, col_widths = c(2.1, 2.1, 2.1))
        
        t2_df <- data.frame(
          `Cost Element` = c("Negotiated CLINs-Labor", "Travel", "Other Direct Costs"),
          IGE      = c(fmt_usd(ige_lab), fmt_usd(ige_trv), fmt_usd(ige_odc)),
          Proposal = if (show_cp) c(fmt_usd(cp_lab_num), fmt_usd(cp_trv_num), fmt_usd(cp_odc_num)) else rep("$", 3),
          PNP      = rep("$", 3),
          stringsAsFactors = FALSE, check.names = FALSE
        )
        ft2 <- style_te_table(t2_df, bold_last = FALSE, right_cols = 2:4, col_widths = c(2.7, 1.2, 1.2, 1.2))
        
        # Table 3: Per-task IGE & CP breakdown with Total row
        t3_rows <- lapply(seq_along(cur), function(idx) {
          data.frame(
            Task     = format_task_label(idx, cur[[idx]]$name),
            IGE      = fmt_usd(ige_calcs[[idx]]$final_total),
            Proposal = if (show_cp) fmt_usd(cp_calcs[[idx]]$final_total) else "$",
            PNP      = "$",
            stringsAsFactors = FALSE, check.names = FALSE
          )
        })
        t3_total <- data.frame(
          Task     = "Total",
          IGE      = fmt_usd(ige_gt),
          Proposal = if (show_cp) fmt_usd(cp_gt_num) else "$",
          PNP      = "$",
          stringsAsFactors = FALSE, check.names = FALSE
        )
        t3_df <- do.call(rbind, c(t3_rows, list(t3_total)))
        ft3 <- style_te_table(t3_df, bold_last = TRUE, right_cols = 2:4, col_widths = c(2.7, 1.2, 1.2, 1.2))
        
        doc <- officer::read_docx(template_path)
        doc <- replace_anchor_with_flextable(doc, "<<TABLE_1>>", ft1)
        doc <- replace_anchor_with_flextable(doc, "<<TABLE_2>>", ft2)
        doc <- replace_anchor_with_flextable(doc, "<<TABLE_3>>", ft3)
        
        doc_sum <- officer::docx_summary(doc)
        if (!is.null(doc_sum$text) && any(grepl("<<TASK_BLOCKS>>", doc_sum$text, fixed = TRUE), na.rm = TRUE)) {
          doc <- officer::cursor_reach(doc, keyword = "<<TASK_BLOCKS>>")
          doc <- officer::body_remove(doc)
        }
        
        for (idx in seq_along(cur)) {
          t <- cur[[idx]]
          doc <- add_bold_line(doc, format_task_label(idx, t$name), size = 11, color = "#1F4E79")
          doc <- write_bucket_docx(doc, "IGE", t$ige, apply_labor_fee = fee_on)
          if (show_cp) {
            doc <- write_bucket_docx(doc, "CP", t$cp, apply_labor_fee = fee_on)
          }
        }
        
        replacements <- list(
          "<<PROJECT_TITLE>>"   = safe_chr(input$project_title, ""),
          "<<CONTRACT_NUMBER>>" = safe_chr(input$contract_number, ""),
          "<<TO_WHOM>>"         = safe_chr(input$to_whom, ""),
          "<<PID_NUMBER>>"      = safe_chr(input$pid_number, ""),
          "<<TYPE_OF_CON>>"     = safe_chr(input$type_of_con, ""),
          "<<COMPANY_NAME>>"    = safe_chr(input$company_name, ""),
          "<<GRAND_TOTAL>>"     = safe_chr(fmt_usd(ige_gt), "$0.00"),
          "<<TOTAL_LABOR>>"     = safe_chr(fmt_usd(ige_lab), "$0.00"),
          "<<TOTAL_TRAVEL>>"    = safe_chr(fmt_usd(ige_trv), "$0.00"),
          "<<TOTAL_ODC>>"       = safe_chr(fmt_usd(ige_odc), "$0.00"),
          "<<CP_GRAND_TOTAL>>"  = if (show_cp) fmt_usd(cp_gt_num) else "$",
          "<<CP_TOTAL_LABOR>>"  = if (show_cp) fmt_usd(cp_lab_num) else "$",
          "<<CP_TOTAL_TRAVEL>>" = if (show_cp) fmt_usd(cp_trv_num) else "$",
          "<<CP_TOTAL_ODC>>"    = if (show_cp) fmt_usd(cp_odc_num) else "$",
          "<<PROPOSAL_DATE>>"   = safe_chr(prop_dt, "ADD"),
          "<<PREPARED_BY>>"     = safe_chr(input$prepared_by, "")
        )
        
        for (tok in names(replacements)) {
          doc <- officer::body_replace_all_text(
            doc,
            old_value = as.character(tok),
            new_value = safe_chr(replacements[[tok]], ""),
            fixed = TRUE
          )
        }
        
        print(doc, target = file)
      }, error = function(e) {
        message("[dl_docx ERROR] ", conditionMessage(e))
        stop(e)
      })
    }
  )
  
  output$dl_xlsx <- downloadHandler(
    filename = function() {
      slug <- gsub("[^A-Za-z0-9_-]+", "_", safe_chr(input$contract_number, "contract"))
      if (!nzchar(slug)) slug <- "contract"
      paste0("Tech_Eval_", slug, "_Summary.xlsx")
    },
    content = function(file) {
      cur     <- sync_tasks(tasks(), nonce = ui_nonce())
      show_cp <- isTRUE(input$has_cp)
      fee_on  <- isTRUE(input$apply_labor_fee)
      meta <- list(
        project_title   = safe_chr(input$project_title, ""),
        contract_number = safe_chr(input$contract_number, ""),
        to_whom         = safe_chr(input$to_whom, ""),
        pid_number      = safe_chr(input$pid_number, ""),
        type_of_con     = safe_chr(input$type_of_con, ""),
        company_name    = safe_chr(input$company_name, ""),
        prepared_by     = safe_chr(input$prepared_by, ""),
        proposal_date   = if (show_cp && !is.null(input$proposal_date)) safe_chr(format(input$proposal_date, "%Y-%m-%d"), "") else ""
      )
      build_excel_summary(file, cur, meta, show_cp, fee_on)
    }
  )
}

shinyApp(ui, server)
