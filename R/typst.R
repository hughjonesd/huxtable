# Typst printing ------------------------------------------------------------------

#' @export
#'
#' @rdname to_typst
print_typst <- function(ht, ...) {
  cat(to_typst(ht, ...))
}


#' Create Typst markup representing a huxtable
#'
#' These functions print or return a Typst table.
#'
#' Consecutive header rows form a single header. Separate groups of header
#' rows stay in place and require Typst 0.14.0 or later.
#'
#' @param ht A huxtable.
#' @param ... Arguments passed to methods. Not currently used.
#'
#' @return `to_typst` returns a Typst string. `print_typst` prints the string and returns `NULL`.
#' @export
#'
#' @family printing functions
#'
#' @examples
#' ht <- huxtable(a = 1:3, b = letters[1:3])
#' to_typst(ht)
to_typst <- function(ht, ...) {
  if (!check_positive_dims(ht)) {
    return("")
  }

  contents <- clean_contents(ht, output_type = "typst")
  shadow <- matrix(display_cells(ht)$shadowed, nrow(ht), ncol(ht))
  table_opts <- typst_table_options(ht)
  table_start <- paste0("table(\n  ", paste(table_opts, collapse = ",\n  "), ",\n")

  cells <- matrix("", nrow(ht), ncol(ht))

  for (row in seq_len(nrow(ht))) {
    for (col in seq_len(ncol(ht))) {
      if (!shadow[row, col]) {
        cells[row, col] <- typst_cell(
          ht = ht,
          row = row,
          col = col,
          content = contents[row, col]
        )
      }
    }
  }

  row_strings <- apply(cells, 1, function(x) paste(x[x != ""], collapse = ", "))

  # Omit rows completely covered by merged cells.
  visible <- nzchar(row_strings)
  row_strings <- row_strings[visible]
  headers <- header_rows(ht)[visible]

  # Wrap each consecutive run of header rows in place.
  if (any(headers)) {
    changes <- diff(c(FALSE, headers, FALSE))
    starts <- which(changes == 1)
    ends <- which(changes == -1) - 1L
    row_strings[headers] <- paste0("  ", row_strings[headers])
    row_strings[starts] <- paste0("table.header(\n  ", row_strings[starts])
    row_strings[ends] <- paste0(row_strings[ends], "\n  )")
  }

  notes <- sanitize(table_notes(ht), "typst")
  cell_notes <- resolve_cell_notes(ht)
  if (length(cell_notes$notes) > 0L) {
    note_markers <- sanitize(cell_notes$markers, "typst")
    note_text <- sanitize(cell_notes$notes, "typst")
    notes <- c(
      notes,
      paste0("#super[", note_markers, "] #h(0.2em) ", note_text)
    )
  }
  footer_block <- ""
  if (length(notes) > 0L) {
    note_cells <- sprintf(
      "    table.cell(colspan: %d, align: left)[%s]",
      ncol(ht), notes
    )
    footer_block <- paste0(
      "  table.footer(\n",
      "    repeat: false,\n",
      paste0(note_cells, collapse = ",\n"),
      "\n  ),\n"
    )
  }

  result <- paste0(
    table_start,
    paste0("  ", row_strings, collapse = ",\n"),
    if (nzchar(footer_block)) ",\n" else "",
    footer_block,
    "\n)"
  )

  w <- width(ht)
  h <- height(ht)
  if (!is.na(w) || !is.na(h)) {
    dims <- c()
    if (!is.na(w)) {
      if (is.numeric(w)) {
        w <- paste0(w * 100, "%")
      }
      dims <- c(dims, sprintf("width: %s", w))
    }
    if (!is.na(h)) {
      if (is.numeric(h)) {
        h <- paste0(h * 100, "%")
      }
      dims <- c(dims, sprintf("height: %s", h))
    }
    result <- sprintf("block(%s)[#%s]", paste(dims, collapse = ", "), result)
  }

  result <- typst_figure(ht, result)

  if (using_quarto()) {
    result <- paste("\n\n```{=typst}\n", result, "\n```\n\n")
  }

  result
}

# helpers -----------------------------------------------------------------------


#' Build options for a Typst table
#'
#' @param ht A huxtable.
#'
#' @return Character vector of table options to be passed to `#table`.
#' @noRd
typst_table_options <- function(ht) {
  col_w <- col_width(ht)
  if (is.numeric(col_w)) {
    col_w_str <- ifelse(is.na(col_w), "auto", paste0(col_w, "fr"))
  } else {
    col_w_str <- ifelse(is.na(col_w), "auto", col_w)
  }

  w <- width(ht)
  if (!is.na(w) && all(is.na(col_w))) {
    col_w_str <- rep("1fr", ncol(ht))
  }

  table_opts <- c(paste0("columns: (", paste(col_w_str, collapse = ", "), ")"))

  row_h <- row_height(ht)
  if (is.numeric(row_h)) {
    row_h_str <- ifelse(is.na(row_h), "auto", paste0(row_h, "fr"))
  } else {
    row_h_str <- ifelse(is.na(row_h), "auto", row_h)
  }

  h <- height(ht)
  if (!is.na(h) && all(is.na(row_h))) {
    row_h_str <- rep("1fr", nrow(ht))
  }

  if (!all(is.na(row_h)) || !is.na(h)) {
    table_opts <- c(table_opts, paste0("rows: (", paste(row_h_str, collapse = ", "), ")"))
  }

  pos <- position(ht)
  if (!is.na(pos) && pos %in% c("left", "right")) {
    align <- pos
    table_opts <- c(table_opts, sprintf("align: %s", align))
  }

  table_opts <- c(table_opts, "stroke: none")

  bg <- table_background_color(ht)
  if (!is.na(bg)) table_opts <- c(table_opts, sprintf("fill: rgb(%s)", format_color(bg)))

  table_opts
}


#' Surround text by a typst figure
#'
#' @noRd
typst_figure <- function(ht, text) {
  caption_data <- resolve_caption(ht, "typst")
  lab <- caption_data$label
  cap <- if (is.na(caption_data$text)) {
    "none"
  } else {
    cap_body <- sanitize(caption_data$text, type = "typst")

    vpos <- get_caption_vpos(ht)
    hpos <- get_caption_hpos(ht)

    cap_width <- caption_width(ht)
    if (!is.na(cap_width)) {
      if (is.numeric(cap_width)) {
        cap_width <- paste0(cap_width * 100, "%")
      }
      cap_body <- sprintf("block(width: %s)[%s]", cap_width, cap_body)
    }

    cap_body <- sprintf("align(%s)[%s]", hpos, cap_body)

    sprintf("figure.caption(position: %s, %s)", vpos, cap_body)
  }

  cap <- sprintf("caption: %s", cap)

  lab <- if (is.na(lab)) "" else sprintf(" <%s>", lab)

  fig <- paste0(
    "#figure(\n",
    text,
    ",\n",
    cap,
    "\n",
    ")",
    lab
  )

  if (breakable(ht)) {
    fig <- paste(
      "#[",
      "#show figure: set block(breakable: true)",
      "#show table.cell: set table.cell(breakable: false)",
      fig,
      "]",
      sep = "\n"
    )
  }

  return(fig)
}


#' Create a Typst table cell
#'
#' @param ht A huxtable.
#' @param row Row index of the cell.
#' @param col Column index of the cell.
#' @param content Cell contents as a string.
#'
#' @return A single Typst cell string, e.g. `cell()[...]`.
#' @noRd
typst_cell <- function(ht, row, col, content) {
  opts <- typst_cell_options(ht = ht, row = row, col = col)
  text <- typst_cell_text(ht, row, col, content)
  cell_opts <- if (length(opts) > 0) {
    sprintf("(%s)", paste(opts, collapse = ", "))
  } else {
    ""
  }
  sprintf("table.cell%s[%s]", cell_opts, text)
}

#' Derive Typst cell options
#'
#' @param ht A huxtable.
#' @param row Row index.
#' @param col Column index.
#'
#' @return Character vector of cell options (possibly empty).
#' @noRd
typst_cell_options <- function(ht, row, col) {
  opts <- c()

  rowspan <- rowspan(ht)[row, col]
  colspan <- colspan(ht)[row, col]
  if (rowspan > 1) opts <- c(opts, sprintf("rowspan: %d", rowspan))
  if (colspan > 1) opts <- c(opts, sprintf("colspan: %d", colspan))

  horizontal_align <- real_align(ht)[row, col]
  vertical_align <- valign(ht)[row, col]
  vertical_align <- c(top = "top", middle = "horizon", bottom = "bottom")[vertical_align]
  if (!is.na(vertical_align)) {
    opts <- c(opts, sprintf("align: (%s + %s)", horizontal_align, vertical_align))
  } else if (!is.na(horizontal_align)) {
    opts <- c(opts, sprintf("align: %s", horizontal_align))
  }

  bg <- background_color(ht)[row, col]
  if (!is.na(bg)) {
    opts <- c(opts, sprintf("fill: rgb(%s)", format_color(bg)))
  }

  pads <- c(
    top    = top_padding(ht)[row, col],
    right  = right_padding(ht)[row, col],
    bottom = bottom_padding(ht)[row, col],
    left   = left_padding(ht)[row, col]
  )
  default_pad <- 6
  if (!all(is.na(pads)) && any(pads != default_pad)) {
    if (length(unique(pads)) == 1) {
      opts <- c(opts, sprintf("inset: %.4gpt", pads[[1]]))
    } else {
      pad_parts <- sprintf("%s: %.4gpt", names(pads), pads)
      pad_parts <- pad_parts[!is.na(pads)]
      opts <- c(opts, sprintf("inset: (%s)", paste(pad_parts, collapse = ", ")))
    }
  }

  stroke <- typst_stroke(ht, row, col)
  if (length(stroke)) opts <- c(opts, stroke)

  opts
}

#' Construct a Typst stroke declaration
#'
#' @param ht A huxtable.
#' @param row Row index.
#' @param col Column index.
#'
#' @return A single `stroke` option or `NULL` if no borders are set.
#' @noRd
typst_stroke <- function(ht, row, col) {
  tb <- brdr_thickness(top_border(ht))[row, col]
  rb <- brdr_thickness(right_border(ht))[row, col]
  bb <- brdr_thickness(bottom_border(ht))[row, col]
  lb <- brdr_thickness(left_border(ht))[row, col]
  tbs <- top_border_style(ht)[row, col]
  rbs <- right_border_style(ht)[row, col]
  bbs <- bottom_border_style(ht)[row, col]
  lbs <- left_border_style(ht)[row, col]
  tbc <- format_color(top_border_color(ht)[row, col], default = "black")
  rbc <- format_color(right_border_color(ht)[row, col], default = "black")
  bbc <- format_color(bottom_border_color(ht)[row, col], default = "black")
  lbc <- format_color(left_border_color(ht)[row, col], default = "black")

  stroke_side <- function(thickness, style, color) {
    if (is.na(style) || style == "solid") {
      sprintf("stroke(thickness: %.4gpt, paint: rgb(%s))", thickness, color)
    } else {
      dash_styles <- c(dashed = "dashed", dotted = "dotted")
      dash <- dash_styles[style]
      if (is.na(dash)) {
        sprintf("stroke(thickness: %.4gpt, paint: rgb(%s))", thickness, color)
      } else {
        sprintf("stroke(thickness: %.4gpt, paint: rgb(%s), dash: \"%s\")", thickness, color, dash)
      }
    }
  }

  stroke_parts <- c()
  if (tb > 0) stroke_parts <- c(stroke_parts, sprintf("top: %s", stroke_side(tb, tbs, tbc)))
  if (rb > 0) stroke_parts <- c(stroke_parts, sprintf("right: %s", stroke_side(rb, rbs, rbc)))
  if (bb > 0) stroke_parts <- c(stroke_parts, sprintf("bottom: %s", stroke_side(bb, bbs, bbc)))
  if (lb > 0) stroke_parts <- c(stroke_parts, sprintf("left: %s", stroke_side(lb, lbs, lbc)))

  if (length(stroke_parts) > 0) {
    sprintf("stroke: (%s)", paste(stroke_parts, collapse = ", "))
  } else {
    NULL
  }
}

#' Apply text styling for a Typst cell
#'
#' @param ht A huxtable.
#' @param row Row index.
#' @param col Column index.
#' @param cell_text The cell's content string.
#'
#' @return A string containing Typst markup for the styled text.
#' @noRd
typst_cell_text <- function(ht, row, col, cell_text) {
  text_opts <- c()
  if (bold(ht)[row, col]) text_opts <- c(text_opts, "weight: \"bold\"")
  if (italic(ht)[row, col]) text_opts <- c(text_opts, "style: \"italic\"")
  if (!is.na(fs <- font_size(ht)[row, col])) text_opts <- c(text_opts, sprintf("size: %.4gpt", fs))
  if (!is.na(f <- font(ht)[row, col])) text_opts <- c(text_opts, sprintf("font: \"%s\"", f))
  if (!is.na(tc <- text_color(ht)[row, col])) text_opts <- c(text_opts, sprintf("fill: rgb(%s)", format_color(tc)))

  if (length(text_opts) > 0) {
    text <- sprintf("#text(%s)[%s]", paste(text_opts, collapse = ", "), cell_text)
  } else {
    text <- cell_text
  }

  if (!wrap(ht)[row, col]) {
    text <- sprintf("#block(breakable: false)[%s]", text)
  }

  rot <- rotation(ht)[row, col]
  if (!is.na(rot) && rot != 0) {
    text <- sprintf("#rotate(%.4gdeg)[%s]", rot, text)
  }

  text
}
