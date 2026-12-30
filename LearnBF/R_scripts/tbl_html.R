# tbl_html(): minimal HTML table (base R only, no package dependencies)
tbl_html <- function(
    x,
    col.names          = NULL,
    row.names          = NULL,
    align              = "l",
    header_above       = NULL,
    header_above_css   = "",
    header_above_align = "c",
    header_css         = "",
    row_css            = NULL,
    col_css            = NULL,
    merge_cols         = NULL)
{
  align_css <- c(l = "left", c = "center", r = "right")

  css <- function(...)
  {
    p <- trimws(c(...))
    p <- p[!is.na(p) & nzchar(p)]
    if (length(p) == 0) return("")
    paste(ifelse(grepl(";$", p), p, paste0(p, ";")), collapse = " ")
  }
  attr_style <- function(s) if (nzchar(s)) paste0(" style=\"", s, "\"") else ""

  # Character matrix of cell contents:
  m <- as.matrix(x)
  m <- matrix(as.character(m), nrow = nrow(m), ncol = ncol(m))
  m[is.na(m)] <- ""
  nr <- nrow(m)

  al <- rep_len(strsplit(align, "")[[1]], ncol(m))
  if (!is.null(row.names)) {
    m  <- cbind(as.character(row.names), m)
    al <- c("l", al)
    if (!is.null(col.names)) col.names <- c("", col.names)
  }
  nc <- ncol(m)

  row_css <- if (is.null(row_css)) rep("", nr) else rep_len(row_css, nr)
  row_css[is.na(row_css)] <- ""
  col_css_j <- rep("", nc)
  if (!is.null(col_css)) col_css_j[as.integer(names(col_css))] <- col_css

  # rowspan matrix (0 = cell absorbed by the cell above, k = cell spans k rows):
  span <- matrix(1L, nr, nc)
  for (j in merge_cols) {
    g          <- cumsum(c(TRUE, m[-1, j] != m[-nr, j]))
    first      <- !duplicated(g)
    span[, j]  <- ifelse(first, tabulate(g)[g], 0L)
  }

  out <- c(paste0("<table class=\"table\" ",
                  "style=\"width: auto !important; margin-left: auto; margin-right: auto;\">"))

  # Header:
  if (!is.null(header_above) || !is.null(col.names)) out <- c(out, "<thead>")
  if (!is.null(header_above)) {
    nm     <- names(header_above)
    if (is.null(nm)) nm <- rep("", length(header_above))
    labels <- ifelse(nm == "", as.character(header_above), nm)
    spans  <- ifelse(nm == "", 1L, suppressWarnings(as.integer(header_above)))
    cells  <- ifelse(
      nzchar(labels),
      paste0("<th", attr_style(css("border-bottom: hidden", "padding-bottom: 0", "padding-left: 3px",
                                    "padding-right: 3px", paste0("text-align: ", align_css[[header_above_align]]),
                                    header_above_css)),
             " colspan=\"", spans, "\">", labels, "</th>"),
      paste0("<th", attr_style("empty-cells: hide; border-bottom: hidden;"), " colspan=\"", spans, "\"></th>"))
    out <- c(out, "<tr>", cells, "</tr>")
  }
  if (!is.null(col.names)) {
    out <- c(out, "<tr>",
             paste0("<th", vapply(al, function(a) attr_style(css(paste0("text-align: ", align_css[[a]]), header_css)), ""),
                    ">", col.names, "</th>"),
             "</tr>")
  }
  if (!is.null(header_above) || !is.null(col.names)) out <- c(out, "</thead>")

  # Body:
  out <- c(out, "<tbody>")
  for (i in seq_len(nr)) {
    cells <- character(0)
    for (j in seq_len(nc)) {
      if (span[i, j] == 0L) next
      merged <- span[i, j] > 1L
      st     <- css(paste0("text-align: ", align_css[[al[j]]]), col_css_j[j], row_css[i],
                    if (merged) "vertical-align: middle !important")
      cells  <- c(cells, paste0("<td", attr_style(st),
                                if (merged) paste0(" rowspan=\"", span[i, j], "\"") else "",
                                ">", m[i, j], "</td>"))
    }
    out <- c(out, "<tr>", cells, "</tr>")
  }
  out <- c(out, "</tbody>", "</table>")

  paste(out, collapse = "\n")
}


