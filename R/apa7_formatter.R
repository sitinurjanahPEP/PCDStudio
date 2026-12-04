# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# APA 7th Edition Academic Formatting & Typography Engine
# Module: R/apa7_formatter.R -- Research Edition v2.0.0
# ==============================================================================

#' Format Numeric Value According to APA 7th Edition Rules
#'
#' @description Implements APA 7 rules for numbers:
#' - Statistics that cannot exceed 1.0 (e.g., p-values, correlations, proportions,
#'   reliability coefficients, SRMSR, RMSEA, Cohen's h) omit the leading zero (e.g., .05, .82).
#' - Statistics that can exceed 1.0 (e.g., sample size, mean, SD, AIC, BIC, Chi-Square,
#'   deviance, Wald, degrees of freedom) retain the leading zero (e.g., 0.45, 12.30).
#'
#' @param val Numeric value or vector
#' @param type Statistic type ("bounded", "unbounded", "integer", "p_value")
#' @param digits Number of decimal places (default 2 or 3)
#' @return Formatted character string or vector
pcds_apa7_num <- function(val, type = c("bounded", "unbounded", "integer", "p_value"), digits = 2) {
  type <- match.arg(type)
  if (length(val) == 0) return(character(0))

  vapply(val, function(x) {
    if (is.null(x) || is.na(x)) return("NA")
    if (!is.numeric(x)) return(as.character(x))

    if (type == "integer") {
      return(formatC(round(x), format = "d", big.mark = ","))
    }

    if (type == "p_value") {
      if (x < .001) return("< .001")
      formatted <- sprintf(paste0("%.", digits, "f"), x)
      return(sub("^0\\.", ".", formatted))
    }

    formatted <- sprintf(paste0("%.", digits, "f"), x)

    if (type == "bounded") {
      # Strip leading zero if abs(x) < 1
      if (abs(x) < 1 && abs(x) > 0) {
        if (x < 0) {
          return(sub("^-0\\.", "-.", formatted))
        } else {
          return(sub("^0\\.", ".", formatted))
        }
      }
    }

    formatted
  }, character(1))
}

#' Bilingual Statistical Glossary & Label Translator
#'
#' @param term Internal dictionary key
#' @param lang Language code ("en" or "id")
#' @return Translated label string
pcds_apa7_term <- function(term, lang = c("en", "id")) {
  lang <- match.arg(lang)

  dict <- list(
    table = list(en = "Table", id = "Tabel"),
    figure = list(en = "Figure", id = "Gambar"),
    note = list(en = "Note.", id = "Catatan."),
    model_fit = list(en = "Model Fit Statistics", id = "Statistik Kecocokan Model"),
    item_params = list(en = "Item Parameter Estimates", id = "Estimasi Parameter Butir"),
    q_matrix = list(en = "Q-Matrix Incidence Specification", id = "Spesifikasi Matriks-Q"),
    item_fit = list(en = "Item Fit Diagnostics", id = "Diagnostik Kecocokan Butir"),
    model_comp = list(en = "Model Comparison & Relative Information Criteria", id = "Perbandingan Model dan Kriteria Informasi"),
    prevalence = list(en = "Latent Attribute Mastery Prevalence", id = "Prevalensi Penguasaan Atribut Laten"),
    uncertainty = list(en = "Classification Accuracy and Diagnostic Uncertainty", id = "Akurasi Klasifikasi dan Ketidakpastian Diagnostik"),
    cohort_comp = list(en = "Comparative Cohort Analysis & Standardized Shifts", id = "Analisis Komparatif Kohor dan Pergeseran Terstandar"),
    sample_size = list(en = "Sample Size (N)", id = "Ukuran Sampel (N)"),
    items = list(en = "Number of Items (J)", id = "Jumlah Butir (J)"),
    attributes = list(en = "Number of Attributes (K)", id = "Jumlah Atribut (K)"),
    converged = list(en = "Convergence Status", id = "Status Konvergensi"),
    deviance = list(en = "Deviance (-2LL)", id = "Devians (-2LL)"),
    aic = list(en = "Akaike Information Criterion (AIC)", id = "Kriteria Informasi Akaike (AIC)"),
    bic = list(en = "Bayesian Information Criterion (BIC)", id = "Kriteria Informasi Bayesian (BIC)"),
    srmsr = list(en = "Standardized Root Mean Square Residual (SRMSR)", id = "SRMSR Terstandar"),
    m2 = list(en = "M2 Limited-Information Statistic", id = "Statistik Informasi-Terbatas M2"),
    rmsea2 = list(en = "RMSEA_2 Fit Index", id = "Indeks Kecocokan RMSEA_2"),
    slipping = list(en = "Slipping (s)", id = "Slipping (s)"),
    guessing = list(en = "Guessing (g)", id = "Guessing (g)"),
    pvaf = list(en = "Proportion of Variance Accounted For (PVAF)", id = "Proporsi Varians Terjelaskan (PVAF)"),
    cohen_h = list(en = "Cohen's h Effect Size", id = "Ukuran Efek Cohen's h")
  )

  if (!is.null(dict[[term]]) && !is.null(dict[[term]][[lang]])) {
    return(dict[[term]][[lang]])
  }
  term
}

#' Generate APA 7 Compliant Table in HTML Format
#'
#' @description Renders a table strictly adhering to APA 7 style:
#' - Table number in bold on its own line ("Table 1")
#' - Table title in italics with title case ("*Model Fit Statistics for Calibrated CDMs*")
#' - Top border (1.5pt solid), bottom of header row (0.75pt solid), bottom table border (1.5pt solid)
#' - No vertical grid lines
#' - Note paragraph below table with italicized "Note."
#'
#' @param df Data frame to display
#' @param table_num Integer table number
#' @param title Table title
#' @param note Explanatory table note
#' @param lang Language ("en" or "id")
#' @return HTML character string
pcds_apa7_html_table <- function(df, table_num, title, note = NULL, lang = c("en", "id")) {
  lang <- match.arg(lang)
  tbl_word <- pcds_apa7_term("table", lang)
  note_word <- pcds_apa7_term("note", lang)

  if (is.null(df) || nrow(df) == 0) {
    return(paste0("<p class='apa7-empty'><em>No data available for ", tbl_word, " ", table_num, ".</em></p>"))
  }

  headers <- paste0("<th style='border-top: 1.5pt solid #000; border-bottom: 0.75pt solid #000; padding: 6px 12px; text-align: left; font-weight: 600; font-family: \"Times New Roman\", Times, serif; font-size: 11pt;'>",
                    colnames(df), "</th>", collapse = "")

  rows <- vapply(seq_len(nrow(df)), function(i) {
    cells <- paste0("<td style='padding: 5px 12px; font-family: \"Times New Roman\", Times, serif; font-size: 10.5pt; text-align: left; border: none;'>",
                    df[i, ], "</td>", collapse = "")
    paste0("<tr>", cells, "</tr>")
  }, character(1))

  note_html <- if (!is.null(note) && nzchar(note)) {
    paste0("<div style='font-family: \"Times New Roman\", Times, serif; font-size: 10pt; line-height: 1.4; margin-top: 6px;'><em>",
           note_word, "</em> ", note, "</div>")
  } else ""

  paste0(
    "<div class='apa7-table-wrapper' style='margin: 24px 0 32px 0;'>\n",
    "  <div style='font-family: \"Times New Roman\", Times, serif; font-size: 11pt; font-weight: bold; margin-bottom: 2px;'>",
    tbl_word, " ", table_num,
    "</div>\n",
    "  <div style='font-family: \"Times New Roman\", Times, serif; font-size: 11pt; font-style: italic; margin-bottom: 10px;'>",
    title,
    "</div>\n",
    "  <table style='width: 100%; border-collapse: collapse; border-bottom: 1.5pt solid #000; margin-bottom: 4px;'>\n",
    "    <thead>\n      <tr>", headers, "</tr>\n    </thead>\n",
    "    <tbody>\n      ", paste(rows, collapse = "\n      "), "\n    </tbody>\n",
    "  </table>\n",
    "  ", note_html, "\n",
    "</div>"
  )
}

#' Generate APA 7 Compliant Table in LaTeX (booktabs) Format
#'
#' @param df Data frame to format
#' @param table_num Integer table number
#' @param title Table title
#' @param note Explanatory note
#' @param label LaTeX cross-reference label
#' @param lang Language ("en" or "id")
#' @return LaTeX string
pcds_apa7_latex_table <- function(df, table_num, title, note = NULL, label = NULL, lang = c("en", "id")) {
  lang <- match.arg(lang)
  note_word <- pcds_apa7_term("note", lang)
  lbl_str <- if (!is.null(label)) paste0("\\label{", label, "}\n") else ""

  if (is.null(df) || nrow(df) == 0) return("% No data for table\n")

  ncols <- ncol(df)
  col_align <- paste(rep("l", ncols), collapse = "")

  # Clean strings for LaTeX
  clean_tex <- function(x) {
    x <- gsub("%", "\\\\%", x)
    x <- gsub("_", "\\\\_", x)
    x <- gsub("&", "\\\\&", x)
    x
  }

  col_headers <- paste(clean_tex(colnames(df)), collapse = " & ")

  row_lines <- vapply(seq_len(nrow(df)), function(i) {
    vals <- vapply(df[i, ], function(v) clean_tex(as.character(v)), character(1))
    paste0(paste(vals, collapse = " & "), " \\\\")
  }, character(1))

  note_tex <- if (!is.null(note) && nzchar(note)) {
    paste0("\\begin{tablenotes}[flushleft]\n\\small\n\\item \\textit{", note_word, "} ", clean_tex(note), "\n\\end{tablenotes}\n")
  } else ""

  paste0(
    "\\begin{table}[htbp]\n",
    "\\centering\n",
    "\\caption{\\textit{", clean_tex(title), "}}\n",
    lbl_str,
    "\\begin{threeparttable}\n",
    "\\begin{tabular}{", col_align, "}\n",
    "\\toprule\n",
    col_headers, " \\\\\n",
    "\\midrule\n",
    paste(row_lines, collapse = "\n"), "\n",
    "\\bottomrule\n",
    "\\end{tabular}\n",
    note_tex,
    "\\end{threeparttable}\n",
    "\\end{table}\n"
  )
}

#' Generate APA 7 Compliant Table XML for OpenXML (.docx)
#'
#' @param df Data frame to format
#' @param table_num Integer table number
#' @param title Table title
#' @param note Explanatory note
#' @param lang Language ("en" or "id")
#' @return WordprocessingML character string
pcds_apa7_docx_table <- function(df, table_num, title, note = NULL, lang = c("en", "id")) {
  lang <- match.arg(lang)
  tbl_word <- pcds_apa7_term("table", lang)
  note_word <- pcds_apa7_term("note", lang)

  if (is.null(df) || nrow(df) == 0) return("")

  # XML escape
  xml_esc <- function(s) {
    s <- gsub("&", "&amp;", s)
    s <- gsub("<", "&lt;", s)
    s <- gsub(">", "&gt;", s)
    s <- gsub("\"", "&quot;", s)
    s
  }

  # Caption paragraphs
  caption_xml <- paste0(
    "<w:p><w:pPr><w:spacing w:after=\"60\"/></w:pPr>",
    "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:b/><w:sz w:val=\"22\"/></w:rPr>",
    "<w:t>", xml_esc(paste0(tbl_word, " ", table_num)), "</w:t></w:r></w:p>\n",
    "<w:p><w:pPr><w:spacing w:after=\"160\"/></w:pPr>",
    "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:i/><w:sz w:val=\"22\"/></w:rPr>",
    "<w:t>", xml_esc(title), "</w:t></w:r></w:p>\n"
  )

  # Header XML
  header_cells <- vapply(colnames(df), function(col) {
    paste0(
      "<w:tc><w:tcPr><w:tcBorders>",
      "<w:top w:val=\"single\" w:sz=\"12\" w:space=\"0\" w:color=\"000000\"/>",
      "<w:bottom w:val=\"single\" w:sz=\"6\" w:space=\"0\" w:color=\"000000\"/>",
      "<w:left w:val=\"none\"/><w:right w:val=\"none\"/>",
      "</w:tcBorders></w:tcPr>",
      "<w:p><w:pPr><w:jc w:val=\"left\"/><w:spacing w:before=\"80\" w:after=\"80\"/></w:pPr>",
      "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:b/><w:sz w:val=\"20\"/></w:rPr>",
      "<w:t>", xml_esc(as.character(col)), "</w:t></w:r></w:p></w:tc>"
    )
  }, character(1))
  header_row <- paste0("<w:tr><w:trPr><w:tblHeader/></w:trPr>", paste(header_cells, collapse = ""), "</w:tr>")

  # Data Rows XML
  N_rows <- nrow(df)
  body_rows <- vapply(seq_len(N_rows), function(i) {
    is_last <- (i == N_rows)
    cells <- vapply(seq_len(ncol(df)), function(j) {
      val <- as.character(df[i, j])
      border_bottom <- if (is_last) "<w:bottom w:val=\"single\" w:sz=\"12\" w:space=\"0\" w:color=\"000000\"/>" else "<w:bottom w:val=\"none\"/>"
      paste0(
        "<w:tc><w:tcPr><w:tcBorders>",
        border_bottom,
        "<w:top w:val=\"none\"/><w:left w:val=\"none\"/><w:right w:val=\"none\"/>",
        "</w:tcBorders></w:tcPr>",
        "<w:p><w:pPr><w:jc w:val=\"left\"/><w:spacing w:before=\"60\" w:after=\"60\"/></w:pPr>",
        "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:sz w:val=\"20\"/></w:rPr>",
        "<w:t>", xml_esc(val), "</w:t></w:r></w:p></w:tc>"
      )
    }, character(1))
    paste0("<w:tr>", paste(cells, collapse = ""), "</w:tr>")
  }, character(1))

  # Table container
  tbl_xml <- paste0(
    "<w:tbl>\n",
    "<w:tblPr><w:tblW w:w=\"5000\" w:type=\"pct\"/><w:tblLayout w:type=\"autofit\"/></w:tblPr>\n",
    header_row, "\n",
    paste(body_rows, collapse = "\n"), "\n",
    "</w:tbl>\n"
  )

  # Note paragraph
  note_xml <- if (!is.null(note) && nzchar(note)) {
    paste0(
      "<w:p><w:pPr><w:spacing w:before=\"120\" w:after=\"240\"/></w:pPr>",
      "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:i/><w:sz w:val=\"19\"/></w:rPr>",
      "<w:t>", xml_esc(note_word), " </w:t></w:r>",
      "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:sz w:val=\"19\"/></w:rPr>",
      "<w:t>", xml_esc(note), "</w:t></w:r></w:p>\n"
    )
  } else ""

  paste0(caption_xml, tbl_xml, note_xml)
}

#' Generate APA 7 Compliant Figure Caption & Note
#'
#' @param fig_num Integer figure number
#' @param title Figure title
#' @param note Explanatory note
#' @param lang Language ("en" or "id")
#' @param format Output format ("html", "latex", "docx")
#' @return Formatted caption string
pcds_apa7_figure_caption <- function(fig_num, title, note = NULL, lang = c("en", "id"), format = c("html", "latex", "docx")) {
  lang <- match.arg(lang)
  format <- match.arg(format)
  fig_word <- pcds_apa7_term("figure", lang)
  note_word <- pcds_apa7_term("note", lang)

  if (format == "html") {
    note_html <- if (!is.null(note) && nzchar(note)) {
      paste0("<div style='font-family: \"Times New Roman\", Times, serif; font-size: 10pt; color: #334155; margin-top: 4px;'><em>",
             note_word, "</em> ", note, "</div>")
    } else ""
    paste0(
      "<div class='apa7-figure-meta' style='margin: 12px 0 20px 0; text-align: left;'>\n",
      "  <div style='font-family: \"Times New Roman\", Times, serif; font-size: 11pt; font-weight: bold;'>",
      fig_word, " ", fig_num, "</div>\n",
      "  <div style='font-family: \"Times New Roman\", Times, serif; font-size: 11pt; font-style: italic; margin-bottom: 8px;'>",
      title, "</div>\n",
      "  ", note_html, "\n",
      "</div>"
    )
  } else if (format == "latex") {
    clean_tex <- function(x) gsub("_", "\\\\_", gsub("%", "\\\\%", x))
    note_tex <- if (!is.null(note) && nzchar(note)) {
      paste0("\\\\ \\small \\textit{", note_word, "} ", clean_tex(note))
    } else ""
    paste0("\\caption{\\textit{", clean_tex(title), "}", note_tex, "}\n")
  } else {
    # docx
    xml_esc <- function(s) gsub("&", "&amp;", gsub("<", "&lt;", gsub(">", "&gt;", s)))
    paste0(
      "<w:p><w:pPr><w:spacing w:before=\"120\" w:after=\"60\"/></w:pPr>",
      "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:b/><w:sz w:val=\"22\"/></w:rPr>",
      "<w:t>", xml_esc(paste0(fig_word, " ", fig_num)), "</w:t></w:r></w:p>\n",
      "<w:p><w:pPr><w:spacing w:after=\"120\"/></w:pPr>",
      "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:i/><w:sz w:val=\"22\"/></w:rPr>",
      "<w:t>", xml_esc(title), "</w:t></w:r></w:p>\n"
    )
  }
}

#' Standard APA 7 Bibliographic Reference Entries for CDM Psychometrics
#'
#' @return Named list of APA 7 citations
pcds_apa7_references <- function() {
  list(
    de_la_torre_2009 = "de la Torre, J. (2009). DINA model and parameter estimation: A didactic. Journal of Educational and Behavioral Statistics, 34(1), 115\u2013130. https://doi.org/10.3102/1076998607309470",
    de_la_torre_2011 = "de la Torre, J. (2011). The generalized DINA model framework. Psychometrika, 76(2), 179\u2013199. https://doi.org/10.1007/s11336-011-9207-7",
    templin_bradshaw_2014 = "Templin, J., & Bradshaw, L. (2014). Hierarchical diagnostic classification models: A family of models for cognitive diagnosis. Psychometrika, 79(2), 317\u2013339. https://doi.org/10.1007/s11336-013-9362-0",
    liu_tian_xin_2017 = "Liu, Y., Tian, W., & Xin, T. (2017). An application of M2 statistic to evaluate the fit of cognitive diagnostic models. Journal of Educational Measurement, 54(1), 3\u201325. https://doi.org/10.1111/jedm.12130",
    wang_song_ding_2015 = "Wang, W., Song, L., & Ding, S. (2015). An index of classification uncertainty in cognitive diagnostic assessments. Applied Psychological Measurement, 39(8), 589\u2013601. https://doi.org/10.1177/0146621615588185",
    chiu_2013 = "Chiu, C.-Y. (2013). Statistical refinement of the Q-matrix in cognitive diagnosis. Applied Psychological Measurement, 37(8), 598\u2013618. https://doi.org/10.1177/0146621613488436",
    hansen_2016 = "Hansen, M., Cai, L., Monroe, S., & Li, Z. (2016). Limited-information goodness-of-fit testing of diagnostic classification models. British Journal of Mathematical and Statistical Psychology, 69(3), 225\u2013252. https://doi.org/10.1111/bmsp.12074",
    cohen_1988 = "Cohen, J. (1988). Statistical power analysis for the behavioral sciences (2nd ed.). Lawrence Erlbaum Associates."
  )
}
