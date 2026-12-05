# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Master Academic Research Report Generator
# Module: R/academic_reporting.R -- Research Edition v2.0.0
# ==============================================================================

#' Standard 16 Academic Report Sections Metadata
#'
#' @param lang Language code ("en" or "id")
#' @return Data frame of section IDs, numbers, and localized titles
pcds_report_sections_metadata <- function(lang = c("en", "id")) {
  lang <- match.arg(lang)

  if (lang == "id") {
    data.frame(
      id = 1:16,
      key = c("project_info", "abstract", "dataset_desc", "data_prep", "attribute_spec",
              "qmatrix_val", "cdm_methodology", "parameter_estimates", "model_fit",
              "item_diagnostics", "classification", "individual_profiles", "group_mastery",
              "instructional_interp", "limitations", "appendix_references"),
      title = c(
        "1. Informasi Proyek Penelitian",
        "2. Abstrak dan Ringkasan Eksekutif",
        "3. Deskripsi Kumpulan Data",
        "4. Penyiapan Data dan Penilaian Kualitas",
        "5. Spesifikasi Atribut Kognitif",
        "6. Konstruksi dan Validasi Matriks-Q",
        "7. Metodologi Estimasi Model CDM",
        "8. Estimasi Parameter Butir",
        "9. Kecocokan dan Evaluasi Model",
        "10. Diagnostik Butir dan Misfit",
        "11. Klasifikasi Diagnostik Kognitif",
        "12. Profil Penguasaan Individual",
        "13. Analisis Penguasaan Tingkat Kelompok",
        "14. Interpretasi Diagnostik Instruksional",
        "15. Keterbatasan Penelitian",
        "16. Daftar Pustaka dan Apendiks Metodologis"
      ),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      id = 1:16,
      key = c("project_info", "abstract", "dataset_desc", "data_prep", "attribute_spec",
              "qmatrix_val", "cdm_methodology", "parameter_estimates", "model_fit",
              "item_diagnostics", "classification", "individual_profiles", "group_mastery",
              "instructional_interp", "limitations", "appendix_references"),
      title = c(
        "1. Research Project Information",
        "2. Abstract and Executive Summary",
        "3. Dataset Description",
        "4. Data Preparation and Quality Assessment",
        "5. Cognitive Attribute Specification",
        "6. Q-Matrix Construction and Validation",
        "7. CDM Estimation Methodology",
        "8. Model Parameter Estimates",
        "9. Model Fit and Evaluation",
        "10. Item-Level Diagnostics",
        "11. Cognitive Diagnostic Classification",
        "12. Individual Mastery Profiles",
        "13. Group-Level Mastery Analysis",
        "14. Instructional Diagnostic Interpretation",
        "15. Limitations",
        "16. References and Technical Appendix"
      ),
      stringsAsFactors = FALSE
    )
  }
}

#' Reusable Report Templates Section Selection
#'
#' @param template Name of template: "monograph", "journal", "executive", "classroom"
#' @return Integer vector of selected section IDs (1 to 16)
pcds_get_template_sections <- function(template = c("monograph", "journal", "executive", "classroom")) {
  template <- match.arg(template)
  switch(template,
    monograph = 1:16,
    journal = c(2, 3, 5, 6, 7, 8, 9, 10, 11, 13, 15, 16),
    executive = c(1, 2, 3, 13, 14, 15),
    classroom = c(1, 5, 11, 12, 13, 14)
  )
}

#' Generate Self-Contained Academic HTML Report
#'
#' @param metadata Project metadata list
#' @param state Analysis state list
#' @param sections Integer vector of section IDs to include (default 1:16)
#' @param lang Language code ("en" or "id")
#' @param file Output HTML file path
#' @return File path of saved HTML report
pcds_generate_academic_html_report <- function(metadata, state, sections = 1:16, lang = c("en", "id"), file = NULL) {
  lang <- match.arg(lang)
  sec_meta <- pcds_report_sections_metadata(lang)
  narratives <- pcds_generate_academic_narratives(state, lang = lang)

  proj_title <- metadata$title %||% "Physics Cognitive Diagnostic Assessment Study"
  author_name <- metadata$researcher %||% "Primary Psychometrician"
  institution <- metadata$institution %||% "Department of Physics Education"

  dat <- state$data
  Q <- state$Q
  fit <- state$fit
  N <- if (!is.null(dat)) nrow(dat) else 0
  J <- if (!is.null(dat)) ncol(dat) else 0
  K <- if (!is.null(Q)) ncol(Q) else 0
  model_name <- state$fit_model %||% (if (!is.null(fit)) fit$model else "DINA")

  # Build Sections HTML
  body_parts <- list()

  # Section 1: Project Info
  if (1 %in% sections) {
    body_parts$s1 <- paste0(
      "<h2>", sec_meta$title[1], "</h2>\n",
      "<p><strong>", if (lang == "id") "Peneliti Utama:" else "Principal Investigator:", "</strong> ", author_name, "<br>",
      "<strong>", if (lang == "id") "Institusi:" else "Affiliation:", "</strong> ", institution, "<br>",
      "<strong>", if (lang == "id") "Tujuan Penelitian:" else "Research Objectives:", "</strong> ", metadata$objectives %||% "Evaluation of physics competency.", "<br>",
      "<strong>", if (lang == "id") "Waktu Analisis:" else "Analysis Date:", "</strong> ", format(Sys.time(), "%B %d, %Y"), "</p>\n"
    )
  }

  # [PATCH 1.0.2] Classification accuracy is reported from the fit, never asserted.
  tau_val <- tryCatch({
    if (is.null(fit)) NA_real_ else {
      u <- pcds_classification_uncertainty(fit)
      as.numeric(u$summary$Value[grepl("tau_pattern", u$summary$Metric)][1])
    }
  }, error = function(e) NA_real_)
  acc_sentence <- if (is.finite(tau_val)) {
    if (lang == "id") sprintf("Estimasi akurasi klasifikasi tingkat pola sebesar %.3f.", tau_val)
    else sprintf("Estimated pattern-level classification accuracy was %.3f.", tau_val)
  } else ""

  # Section 2: Abstract
  if (2 %in% sections) {
    abs_text <- if (lang == "id") {
      sprintf("Penelitian ini menyajikan analisis diagnostik kognitif komprehensif terhadap respon N = %d siswa pada asesmen fisika yang mengukur K = %d atribut kognitif melalui J = %d butir tes. Kalibrasi dilakukan menggunakan model %s dengan estimasi MML-EM. %s", N, K, J, model_name, acc_sentence)
    } else {
      sprintf("This empirical psychometric study presents a comprehensive cognitive diagnostic assessment of N = %d examinees completing a physics evaluation measuring K = %d latent attributes via J = %d items. Calibration was conducted under the %s framework utilizing MML-EM estimation. %s", N, K, J, model_name, acc_sentence)
    }
    body_parts$s2 <- paste0(
      "<h2>", sec_meta$title[2], "</h2>\n",
      "<div style='background:#F1F5F9; border-left:4px solid #0F1E36; padding:14px; font-style:italic;'>", abs_text, "</div>\n"
    )
  }

  # Section 3: Dataset Description
  if (3 %in% sections) {
    body_parts$s3 <- paste0("<h2>", sec_meta$title[3], "</h2>\n<p>", narratives$dataset, "</p>\n")
  }

  # Section 4: Data Preparation
  if (4 %in% sections) {
    prep_text <- if (lang == "id") {
      pcds_screening_sentence(dat, "id")
    } else {
      pcds_screening_sentence(dat, "en")
    }
    body_parts$s4 <- paste0("<h2>", sec_meta$title[4], "</h2>\n<p>", prep_text, "</p>\n")
  }

  # Section 5: Cognitive Attributes
  if (5 %in% sections) {
    attr_tab_html <- ""
    if (!is.null(state$attributes)) {
      attr_tab_html <- pcds_apa7_html_table(state$attributes, 1, if (lang == "id") "Spesifikasi Taksonomi Atribut Kognitif" else "Cognitive Attribute Taxonomy Specifications", lang = lang)
    }
    body_parts$s5 <- paste0("<h2>", sec_meta$title[5], "</h2>\n", attr_tab_html, "\n")
  }

  # Section 6: Q-Matrix & Validation
  if (6 %in% sections) {
    q_tab_html <- if (!is.null(Q)) pcds_apa7_html_table(as.data.frame(Q), 2, if (lang == "id") "Matriks Insidensi Butir-Atribut (Matriks-Q)" else "Item-to-Attribute Incidence Q-Matrix", lang = lang) else ""
    body_parts$s6 <- paste0("<h2>", sec_meta$title[6], "</h2>\n<p>", narratives$qmatrix, "</p>\n", q_tab_html, "\n")
  }

  # Section 7: CDM Methodology
  if (7 %in% sections) {
    body_parts$s7 <- paste0("<h2>", sec_meta$title[7], "</h2>\n<p>", narratives$estimation, "</p>\n")
  }

  # Section 8: Parameter Estimates
  if (8 %in% sections) {
    p_tab_html <- if (!is.null(fit$item_params)) pcds_apa7_html_table(fit$item_params, 3, if (lang == "id") "Estimasi Parameter Butir Model CDM" else "CDM Item Parameter Estimates", lang = lang) else ""
    body_parts$s8 <- paste0("<h2>", sec_meta$title[8], "</h2>\n<p>", narratives$parameters, "</p>\n", p_tab_html, "\n")
  }

  # Section 9: Model Fit
  if (9 %in% sections) {
    metrics_df <- pcds_model_metrics(fit)
    m_tab_html <- if (nrow(metrics_df) > 0) pcds_apa7_html_table(metrics_df, 4, if (lang == "id") "Statistik Kecocokan Global Model" else "Global Model Fit Statistics", lang = lang) else ""
    body_parts$s9 <- paste0("<h2>", sec_meta$title[9], "</h2>\n<p>", narratives$comparison, "</p>\n", m_tab_html, "\n")
  }

  # Section 10: Item Diagnostics
  if (10 %in% sections) {
    body_parts$s10 <- paste0("<h2>", sec_meta$title[10], "</h2>\n<p>", narratives$item_fit, "</p>\n")
  }

  # Section 11: Classification
  if (11 %in% sections) {
    body_parts$s11 <- paste0("<h2>", sec_meta$title[11], "</h2>\n<p>", narratives$uncertainty, "</p>\n")
  }

  # Section 12: Individual Profiles
  if (12 %in% sections) {
    indiv_intro <- if (lang == "id") "Profil penguasaan atribut individual diperoleh berdasarkan aturan Maximum A Posteriori (MAP) dan probabilitas marginal per atribut."
                   else "Individual mastery profiles were estimated under the Maximum A Posteriori (MAP) criterion alongside marginal mastery probabilities."
    body_parts$s12 <- paste0("<h2>", sec_meta$title[12], "</h2>\n<p>", indiv_intro, "</p>\n")
  }

  # Section 13: Group Mastery
  if (13 %in% sections) {
    body_parts$s13 <- paste0("<h2>", sec_meta$title[13], "</h2>\n<p>", narratives$prevalence, "</p>\n")
  }

  # Section 14: Instructional Interpretation
  if (14 %in% sections) {
    inst_note <- if (lang == "id") {
      "<div style='background:#F0FDF4; border-left:4px solid #16A34A; padding:12px;'><strong>Prinsip Metodologis:</strong> Non-mastery (belum menguasai atribut) merefleksikan ketiadaan kompetensi prasyarat dan tidak boleh disamakan dengan miskonsepsi fisik spesifik tanpa bukti telaah opsi distraktor.</div>"
    } else {
      "<div style='background:#F0FDF4; border-left:4px solid #16A34A; padding:12px;'><strong>Methodological Safeguard:</strong> Cognitive non-mastery indicates the absence of required competencies and must not be conflated with specific student misconceptions without distractor-level empirical verification.</div>"
    }
    body_parts$s14 <- paste0("<h2>", sec_meta$title[14], "</h2>\n", inst_note, "\n")
  }

  # Section 15: Limitations
  if (15 %in% sections) {
    body_parts$s15 <- paste0("<h2>", sec_meta$title[15], "</h2>\n<p>", narratives$limitations, "</p>\n")
  }

  # Section 16: References & Appendix
  if (16 %in% sections) {
    refs <- pcds_apa7_references()
    ref_list_html <- paste0("<p style='padding-left:24px; text-indent:-24px;'>", unlist(refs), "</p>", collapse = "\n")
    app_html <- pcds_generate_methodological_appendix(fit, Q, lang = lang, format = "html")
    body_parts$s16 <- paste0("<h2>", sec_meta$title[16], "</h2>\n<h3>References</h3>\n", ref_list_html, "\n", app_html, "\n")
  }

  full_html <- paste0(
"<!DOCTYPE html>
<html lang='", lang, "'>
<head>
<meta charset='utf-8'>
<title>", proj_title, "</title>
<style>
  body { font-family: 'Times New Roman', Times, serif; color: #111827; background: #F8FAFC; margin: 0; padding: 28px; line-height: 1.8; font-size: 11pt; }
  .report-box { max-width: 900px; margin: 0 auto; background: #FFFFFF; padding: 48px; border: 1px solid #CBD5E1; box-shadow: 0 4px 6px -1px rgba(0,0,0,0.05); }
  h1 { font-size: 18pt; text-align: center; margin-bottom: 8px; font-weight: bold; }
  .subtitle { text-align: center; font-size: 11pt; font-style: italic; margin-bottom: 24px; }
  .authors { text-align: center; font-size: 11pt; margin-bottom: 36px; }
  h2 { font-size: 13pt; font-weight: bold; border-bottom: 1.5pt solid #000; padding-bottom: 4px; margin-top: 32px; }
  h3 { font-size: 11pt; font-weight: bold; font-style: italic; margin-top: 20px; }
  p { text-align: justify; margin-bottom: 12px; }
  @media print {
    body { background: #FFF; padding: 0; }
    .report-box { border: none; box-shadow: none; padding: 0; }
    h2 { page-break-before: always; }
  }
</style>
</head>
<body>
<div class='report-box'>
  <h1>", proj_title, "</h1>
  <div class='subtitle'>Physics Cognitive Diagnostic Studio \u00B7 Research Edition v2.0.0</div>
  <div class='authors'>
    <strong>", author_name, "</strong><br>
    ", institution, "<br>
    ", format(Sys.time(), "%B %Y"), "
  </div>
  ", paste(unlist(body_parts), collapse = "\n"), "
</div>
</body>
</html>"
  )

  if (!is.null(file)) {
    writeLines(full_html, file)
  }
  full_html
}

#' Generate APA 7 Compliant LaTeX Document (.tex)
#'
#' @param metadata Project metadata list
#' @param state Analysis state list
#' @param sections Selected section IDs
#' @param lang Language ("en" or "id")
#' @param file Output LaTeX file path
#' @return LaTeX string
pcds_generate_academic_latex_report <- function(metadata, state, sections = 1:16, lang = c("en", "id"), file = NULL) {
  lang <- match.arg(lang)
  sec_meta <- pcds_report_sections_metadata(lang)
  narratives <- pcds_generate_academic_narratives(state, lang = lang)

  proj_title <- metadata$title %||% "Physics Cognitive Diagnostic Assessment Study"
  author_name <- metadata$researcher %||% "Primary Psychometrician"
  institution <- metadata$institution %||% "Department of Physics Education"

  clean_tex <- function(x) {
    x <- gsub("%", "\\\\%", x)
    x <- gsub("_", "\\\\_", x)
    x <- gsub("&", "\\\\&", x)
    x
  }

  body_tex <- list()

  # Section 1
  if (1 %in% sections) {
    body_tex$s1 <- paste0(
      "\\section{", clean_tex(sec_meta$title[1]), "}\n",
      "\\textbf{Principal Investigator:} ", clean_tex(author_name), " \\\\\n",
      "\\textbf{Affiliation:} ", clean_tex(institution), " \\\\\n",
      "\\textbf{Date:} ", format(Sys.time(), "%B %d, %Y"), "\n\n"
    )
  }

  # Section 2: Abstract
  if (2 %in% sections) {
    body_tex$s2 <- paste0(
      "\\begin{abstract}\n",
      "This empirical investigation applies modern Cognitive Diagnostic Modeling (CDM) to evaluate student physics competencies using verifiable MML-EM psychometric calibration.\n",
      "\\end{abstract}\n\n"
    )
  }

  # Section 3: Dataset
  if (3 %in% sections) {
    body_tex$s3 <- paste0("\\section{", clean_tex(sec_meta$title[3]), "}\n", clean_tex(narratives$dataset), "\n\n")
  }

  # Section 6: Q-Matrix
  if (6 %in% sections) {
    q_tex <- if (!is.null(state$Q)) pcds_apa7_latex_table(as.data.frame(state$Q), 1, "Item-to-Attribute Incidence Q-Matrix", lang = lang) else ""
    body_tex$s6 <- paste0("\\section{", clean_tex(sec_meta$title[6]), "}\n", clean_tex(narratives$qmatrix), "\n\n", q_tex, "\n\n")
  }

  # Section 8: Parameters
  if (8 %in% sections) {
    p_tex <- if (!is.null(state$fit$item_params)) pcds_apa7_latex_table(state$fit$item_params, 2, "CDM Item Parameter Estimates", lang = lang) else ""
    body_tex$s8 <- paste0("\\section{", clean_tex(sec_meta$title[8]), "}\n", clean_tex(narratives$parameters), "\n\n", p_tex, "\n\n")
  }

  # Section 9: Model Fit
  if (9 %in% sections) {
    m_df <- pcds_model_metrics(state$fit)
    m_tex <- if (nrow(m_df) > 0) pcds_apa7_latex_table(m_df, 3, "Global Model Fit Statistics", lang = lang) else ""
    body_tex$s9 <- paste0("\\section{", clean_tex(sec_meta$title[9]), "}\n", clean_tex(narratives$estimation), "\n\n", m_tex, "\n\n")
  }

  # Section 15: Limitations
  if (15 %in% sections) {
    body_tex$s15 <- paste0("\\section{", clean_tex(sec_meta$title[15]), "}\n", clean_tex(narratives$limitations), "\n\n")
  }

  # Section 16: References & Appendix
  if (16 %in% sections) {
    app_tex <- pcds_generate_methodological_appendix(state$fit, state$Q, lang = lang, format = "latex")
    body_tex$s16 <- paste0("\\section{", clean_tex(sec_meta$title[16]), "}\n\n", app_tex, "\n\n")
  }

  full_tex <- paste0(
"\\documentclass[11pt,a4paper]{article}
\\usepackage[margin=1in]{geometry}
\\usepackage{amsmath,amssymb}
\\usepackage{booktabs}
\\usepackage{threeparttable}
\\usepackage{caption}
\\usepackage{graphicx}
\\usepackage{hyperref}
\\usepackage{microtype}

\\title{\\textbf{", clean_tex(proj_title), "}\\\\ \\large Physics Cognitive Diagnostic Studio -- Research Edition v2.0.0}
\\author{", clean_tex(author_name), " \\\\ \\small ", clean_tex(institution), "}
\\date{", format(Sys.time(), "%B %Y"), "}

\\begin{document}
\\maketitle

", paste(unlist(body_tex), collapse = "\n"), "

\\end{document}"
  )

  if (!is.null(file)) {
    writeLines(full_tex, file)
  }
  full_tex
}

#' Generate APA 7 Microsoft Word Document (.docx)
#'
#' @description Generates a native OpenXML (.docx) document containing APA 7 formatted
#' headings, paragraphs, and tables using standard base tools.
#'
#' @param metadata Project metadata list
#' @param state Analysis state list
#' @param sections Selected section IDs
#' @param lang Language ("en" or "id")
#' @param file Output .docx file path
#' @return File path of created .docx document
pcds_generate_academic_docx_report <- function(metadata, state, sections = 1:16, lang = c("en", "id"), file) {
  lang <- match.arg(lang)
  sec_meta <- pcds_report_sections_metadata(lang)
  narratives <- pcds_generate_academic_narratives(state, lang = lang)

  proj_title <- metadata$title %||% "Physics Cognitive Diagnostic Assessment Study"
  author_name <- metadata$researcher %||% "Primary Psychometrician"
  institution <- metadata$institution %||% "Department of Physics Education"

  xml_esc <- function(s) {
    s <- gsub("&", "&amp;", s)
    s <- gsub("<", "&lt;", s)
    s <- gsub(">", "&gt;", s)
    s <- gsub("\"", "&quot;", s)
    s
  }

  # Create temp build dir
  tmp_dir <- tempfile(pattern = "pcds_docx_")
  dir.create(tmp_dir, recursive = TRUE)
  dir.create(file.path(tmp_dir, "_rels"))
  dir.create(file.path(tmp_dir, "word"))
  dir.create(file.path(tmp_dir, "word", "_rels"))

  # [Content_Types].xml
  writeLines('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
  <Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
  <Default Extension="xml" ContentType="application/xml"/>
  <Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>
</Types>', file.path(tmp_dir, "[Content_Types].xml"))

  # _rels/.rels
  writeLines('<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
  <Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>
</Relationships>', file.path(tmp_dir, "_rels", ".rels"))

  # Body Content XML
  body_xml <- list()

  # Title Paragraphs
  body_xml$title <- paste0(
    "<w:p><w:pPr><w:jc w:val=\"center\"/><w:spacing w:before=\"240\" w:after=\"120\"/></w:pPr>",
    "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:b/><w:sz w:val=\"36\"/></w:rPr>",
    "<w:t>", xml_esc(proj_title), "</w:t></w:r></w:p>\n",
    "<w:p><w:pPr><w:jc w:val=\"center\"/><w:spacing w:after=\"240\"/></w:pPr>",
    "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:i/><w:sz w:val=\"24\"/></w:rPr>",
    "<w:t>Physics Cognitive Diagnostic Studio \u00B7 Research Edition v2.0.0</w:t></w:r></w:p>\n",
    "<w:p><w:pPr><w:jc w:val=\"center\"/><w:spacing w:after=\"360\"/></w:pPr>",
    "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:b/><w:sz w:val=\"24\"/></w:rPr>",
    "<w:t>", xml_esc(author_name), " (", xml_esc(institution), ")</w:t></w:r></w:p>\n"
  )

  add_heading <- function(text) {
    paste0(
      "<w:p><w:pPr><w:spacing w:before=\"280\" w:after=\"120\"/></w:pPr>",
      "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:b/><w:sz w:val=\"26\"/></w:rPr>",
      "<w:t>", xml_esc(text), "</w:t></w:r></w:p>\n"
    )
  }

  add_para <- function(text) {
    paste0(
      "<w:p><w:pPr><w:spacing w:before=\"60\" w:after=\"120\"/><w:ind w:firstLine=\"720\"/></w:pPr>",
      "<w:r><w:rPr><w:rFonts w:ascii=\"Times New Roman\" w:hAnsi=\"Times New Roman\"/><w:sz w:val=\"22\"/></w:rPr>",
      "<w:t>", xml_esc(text), "</w:t></w:r></w:p>\n"
    )
  }

  # Build Sections
  if (1 %in% sections) {
    body_xml$s1 <- paste0(add_heading(sec_meta$title[1]), add_para(paste("Principal Investigator:", author_name, "| Institution:", institution)))
  }
  if (3 %in% sections) {
    body_xml$s3 <- paste0(add_heading(sec_meta$title[3]), add_para(narratives$dataset))
  }
  if (6 %in% sections) {
    q_docx_tbl <- if (!is.null(state$Q)) pcds_apa7_docx_table(as.data.frame(state$Q), 1, "Item-to-Attribute Incidence Q-Matrix", lang = lang) else ""
    body_xml$s6 <- paste0(add_heading(sec_meta$title[6]), add_para(narratives$qmatrix), q_docx_tbl)
  }
  if (8 %in% sections) {
    p_docx_tbl <- if (!is.null(state$fit$item_params)) pcds_apa7_docx_table(state$fit$item_params, 2, "CDM Item Parameter Estimates", lang = lang) else ""
    body_xml$s8 <- paste0(add_heading(sec_meta$title[8]), add_para(narratives$parameters), p_docx_tbl)
  }
  if (9 %in% sections) {
    m_df <- pcds_model_metrics(state$fit)
    m_docx_tbl <- if (nrow(m_df) > 0) pcds_apa7_docx_table(m_df, 3, "Global Model Fit Statistics", lang = lang) else ""
    body_xml$s9 <- paste0(add_heading(sec_meta$title[9]), add_para(narratives$estimation), m_docx_tbl)
  }
  if (15 %in% sections) {
    body_xml$s15 <- paste0(add_heading(sec_meta$title[15]), add_para(narratives$limitations))
  }

  # Complete word/document.xml
  doc_xml <- paste0(
'<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">
  <w:body>
    ', paste(unlist(body_xml), collapse = "\n"), '
    <w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>
  </w:body>
</w:document>'
  )
  writeLines(doc_xml, file.path(tmp_dir, "word", "document.xml"))

  # Compress into .docx
  file <- normalizePath(file, mustWork = FALSE)
  tar_bin <- Sys.which("tar")
  old_wd <- setwd(tmp_dir)
  on.exit(setwd(old_wd), add = TRUE)
  system2(tar_bin, c("-a", "-c", "-f", file, "[Content_Types].xml", "_rels", "word"), invisible = TRUE)
  setwd(old_wd)
  unlink(tmp_dir, recursive = TRUE)

  file
}

#' Generate Standalone Academic PDF Report (.pdf)
#'
#' @description Generates a multi-page publication PDF with academic cover page,
#' tables, and vector graphics using pure R base PDF device.
#'
#' @param metadata Project metadata list
#' @param state Analysis state list
#' @param sections Selected section IDs
#' @param lang Language ("en" or "id")
#' @param file Output .pdf file path
#' @return File path of created .pdf report
pcds_generate_academic_pdf_report <- function(metadata, state, sections = 1:16, lang = c("en", "id"), file) {
  lang <- match.arg(lang)
  sec_meta <- pcds_report_sections_metadata(lang)
  narratives <- pcds_generate_academic_narratives(state, lang = lang)

  proj_title <- metadata$title %||% "Physics Cognitive Diagnostic Assessment Study"
  author_name <- metadata$researcher %||% "Primary Psychometrician"
  institution <- metadata$institution %||% "Department of Physics Education"

  grDevices::pdf(file, width = 8.5, height = 11, paper = "letter")

  # Page 1: Title Page & Executive Summary
  par(mar = c(3, 3, 3, 3), family = "serif")
  plot.new()
  text(0.5, 0.88, proj_title, cex = 1.6, font = 2)
  text(0.5, 0.83, "Physics Cognitive Diagnostic Studio \u00B7 Research Edition v2.0.0", cex = 1.0, font = 3, col = "#475569")
  text(0.5, 0.77, paste(author_name, "\u2014", institution), cex = 1.1, font = 2)
  text(0.5, 0.73, format(Sys.time(), "%B %d, %Y"), cex = 0.9, col = "#64748B")

  segments(0.1, 0.69, 0.9, 0.69, lwd = 1.5, col = "#0F1E36")

  # Overview Box
  rect(0.1, 0.45, 0.9, 0.66, col = "#F8FAFC", border = "#CBD5E1")
  text(0.5, 0.62, "Executive Abstract & Diagnostic Specification", font = 2, cex = 1.1)

  N <- if (!is.null(state$data)) nrow(state$data) else 0
  J <- if (!is.null(state$data)) ncol(state$data) else 0
  K <- if (!is.null(state$Q)) ncol(state$Q) else 0
  m_name <- state$fit_model %||% (if (!is.null(state$fit)) state$fit$model else "DINA")

  text(0.5, 0.55, sprintf("Calibrated Model: %s  |  Sample Size: N = %d  |  Items: J = %d  |  Attributes: K = %d", m_name, N, J, K), font = 2, cex = 0.95)
  text(0.5, 0.49, "Estimation: Marginal Maximum Likelihood EM  |  Standard: APA 7th Edition", font = 3, cex = 0.85, col = "#475569")

  # Page 2+: Selected Visual Diagnostics
  if (6 %in% sections && !is.null(state$Q)) {
    pcds_draw_figure("qmatrix_heatmap", state, lang = lang)
  }
  if (8 %in% sections && !is.null(state$fit$item_params)) {
    pcds_draw_figure("item_parameters", state, lang = lang)
  }
  if (9 %in% sections && length(state$models) > 0) {
    pcds_draw_figure("model_comparison", state, lang = lang)
  }
  if (11 %in% sections && !is.null(state$fit)) {
    pcds_draw_figure("classification_uncertainty", state, lang = lang)
  }
  if (13 %in% sections && !is.null(state$fit)) {
    pcds_draw_figure("examinee_heatmap", state, lang = lang)
  }

  grDevices::dev.off()
  file
}

#' Master Academic Report Dispatcher
#'
#' @param format Target format: "html", "docx", "pdf", "latex"
#' @param metadata Project metadata list
#' @param state Analysis state list
#' @param sections Selected section IDs
#' @param lang Language ("en" or "id")
#' @param file Output path
#' @return File path of created report
pcds_generate_academic_report <- function(format = c("html", "docx", "pdf", "latex"),
                                         metadata, state, sections = 1:16, lang = c("en", "id"), file) {
  format <- match.arg(format)
  lang <- match.arg(lang)

  switch(format,
    html = pcds_generate_academic_html_report(metadata, state, sections = sections, lang = lang, file = file),
    docx = pcds_generate_academic_docx_report(metadata, state, sections = sections, lang = lang, file = file),
    pdf = pcds_generate_academic_pdf_report(metadata, state, sections = sections, lang = lang, file = file),
    latex = pcds_generate_academic_latex_report(metadata, state, sections = sections, lang = lang, file = file)
  )
}


# [PATCH 1.0.2] Data-screening sentence computed from the data (replaces fixed text
# that claimed no anomalies regardless of the data).
pcds_screening_sentence <- function(dat, lang = c("en", "id")) {
  lang <- match.arg(lang)
  if (is.null(dat) || !NROW(dat)) return("")
  X <- as.matrix(dat)
  tot <- rowSums(X, na.rm = TRUE)
  n0 <- sum(tot == 0); nJ <- sum(tot == ncol(X))
  pv <- colMeans(X, na.rm = TRUE); nzv <- sum(pv %in% c(0, 1))
  pats <- apply(X, 1, paste, collapse = "")
  nz <- tot > 0
  dup <- sum(nz & (duplicated(pats) | duplicated(pats, fromLast = TRUE)))
  nmiss <- sum(!stats::complete.cases(X))
  if (lang == "id") {
    sprintf(paste("Matriks respon (N = %d, J = %d) diperiksa sebelum kalibrasi: %d peserta memiliki data hilang,",
                  "%d peserta memperoleh skor 0, %d memperoleh skor sempurna, %d butir tidak bervariasi,",
                  "dan %d baris berbagi pola respon bukan-nol yang identik dengan baris lain."),
            nrow(X), ncol(X), nmiss, n0, nJ, nzv, dup)
  } else {
    sprintf(paste("The response matrix (N = %d, J = %d) was screened before calibration: %d examinees had missing data,",
                  "%d had a total score of 0, %d had a perfect score, %d items had zero variance,",
                  "and %d rows shared an identical non-zero response pattern with another row."),
            nrow(X), ncol(X), nmiss, n0, nJ, nzv, dup)
  }
}
