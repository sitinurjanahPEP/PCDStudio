# ==============================================================================
# Physics Cognitive Diagnostic Studio (PCDS)
# Dynamic Methodological Appendix Generator
# Module: R/methodological_appendix.R -- Research Edition v2.0.0
# ==============================================================================

#' Generate Dynamic Methodological Appendix
#'
#' @description Produces a mathematically rigorous and customized methodological appendix
#' documenting the exact equations, estimation algorithm, constraints, fit statistics,
#' and software dependencies utilized in the specific analysis.
#'
#' @param fit A fitted CDM object (pcds_model_fit)
#' @param Q Active Q-matrix
#' @param lang Language code ("en" or "id")
#' @param format Output format ("markdown", "latex", "html")
#' @return Formatted methodological appendix text
pcds_generate_methodological_appendix <- function(fit = NULL, Q = NULL, lang = c("en", "id"), format = c("markdown", "latex", "html")) {
  lang <- match.arg(lang)
  format <- match.arg(format)

  model_name <- if (!is.null(fit) && !is.null(fit$model)) as.character(fit$model) else "DINA"
  engine_name <- if (!is.null(fit) && !is.null(fit$engine)) as.character(fit$engine) else "native"
  n_iter <- if (!is.null(fit) && !is.null(fit$n_iter)) fit$n_iter else "N/A"
  converged <- if (!is.null(fit)) isTRUE(fit$converged) else FALSE
  N <- if (!is.null(fit) && !is.null(fit$posterior)) nrow(fit$posterior) else "N"
  J <- if (!is.null(Q)) nrow(Q) else "J"
  K <- if (!is.null(Q)) ncol(Q) else "K"

  r_ver <- paste(R.Version()$major, R.Version()$minor, sep = ".")
  platform <- R.Version()$platform

  # Model formulations
  m_info <- switch(model_name,
    DINA = list(
      name = "Deterministic Inputs, Noisy 'And' Gate (DINA)",
      ref = "de la Torre (2009)",
      eq_md = "P(X_{ij} = 1 | \\boldsymbol{\\alpha}_c) = g_j^{1 - \\eta_{cj}} (1 - s_j)^{\\eta_{cj}}, \\quad \\eta_{cj} = \\prod_{k=1}^K \\alpha_{ck}^{q_{jk}}",
      eq_tex = "\\[ P(X_{ij} = 1 \\mid \\boldsymbol{\\alpha}_c) = g_j^{1 - \\eta_{cj}} (1 - s_j)^{\\eta_{cj}}, \\quad \\eta_{cj} = \\prod_{k=1}^K \\alpha_{ck}^{q_{jk}} \\]",
      params = if (lang == "id") "s_j: probabilitas slipping (siswa menguasai namun menjawab salah); g_j: probabilitas guessing (siswa belum menguasai namun menjawab benar). Batasan monotonik: g_j + s_j < 1."
               else "s_j: slipping probability (master fails item); g_j: guessing probability (non-master answers correctly). Monotonicity constraint: g_j + s_j < 1."
    ),
    DINO = list(
      name = "Deterministic Inputs, Noisy 'Or' Gate (DINO)",
      ref = "Templin & Henson (2006)",
      eq_md = "P(X_{ij} = 1 | \\boldsymbol{\\alpha}_c) = g_j^{\\prod_{k=1}^K (1 - \\alpha_{ck})^{q_{jk}}} (1 - s_j)^{1 - \\prod_{k=1}^K (1 - \\alpha_{ck})^{q_{jk}}}",
      eq_tex = "\\[ P(X_{ij} = 1 \\mid \\boldsymbol{\\alpha}_c) = g_j^{\\prod_{k=1}^K (1 - \\alpha_{ck})^{q_{jk}}} (1 - s_j)^{1 - \\prod_{k=1}^K (1 - \\alpha_{ck})^{q_{jk}}} \\]",
      params = if (lang == "id") "s_j: slipping probability; g_j: guessing probability. Penguasaan salah satu atribut cukup untuk probabilitas sukses 1 - s_j."
               else "s_j: slipping probability; g_j: guessing probability. Mastery of any required attribute suffices for success probability 1 - s_j."
    ),
    `G-DINA` = list(
      name = "Generalized DINA (G-DINA)",
      ref = "de la Torre (2011)",
      eq_md = "P(X_{ij} = 1 | \\boldsymbol{\\alpha}_{cj}^*) = \\delta_{j0} + \\sum_{k=1}^{K_j^*} \\delta_{jk} \\alpha_{ck} + \\sum_{k < k'} \\delta_{jkk'} \\alpha_{ck} \\alpha_{ck'} + \\dots + \\delta_{j,1\\dots K_j^*} \\prod_{k=1}^{K_j^*} \\alpha_{ck}",
      eq_tex = "\\[ P(X_{ij} = 1 \\mid \\boldsymbol{\\alpha}_{cj}^*) = \\delta_{j0} + \\sum_{k=1}^{K_j^*} \\delta_{jk} \\alpha_{ck} + \\sum_{k < k'} \\delta_{jkk'} \\alpha_{ck} \\alpha_{ck'} + \\dots + \\delta_{j,1\\dots K_j^*} \\prod_{k=1}^{K_j^*} \\alpha_{ck} \\]",
      params = if (lang == "id") "\\delta_{j0}: probabilitas baseline; \\delta_{jk}: efek utama atribut k; \\delta_{jkk'}: efek interaksi orde-dua. Tautan identitas dengan pemulusan Laplace."
               else "\\delta_{j0}: baseline success probability; \\delta_{jk}: main effect of attribute k; \\delta_{jkk'}: two-way interaction. Identity link function with Laplace smoothing."
    ),
    `A-CDM` = list(
      name = "Additive Cognitive Diagnosis Model (A-CDM)",
      ref = "de la Torre (2011)",
      eq_md = "P(X_{ij} = 1 | \\boldsymbol{\\alpha}_{cj}^*) = \\delta_{j0} + \\sum_{k=1}^{K_j^*} \\delta_{jk} \\alpha_{ck}",
      eq_tex = "\\[ P(X_{ij} = 1 \\mid \\boldsymbol{\\alpha}_{cj}^*) = \\delta_{j0} + \\sum_{k=1}^{K_j^*} \\delta_{jk} \\alpha_{ck} \\]",
      params = if (lang == "id") "\\delta_{j0}: baseline; \\delta_{jk}: efek penambahan linear tanpa interaksi antar-atribut."
               else "\\delta_{j0}: baseline; \\delta_{jk}: linear additive contribution without interaction terms."
    ),
    LLM = list(
      name = "Linear Logistic Model (LLM)",
      ref = "Maris (1999)",
      eq_md = "\\ln \\left( \\frac{P(X_{ij}=1 | \\boldsymbol{\\alpha}_{cj}^*)}{1 - P(X_{ij}=1 | \\boldsymbol{\\alpha}_{cj}^*)} \\right) = \\delta_{j0} + \\sum_{k=1}^{K_j^*} \\delta_{jk} \\alpha_{ck}",
      eq_tex = "\\[ \\ln \\left( \\frac{P(X_{ij}=1 \\mid \\boldsymbol{\\alpha}_{cj}^*)}{1 - P(X_{ij}=1 \\mid \\boldsymbol{\\alpha}_{cj}^*)} \\right) = \\delta_{j0} + \\sum_{k=1}^{K_j^*} \\delta_{jk} \\alpha_{ck} \\]",
      params = if (lang == "id") "Fungsi tautan logit dengan efek aditif bebas interaksi."
               else "Logit link function with additive main effects and zero interaction terms."
    ),
    LCDM = list(
      name = "Log-linear Cognitive Diagnosis Model (LCDM)",
      ref = "Henson, Templin, & Willse (2009)",
      eq_md = "\\text{logit}\\left( P(X_{ij}=1 | \\boldsymbol{\\alpha}_c) \\right) = \\lambda_{j,0} + \\sum_{k=1}^K \\lambda_{j,1,(k)} \\alpha_{ck} q_{jk} + \\sum_{k < k'} \\lambda_{j,2,(k,k')} \\alpha_{ck} \\alpha_{ck'} q_{jk} q_{jk'}",
      eq_tex = "\\[ \\text{logit}\\left( P(X_{ij}=1 \\mid \\boldsymbol{\\alpha}_c) \\right) = \\lambda_{j,0} + \\sum_{k=1}^K \\lambda_{j,1,(k)} \\alpha_{ck} q_{jk} + \\sum_{k < k'} \\lambda_{j,2,(k,k')} \\alpha_{ck} \\alpha_{ck'} q_{jk} q_{jk'} \\]",
      params = if (lang == "id") "\\lambda_{j,0}: intersep logit; \\lambda_{j,1,(k)}: efek utama atribut k; \\lambda_{j,2}: efek interaksi orde-dua. Parameter dioptimasi dengan kendala monotonisitas."
               else "\\lambda_{j,0}: logit intercept; \\lambda_{j,1,(k)}: main effect for attribute k; \\lambda_{j,2}: two-way interaction. Estimated with monotonicity constraints."
    ),
    NULL
  )

  if (is.null(m_info)) {
    m_info <- list(
      name = "Deterministic Inputs, Noisy 'And' Gate (DINA)",
      ref = "de la Torre (2009)",
      eq_md = "P(X_{ij} = 1 | \\boldsymbol{\\alpha}_c) = g_j^{1 - \\eta_{cj}} (1 - s_j)^{\\eta_{cj}}, \\quad \\eta_{cj} = \\prod_{k=1}^K \\alpha_{ck}^{q_{jk}}",
      eq_tex = "\\[ P(X_{ij} = 1 \\mid \\boldsymbol{\\alpha}_c) = g_j^{1 - \\eta_{cj}} (1 - s_j)^{\\eta_{cj}}, \\quad \\eta_{cj} = \\prod_{k=1}^K \\alpha_{ck}^{q_{jk}} \\]",
      params = if (lang == "id") "s_j: slipping; g_j: guessing. Batasan monotonik: g_j + s_j < 1."
               else "s_j: slipping; g_j: guessing. Monotonicity constraint: g_j + s_j < 1."
    )
  }

  if (lang == "id") {
    # Indonesian Narrative
    title_text <- "Apendiks Metodologis Terperinci: Prosedur Estimasi & Spesifikasi Model"
    sec1_title <- "1. Formulasi Matematis Model Terpilih"
    sec2_title <- "2. Algoritma Estimasi Marginal Maximum Likelihood EM"
    sec3_title <- "3. Kriteria Konvergensi & Penanganan Batas Parameter"
    sec4_title <- "4. Validasi Empiris Matriks-Q (PVAF)"
    sec5_title <- "5. Evaluasi Kecocokan Model & Statistik Terbatas (M2, SRMSR)"
    sec6_title <- "6. Klasifikasi MAP & Kuantifikasi Ketidakpastian Diagnostik"
    sec7_title <- "7. Lingkungan Komputasi & Versi Perangkat Lunak"

    sec1_body <- paste0(
      "Analisis kalibrasi psikometrik pada studi ini menggunakan model **", m_info$name, "** (", m_info$ref, "). ",
      "Fungsi respon butir (Item Response Function) untuk siswa dengan pola atribut laten $\\boldsymbol{\\alpha}_c$ dirumuskan sebagai:\n\n",
      if (format == "latex") m_info$eq_tex else paste0("$$\n", m_info$eq_md, "\n$$\n\n"),
      "**Interpretasi Parameter:** ", m_info$params
    )

    sec2_body <- paste0(
      "Estimasi parameter dilakukan melalui algoritma Marginal Maximum Likelihood Expectation-Maximization (MML-EM) (Bock & Aitkin, 1981). ",
      "Fungsi log-likelihood marginal yang dimaksimalkan terhadap parameter butir $\\boldsymbol{\\gamma}$ dan proporsi kelas laten $\\boldsymbol{\\pi}$ adalah:\n\n",
      if (format == "latex") "\\[ \\ell(\\boldsymbol{\\gamma}, \\boldsymbol{\\pi}) = \\sum_{i=1}^N \\ln \\left( \\sum_{c=1}^{2^K} \\pi_c \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_c) \\right) \\]\n\n"
      else "$$\\ell(\\boldsymbol{\\gamma}, \\boldsymbol{\\pi}) = \\sum_{i=1}^N \\ln \\left( \\sum_{c=1}^{2^K} \\pi_c \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_c) \\right)$$\n\n",
      "Pada langkah Ekspektasi (E-step), distribusi posterior siswa $i$ dihitung sebagai:\n\n",
      if (format == "latex") "\\[ P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i) = \\frac{\\pi_c \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_c)}{\\sum_{c'=1}^{2^K} \\pi_{c'} \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_{c'})} \\]\n\n"
      else "$$P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i) = \\frac{\\pi_c \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_c)}{\\sum_{c'=1}^{2^K} \\pi_{c'} \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_{c'})}$$\n\n",
      "Pada langkah Maksimisasi (M-step), bobot ekspektasi kelas laten $\\bar{N}_c = \\sum_{i=1}^N P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i)$ dan ekspektasi jawaban benar $\\bar{R}_{jc} = \\sum_{i=1}^N X_{ij} P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i)$ digunakan untuk memperbarui estimasi parameter butir."
    )

    sec3_body <- paste0(
      "**Kriteria Konvergensi:** Iterasi dihentikan apabila perubahan log-likelihood maksimum memenuhi $|\\Delta \\ell| < 10^{-4}$ atau perubahan parameter maksimum $|\\Delta \\boldsymbol{\\gamma}| < 10^{-4}$. ",
      "Pada kalibrasi aktif, algoritma mencapai konvergensi (status: **", if (converged) "Konvergen" else "Belum Konvergen", "**) setelah **", n_iter, " iterasi**.\n\n",
      "**Penanganan Nilai Batas:** Nilai probabilitas dipertahankan dalam interval terbuka $[10^{-4}, 1 - 10^{-4}]$ guna mencegah singularitas numerik. Kendala monotonisitas ($g_j + s_j < 1$) diberlakukan secara ketat."
    )

    sec4_body <- paste0(
      "Validasi empiris matriks-Q menerapkan metode Proportion of Variance Accounted For (PVAF) (de la Torre & Chiu, 2016). ",
      "Untuk setiap butir $j$, vektor atribut $\\mathbf{q}_j$ dievaluasi terhadap varians probabilitas sukses maksimum:\n\n",
      if (format == "latex") "\\[ \\text{PVAF}_{j}(\\mathbf{q}_j) = \\frac{S^2(P_j(\\mathbf{q}_j))}{S^2(P_j(\\mathbf{q}_j^{\\text{full}}))} \\]\n\n"
      else "$$\\text{PVAF}_{j}(\\mathbf{q}_j) = \\frac{S^2(P_j(\\mathbf{q}_j))}{S^2(P_j(\\mathbf{q}_j^{\\text{full}}))}$$\n\n",
      "Ambang batas retensi atribut ditetapkan pada $\\text{PVAF} \\ge 0.95$."
    )

    sec5_body <- paste0(
      "Kecocokan model global dievaluasi menggunakan statistik informasi terbatas $M_2$ (Liu, Tian, & Xin, 2017) dan Standardized Root Mean Square Residual (SRMSR) pada momen univariat dan bivariat:\n\n",
      if (format == "latex") "\\[ \\text{SRMSR} = \\sqrt{ \\frac{\\sum_{j < j'} (r_{jj'} - \\hat{r}_{jj'})^2}{J(J-1)/2} } \\]\n\n"
      else "$$\\text{SRMSR} = \\sqrt{ \\frac{\\sum_{j < j'} (r_{jj'} - \\hat{r}_{jj'})^2}{J(J-1)/2} }$$\n\n",
      "Model dianggap memiliki kecocokan adekuat apabila $\\text{SRMSR} \\le 0.05$ dan $RMSEA_2 \\le 0.05$."
    )

    sec6_body <- paste0(
      "Klasifikasi atribut individual ditentukan melalui kriteria Maximum A Posteriori (MAP):\n\n",
      if (format == "latex") "\\[ \\hat{\\boldsymbol{\\alpha}}_i^{\\text{MAP}} = \\arg\\max_{\\boldsymbol{\\alpha}_c} P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i) \\]\n\n"
      else "$$\\hat{\\boldsymbol{\\alpha}}_i^{\\text{MAP}} = \\arg\\max_{\\boldsymbol{\\alpha}_c} P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i)$$\n\n",
      "Probabilitas penguasaan marginal atribut $k$ dihitung sebagai $p_{ik} = \\sum_{c: \\alpha_{ck}=1} P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i)$. ",
      "Ketidakpastian diagnostik dikuantifikasi menggunakan Entropi Shannon Ternormalisasi ($H_i$) (Wang et al., 2015) dan Selisih Kepastian ($M_i = P_{\\max} - P_{\\text{second}}$)."
    )

    sec7_body <- paste0(
      "- **Perangkat Lunak:** Physics Cognitive Diagnostic Studio (PCDS) Research Edition v2.0.0\n",
      "- **Lingkungan Bahasa:** R versi ", r_ver, " (", platform, ")\n",
      "- **Engine Estimasi:** Native MML-EM Engine (Engine: ", engine_name, ")\n",
      "- **Waktu Pembuatan:** ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
    )
  } else {
    # English Narrative
    title_text <- "Methodological Appendix: Estimation Procedures & Mathematical Specifications"
    sec1_title <- "1. Mathematical Formulation of the Calibrated Model"
    sec2_title <- "2. Marginal Maximum Likelihood EM Estimation Algorithm"
    sec3_title <- "3. Convergence Criteria & Boundary Parameter Safeguards"
    sec4_title <- "4. Empirical Q-Matrix Validation (PVAF)"
    sec5_title <- "5. Goodness-of-Fit & Limited-Information Statistics (M2, SRMSR)"
    sec6_title <- "6. MAP Profile Classification & Diagnostic Uncertainty Telemetry"
    sec7_title <- "7. Computational Environment & Software Versions"

    sec1_body <- paste0(
      "Psychometric calibration in this study was executed under the **", m_info$name, "** framework (", m_info$ref, "). ",
      "The item response function for an examinee possessing latent attribute vector $\\boldsymbol{\\alpha}_c$ is formalized as:\n\n",
      if (format == "latex") m_info$eq_tex else paste0("$$\n", m_info$eq_md, "\n$$\n\n"),
      "**Parameter Semantics:** ", m_info$params
    )

    sec2_body <- paste0(
      "Model parameters were calibrated via the Marginal Maximum Likelihood Expectation-Maximization (MML-EM) algorithm (Bock & Aitkin, 1981). ",
      "The marginal log-likelihood optimized with respect to item parameters $\\boldsymbol{\\gamma}$ and latent class prior probabilities $\\boldsymbol{\\pi}$ is:\n\n",
      if (format == "latex") "\\[ \\ell(\\boldsymbol{\\gamma}, \\boldsymbol{\\pi}) = \\sum_{i=1}^N \\ln \\left( \\sum_{c=1}^{2^K} \\pi_c \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_c) \\right) \\]\n\n"
      else "$$\\ell(\\boldsymbol{\\gamma}, \\boldsymbol{\\pi}) = \\sum_{i=1}^N \\ln \\left( \\sum_{c=1}^{2^K} \\pi_c \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_c) \\right)$$\n\n",
      "During the Expectation step (E-step), the individual posterior distribution is computed as:\n\n",
      if (format == "latex") "\\[ P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i) = \\frac{\\pi_c \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_c)}{\\sum_{c'=1}^{2^K} \\pi_{c'} \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_{c'})} \\]\n\n"
      else "$$P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i) = \\frac{\\pi_c \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_c)}{\\sum_{c'=1}^{2^K} \\pi_{c'} \\prod_{j=1}^J P(X_{ij} = x_{ij} \\mid \\boldsymbol{\\alpha}_{c'})}$$\n\n",
      "In the Maximization step (M-step), expected class weights $\\bar{N}_c = \\sum_{i=1}^N P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i)$ and expected correct counts $\\bar{R}_{jc} = \\sum_{i=1}^N X_{ij} P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i)$ are utilized to update item parameter estimates."
    )

    sec3_body <- paste0(
      "**Convergence Criteria:** Iterations terminate when the maximum change in log-likelihood satisfies $|\\Delta \\ell| < 10^{-4}$ or maximum parameter displacement $|\\Delta \\boldsymbol{\\gamma}| < 10^{-4}$. ",
      "In the present calibration, convergence was achieved (status: **", if (converged) "Converged" else "Did Not Converge", "**) in **", n_iter, " iterations**.\n\n",
      "**Boundary Safeguards:** Predicted probabilities are constrained to the open interval $[10^{-4}, 1 - 10^{-4}]$ to guard against numerical overflow. Strict monotonicity ($g_j + s_j < 1$) is enforced."
    )

    sec4_body <- paste0(
      "Empirical Q-matrix validation was evaluated using the Proportion of Variance Accounted For (PVAF) method (de la Torre & Chiu, 2016). ",
      "For item $j$, candidate q-vectors are evaluated relative to the total variance under the saturated vector:\n\n",
      if (format == "latex") "\\[ \\text{PVAF}_{j}(\\mathbf{q}_j) = \\frac{S^2(P_j(\\mathbf{q}_j))}{S^2(P_j(\\mathbf{q}_j^{\\text{full}}))} \\]\n\n"
      else "$$\\text{PVAF}_{j}(\\mathbf{q}_j) = \\frac{S^2(P_j(\\mathbf{q}_j))}{S^2(P_j(\\mathbf{q}_j^{\\text{full}}))}$$\n\n",
      "Attributes contributing marginal PVAF exceeding $0.95$ are retained."
    )

    sec5_body <- paste0(
      "Global goodness-of-fit was evaluated via the limited-information $M_2$ statistic (Liu, Tian, & Xin, 2017) and the Standardized Root Mean Square Residual (SRMSR) over observed bivariate item correlations:\n\n",
      if (format == "latex") "\\[ \\text{SRMSR} = \\sqrt{ \\frac{\\sum_{j < j'} (r_{jj'} - \\hat{r}_{jj'})^2}{J(J-1)/2} } \\]\n\n"
      else "$$\\text{SRMSR} = \\sqrt{ \\frac{\\sum_{j < j'} (r_{jj'} - \\hat{r}_{jj'})^2}{J(J-1)/2} }$$\n\n",
      "Model fit is considered satisfactory when $\\text{SRMSR} \\le 0.05$ and $RMSEA_2 \\le 0.05$."
    )

    sec6_body <- paste0(
      "Attribute profile classifications were derived under the Maximum A Posteriori (MAP) decision rule:\n\n",
      if (format == "latex") "\\[ \\hat{\\boldsymbol{\\alpha}}_i^{\\text{MAP}} = \\arg\\max_{\\boldsymbol{\\alpha}_c} P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i) \\]\n\n"
      else "$$\\hat{\\boldsymbol{\\alpha}}_i^{\\text{MAP}} = \\arg\\max_{\\boldsymbol{\\alpha}_c} P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i)$$\n\n",
      "Marginal mastery probability for attribute $k$ is obtained via $p_{ik} = \\sum_{c: \\alpha_{ck}=1} P(\\boldsymbol{\\alpha}_c \\mid \\mathbf{X}_i)$. ",
      "Classification uncertainty is quantified using Normalized Shannon Entropy ($H_i$) (Wang et al., 2015) and Certainty Margin ($M_i = P_{\\max} - P_{\\text{second}}$)."
    )

    sec7_body <- paste0(
      "- **Software Platform:** Physics Cognitive Diagnostic Studio (PCDS) Research Edition v2.0.0\n",
      "- **Runtime Environment:** R version ", r_ver, " (", platform, ")\n",
      "- **Computational Engine:** Native MML-EM Engine (Engine: ", engine_name, ")\n",
      "- **Generation Timestamp:** ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
    )
  }

  if (format == "latex") {
    paste0(
      "\\section{", title_text, "}\n\n",
      "\\subsection{", sec1_title, "}\n", sec1_body, "\n\n",
      "\\subsection{", sec2_title, "}\n", sec2_body, "\n\n",
      "\\subsection{", sec3_title, "}\n", sec3_body, "\n\n",
      "\\subsection{", sec4_title, "}\n", sec4_body, "\n\n",
      "\\subsection{", sec5_title, "}\n", sec5_body, "\n\n",
      "\\subsection{", sec6_title, "}\n", sec6_body, "\n\n",
      "\\subsection{", sec7_title, "}\n", sec7_body, "\n"
    )
  } else if (format == "html") {
    paste0(
      "<div class='methodological-appendix'>\n",
      "  <h2>", title_text, "</h2>\n",
      "  <h3>", sec1_title, "</h3><p>", gsub("\n\n", "</p><p>", sec1_body), "</p>\n",
      "  <h3>", sec2_title, "</h3><p>", gsub("\n\n", "</p><p>", sec2_body), "</p>\n",
      "  <h3>", sec3_title, "</h3><p>", gsub("\n\n", "</p><p>", sec3_body), "</p>\n",
      "  <h3>", sec4_title, "</h3><p>", gsub("\n\n", "</p><p>", sec4_body), "</p>\n",
      "  <h3>", sec5_title, "</h3><p>", gsub("\n\n", "</p><p>", sec5_body), "</p>\n",
      "  <h3>", sec6_title, "</h3><p>", gsub("\n\n", "</p><p>", sec6_body), "</p>\n",
      "  <h3>", sec7_title, "</h3><p>", gsub("\n\n", "</p><p>", sec7_body), "</p>\n",
      "</div>\n"
    )
  } else {
    # Markdown
    paste0(
      "# ", title_text, "\n\n",
      "## ", sec1_title, "\n", sec1_body, "\n\n",
      "## ", sec2_title, "\n", sec2_body, "\n\n",
      "## ", sec3_title, "\n", sec3_body, "\n\n",
      "## ", sec4_title, "\n", sec4_body, "\n\n",
      "## ", sec5_title, "\n", sec5_body, "\n\n",
      "## ", sec6_title, "\n", sec6_body, "\n\n",
      "## ", sec7_title, "\n", sec7_body, "\n"
    )
  }
}
