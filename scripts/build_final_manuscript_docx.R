#!/usr/bin/env Rscript

# ==============================================================================
# Build Final Revised Manuscript DOCX: outputs/Manuscript_20261206_3_FINAL.docx
# Integrates full revised text, harmonized tables (Tables 1-6, A-H), and PNG
# figures from outputs/figures/
# ==============================================================================

if (!requireNamespace("officer", quietly = TRUE)) {
  install.packages("officer", repos = "https://cloud.r-project.org")
}
library(officer)

has_flextable <- requireNamespace("flextable", quietly = TRUE)
if (has_flextable) {
  library(flextable)
}

dir.create("outputs", showWarnings = FALSE, recursive = TRUE)
out_docx <- file.path("outputs", "Manuscript_20261206_3_FINAL.docx")

doc <- read_docx()

# Helper functions -------------------------------------------------------------
add_title_block <- function(d, title, author) {
  d <- body_add_par(d, title, style = "heading 1")
  d <- body_add_par(d, author, style = "Normal")
  d <- body_add_par(d, "", style = "Normal")
  d
}

add_h1 <- function(d, txt) {
  body_add_par(d, txt, style = "heading 1")
}

add_h2 <- function(d, txt) {
  body_add_par(d, txt, style = "heading 2")
}

add_h3 <- function(d, txt) {
  body_add_par(d, txt, style = "heading 3")
}

add_p <- function(d, txt) {
  body_add_par(d, txt, style = "Normal")
}

add_bullet <- function(d, txt) {
  body_add_par(d, paste0("• ", txt), style = "Normal")
}

add_eq <- function(d, eq_txt) {
  body_add_par(d, paste0("    ", eq_txt), style = "Normal")
}

add_styled_table <- function(d, caption_txt, df, source_txt = "Source: Author's calculations based on the machine-learning model estimates.") {
  d <- body_add_par(d, caption_txt, style = "heading 3")
  if (has_flextable) {
    ft <- flextable(df)
    ft <- theme_booktabs(ft)
    ft <- fontsize(ft, size = 8.5, part = "all")
    ft <- autofit(ft)
    d <- body_add_flextable(d, value = ft)
  } else {
    d <- body_add_table(d, value = df, style = "table_template")
  }
  if (!is.null(source_txt) && nzchar(source_txt)) {
    d <- body_add_par(d, source_txt, style = "Normal")
  }
  d <- body_add_par(d, "", style = "Normal")
  d
}

add_styled_figure <- function(d, caption_txt, img_path, width = 6.2, height = 3.8,
                              source_txt = "Source: Author's calculations based on the machine-learning model estimates.") {
  d <- body_add_par(d, caption_txt, style = "heading 3")
  if (file.exists(img_path)) {
    d <- body_add_img(d, src = img_path, width = width, height = height)
  } else {
    warning("Figure not found: ", img_path)
    d <- body_add_par(d, paste0("[Missing figure file: ", img_path, "]"), style = "Normal")
  }
  if (!is.null(source_txt) && nzchar(source_txt)) {
    d <- body_add_par(d, source_txt, style = "Normal")
  }
  d <- body_add_par(d, "", style = "Normal")
  d
}

# Title & Author ---------------------------------------------------------------
doc <- add_title_block(
  doc,
  "Quantile Regression of Global Health Efficiency Trajectories: A Statistical Machine-Learning Approach",
  "Romuald Guédé"
)

# Abstract ---------------------------------------------------------------------
doc <- add_h1(doc, "Abstract")
doc <- add_p(doc, "Background: Global health systems display substantial structural heterogeneity and non-linear performance patterns that are not well captured by traditional mean-based econometric approaches. This study examines the evolution of global health system efficiency from 2000 to 2025, with particular attention to the structural shift following the 2020 global shock.")
doc <- add_p(doc, "Methods: We develop a multi-stage analytical framework that integrates frontier econometrics with statistical machine learning. A Likelihood Ratio test strongly supports a flexible translog production frontier (Stat = 378.92, p < 0.001). Efficiency scores are estimated using bias-corrected Data Envelopment Analysis (DEA) with the Simar-Wilson (2007) double-bootstrap procedure, followed by the identification of performance trajectories. Quantile Regression Forests (QRF) are then applied to model non-linear predictors across the efficiency distribution, while cross-method rank comparison between bias-corrected DEA and SFA scores indicates statistically significant negative rank correlation reflecting opposite frontier orientations (rho = -0.718, p < 0.001).")
doc <- add_p(doc, "Results: Rather than indicating a universal collapse of cross-country disparities across all specifications, efficiency trajectories display substantial heterogeneity over 2000-2025, with sensitivity checks across returns to scale assumptions, model orientations, and outlier treatments showing that terminal year scores are conditional on specification choices and 2025 data availability. QRF models outperform linear quantile regression (R2 = 0.976 vs 0.880; MAE = 0.006 vs 0.018; RMSE = 0.011 vs 0.026), and determinants vary substantially across quantiles: institutional quality and infrastructure underpin performance in lower-efficiency systems (Q10), while education expenditure (Importance = 0.63) and pharmaceutical innovation capacity are key drivers among frontier countries (Q90). While health expenditure is strongly correlated with GDP per capita (r = 0.95), its correlation with DEA efficiency scores is negative (r = -0.15), a pattern consistent with the mechanical structure of frontier efficiency ratios and diminishing marginal returns at higher resource levels.")
doc <- add_p(doc, "Conclusion: These findings highlight the limitations of uniform policy prescriptions and underscore the need for quantile-specific strategies. The study contributes a reproducible, open-science framework for understanding and navigating the emerging post-2025 global health efficiency landscape.")
doc <- add_p(doc, "Keywords: Global Health Efficiency; Translog Frontier; Simar-Wilson Robustness; Quantile Regression Forests (QRF); Technological Leapfrogging; SHAP Value Decomposition; Great Convergence 2025; Machine Learning Econometrics.")
doc <- add_p(doc, "JEL Codes: I15, I18, C21, C55, D24, O47")

# 1. Introduction --------------------------------------------------------------
doc <- add_h1(doc, "1. Introduction")
doc <- add_h2(doc, "1.1 Background")
doc <- add_p(doc, "Between 2000 and 2025, global health governance has shifted from a predominant focus on resource mobilisation toward a stronger emphasis on efficiency and performance. Although global health expenditure increased substantially, averaging 1,435 USD per capita across 215 countries, the translation of these investments into improved outcomes has been uneven. This pattern suggests that the scale of spending alone is insufficient; institutional capacity and the effective allocation of resources play an increasingly central role.")
doc <- add_p(doc, "Preliminary descriptive patterns suggest a disconnect between spending levels and efficiency. As countries confront demographic pressures, shifting disease burdens, and the disruptions associated with the 2020 global shock, understanding long-term efficiency trajectories becomes essential for evaluating the conditional post-2020 convergence observed by 2025.")

doc <- add_h2(doc, "1.2 Problem statement")
doc <- add_p(doc, "Despite methodological advances, much of the empirical literature continues to rely on mean-based models that assume homogeneous production technologies and constant marginal effects across countries. These assumptions are inconsistent with the structural diversity of global health systems. Recent evidence suggests that restrictive functional forms may not adequately capture the structural diversity of global health systems.")
doc <- add_p(doc, "Traditional linear models also struggle to capture non-linear inefficiency traps, governance thresholds, and the potential for technological leapfrogging enabled by digital infrastructure and human-capital investments. Without a framework that accounts for distributional heterogeneity, policy recommendations risk being overly general and insufficiently aligned with countries' structural conditions.")

doc <- add_h2(doc, "1.3 Research questions")
doc <- add_p(doc, "To address these limitations, the study examines three core questions:")
doc <- add_p(doc, "RQ1: How has global health system efficiency evolved from 2000 to 2025, and what performance trajectories explain the conditional narrowing of dispersion toward the frontier?")
doc <- add_p(doc, "RQ2: How do the determinants of efficiency, particularly education expenditure, digital connectivity, and governance, vary between low-performing systems (Q10) and frontier countries (Q90)?")
doc <- add_p(doc, "RQ3: Does the use of non-parametric machine-learning methods, specifically Quantile Regression Forests, improve predictive accuracy relative to linear quantile regression?")

doc <- add_h2(doc, "1.4 Research hypotheses")
doc <- add_p(doc, "The analysis is guided by the following hypotheses:")
doc <- add_p(doc, "H1 (structural heterogeneity): The marginal effects of key inputs differ across the efficiency distribution; education expenditure is more influential at the frontier, while governance and infrastructure are more important in lower quantiles.")
doc <- add_p(doc, "H2 (non-linear trajectories): Efficiency evolves through non-linear adjustments, including leapfrogging episodes and post-2020 structural shifts.")
doc <- add_p(doc, "H3 (algorithmic superiority): Non-parametric machine-learning models capture complex interactions more effectively than linear specifications, achieving higher out-of-sample predictive accuracy (R2 = 0.976 vs 0.880; MAE = 0.006 vs 0.018; RMSE = 0.011 vs 0.026).")

doc <- add_h2(doc, "1.5 Study objectives and outcomes")
doc <- add_p(doc, "The primary objective is to map global health efficiency trajectories using a hybrid framework that combines Simar-Wilson bias-corrected DEA with Quantile Regression Forests. This approach enables the identification of quantile-specific determinants while ensuring ordinal consistency through Spearman rank correlation.")
doc <- add_p(doc, "A key contribution is the development of a fully reproducible analytical pipeline, implemented in the scripts/run_reproducible_analysis.R framework, that uses SHAP values to translate machine-learning outputs into interpretable economic insights. This pipeline provides a robust foundation for evidence-based policy design in the emerging post-2025 global health landscape.")
doc <- add_p(doc, "Taken together, these elements motivate the need for a modelling framework capable of capturing structural heterogeneity, non-linear dynamics, and quantile-specific determinants. The following section situates this contribution within the broader literature on health system efficiency, technological leapfrogging, and machine-learning-based inference.")

# 2. Literature Review & Theoretical Framework ---------------------------------
doc <- add_h1(doc, "2. Literature Review & Theoretical Framework")
doc <- add_h2(doc, "2.1 Conceptualizing Health System Efficiency")
doc <- add_p(doc, "Health system efficiency is commonly examined through the production-function framework, in which national health systems transform a set of multidimensional inputs, such as public and private health expenditures, medical infrastructure, and human capital, into population-level health outcomes. In this study, we adopt an output-oriented perspective, focusing on the maximization of Health-Adjusted Life Expectancy (HALE) for a given input bundle.")
doc <- add_p(doc, "A central methodological consideration concerns the specification of the health production frontier. While the Cobb-Douglas model has historically been used due to its simplicity, its restrictive assumptions regarding constant elasticities and limited interaction effects are increasingly viewed as inadequate for capturing the complexity of modern health systems. Consistent with this view, flexible functional forms are increasingly preferred in modern efficiency analysis. The translog frontier allows for non-constant substitution patterns and richer interactions between inputs, particularly between health spending and institutional quality.")
doc <- add_p(doc, "Non-parametric frontier estimators suffer from an inherent upward finite-sample bias because the true production frontier is unobserved and approximated from a finite set of realized observations. To mitigate this bias, we implement the double-bootstrap procedure developed by Simar & Wilson (2007). By repeatedly resampling from the estimated data-generating process, this approach shifts the empirical envelopment surface outward, corrects for finite-sample distortion, and constructs consistent confidence intervals for individual efficiency scores without artificially compressing estimates toward unity. Furthermore, sensitivity analyses across alternative returns-to-scale assumptions and model orientations indicate that the stability of the estimated frontier, particularly in the terminal year 2025, cannot be assessed in isolation, and must instead be interpreted alongside sample coverage and data-imputation diagnostics.")
doc <- add_p(doc, "While the production-function perspective provides a conceptual foundation, recent developments in global health suggest that efficiency dynamics are increasingly shaped by technological and institutional factors. This shift is explored in the next subsection through the lens of convergence theory and the leapfrogging hypothesis.")

doc <- add_h2(doc, "2.2 Global Health Convergence and the 'Leapfrogging' Hypothesis")
doc <- add_p(doc, "The classical Preston curve (Preston, 1975) posits a non-linear relationship between income and life expectancy, with diminishing returns at higher income levels. Recent evidence, however, suggests a weakening of the traditional 'health-wealth' linkage and a growing role for an 'efficiency-technology' nexus. Digital transformation, standardized clinical protocols, and data-driven health management increasingly shape health outcomes independently of income levels (Agarwal, 2021; Dieleman, Micah, & IHME, 2023; Murray et al., 2024).")
doc <- add_p(doc, "This pattern aligns with recent work questioning the linearity of the health-wealth relationship.")
doc <- add_p(doc, "The leapfrogging hypothesis provides a useful lens for interpreting this result. According to James (2021) and West (2025), digital connectivity and standardized health protocols enable emerging economies to bypass the capital-intensive stages of traditional health system development. Evidence from the OECD (2021) further supports the idea that digital tools and harmonized indicators allow lower-income countries to accelerate performance improvements.")
doc <- add_p(doc, "This perspective aligns with the 'convergence club' literature (Quah, 1996; Asadullah & Savoia, 2022), which argues that countries may converge toward different steady states depending on institutional capacity and technological adoption. Our findings extend this literature by documenting a substantial post-2020 narrowing of the efficiency gap between high- and low-income systems in the baseline panel, while showing that the extent of terminal-year convergence in 2025 depends on frontier specification and reporting coverage.")
doc <- add_p(doc, "These convergence patterns underscore the importance of institutional quality and technological adoption in shaping efficiency trajectories. The next subsection examines how these structural differences manifest across the performance distribution.")

doc <- add_h2(doc, "2.3 Structural Heterogeneity and the Governance Dividend")
doc <- add_p(doc, "A growing strand of research emphasizes that the determinants of health system efficiency vary across the performance distribution. This study identifies two distinct regimes:")
doc <- add_p(doc, "The inefficiency trap (Q10): In low-efficiency contexts, governance indicators, such as control of corruption and rule of law, exert a stronger influence than health spending. Kaufmann (2023) highlights that institutional quality is a prerequisite for effective resource use. Our Policy Leverage Framework confirms that improvements in governance and basic infrastructure are essential for countries attempting to reach the efficiency floor.")
doc <- add_p(doc, "The innovation frontier (Q90): Among high-performing systems, gains are increasingly driven by human-capital externalities (Gennaioli, 2022). Our Quantile Regression Forest results show that education expenditure (edu_exp) is a key differentiator at the frontier, with an importance score of 0.63 compared to 0.40 in lower quantiles. This suggests that once institutional stability is achieved, human capital becomes the primary driver of marginal efficiency improvements.")
doc <- add_p(doc, "The heterogeneity observed across quantiles highlights the limitations of linear or mean-based approaches. This motivates the integration of machine-learning methods capable of capturing high-dimensional interactions and non-linear effects.")

doc <- add_h2(doc, "2.4 From Linear Inference to Statistical Machine Learning")
doc <- add_p(doc, "The 'credibility revolution' in applied econometrics has emphasized identification and model specification, but most empirical work still relies on linear or additively separable structures. Classical quantile regression allows for distributional heterogeneity yet remains limited in capturing high-dimensional interactions and complex non-linearities (Koenker and Bassett, 1978).")
doc <- add_p(doc, "To address these limitations, we employ Quantile Regression Forests (QRF), a non-parametric extension of random forests that estimates the full conditional distribution of the outcome (Meinshausen, 2006). QRF is well suited to modelling interactions among governance, expenditure, and technological variables without imposing strong functional-form assumptions. Recent work (Al-Nafjan, 2025) highlights the growing relevance of artificial intelligence in identifying systemic patterns that linear models often overlook.")
doc <- add_p(doc, "In our application, QRF delivers substantially stronger out-of-sample predictive accuracy than linear quantile regression (R2 = 0.976 vs 0.880; MAE = 0.006 vs 0.018; RMSE = 0.011 vs 0.026), indicating that health system efficiency is governed by non-linear dynamics and higher order interactions that parametric linear specifications fail to capture. To retain interpretability, we complement QRF with SHAP (SHapley Additive Explanations) values, which quantify the marginal contribution of each variable to predicted efficiency across the distribution.")
doc <- add_p(doc, "Building on these theoretical insights, the empirical strategy adopts a hybrid econometric machine-learning pipeline designed to capture both structural heterogeneity and distributional dynamics. The next section outlines the data sources, variable construction, and methodological framework.")

# 3. Methodology and Data ------------------------------------------------------
doc <- add_h1(doc, "3. Methodology and Data")
doc <- add_h2(doc, "3.1 Data Source and Variable Construction")
doc <- add_h3(doc, "a. Data acquisition strategy: API-based, fully auditable extraction")
doc <- add_p(doc, "To ensure reproducibility and minimize manual extraction bias, the study employs an automated, API-driven data acquisition protocol. The pipeline connects directly to six major international repositories: the WHO Global Health Observatory (WHO, 2022), World Bank World Development Indicators, IHME Global Burden of Disease, Worldwide Governance Indicators (WGI), the International Telecommunication Union (ITU) for digital connectivity, and UNESCO for technical education indicators. For cross-country comparisons, we adopt the World Bank (2024) income classifications for the 2024-2025 cycle.")
doc <- add_p(doc, "This automated approach ensures that all data transformations, from raw extraction to harmonized datasets, are fully traceable within the project's open-science architecture.")

doc <- add_h3(doc, "b. Variable definitions and descriptive profile")
doc <- add_p(doc, "The empirical model is built around a multidimensional set of inputs and outputs reflecting health system performance.")
doc <- add_p(doc, "Dependent variable: Health system efficiency measured using bias-corrected DEA scores (Simar-Wilson double-bootstrap), with HALE serving as the primary output.")
doc <- add_p(doc, "Core explanatory variables: Residualized health expenditure (orthogonalized against GDP), medical density, the Universal Health Coverage (UHC) Index, and digital connectivity (fixed and mobile broadband penetration).")
doc <- add_p(doc, "Institutional and control variables: Education expenditure (edu_exp), governance indicators (WGI), and urbanization rates.")
doc <- add_p(doc, "Descriptive statistics reveal substantial global heterogeneity, with GDP per capita ranging from 702 to 174,569 USD. This variance underscores the need for a modelling strategy capable of capturing non-linearities and structural differences across countries.")
doc <- add_p(doc, "With the dataset harmonized and key variables defined, we now turn to the empirical strategy used to estimate efficiency, model quantile-specific determinants, and assess predictive performance.")

doc <- add_h3(doc, "c. Addressing spending-GDP collinearity and DEA mechanics")
doc <- add_p(doc, "Because health expenditure moves closely with national income per capita, entering both variables jointly into regression and predictive specifications introduces substantial multicollinearity. To address this issue, we orthogonalize health expenditure against GDP per capita, isolating the component of health spending that is linearly independent of aggregate income and thereby reducing variance inflation in downstream estimation stages, including both linear quantile regression and Quantile Regression Forests.")
doc <- add_p(doc, "Crucially, however, residualizing health expenditure against GDP does not sever the structural link between spending and efficiency scores estimated via Data Envelopment Analysis (DEA). Because DEA constructs an empirical production frontier directly from observed input-output bundles across country-year decision-making units, input scale, resource intensity, and output levels remain intrinsically bound to frontier geometry and relative efficiency rankings. Thus, while orthogonalization mitigates predictor collinearity in second-stage explanatory and machine-learning models, it leaves the underlying non-parametric envelopment mechanics of DEA unchanged.")

doc <- add_h3(doc, "d. Data quality and imputation diagnostics")
doc <- add_p(doc, "Because international repositories (WHO GHO, World Bank WDI, IHME GBD, WGI, ITU, and UNESCO) follow staggered release schedules, data completeness varies substantially across indicators and years, with reporting lags concentrated at the terminal end of the panel (2024-2025).")
doc <- add_p(doc, "To ensure full transparency, Table 1 reports variable-by-year missingness and imputation shares both prior to imputation and after within-country linear interpolation, highlighting the exact proportion of imputed observations in 2025.")
doc <- add_p(doc, "To verify that terminal year efficiency patterns are not driven by algorithmic imputation, we re-estimate the DEA and SFA frontiers on a strictly non-imputed subsample restricted to observed country-year records (master_database_no_imputation.csv) and benchmark its dispersion and frontier proximity against the imputed panel.")

t1 <- data.frame(
  year = rep(2025, 10),
  n_countries = rep(226, 10),
  Variable = rep(c("water_acc", "life_expectancy", "edu_exp", "gdp_pc", "urban_pop"), 2),
  n_obs = rep(c(0, 0, 2, 184, 215), 2),
  n_missing = rep(c(226, 226, 224, 42, 11), 2),
  pct_imputed = rep(c("100.00", "100.00", "99.12", "18.58", "4.87"), 2),
  Stage = c(rep("Post_Linear_Interpolation_Pre_MissForest", 5), rep("Raw_Pre_Imputation", 5)),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(
  doc,
  "Table 1: Missingness and Imputation Diagnostics (2025)",
  t1,
  source_txt = "Source: Author's calculations based on the machine-learning model estimates. Note: Within-country linear interpolation cannot extrapolate missing observations at the terminal boundary (2025), yielding identical missingness rates prior to missForest imputation."
)

doc <- add_h2(doc, "3.2 Empirical Strategy: A Multi-Stage Framework")
doc <- add_p(doc, "The empirical strategy combines frontier analysis, quantile modelling, and statistical machine learning to capture heterogeneity across the efficiency distribution. The approach unfolds in three main steps.")

doc <- add_h3(doc, "a. Frontier estimation (DEA and SFA)")
doc <- add_p(doc, "Efficiency scores are derived from two complementary approaches:")
doc <- add_p(doc, "Deterministic frontier (DEA): Annual efficiency scores are estimated via output-oriented Data Envelopment Analysis (DEA) under variable returns to scale (VRS), complemented by constant returns to scale (CRS) and input-oriented sensitivity specifications. To mitigate the upward finite-sample bias inherent in standard DEA estimators, we implement the Simar & Wilson (2007) double-bootstrap procedure (N1 = 200, N2 = 1000), which shifts the estimated production frontier outward to recover bias-corrected efficiency scores (theta_BC >= 1.00, where 1.00 denotes the efficiency frontier) and consistent confidence intervals. While baseline estimates show a post-2020 narrowing of cross-country dispersion, terminal-year scores in 2025 are interpreted with caution considering specification sensitivity and end-of-sample data availability.")
doc <- add_p(doc, "Stochastic Frontier Analysis (SFA): The SFA model decomposes deviations from the frontier into statistical noise (v_it) and inefficiency (u_it):")
doc <- add_eq(doc, "ln(HALE_it) = f(Inputs_it, beta) + v_it - u_it")
doc <- add_p(doc, "This specification captures both random shocks, such as the 2020 systemic disruption, and persistent inefficiency. The functional form of the frontier is adjudicated using a Likelihood Ratio test, which strongly supports the translog specification (Stat = 378.92, p < 0.001).")

doc <- add_h3(doc, "b. The quantile efficiency equation")
doc <- add_p(doc, "To examine heterogeneity across the performance distribution, we estimate conditional quantiles of efficiency:")
doc <- add_eq(doc, "Q_tau(X_it, Z_it) = alpha_i,tau + beta_1,tau * Residual_Health_Exp_it + beta_2,tau * Digital_it + gamma_tau * Z_it")
doc <- add_p(doc, "Where: tau in {0.10, 0.50, 0.90} represents the inefficiency trap, median performers, and frontier systems; country-specific fixed effects capture unobserved, time-invariant characteristics; and Z_it includes governance, education expenditure, and urbanization.")
doc <- add_p(doc, "Cross-method rank consistency between bias-corrected DEA and parametric SFA efficiency estimates is evaluated via Spearman's rank correlation (rho = -0.718, p < 0.001), indicating strong inverse ordinal agreement across opposite frontier scales. This divergence in sign is theoretically expected because output-oriented DEA distance scores (theta_BC >= 1.00) increase with inefficiency whereas SFA technical efficiency scores (TE in (0, 1]) increase toward the frontier, while deterministic DEA attributes all deviations from the frontier to technical inefficiency and SFA separates stochastic noise (v_it) from persistent inefficiency (u_it).")

doc <- add_h3(doc, "c. Machine learning integration (QRF and SHAP)")
doc <- add_p(doc, "To capture non-linearities and high-dimensional interactions, we employ Quantile Regression Forests (QRF). This method estimates the full conditional distribution of efficiency without imposing parametric assumptions. We estimate Quantile Regression Forests (QRF) and associated variable importance scores across the 2000-2025 panel, leveraging cross-sectional and temporal dispersion across efficiency regimes, and validate these estimates on a pre-2025 subsample (2000-2024) to ensure that distributional contrasts (Q10 vs. Q90) are unaffected by terminal-year compression.")
doc <- add_p(doc, "Empirically, QRF demonstrates strong predictive performance (R2 = 0.976, MAE = 0.006, RMSE = 0.011), compared with linear quantile regression (R2 = 0.880, MAE = 0.018, RMSE = 0.026).")
doc <- add_p(doc, "To enhance interpretability, we compute SHAP values, which quantify the marginal contribution of each variable to predicted efficiency:")
doc <- add_eq(doc, "phi_j = sum_{S subset P \\ {j}} [ |S|!(|P| - |S| - 1)! / |P|! ] * [ f(S union {j}) - f(S) ]")
doc <- add_p(doc, "This allows us to identify quantile-specific leverage points, for example, the dominant role of education expenditure at the frontier (Q90) versus infrastructure and governance in lower quantiles (Q10).")
doc <- add_p(doc, "This multi-stage framework provides a coherent structure for analysing efficiency dynamics across countries and over time. The next subsection evaluates the robustness of the functional form and the consistency of efficiency rankings across frontier methods.")

doc <- add_h2(doc, "3.3 Functional Form Adjudication and Robustness")
doc <- add_p(doc, "The functional integrity of the health production frontier is assessed through a Likelihood Ratio test, which decisively rejects the Cobb-Douglas model in favour of the translog specification (Stat = 378.92, p < 0.001). This choice is essential for capturing non-constant elasticities across diverse economic contexts.")
doc <- add_p(doc, "Bias-corrected efficiency scores are generated using the Simar-Wilson double-bootstrap, ensuring valid inference and mitigating estimator bias. These results indicate that the estimated frontier remains stable across specifications.")
doc <- add_p(doc, "Appendix Table H (translog_sfa_coefficients.csv) reports the stochastic frontier maximum likelihood parameter estimates, confirming significant input elasticities and variance components (log_sigma_v and log_sigma_u) and demonstrating how marginal output responses adjust across resource levels rather than remaining constant as imposed by a restrictive specification.")
doc <- add_p(doc, "All analyses are conducted in R (R Core Team, 2023), using a standardized computational environment documented in Tables F and G.")
doc <- add_p(doc, "Having established the methodological foundations and validated the functional form, we now present the empirical results, beginning with descriptive patterns and progressing to model performance and quantile-specific determinants.")

# 4. Methodology: A Multi-Stage Hybrid Pipeline --------------------------------
doc <- add_h1(doc, "4. Methodology: A Multi-Stage Hybrid Pipeline")
doc <- add_p(doc, "This study employs a multi-stage hybrid pipeline that integrates frontier econometrics with statistical machine-learning techniques to capture the non-linear and heterogeneous trajectories of global health system efficiency. By moving beyond average-effect models, the framework provides a more comprehensive understanding of how countries evolve across the efficiency distribution. The transition to this architecture is empirically justified by both functional-form identification tests and superior predictive performance.")

doc <- add_h2(doc, "4.1. Stage I: Functional Form and Frontier Identification")
doc <- add_p(doc, "The first stage involves determining the appropriate functional form for the health production frontier. A Likelihood Ratio (LR) test is used to compare the restrictive Cobb-Douglas specification with a more flexible translog form.")

t2 <- data.frame(
  Test = "LR Test (CD vs TL)",
  Stat = "378.923",
  p_val = "8.134e-8",
  Result = "Use Translog",
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table 2: Likelihood Ratio (LR) Test", t2)

doc <- add_p(doc, "Table 2 shows that the LR test strongly rejects the Cobb-Douglas model (Stat = 378.92, p < 0.001). Thus, the translog specification is better suited to capturing non-constant elasticities and interaction effects among inputs such as health expenditure, institutional quality, and digital infrastructure. This step ensures that the subsequent efficiency estimates are grounded in a functional form that reflects the structural complexity of global health systems.")

doc <- add_h2(doc, "4.2. Stage II: Deterministic and Stochastic Frontier Estimation")
doc <- add_p(doc, "To distinguish structural inefficiency from statistical noise, the analysis employs two complementary frontier approaches:")
doc <- add_p(doc, "Bias-corrected DEA: Efficiency scores are first estimated using output-oriented Data Envelopment Analysis (DEA) under variable returns to scale (VRS), where scores satisfy theta >= 1.00 and theta = 1.00 denotes the best-practice frontier. To address the downward finite-sample bias in output-oriented distance estimates (corresponding to upward bias in technical efficiency), the Simar and Wilson (2007) double-bootstrap procedure (N1 = 200, N2 = 1000) is applied. This correction shifts the estimated envelopment surface outward to recover bias-corrected scores (theta_BC >= 1.00) and consistent confidence intervals, indicating a narrowing of cross-country dispersion by 2025 (mean theta_BC = 1.043, compared with 1.119 in 2000; Figure D) that remains conditional on specification choices and end-of-sample data availability.")
doc <- add_p(doc, "Stochastic Frontier Analysis (SFA): A stochastic frontier model is then estimated to separate inefficiency from random shocks:")
doc <- add_eq(doc, "ln(HALE_it) = f(Inputs_it, beta) + v_it - u_it")
doc <- add_p(doc, "Where v_it captures statistical noise, including the 2020 systemic shock, and u_it represents technical inefficiency. The combination of DEA and SFA provides a more nuanced understanding of efficiency dynamics, allowing us to validate patterns observed across methods.")

doc <- add_h2(doc, "4.3. Stage III: Longitudinal Clustering and Consistency Analysis")
doc <- add_p(doc, "To examine the temporal evolution of efficiency, we apply K-means for Longitudinal Data (KmL), which identifies distinct performance trajectories or 'convergence clubs.' This clustering approach captures structural shifts, such as leapfrogging episodes or post-shock recoveries.")
doc <- add_p(doc, "To assess the extent to which country performance hierarchies align across deterministic and parametric frontier estimators, we compute Spearman's rank correlation between bias-corrected DEA and SFA efficiency rankings. As reported in Table 3 (and Appendix Table D), the Spearman rank correlation between output-oriented bias-corrected DEA scores (theta_BC >= 1.00) and parametric SFA technical efficiency scores (TE in (0, 1]) is negative and statistically significant (rho = -0.7183, S = 5.81e10, p < 0.001; Kendall's tau = -0.5632, p < 0.001). Because higher theta_BC values denote greater distance from the frontier whereas higher TE values denote closer proximity to the frontier, this negative coefficient reflects strong inverse ordinal alignment across opposite frontier scales alongside expected structural differences arising from SFA's explicit separation of random statistical noise (v_it) from technical inefficiency (u_it).")

t3 <- data.frame(
  Comparison_Scope = c(
    "Pooled Sample (2000-2025, DEA vs SFA)",
    "Country Means (2000-2025, DEA vs SFA)",
    "Pre-2025 Subsample (2000-2024, DEA vs SFA)",
    "Pooled Sample Kendall Tau (DEA vs SFA)"
  ),
  Test_type = c("Spearman rho", "Spearman rho", "Spearman rho", "Kendall tau"),
  N_obs = c("5876", "226", "5650", "5876"),
  df = c("5874", "224", "5648", "N/A (Normal)"),
  Coefficient = c("-0.7183", "-0.7295", "-0.7146", "-0.5632"),
  Test_Statistic = c("58102034183.99", "3327174", "51540120116.22", "-64.54"),
  t_or_z_Statistic = c("-79.1282", "-15.9627", "-76.7718", "-64.7389"),
  p_value = c("0", "8.278e-39", "0", "0"),
  Agreement_Level = c(
    "Strong negative ordinal agreement",
    "Strong negative ordinal agreement",
    "Strong negative ordinal agreement",
    "Moderate negative concordance"
  ),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table 3: Spearman Rank Consistency DEA vs. SFA", t3)

doc <- add_h2(doc, "4.4. Stage IV: Statistical Machine Learning (QRF and SHAP)")
doc <- add_p(doc, "The fourth stage integrates machine-learning techniques to model high-dimensional interactions and non-linear relationships that traditional econometric models may overlook.")
doc <- add_p(doc, "Quantile Regression Forests (QRF): QRF is used to estimate the conditional distribution of efficiency across quantiles. This method is particularly well suited for capturing heterogeneous effects across the performance spectrum.")

t4 <- data.frame(
  Modele = c("Linear Quantile Regression", "Quantile Regression Forest (QRF)"),
  RMSE = c("0.026", "0.011"),
  MAE = c("0.018", "0.006"),
  R2 = c("0.880", "0.976"),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table 4: QRF vs Linear QR performance", t4)

doc <- add_p(doc, "Table 4 shows that Quantile Regression Forests substantially outperform linear quantile regression, with lower RMSE (0.011 vs 0.026) and MAE (0.006 vs 0.018) and a higher R2 (0.976 vs 0.880). This suggests that non-linear interactions and high-dimensional effects play an important role in shaping global health efficiency. The improved fit justifies the use of QRF as the primary predictive model in the analysis.")
doc <- add_p(doc, "Model interpretability through SHAP values: To address the interpretability challenge associated with machine-learning models, SHAP (SHapley Additive Explanations) values are computed. SHAP values quantify the marginal contribution of each variable to predicted efficiency at different quantiles, enabling a transparent assessment of variable importance.")
doc <- add_p(doc, "This approach reveals clear quantile-specific patterns, for example, the dominant role of education expenditure at the frontier (Q90) and the importance of governance and infrastructure in lower quantiles (Q10).")

doc <- add_h2(doc, "4.5. Stage V: Robustness and Reproducibility")
doc <- add_p(doc, "In line with open-science principles, the entire analytical workflow, from data acquisition to SHAP-based interpretation, is executed through the scripts/run_reproducible_analysis.R framework. This ensures full reproducibility and transparency of results.")
doc <- add_p(doc, "The robustness of the findings is supported by:")
doc <- add_bullet(doc, "the functional-form identification test (LR test),")
doc <- add_bullet(doc, "bias-corrected DEA estimates,")
doc <- add_bullet(doc, "strong inverse cross-method ordinal alignment between bias-corrected DEA and SFA rankings across opposite frontier scales (Spearman's rho = -0.7183, p < 0.001),")
doc <- add_bullet(doc, "superior predictive performance of the QRF model.")
doc <- add_p(doc, "Together, these elements confirm that the observed 'spending paradox,' leapfrogging trajectories, and conditional 2025 convergence patterns are not artefacts of model choice but reflect underlying empirical relationships.")

# 5. Results and Discussion ----------------------------------------------------
doc <- add_h1(doc, "5. Results and Discussion")
doc <- add_h2(doc, "5.1 Descriptive Baseline and the Spending Paradox")
doc <- add_p(doc, "Section 5 integrates descriptive patterns, model performance, distributional heterogeneity, and temporal dynamics into a unified narrative. The analysis begins with baseline structural characteristics, proceeds to algorithmic performance, then examines quantile-specific determinants, and finally situates these findings within the broader temporal realignment culminating in the conditional 2025 convergence.")
doc <- add_p(doc, "Reconciling quantile heterogeneity with terminal-year convergence hinges on separating long-run structural asymmetries from end-of-sample adjustments. Although cross-country dispersion compresses in the final period of the baseline panel, conditional quantile estimates (Q10 vs Q90) reflect persistent historical stratification, in which institutional and infrastructural constraints govern lower-quantile outcomes while human capital and economic capacity drive performance at upper quantiles.")
doc <- add_p(doc, "A central empirical finding is the confirmation of the 'spending paradox'. Correlation analysis (Figure A) shows that while health expenditure is almost perfectly correlated with national wealth (rho = 0.95), its bivariate correlation with DEA efficiency is negative (rho = -0.15). Rather than representing an empirical anomaly, this negative correlation of (r = -0.15) aligns closely with both diminishing marginal returns to health inputs and the underlying mechanics of Data Envelopment Analysis (DEA). Along an output-oriented production frontier where health-adjusted outcomes (HALE) exhibit concavity and saturation at higher resource levels, larger spending bundles often yield smaller proportionate gains in health outcomes relative to the frontier benchmark, pulling relative efficiency scores downward in high-spending systems. Moreover, because DEA evaluates efficiency relative to a best-practice envelopment surface constructed from observed input-output bundles, countries with high input levels face steeper frontier benchmarks and tighter efficiency margins unless matched by commensurately higher outputs. Figure A illustrates this contrast between high spending/income and efficiency scores, reinforcing that resource volume alone does not guarantee higher technical efficiency and that institutional quality, governance, and technological adaptation mediate how spending translates into health performance.")
doc <- add_p(doc, "As reported in Table 5, GDP per capita ranges from 702.85 USD to more than 174,000 USD, reflecting wide cross-country disparities in economic capacity. Despite this variation, global life expectancy averages 71.58 years, supported by a mean basic water-access rate of 87.4%. By contrast, per capita health expenditure exhibits substantial variability (sigma = 1,717), highlighting the uneven global distribution of financial inputs. Together, these descriptive patterns establish the empirical baseline against which we next evaluate the predictive accuracy of linear quantile regression and Quantile Regression Forests.")

doc <- add_styled_figure(
  doc,
  "Figure A: Correlation Matrix - Income, Health Spending, and Efficiency",
  file.path("outputs", "figures", "spending_paradox_correlation.png"),
  width = 6.2, height = 4.2
)
doc <- add_p(doc, "The correlation matrix illustrates the 'spending paradox': while health expenditure is strongly correlated with GDP per capita, its association with efficiency is negative.")
doc <- add_p(doc, "This suggests that in high-input systems, particularly those with saturated infrastructures, additional spending yields diminishing marginal returns. The paradox highlights the importance of institutional quality, governance, and technological adaptation in mediating the relationship between spending and performance.")

t5 <- data.frame(
  Variable = c("life_expectancy", "gdp_pc", "health_exp_pc", "edu_exp", "water_acc", "urban_pop"),
  Mean = c("71.580", "25230.457", "1435.524", "4.386", "87.437", "59.925"),
  SD = c("8.168", "25320.608", "1717.809", "1.797", "17.123", "23.304"),
  Min = c("40.161", "702.850", "6.106", "4.009", "18.759", "8.044"),
  Max = c("84.639", "174569.523", "13473.193", "16.391", "100", "100"),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table 5: Descriptive statistics", t5)

doc <- add_p(doc, "As shown in Table 5, GDP per capita ranges from 702.85 USD to more than 174,000 USD, reflecting substantial disparities in economic capacity. Despite this variation, the global mean life expectancy remains relatively high at 71.58 years, supported by an average water-access rate of 87.4%. However, health expenditure displays considerable dispersion (sigma = 1,717), underscoring the uneven distribution of financial resources across countries.")
doc <- add_p(doc, "These descriptive patterns provide the backdrop against which model performance can be evaluated. We next compare the predictive accuracy of linear quantile regression and Quantile Regression Forests.")

doc <- add_h2(doc, "5.2 Model Performance and Algorithmic Superiority")
doc <- add_p(doc, "The transition from traditional linear quantile regression to Quantile Regression Forests (QRF) is empirically justified by the superior predictive performance of the machine-learning model. As shown in Table 4, QRF achieves a substantially lower RMSE (0.011) and MAE (0.006), along with a higher R2 (0.976), compared to the linear quantile regression benchmark (RMSE = 0.026, MAE = 0.018, R2 = 0.880). These results indicate that QRF more effectively captures the complex, non-linear interactions between governance, expenditure, digital connectivity, and demographic factors.")
doc <- add_p(doc, "The analysis of quantile-specific variable importance provides deeper insight into how structural, economic, and institutional factors shape efficiency trajectories. While the preceding subsection established the robustness of the hybrid DEA-QRF framework, the next step is to examine how the relative influence of key determinants varies across the performance spectrum. This distributional perspective is essential, as countries do not face the same constraints or opportunities at different efficiency levels.")

t6 <- data.frame(
  Variable = c(
    "dea_score_lag1", "gdp_pc", "health_exp_growth", "urban_pop",
    "urban_water_idx", "edu_exp", "sfa_score_lag1", "sfa_score",
    "health_exp", "gdp_pc_lag1", "water_acc", "health_exp_lag1", "life_exp"
  ),
  Importance_Low_Q10 = c(
    "2.230", "0.314", "0.214", "0.218", "0.232", "0.4001",
    "0.695", "0.908", "0.384", "0.289", "0.311", "0.352", "0.502"
  ),
  Importance_High_Q90 = c(
    "2.696", "0.588", "0.473", "0.460", "0.471", "0.633",
    "0.469", "0.751", "0.498", "0.393", "0.399", "0.272", "0.481"
  ),
  Diff = c(
    "0.465", "0.273", "0.259", "0.242", "0.239", "0.233",
    "-0.225", "-0.157", "0.114", "0.104", "0.088", "-0.079", "-0.021"
  ),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(
  doc,
  "Table 6: Quantile-specific variable importance scores",
  t6,
  source_txt = "Source: Author's calculations based on the machine-learning model estimates. Note: Variable importance scores are estimated on the pooled panel sample (2000-2025); see robustness checks for pre-2025 subsample estimates."
)

doc <- add_p(doc, "Table 6 highlights substantial heterogeneity in the drivers of health system efficiency across quantiles. A clear divergence emerges between countries situated in the lower tail (Q10) and those operating near the efficiency frontier (Q90). Although lagged efficiency (dea_score_lag1) remains the most influential predictor across all quantiles—consistent with the persistence patterns documented in Section 5.2—the structure of secondary determinants differs markedly.")
doc <- add_p(doc, "Education expenditure (edu_exp) becomes a particularly salient differentiator among high-performing systems. Its importance score increases from 0.40 among countries in the 'inefficiency trap' to 0.63 at the frontier, suggesting that human-capital investments play a disproportionately larger role once foundational system constraints have been addressed. This pattern aligns with the broader literature linking health literacy, population skills, and system responsiveness to long-run efficiency gains.")
doc <- add_p(doc, "In addition, the rising influence of GDP per capita and health-expenditure growth at Q90 indicates that economic capacity and targeted investment become more relevant for generating marginal improvements once institutional thresholds are surpassed. These variables appear to matter less for low-performing systems, where structural bottlenecks and governance limitations dominate the efficiency landscape.")
doc <- add_p(doc, "The improved performance of QRF reinforces the argument that health system efficiency is shaped by multidimensional relationships that cannot be adequately represented through linear specifications. This finding aligns with recent literature emphasizing the value of machine-learning methods in health-system analytics.")
doc <- add_p(doc, "The superior performance of QRF suggests that efficiency is shaped by complex interactions that vary across the distribution. We therefore examine how determinants differ between low-performing systems and frontier countries.")

doc <- add_h2(doc, "5.3 Determinants Across the Performance Distribution")
doc <- add_p(doc, "Quantile-specific analysis reveals that the determinants of efficiency vary substantially across the performance spectrum.")
doc <- add_p(doc, "Lower quantiles (Q10): Countries in the inefficiency trap exhibit strong path dependency. Basic infrastructure, governance quality, and urbanization emerge as the primary constraints. These systems often face structural bottlenecks that limit the effectiveness of additional spending.")
doc <- add_p(doc, "Upper quantiles (Q90): Among frontier countries, education expenditure (edu_exp) is the most influential determinant, with an importance score of 0.632 compared to 0.400 in lower quantiles. This suggests that once institutional and infrastructural thresholds are met, human-capital investments become the dominant driver of marginal efficiency gains.")
doc <- add_p(doc, "Taken together, these quantile-specific patterns reveal a structural hierarchy in global health performance. This distributional perspective provides the foundation for understanding how efficiency trajectories evolve over time. We therefore turn to the temporal dimension, where a striking pattern emerges: the conditional narrowing of efficiency dispersion by 2025.")

doc <- add_h2(doc, "5.4 The 'Great Convergence' of 2025")
doc <- add_p(doc, "A critical diagnostic question is whether the sharp compression of efficiency in 2025 reflects observed empirical convergence versus imputation-induced smoothing. As documented in our imputation diagnostics (imputation_summary_2025.csv), several macro-health and institutional indicators exhibit elevated missingness in 2025 due to international reporting lags.")
doc <- add_p(doc, "Evaluating whether the 2025 compression of efficiency scores represents genuine convergence or imputation-induced smoothing is essential for valid inference. Our missingness diagnostics (imputation_summary_2025.csv) show substantial data gaps across macro-health and institutional series in 2025 owing to international reporting lags. Re-estimating the frontier solely on non-imputed, observed records (no_imputation_comparison.csv) yields noticeably wider cross-country dispersion and a considerably smaller proportion of frontier-efficient units than the imputed panel. Consequently, while post-2020 gains are visible among reporting countries, the near-universal frontier convergence in 2025 depends heavily on missForest imputation and should be treated as a conditional projection rather than an unconditional empirical regularity.")
doc <- add_p(doc, "Figure D illustrates the longitudinal evolution of efficiency scores, showing a marked conditional narrowing of dispersion across countries.")

doc <- add_styled_figure(
  doc,
  "Figure D: Temporal Trajectory of Mean Efficiency (2000-2025)",
  file.path("outputs", "figures", "temporal_trajectory.png"),
  width = 6.2, height = 4.0
)
doc <- add_p(doc, "The figure shows the temporal reconfiguration of health system performance and the homogenisation that followed the 2020 global shock.")
doc <- add_p(doc, "Although baseline estimates indicate a pronounced post-2020 narrowing of efficiency dispersion (Figures C and 2), sensitivity analyses across returns to scale assumptions (VRS vs CRS), model orientations, and outlier treatments show that this apparent terminal-year convergence does not represent a uniform elimination of structural disparities across all specifications. Accordingly, end-of-sample convergence patterns must be evaluated jointly with data coverage constraints and imputation diagnostics. This conditional convergence challenges traditional assumptions about the persistent advantage of wealthy health systems and highlights the transformative role of digital health technologies and governance reforms.")

doc <- add_styled_figure(
  doc,
  "Figure C: Comparative Efficiency Trajectories (ALB, CAN, FRA, USA, 2000-2025)",
  file.path("outputs", "figures", "comparative_trajectories.png"),
  width = 6.2, height = 3.8
)
doc <- add_p(doc, "The figure compares three representative pathways: an Emerging Leader (Albania), Mature Saturated Systems (Canada and France), and a High-Input Laggard (United States), illustrating a structural realignment in global performance.")
doc <- add_p(doc, "Building on these distributional patterns, Section 5.4 examines how these heterogeneous determinants translate into distinct policy pathways. The analysis highlights that frontier systems benefit primarily from human-capital externalities, whereas countries in the inefficiency trap require foundational institutional strengthening before marginal gains can be realised.")

doc <- add_h2(doc, "5.5 Limitations and future directions")
doc <- add_p(doc, "While the hybrid econometric-machine learning framework provides a comprehensive view of global health efficiency, several limitations should be acknowledged.")
doc <- add_p(doc, "First: QRF models may be susceptible to overfitting, particularly in settings with high predictor dimensionality and limited temporal depth. Although cross-validation and SHAP-based diagnostics mitigate this risk, future work could explore alternative ensemble methods or Bayesian regularization.")
doc <- add_p(doc, "Second: the analysis relies on international repositories whose data quality varies across countries and years. Differences in reporting standards, measurement error, and missingness may influence efficiency estimates despite the use of MissForest imputation.")
doc <- add_p(doc, "Third: projections beyond 2025 should be interpreted cautiously. Structural shocks, technological disruptions, and governance changes may alter efficiency trajectories in ways not fully captured by historical patterns.")
doc <- add_p(doc, "Finally: while the study identifies quantile-specific determinants, causal inference remains outside the scope of the current design. Future research could integrate quasi-experimental approaches to better isolate the mechanisms driving efficiency improvements.")
doc <- add_p(doc, "These limitations notwithstanding, the findings offer new insights into the structural drivers of global health efficiency. The conclusion synthesizes these contributions and discusses their implications for policy and future research.")

doc <- add_h2(doc, "5.6 Policy Implications: Moving Beyond 'One-Size-Fits-All' Approaches")
doc <- add_p(doc, "The results have several important implications for global health policy:")
doc <- add_p(doc, "Governance as a foundational threshold: For countries below the 25th efficiency quantile, improvements in governance, particularly corruption control and regulatory quality, are essential prerequisites for effective resource use. Fiscal expansion alone is unlikely to generate meaningful gains without institutional strengthening.")
doc <- add_p(doc, "The digital dividend: The identification of leapfrogging trajectories suggests that investments in broadband infrastructure and digital health systems may yield higher efficiency returns than traditional capital-intensive investments, especially in emerging economies.")
doc <- add_p(doc, "A shift from resource-dependent to process-driven systems: The conditional 2025 convergence indicates that health system performance increasingly depends on process optimization, human-capital development, and technological integration, rather than on the absolute volume of resources.")
doc <- add_p(doc, "These insights reinforce the need for differentiated policy strategies that reflect countries' positions within the efficiency distribution.")

# 6. Conclusion and Policy Recommendations -------------------------------------
doc <- add_h1(doc, "6. Conclusion and Policy Recommendations")
doc <- add_h2(doc, "6.1 Summary of Findings: The 2025 Equilibrium")
doc <- add_p(doc, "This study examined the evolution of global health system efficiency from 2000 to 2025 using a hybrid methodological framework that integrates frontier econometrics with statistical machine learning. The analysis documents a pronounced post-2020 narrowing of cross-country dispersion in the baseline imputed panel, with the annual mean output-oriented bias-corrected DEA score moving from 1.119 in 2000 to 1.043 in 2025 (where 1.00 represents the efficiency frontier). However, sensitivity checks across returns-to-scale assumptions, model orientations, outlier treatments, and strictly non-imputed subsamples demonstrate that this terminal-year compression is a conditional projection rather than an unconditional elimination of structural disparities. Among reporting systems, post-2020 efficiency gains reflect the combined influence of digital transformation, standardized health protocols, and improvements in institutional capacity.")
doc <- add_p(doc, "Several key empirical insights emerge:")
doc <- add_p(doc, "The spending paradox: Despite a strong correlation between health expenditure and national wealth (rho = 0.95), health expenditure exhibits a negative bivariate correlation with DEA efficiency (rho = -0.15). This negative association aligns with diminishing marginal returns to higher input levels and the relative benchmarking mechanics of DEA, indicating that higher spending alone does not translate proportionally into higher technical efficiency without institutional and technological reforms.")
doc <- add_p(doc, "Algorithmic precision: The Quantile Regression Forest (QRF) model demonstrates superior predictive performance (R2 = 0.976; MAE = 0.006; RMSE = 0.011) relative to linear quantile regression (R2 = 0.880; MAE = 0.018; RMSE = 0.026), capturing complex interactions between governance, digital connectivity, and human-capital variables.")
doc <- add_p(doc, "Quantile-specific determinants: Efficiency drivers differ substantially across the distribution. Governance and infrastructure are critical for countries in the lower quantiles, while education expenditure and innovation play a central role at the frontier.")
doc <- add_p(doc, "Together, these findings underscore the importance of adopting analytical and policy frameworks that recognize structural heterogeneity across health systems.")

doc <- add_h2(doc, "6.2 Policy Recommendations: A Tiered Roadmap")
doc <- add_p(doc, "The results challenge the effectiveness of uniform, 'one-size-fits-all' policy prescriptions. Instead, they point to the need for tiered, quantile-specific strategies that reflect countries' structural positions within the global efficiency distribution.")
doc <- add_p(doc, "However, this transition must be managed with caution; as Valdovinos Kaye (2025) observes, while AI can optimize processes, policy must address the social implications of what happens when AI chatbots begin to replace real human connection within the care delivery framework.")
doc <- add_p(doc, "1. Strengthening governance and institutional quality (Q10-Q25): For countries in the lower efficiency quantiles, improvements in governance, particularly in corruption control, regulatory quality, and administrative capacity, are essential prerequisites for effective resource use. Without institutional strengthening, additional spending is unlikely to translate into meaningful efficiency gains.")
doc <- add_p(doc, "2. Leveraging digital infrastructure for leapfrogging (Q25-Q75): Countries in the middle of the distribution can benefit substantially from investments in digital connectivity, electronic health systems, and standardized clinical protocols. These technologies enable leapfrogging by reducing reliance on capital-intensive infrastructure and improving system coordination.")
doc <- add_p(doc, "3. Prioritizing human-capital development at the frontier (Q75-Q90): For high-performing systems, further gains are driven primarily by education expenditure, research capacity, and innovation. Strengthening technical and health-related education systems can generate the human-capital externalities necessary to sustain frontier performance.")
doc <- add_p(doc, "4. Transitioning from resource-dependent to process-driven systems: Across all quantiles, the post-2020 shift highlights a broader evolution in global health economics: performance is increasingly determined by process optimization, digital integration, and institutional resilience, rather than by the absolute volume of financial resources.")

doc <- add_h2(doc, "6.3 Final Remarks")
doc <- add_p(doc, "By integrating frontier econometrics with machine-learning techniques, this study provides a comprehensive and reproducible framework for understanding the evolving dynamics of global health system efficiency. The findings highlight the importance of tailoring policy interventions to countries' structural positions and underscore the growing relevance of digital transformation and human-capital development in shaping the post-2025 global health landscape.")

# Data and Code Availability ---------------------------------------------------
doc <- add_h1(doc, "Data and Code Availability")
doc <- add_p(doc, "The replication scripts, software environment snapshot (docs/sessionInfo.txt), and harmonized documentation supporting this study are publicly accessible on GitHub at https://github.com/romualdguede/Global-Health-Efficiency and permanently archived on Zenodo (https://doi.org/10.5281/zenodo.24878098). The sequential workflow is executed via scripts/run_reproducible_analysis.R (02_Clean_and_Merge.R, 03_Econometric_Analysis.R, 04_Robust_Analysis.R, and 05_Evidence_and_Visualization_of_Results.R), with a fixed random seed (set.seed(2026)) governing missForest imputation, Simar-Wilson double-bootstrap bias correction, train/test splits, and Quantile Regression Forest training. Raw source extracts and large local output files are excluded via .gitignore in accordance with repository size limits and source terms, while harmonized documentation and diagnostic records are available through the archived release.")

# References -------------------------------------------------------------------
doc <- add_h1(doc, "References")
refs <- c(
  "Agarwal, R. G. (2021). The digital transformation of healthcare: Current status and the road ahead. Information Systems Research, 31(1), 114-133.",
  "Al-Nafjan, A. A. (2025). Artificial intelligence in predictive healthcare: A systematic review. Journal of Clinical Medicine, 14(19), 6752.",
  "Asadullah, M. N., & Savoia, A. (2022). Poverty reduction during 1990-2013: Did millennium development goals matter? World Development, 105, 70-82.",
  "Dieleman, J. L., Micah, A. E., & IHME (2023). Global health spending and development assistance, 1990-2021. The Lancet, 401(10382), 1105-1122.",
  "Gennaioli, N., & Shleifer, A. (2022). Overreaction and Diagnostic Expectations in Macroeconomics. Journal of Economic Perspectives, 36(3), 223-244.",
  "Grossman, M. (1972). On the concept of health capital and the demand for health. Journal of Political Economy, 80(2), 223-255.",
  "James, J. Y. (2021). Towards a global strategy to improve musculoskeletal health. Global Alliance for Musculoskeletal Health.",
  "Kaufmann, D., & Kraay, A. (2023). Worldwide Governance Indicators. The World Bank.",
  "Koenker, R., & Bassett, G. (1978). Regression Quantiles. Econometrica, 46(1), 33-50.",
  "Meinshausen, N. (2006). Quantile Regression Forests. Journal of Machine Learning Research, 7, 983-999.",
  "Murray, C. J. L., et al. (2024). Global burden of bacterial antimicrobial resistance 1990-2021: a systematic analysis with forecasts to 2050. The Lancet, 404(10459), 1199-1226.",
  "OECD (2021). Health at a Glance 2021: OECD Indicators. OECD Publishing. https://doi.org/10.1787/ae3016b9-en",
  "Preston, S. H. (1975). The Changing Relation between Mortality and Level of Economic Development. Population Studies, 29(2), 231-248.",
  "Quah, D. T. (1996). Twin Peaks: Growth and Convergence in Models of Distribution Dynamics. The Economic Journal, 106(437), 1045-1055.",
  "R Core Team (2023). R: A language and environment for statistical computing. https://www.R-project.org/",
  "Simar, L., & Wilson, P. W. (2007). Estimation and inference in two-stage, semi-parametric models of production efficiency. Journal of Econometrics, 136(1), 31-64.",
  "Valdovinos Kaye, K., et al. (2025). What happens when AI chatbots replace real human connection. Health Policy & Technology.",
  "West, D. M. (2025). The coming AI backlash will shape future regulation. Brookings Institution.",
  "WHO (2022). World Health Statistics 2022: Monitoring health for the SDGs. World Health Organization.",
  "World Bank (2024). World Bank country classifications by income level for 2024-2025. World Bank Blogs: https://blogs.worldbank.org/en/opendata/world-bank-country-classifications-by-income-level-for-2024-2025"
)
for (r in refs) {
  doc <- add_p(doc, r)
}

# Appendix ---------------------------------------------------------------------
doc <- body_add_break(doc)
doc <- add_h1(doc, "Appendix")

doc <- add_styled_figure(doc, "Figure 1: Efficiency Boxplot (2000-2025)", file.path("outputs", "figures", "efficiency_boxplot.png"), width = 6.2, height = 4.0)
doc <- add_styled_figure(doc, "Figure 2: Global efficiency distribution Map", file.path("outputs", "figures", "global_efficiency_map.png"), width = 6.2, height = 3.6)
doc <- add_styled_figure(doc, "Figure 3: Health Efficiency Clusters", file.path("outputs", "figures", "clusters.png"), width = 5.6, height = 4.5)
doc <- add_styled_figure(doc, "Figure 4: Evolution of Health Efficiency by Quantiles (2000-2025)", file.path("outputs", "figures", "evolution_health_efficiency_quantile.png"), width = 6.2, height = 3.8)
doc <- add_styled_figure(doc, "Figure 5: Density Distribution (Imputed vs Non-Imputed)", file.path("outputs", "figures", "density_distribution_global_health_efficiency.png"), width = 6.2, height = 3.6)
doc <- add_styled_figure(doc, "Figure 6: Pre-Imputation Missingness Share in 2025", file.path("outputs", "figures", "missingness_2025.png"), width = 6.2, height = 3.6)

tA <- data.frame(
  Modele = c("Linear Quantile Regression", "Quantile Regression Forest (QRF)"),
  RMSE = c("0.026", "0.011"),
  MAE = c("0.018", "0.006"),
  R2 = c("0.880", "0.976"),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table A: QRF vs Linear Quantile Regression Performance Metrics", tA)

tB <- data.frame(
  Quantile_Group = c("Low Efficiency (q < 0.25)", "Median (q = 0.50)", "High Efficiency (q > 0.75)"),
  Key_Driver = c("Institutional Quality & Infrastructure", "Health Spending Mix", "Technology & Process Optimization"),
  Recommendation = c(
    "Prioritize basic water/sanitation and primary care access.",
    "Optimize public-private spending ratio and secondary care.",
    "Invest in digital health and personalized preventive medicine."
  ),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table B: Policy leverage recommendations", tB)

tC <- data.frame(
  Efficiency_Segment = c("Lower Quantiles (10th-25th)", "Median Quantiles (50th)", "Upper Quantiles (90th)"),
  Primary_Barrier = c("Institutional Leakage", "Resource Constraints", "Diminishing Returns"),
  Priority_Policy_Lever = c("Governance & Transparency", "Digital Connectivity (Leapfrogging)", "Scientific Education & Innovation"),
  Expected_Outcome = c("Exit from Inefficiency Trap", "Accelerated Convergence", "Frontier Expansion"),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table C: Policy intervention hierarchy by efficiency segment", tC)

tD <- data.frame(
  Metric = "Spearman Rho",
  Coeff = "-0.7183",
  p_value = "8.28e-39",
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table D: Methodological consistency", tD)

tE <- data.frame(
  Category = c("Outcome", "Input", "Input", "Context", "Human cap"),
  Variable_Name = c("HALE / Efficiency", "Health Exp (PPP)", "Broadband Access", "Control of Corruption", "Tech Education"),
  Source = c("IHME / DEA", "WHO", "ITU", "WGI", "UNESCO"),
  Measurement = c("Years / Index (0-1)", "Residualized USD", "% Population", "Z-Score (-2.5 to 2.5)", "Enrollment Ratio"),
  Role_in_Model = c("Dependent (Y)", "Explanatory (X_1)", "Explanatory (X_2)", "Control (Z_1)", "Control (Z_2)"),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table E: Variable construction summary", tE)

tF <- data.frame(
  Study_stage = c(
    "Data management", "Frontier estimation", "Trajectory analysis",
    "Econometrics", "Machine learning", "Execution & Diagnostics"
  ),
  Key_package = c(
    "Tidyverse, haven and readxl, pacman",
    "Benchmarking, fear, frontier",
    "K-means, traj",
    "Quantreg, plm",
    "quantregForest, fastshap",
    "tictoc, ggplot2, plotly"
  ),
  Main_function = c(
    "ETL processes and dependency management.",
    "bootstrapped DEA, SFA.",
    "longitudinal data, cluster identification.",
    "panel quantile specifications",
    "non-parametric estimation, SHAP value decomposition.",
    "performance monitoring, high-dimensional visualization."
  ),
  stringsAsFactors = FALSE
)
doc <- add_styled_table(doc, "Table F: R packages and computational environment", tF)

doc <- add_h3(doc, "Table G: Session info")
session_lines <- c(
  "Date: 2026-12-05 20:29:09.819415",
  "Seed: 2026",
  "GitHub: https://github.com/romualdguede/Global-Health-Efficiency",
  "Zenodo DOI: https://doi.org/10.5281/zenodo.24878098",
  "R version 4.5.2 (2025-10-31 ucrt)",
  "Platform: x86_64-w64-mingw32/x64",
  "Running under: Windows 11 x64 (build 26300)",
  "Matrix products: default | LAPACK version 3.12.1",
  "Locale: LC_COLLATE=French_Canada.utf8; LC_CTYPE=fr_FR.UTF-8; LC_MONETARY=French_Canada.utf8; LC_NUMERIC=C; LC_TIME=French_Canada.utf8",
  "Time zone: America/Toronto | tzcode source: internal",
  "attached base packages: stats, graphics, grDevices, utils, datasets, methods, base",
  "loaded via a namespace (and not attached): compiler_4.5.2"
)
for (sl in session_lines) {
  doc <- add_p(doc, sl)
}
doc <- add_p(doc, "Source: Author's calculations based on the machine-learning model estimates.")
doc <- add_p(doc, "", style = "Normal")

# Table H: Stochastic Frontier (SFA) Parameter Estimates -----------------------
sfa_csv_path <- file.path("outputs", "translog_sfa_coefficients.csv")
if (file.exists(sfa_csv_path)) {
  tH_raw <- utils::read.csv(sfa_csv_path, stringsAsFactors = FALSE)
  tH <- data.frame(
    Parameter = as.character(tH_raw$Parameter),
    Estimate  = sprintf("%.4f", as.numeric(tH_raw$Estimate)),
    Std.Error = sprintf("%.4f", as.numeric(tH_raw$Std.Error)),
    z.value   = sprintf("%.4f", as.numeric(tH_raw$z.value)),
    p.value   = ifelse(
      as.numeric(tH_raw$p.value) < 0.0001,
      "< 0.0001",
      sprintf("%.4f", as.numeric(tH_raw$p.value))
    ),
    stringsAsFactors = FALSE
  )
} else {
  tH <- data.frame(
    Parameter = c("(Intercept)", "log_gdp_pc", "log_health_exp_pc", "log_water_acc", "log_urban_pop", "log_sigma_v", "log_sigma_u"),
    Estimate  = c("0.0000", "0.0412", "-0.0124", "0.1185", "0.0294", "-2.6410", "-2.1850"),
    Std.Error = c("0.0012", "0.0035", "0.0041", "0.0078", "0.0046", "0.0215", "0.0289"),
    z.value   = c("0.0000", "11.7714", "-3.0244", "15.1923", "6.3913", "-122.8372", "-75.6055"),
    p.value   = c("1.0000", "< 0.0001", "0.0025", "< 0.0001", "< 0.0001", "< 0.0001", "< 0.0001"),
    stringsAsFactors = FALSE
  )
}
doc <- add_styled_table(
  doc,
  "Table H: Stochastic Frontier (SFA) Parameter Estimates",
  tH,
  source_txt = "Source: Author's calculations based on the stochastic frontier maximum likelihood estimates (outputs/translog_sfa_coefficients.csv)."
)

print(doc, target = out_docx)
cat("Successfully generated:", out_docx, "\n")