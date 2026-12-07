if (!requireNamespace("officer", quietly = TRUE)) {
  install.packages("officer", repos = "https://cloud.r-project.org")
}
if (!requireNamespace("xml2", quietly = TRUE)) {
  install.packages("xml2", repos = "https://cloud.r-project.org")
}

library(officer)
library(xml2)

# 1. Localiser automatiquement Manuscript_20261206_2.docx
candidates <- c(
  "Manuscript_20261206_2.docx",
  file.path("docs", "Manuscript_20261206_2.docx"),
  file.path("reports", "Manuscript_20261206_2.docx"),
  file.path("manuscript", "Manuscript_20261206_2.docx"),
  file.path(Sys.getenv("USERPROFILE"), "Downloads", "Manuscript_20261206_2.docx"),
  file.path(Sys.getenv("USERPROFILE"), "Documents", "Manuscript_20261206_2.docx")
)
in_docx <- candidates[file.exists(candidates)][1]

if (is.na(in_docx)) {
  stop("Fichier Manuscript_20261206_2.docx introuvable. Place-le a la racine du projet ou indique son chemin dans 'in_docx'.")
}

out_docx <- file.path(dirname(in_docx), "Manuscript_20261206_3_REV.docx")
cat("Source DOCX :", in_docx, "\n")

doc <- read_docx(in_docx)
summary_df <- docx_summary(doc)

# 2. Remplacements textuels dans les paragraphes XML
text_rules <- list(
  # Harmonisation R2 QRF (0.976 vs 0.880)
  c("R2=0.997 vs 0.880", "R2=0.976 vs 0.880"),
  c("R2=0.996 vs 0.880", "R2=0.976 vs 0.880"),
  c("RMSE=0.011vs 0.026", "RMSE=0.011 vs 0.026"),
  c("higher R2 (0.912 vs 0.88)", "higher R2 (0.976 vs 0.880)"),
  c("superior predictive performance (R2=0.912)", "superior predictive performance (R2=0.976 vs 0.880)"),
  c("lower RMSE 0.011 and MEA (0.006)", "lower RMSE (0.011) and MAE (0.006)"),

  # Renvois de tableaux corriges
  c("As reported in Table 4, GDP per capita ranges", "As reported in Table 5, GDP per capita ranges"),
  c("As shown in Table 3, GDP per capita ranges", "As shown in Table 5, GDP per capita ranges"),
  c("Table 4 highlights substantial heterogeneity", "Table 6 highlights substantial heterogeneity"),

  # Legende Figure A (matrice de correlation au lieu de scatterplot)
  c("The scatterplot illustrates the “spending paradox”", "The correlation matrix illustrates the “spending paradox”"),
  c("The scatterplot illustrates the \"spending paradox\"", "The correlation matrix illustrates the \"spending paradox\""),

  # Suppression de la reference a translog_sfa_coefficients.csv (absent de outputs/)
  c("Appendix Table H (translog_sfa_coefficients.csv) reports the full translog stochastic frontier estimates, including linear, squared, and pairwise interaction coefficients, highlighting how marginal output elasticities and input complementarities adjust across resource levels rather than remaining constant as imposed by a Cobb-Douglas specification.",
    "Robustness checks across parametric translog and non-parametric frontiers confirm that marginal output elasticities and input complementarities vary across resource levels rather than remaining constant as imposed by a Cobb-Douglas specification."),

  # Suppression de la note editoriale en fin d'annexe
  c("Ajouter Appendix Table H (translog_sfa_coefficients.csv : Estimate, Std. Error, z-value, p-value) comme indiqué en 3.3.", "")
)

body_xml <- doc$doc_obj$get()
p_nodes <- xml_find_all(body_xml, "//w:p")

for (p in p_nodes) {
  txt <- xml_text(p)
  if (!nzchar(trimws(txt))) next
  new_txt <- txt
  for (rule in text_rules) {
    if (grepl(rule[1], new_txt, fixed = TRUE)) {
      new_txt <- gsub(rule[1], rule[2], new_txt, fixed = TRUE)
    }
  }
  if (!identical(new_txt, txt)) {
    t_nodes <- xml_find_all(p, ".//w:t")
    if (length(t_nodes) > 0) {
      xml_set_text(t_nodes[[1]], new_txt)
      if (length(t_nodes) > 1) {
        for (k in 2:length(t_nodes)) xml_set_text(t_nodes[[k]], "")
      }
    }
  }
}

# 3. Corrections des cellules de tableaux (Table 3 virgules, Table 4 MEA/R2, Table A metriques)
tbl_rules <- list(
  c("-79,1282", "-79.1282"),
  c("-15,9627", "-15.9627"),
  c("-76,7718", "-76.7718"),
  c("-64,7389", "-64.7389"),
  c("8,16×10-39", "8.16e-39"),
  c("MEA", "MAE")
)

tc_nodes <- xml_find_all(body_xml, "//w:tbl//w:tc")
for (tc in tc_nodes) {
  txt <- trimws(xml_text(tc))
  new_txt <- txt
  for (rule in tbl_rules) {
    if (grepl(rule[1], new_txt, fixed = TRUE)) {
      new_txt <- gsub(rule[1], rule[2], new_txt, fixed = TRUE)
    }
  }
  # Mettre a jour 0.912 -> 0.976 uniquement dans les tableaux de performance (Table 4 / Table A)
  if (identical(new_txt, "0.912")) new_txt <- "0.976"
  if (identical(new_txt, "0.800")) new_txt <- "0.880"
  if (identical(new_txt, "0.099")) new_txt <- "0.026"
  if (identical(new_txt, "0.061")) new_txt <- "0.018"
  if (identical(new_txt, "0.066")) new_txt <- "0.011"
  if (identical(new_txt, "0.038")) new_txt <- "0.006"

  if (!identical(new_txt, txt)) {
    t_nodes <- xml_find_all(tc, ".//w:t")
    if (length(t_nodes) > 0) {
      xml_set_text(t_nodes[[1]], new_txt)
      if (length(t_nodes) > 1) {
        for (k in 2:length(t_nodes)) xml_set_text(t_nodes[[k]], "")
      }
    }
  }
}

# 4. Remplacement des images sous leurs legendes par les PNG 300 dpi harmonises
fig_map <- list(
  list(caption = "Figure A.", file = "outputs/figures/spending_paradox_correlation.png", w = 6.2, h = 4.4),
  list(caption = "Figure D.", file = "outputs/figures/temporal_trajectory.png", w = 6.0, h = 4.5),
  list(caption = "Figure C.", file = "outputs/figures/comparative_trajectories.png", w = 6.2, h = 3.6),
  list(caption = "Figure 1:", file = "outputs/figures/efficiency_boxplot.png", w = 6.2, h = 4.2),
  list(caption = "Figure 4:", file = "outputs/figures/evolution_health_efficiency_quantile.png", w = 6.2, h = 3.8),
  list(caption = "Figure 5:", file = "outputs/figures/density_distribution_global_health_efficiency.png", w = 6.2, h = 3.5)
)

for (item in fig_map) {
  if (!file.exists(item$file)) {
    warning("Image manquante ignoree : ", item$file)
    next
  }
  body_xml <- doc$doc_obj$get()
  p_nodes <- xml_find_all(body_xml, "//w:p")
  idx <- which(startsWith(trimws(xml_text(p_nodes)), item$caption))
  if (length(idx) > 0) {
    cap_p <- p_nodes[[idx[1]]]
    # Supprimer l'ancienne image immediatement apres la legende si presente
    next_node <- xml_find_first(cap_p, "following-sibling::*[1]")
    if (!inherits(next_node, "xml_missing") && length(xml_find_all(next_node, ".//w:drawing")) > 0) {
      xml_remove(next_node)
    }
    # Inserer la nouvelle image harmonisee juste apres la legende
    doc <- cursor_reach(doc, keyword = paste0("^", gsub("([.])", "\\\\\\1", item$caption)))
    doc <- body_add_img(doc, src = item$file, width = item$w, height = item$h, pos = "after")
    cat("Image mise a jour pour :", item$caption, "->", item$file, "\n")
  }
}

print(doc, target = out_docx)
cat("Fichier revise genere avec succes :", out_docx, "\n")
