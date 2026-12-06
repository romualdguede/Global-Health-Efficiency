# ==============================================================================
# Export Point-by-Point Response to Reviewers (.md -> .docx)
# Repository: https://github.com/romualdguede/Global-Health-Efficiency
# DOI Archive: https://doi.org/10.5281/zenodo.24878098
# ==============================================================================

if (!requireNamespace("officer", quietly = TRUE) || !requireNamespace("flextable", quietly = TRUE)) {
  stop("Please install 'officer' and 'flextable': install.packages(c('officer', 'flextable'))")
}

library(officer)
library(flextable)

md_file <- "response_to_reviewers.md"
out_docx <- "response_to_reviewers.docx"

if (!file.exists(md_file)) {
  stop("Missing file: ", md_file)
}

lines <- readLines(md_file, encoding = "UTF-8", warn = FALSE)
table_lines <- lines[grepl("^\\|", lines)]

parse_md_row <- function(row_str) {
  parts <- strsplit(row_str, "\\|", fixed = FALSE)[[1]]
  parts <- trimws(parts)
  parts <- parts[nzchar(parts)]
  parts
}

rows_parsed <- lapply(table_lines, parse_md_row)
rows_parsed <- Filter(function(r) length(r) >= 2 && !grepl("^:?-+:?$", r[1]), rows_parsed)

if (length(rows_parsed) < 2) {
  stop("Could not parse Point-by-Point table rows from ", md_file)
}

header <- rows_parsed[[1]][1:2]
body_rows <- rows_parsed[-1]

df_resp <- do.call(rbind, lapply(body_rows, function(r) {
  data.frame(
    col1 = gsub("\\*\\*", "", r[1]),
    col2 = gsub("\\*\\*", "", r[2]),
    stringsAsFactors = FALSE
  )
}))
names(df_resp) <- header

ft <- flextable(df_resp)
ft <- theme_box(ft)
ft <- bold(ft, part = "header")
ft <- bg(ft, bg = "#1B365D", part = "header")
ft <- color(ft, color = "white", part = "header")
ft <- bg(ft, bg = "#F4F7FA", i = seq(2, nrow(df_resp), by = 2), part = "body")
ft <- fontsize(ft, size = 9.5, part = "all")
ft <- set_table_properties(ft, layout = "fixed", width = 1)
ft <- width(ft, j = 1, width = 2.3)
ft <- width(ft, j = 2, width = 4.5)
ft <- valign(ft, valign = "top", part = "all")

doc <- read_docx()
doc <- body_add_par(doc, "Response to Reviewers (Point-by-Point)", style = "heading 1")
doc <- body_add_par(
  doc,
  "Manuscript: Quantile Regression of Global Health Efficiency Trajectories: A Statistical Machine-Learning Approach (Applied Economics)",
  style = "Normal"
)
doc <- body_add_par(
  doc,
  "GitHub: https://github.com/romualdguede/Global-Health-Efficiency | Zenodo DOI: https://doi.org/10.5281/zenodo.24878098",
  style = "Normal"
)
doc <- body_add_par(doc, "", style = "Normal")
doc <- body_add_flextable(doc, ft)

print(doc, target = out_docx)
message("Successfully generated: ", out_docx)
