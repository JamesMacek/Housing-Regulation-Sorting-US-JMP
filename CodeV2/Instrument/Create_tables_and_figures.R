# Create_tables_and_figures.R
# ─────────────────────────────────────────────────────────────────────────────
# Table 1: IV (Panel A) and OLS (Panel B) estimates of Omega(z) by skill group
#
# Reads (relative to project root):
#   DataV2/US_Data/Instrument/OLSMSAClust_byIncomeType.txt
#   DataV2/US_Data/Instrument/FullIVBartlett_byIncomeType.txt
#
# Writes:
#   Writeups/CurrentDraft/DRAFT/Table1_Combined_bySkillGroup.tex
#
# Include in DRAFT.tex with:
#   \makebox[\textwidth]{\input{Table1_Combined_bySkillGroup.tex}}
# Requires LaTeX packages: booktabs
# Run from project root: C:/Users/james/Dropbox/SchoolFolder/Projects/Zoning
# ─────────────────────────────────────────────────────────────────────────────

library(stringr)

# ── Paths ───────────────────────────────────────────────────────────────────
instrument_dir <- "DataV2/US_Data/Instrument"
draft_dir      <- "DataV2/US_Data/Instrument"

ols_txt_path <- file.path(instrument_dir, "OLSMSAClust_byIncomeType.txt")
iv_txt_path  <- file.path(instrument_dir, "FullIVBartlett_byIncomeType.txt")
out_path     <- file.path(draft_dir,      "Table1_Combined_bySkillGroup.tex")

# ── Helpers ──────────────────────────────────────────────────────────────────

# Parse an outreg2 tab-delimited .txt file into a character matrix.
# Columns 3–5 hold the three income-group results (Low, Med, High).
parse_outreg_txt <- function(path) {
  lines <- readLines(path, warn = FALSE)
  rows  <- lapply(lines, function(l) str_split(l, "\t")[[1]])
  ncols <- max(lengths(rows))
  mat   <- do.call(rbind, lapply(rows, function(r) {
    length(r) <- ncols; r[is.na(r)] <- ""; r
  }))
  mat
}

# Return list(coef, se) for a variable; both are length-3 character vectors.
get_coef_se <- function(mat, varname) {
  idx <- which(mat[, 1] == varname)
  if (!length(idx)) stop(paste("Variable not found:", varname))
  coef   <- trimws(mat[idx,      3:5])
  se_raw <- trimws(mat[idx + 1L, 3:5])
  se     <- paste0("(", str_replace_all(se_raw, "[()]", ""), ")")
  list(coef = coef, se = se)
}

# Return a statistics row (length 3) by regex pattern on column 1.
get_stat_row <- function(mat, pattern, default = rep("", 3)) {
  idx <- which(str_detect(mat[, 1], pattern))
  if (!length(idx)) return(default)
  trimws(mat[idx[1L], 3:5])
}

# ── Extract all estimates ────────────────────────────────────────────────────

ols_mat <- parse_outreg_txt(ols_txt_path)
iv_mat  <- parse_outreg_txt(iv_txt_path)

# Main coefficient of interest: Omega(z)
iv_inc    <- get_coef_se(iv_mat,  "log_Average_Income")
ols_inc   <- get_coef_se(ols_mat, "log_Average_Income")

# Slope controls included as regressors in both specifications
iv_slope  <- get_coef_se(iv_mat,  "Average_Slope_control")
ols_slope <- get_coef_se(ols_mat, "Average_Slope_control")

iv_local  <- get_coef_se(iv_mat,  "Avg_Slope")
ols_local <- get_coef_se(ols_mat, "Avg_Slope")

# Statistics rows
iv_obs    <- get_stat_row(iv_mat,  "^Observations")
ols_obs   <- get_stat_row(ols_mat, "^Observations")

iv_donut  <- get_stat_row(iv_mat, "^Donut")[1]
iv_kp     <- get_stat_row(iv_mat, "^FStat", default = rep("---", 3))

base_ctrl <- get_stat_row(iv_mat, "^Base Controls")[1]
amen_ctrl <- get_stat_row(iv_mat, "^Amen/Topo Controls")[1]

# ── LaTeX helpers ────────────────────────────────────────────────────────────
# Panel A = IV (cols 1–3), Panel B = OLS (cols 4–6)

# Data row: label + 3 IV values + 3 OLS values = 7 cells
row7 <- function(label, iv_vals, ols_vals) {
  cells <- paste(c(iv_vals, ols_vals), collapse = " & ")
  sprintf("%s & %s \\\\", label, cells)
}

# SE row: blank label + 6 footnotesize standard errors = 7 cells
se_row7 <- function(iv_se, ols_se) {
  all_se <- c(iv_se, ols_se)
  cells  <- paste(sprintf("{\\footnotesize %s}", all_se), collapse = " & ")
  paste0("& ", cells, " \\\\")
}

# ── Assemble LaTeX tabular ────────────────────────────────────────────────────

tex <- c(
  "",
  "{\\setlength{\\tabcolsep}{4pt}",
  "\\begin{tabular}{lcccccc}",
  "\\toprule",

  # Dependent variable label spanning all columns
  "\\multicolumn{7}{l}{\\textit{Dependent variable:} $\\log b_i(z)$} \\\\",
  "\\midrule",

  # Panel headers with cmidrules
  sprintf(
    "& \\multicolumn{3}{c}{\\textit{Panel A: IV (Donut: %s)}} & \\multicolumn{3}{c}{\\textit{Panel B: OLS}} \\\\",
    iv_donut
  ),
  "\\cmidrule(r){2-4} \\cmidrule(l){5-7}",
  "Skill group: & (1) Low & (2) Med & (3) High & (4) Low & (5) Med & (6) High \\\\",
  "\\midrule",

  # ── ln Income (main parameter Omega(z)) ────────────────────────────────────
  row7("$\\ln$ Income", iv_inc$coef, ols_inc$coef),
  se_row7(iv_inc$se, ols_inc$se),
  "\\addlinespace[4pt]",

  # ── Slope Control (inner buffer average slope) ─────────────────────────────
  row7("Slope Control", iv_slope$coef, ols_slope$coef),
  se_row7(iv_slope$se, ols_slope$se),
  "\\addlinespace[4pt]",

  # ── Local Slope Control (own block group average slope) ────────────────────
  row7("Local Slope Control", iv_local$coef, ols_local$coef),
  se_row7(iv_local$se, ols_local$se),
  "\\addlinespace[6pt]",

  # ── Summary statistics ──────────────────────────────────────────────────────
  row7("Observations", iv_obs, ols_obs),
  row7("KP F-stat", iv_kp, rep("---", 3)),
  "\\midrule",

  # ── Specification indicators ─────────────────────────────────────────────────
  row7("MSA Fixed Effects",   rep("Yes",        3), rep("Yes",        3)),
  row7("Base Controls",       rep(base_ctrl,    3), rep(base_ctrl,    3)),
  row7("Amen/Topo Controls",  rep(amen_ctrl,    3), rep(amen_ctrl,    3)),
  row7("Density Control",     rep("No",         3), rep("No",         3)),
  "\\bottomrule",

  # ── Footer notes ────────────────────────────────────────────────────────────
  paste0(
    "\\multicolumn{7}{l}{{\\footnotesize ",
    "Panel A: IV standard errors from Bartlett spatial kernel (35 km bandwidth). ",
    "Panel B: OLS standard errors clustered at the MSA level.",
    "}} \\\\"
  ),
  "\\multicolumn{7}{l}{{\\footnotesize *** p$<$0.01, ** p$<$0.05, * p$<$0.1}} \\\\",
  "\\end{tabular}",
  "}",
  ""
)

# ── Write output ──────────────────────────────────────────────────────────────
writeLines(tex, out_path)
message("Table written to: ", out_path)

message("\nPanel A (IV)  - Low: ", iv_inc$coef[1],  " Med: ", iv_inc$coef[2],  " High: ", iv_inc$coef[3])
message("Panel B (OLS) - Low: ", ols_inc$coef[1], " Med: ", ols_inc$coef[2], " High: ", ols_inc$coef[3])
message("KP F-stat: ", paste(iv_kp, collapse = " / "))
