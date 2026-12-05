# ==============================================================================
# uLCI: COMPLETE ANALYSIS, FIGURES, AND TABLES
# Khan MA, Pine SR, Gonzalez FJ, Wang XW, Harris CC, Patel DP. An Interpretable Urinary Metabolite
# Index (uLCI) for Noninvasive Lung Cancer Detection: Development and Independent External Validation.
# Cancer Research Communications. Version 1.0.0 (standalone: asks you to select the two Excel files)
#
# What it does, in order:
#   Step 0  installs any missing R packages
#   Step 1  asks you to select the two Excel files (file dialog)
#   Step 2  data preprocessing (cohort definitions, standardization constants)
#   Step 3  original submission model with race (comparison only, Suppl. Table S7)
#   Parts 1-5  race-free uLCI and all revision analyses, Figures 1-3, S2-S6
#   Parts 6-7  Figures S1, S7, S8, all tables, reviewer summary
#
# Outputs (all saved in OUT_DIR), every figure and table as .pdf, .svg, and 400-dpi .tif:
#   Figures: Figure1-3, FigureS1-S8 (Arial, FONT_SIZE pt, 7-inch width, colorblind-safe)
#   Tables:  Table1, Table2, TableS2-S12, TableS14 (S1, LC-MS/MS conditions, and S13, Colorado smoking-text
#            mapping rules, are descriptive and are not generated here)
#            Table numbers follow the order of first citation in the revised manuscript
#            Tables_editable.docx  (all tables as editable Word tables, for the manuscript)
#   Reviewer_Analyses_Summary (.pdf/.svg; also in the .docx): every reviewer request and its result
#   ulci_revision_results.json (every number used in the manuscript and letter)
#
# Run time: about 20 minutes. Set QUICK_TEST <- TRUE for a fast check that
# everything runs (quick-test numbers are NOT for the manuscript).
# ==============================================================================

# ---- settings -----------------------------------------------------------------
# When you run the script, it asks you to select the two Excel files (see README.md
# for the required columns). The file dialog opens in DATA_DIR; results go to OUT_DIR.
DATA_DIR     <- getwd()
OUT_DIR      <- file.path(getwd(), "output")
FONT         <- "Arial"  # one font for all figures and tables
FONT_SIZE    <- 9        # pt, all text in every figure and table
FIG_W        <- 7        # inches, figure width
MAX_W        <- 7.7      # inches: no figure or table page is wider than this
MAX_H        <- 9.9      # inches: no figure or table page is taller than this
PROXY        <- ""     # optional: "http://PROXY_ADDRESS:PORT" if CRAN is reached through a proxy
QUICK_TEST   <- FALSE

N_REPEATS     <- 10    # repeats of 10-fold CV for lambda selection
N_BOOT_CI     <- 2000  # bootstrap resamples for AUC CIs (Part 1)
B_OPTIMISM    <- 1000  # bootstrap replicates for optimism correction
B_CI          <- 1000  # bootstrap replicates for calibration CIs
NRI_ITER      <- 1000  # bootstrap iterations for NRI/IDI CIs
OUTER_REPEATS <- 5     # repeats of outer 10-fold CV in the benchmark
OUTER_K       <- 10
if (QUICK_TEST) { N_BOOT_CI <- 200; B_OPTIMISM <- 20; B_CI <- 100; NRI_ITER <- 100; OUTER_REPEATS <- 1 }

# ==============================================================================
# STEP 0. PACKAGES (missing ones are installed from CRAN)
# ==============================================================================
pkgs <- c("readxl", "dplyr", "tidyr", "rstudioapi", "glmnet", "pROC", "ResourceSelection", "nricens",
          "clinfun", "survival", "caret", "randomForest", "kernlab", "naivebayes", "ggplot2",
          "patchwork", "dcurves", "scales", "jsonlite", "gridExtra", "svglite", "flextable", "officer", "ragg")
have <- function(x) vapply(x, requireNamespace, logical(1), quietly = TRUE)
cat("R", as.character(getRversion()), "|", R.version$platform, "\n")
if (nzchar(PROXY)) Sys.setenv(http_proxy = PROXY, https_proxy = PROXY)
miss <- pkgs[!have(pkgs)]
if (length(miss)) {
  cat("Missing packages:", paste(miss, collapse = ", "), "\n")
  # Try the repository already configured in RStudio first, then other CRAN mirrors.
  cur <- getOption("repos")[["CRAN"]]
  repos_try <- unique(c(if (!is.null(cur) && !grepl("@CRAN@", cur)) cur,
                        "https://cran.rstudio.com", "https://packagemanager.posit.co/cran/latest",
                        "https://cloud.r-project.org", "https://cran.r-project.org"))
  # On Windows, "wininet" uses the system (institutional) proxy settings.
  methods_try <- if (.Platform$OS.type == "windows") c(getOption("download.file.method", "libcurl"), "wininet", "libcurl") else c("libcurl")
  methods_try <- unique(methods_try[nzchar(methods_try)])
  pkg_type <- if (.Platform$OS.type == "windows") "binary" else getOption("pkgType")
  done <- FALSE
  for (m in methods_try) {
    for (r in repos_try) {
      old <- options(download.file.method = m, repos = c(CRAN = r))
      ok <- tryCatch(nrow(suppressWarnings(available.packages(type = pkg_type))) > 0, error = function(e) FALSE)
      cat(sprintf("  %-48s method %-8s %s\n", r, m, if (ok) "reachable" else "not reachable"))
      if (ok) {
        cat("Installing from", r, "(download method:", m, ")\n")
        try(install.packages(miss, type = pkg_type, dependencies = c("Depends", "Imports", "LinkingTo")), silent = FALSE)
        miss <- pkgs[!have(pkgs)]
        if (!length(miss)) { done <- TRUE; break }
      }
      options(old)
    }
    if (done) break
  }
  if (length(miss)) stop(
    "\nThese packages could not be installed: ", paste(miss, collapse = ", "),
    "\nR could not reach any CRAN mirror from this computer. Options:",
    "\n  1) In RStudio: Tools > Global Options > Packages > Primary CRAN repository > Change, pick a mirror, then rerun.",
    "\n  2) In RStudio: Tools > Install Packages, type the names above, and click Install.",
    "\n  3) If CRAN is reached through a proxy, enter it in PROXY in the settings, then rerun.")
}
suppressPackageStartupMessages(for (p in setdiff(pkgs, "rstudioapi")) library(p, character.only = TRUE))
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(OUT_DIR)) stop("Cannot create or open OUT_DIR: ", OUT_DIR)
PDFDEV <- if (capabilities("cairo")) cairo_pdf else "pdf"
TXT <- FONT_SIZE / ggplot2::.pt        # text size for geom_text/annotate, in ggplot units
TABLES <- list()                       # collected for the editable Word file
# Save a figure (or table page) as both PDF and SVG, with the chosen font
# Figure label shown at the top-left of each figure ("Figure 1", "Figure S1", ...).
# Tables already start with their label in the title, so they get none here.
fig_label <- function(name) {
  if (grepl("^FigureS[0-9]+$", name)) return(sub("^FigureS", "Figure S", name))
  if (grepl("^Figure[0-9]+$", name))  return(sub("^Figure", "Figure ", name))
  NULL
}
LABEL_H <- 0.3   # inches added above a figure for its label
save_fig <- function(plot, name, width, height) {
  lab <- fig_label(name)
  if (!is.null(lab)) {
    g <- if (inherits(plot, "patchwork")) patchwork::patchworkGrob(plot) else if (inherits(plot, "ggplot")) ggplotGrob(plot) else plot
    hdr <- grid::textGrob(lab, x = unit(0.05, "in"), hjust = 0, gp = grid::gpar(fontface = "bold", fontsize = FONT_SIZE, fontfamily = FONT))
    plot <- gridExtra::arrangeGrob(hdr, g, ncol = 1, heights = unit(c(LABEL_H, height), "in"))
    height <- height + LABEL_H
  }
  width <- min(width, MAX_W); height <- min(height, MAX_H)
  if (identical(PDFDEV, cairo_pdf)) {
    ggsave(file.path(OUT_DIR, paste0(name, ".pdf")), plot, width = width, height = height, device = cairo_pdf, family = FONT, limitsize = FALSE)
  } else {
    ggsave(file.path(OUT_DIR, paste0(name, ".pdf")), plot, width = width, height = height, device = "pdf", family = "Helvetica", limitsize = FALSE)
  }
  ggsave(file.path(OUT_DIR, paste0(name, ".svg")), plot, width = width, height = height, device = svglite::svglite,
         fix_text_size = FALSE, system_fonts = list(sans = FONT), limitsize = FALSE)
  ggsave(file.path(OUT_DIR, paste0(name, ".tif")), plot, width = width, height = height, device = ragg::agg_tiff,
         dpi = 400, compression = "lzw", background = "white", limitsize = FALSE)
}

# ==============================================================================
# STEP 1. SELECT THE TWO EXCEL FILES
# ==============================================================================
# A file dialog opens twice: first select the NCI-MD file, then the Colorado file.
pick_file <- function(label, example) {
  if (!interactive()) stop("Run this script in RStudio (interactive session) so the file dialog can open.")
  start <- if (dir.exists(DATA_DIR)) DATA_DIR else getwd()
  message("\n>>> Select the ", label, " Excel file (", example, ")")
  f <- if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    rstudioapi::selectFile(caption = paste0("Select the ", label, " Excel file (", example, ")"),
                           path = start, filter = "Excel files (*.xlsx *.xls)")
  } else if (.Platform$OS.type == "windows") {
    utils::choose.files(default = file.path(start, "*.xlsx"), caption = paste("Select the", label, "Excel file"),
                        multi = FALSE, filters = matrix(c("Excel files", "*.xlsx;*.xls"), 1))
  } else file.choose()
  if (!length(f) || is.na(f) || !nzchar(f)) stop("No file selected for ", label, ". Run the script again.")
  if (!grepl("\\.xlsx?$", f, ignore.case = TRUE)) stop("The selected file is not an Excel file: ", f)
  message("    Selected: ", f)
  f
}
nci_path <- pick_file("NCI-MD development cohort", "first file")
co_path  <- pick_file("Colorado validation cohort", "second file")

# Basic check that the two files were not swapped
chk <- function(path, must) { n <- names(suppressMessages(readxl::read_excel(path, n_max = 0, .name_repair = "minimal"))); all(must %in% n) }
if (!chk(nci_path, c("St", "NCP_NM", "Race (AA=1,EA=2)")))
  stop("The first file does not look like the NCI-MD file (columns St, NCP_NM, Race not found). Run again and select it first.")
if (!chk(co_path, c("CS_nM", "NCP_nM", "Age_org")))
  stop("The second file does not look like the Colorado file (columns CS_nM, NCP_nM, Age_org not found).")

# ==============================================================================
# STEP 2. DATA PREPROCESSING
# ==============================================================================
fix_names <- function(x) make.unique(ifelse(is.na(x) | x == "", paste0("blank_", seq_along(x)), x))

# ---- NCI-MD development cohort ----
nci_raw <- read_excel(nci_path, .name_repair = fix_names)
nci <- nci_raw %>%
  select(-any_of(c("sex", "race"))) %>%                 # drop duplicate lowercase columns
  rename(status = `Status (control=0,cases=1)`, smoking = `Smoking (NSK=0,SK=1)`, age = Age,
         sex = `Sex (Male=1,Female=2)`, race = `Race (AA=1,EA=2)`, stage = St,
         CP = NCP_NM, CS = CS_NM, surv_months = Time_Survival_Months, dead = Status_Dead) %>%
  filter(!is.na(status), !is.na(CR), !is.na(NANA), !is.na(CP), !is.na(CS),
         !is.na(age), !is.na(race), !is.na(smoking)) %>%
  mutate(cohort = "NCI-MD", race_bin = ifelse(race == 1, 1, 0),
         CR_log = log1p(CR), NANA_log = log1p(NANA), CP_log = log1p(CP), CS_log = log1p(CS),
         female = ifelse(sex == 2, 1, 0),
         stage_group = case_when(status == 0 ~ "Control", stage == 1 ~ "I", stage == 2 ~ "II",
                                 stage == 3 ~ "III", stage == 4 ~ "IV", TRUE ~ NA_character_))

# ---- Colorado validation cohort ----
co_raw <- read_excel(co_path, .name_repair = fix_names)
smoking_map <- c("never" = 0, "no" = 0, "denies smoking" = 0, "no smoking" = 0,
                 "no cigarette smoking" = 0, "no history of smoking" = 0, "non-smoker" = 0,
                 "former" = 1, "current" = 1, "current some days" = 1, "current every day" = 1,
                 "former pipe" = 1, "former cigar" = 1, "previous history of smoking" = 1)
co <- co_raw %>%
  filter(!is.na(CS_nM)) %>%
  mutate(status = status, smoking = smoking_map[`Smoking (NSK=0,SK=1)`], age = Age_org,
         sex_char = `Sex (Male=0,Female=1)`, female = ifelse(sex_char == "F", 1, 0),
         race_raw = `race (AA: 0, 1:EA, 2: Other, 3: Unknown )`, race_bin = ifelse(race_raw == "African Am.", 1, 0),
         stage_raw = Stage_Org, CP = NCP_nM, CS = CS_nM,
         surv_months = Time_Survival_Months, dead = Status_Dead, cohort = "Colorado",
         CR_log = log1p(CR), NANA_log = log1p(NANA), CP_log = log1p(CP), CS_log = log1p(CS),
         stage_group = case_when(status == 0 ~ "Control", stage_raw == 1 ~ "I", stage_raw == 2 ~ "II",
                                 stage_raw == 3 ~ "III", stage_raw == 4 ~ "IV", TRUE ~ NA_character_))
if (any(is.na(co$smoking))) warning("Unmapped Colorado smoking entries: ",
                                    paste(unique(co$`Smoking (NSK=0,SK=1)`[is.na(co$smoking)]), collapse = "; "))

std_params <- list(
  CR_log = c(mean = mean(nci$CR_log), sd = sd(nci$CR_log)), NANA_log = c(mean = mean(nci$NANA_log), sd = sd(nci$NANA_log)),
  CP_log = c(mean = mean(nci$CP_log), sd = sd(nci$CP_log)), CS_log = c(mean = mean(nci$CS_log), sd = sd(nci$CS_log)),
  age = c(mean = mean(nci$age), sd = sd(nci$age)), race_bin = c(mean = mean(nci$race_bin), sd = sd(nci$race_bin)),
  smoking = c(mean = mean(nci$smoking), sd = sd(nci$smoking)))

cat(sprintf("NCI-MD: %d of %d records (%d controls, %d cases)\n", nrow(nci), nrow(nci_raw), sum(nci$status == 0), sum(nci$status == 1)))
cat(sprintf("Colorado: %d of %d records (%d controls, %d cases)\n", nrow(co), nrow(co_raw), sum(co$status == 0), sum(co$status == 1)))
if (nrow(nci) != 845 || nrow(co) != 488) warning("Cohort sizes differ from the manuscript (845 and 488). Check the input files.")

# ==============================================================================
# STEP 3. ORIGINAL SUBMISSION MODEL WITH RACE (comparison only, Suppl. Table S7)
# ==============================================================================
standardise <- function(x, param) (x - param["mean"]) / param["sd"]
nci$CR_z <- standardise(nci$CR_log, std_params$CR_log); nci$NANA_z <- standardise(nci$NANA_log, std_params$NANA_log)
nci$CP_z <- standardise(nci$CP_log, std_params$CP_log); nci$CS_z <- standardise(nci$CS_log, std_params$CS_log)
nci$age_z <- standardise(nci$age, std_params$age); nci$race_z <- standardise(nci$race_bin, std_params$race_bin)
nci$smoke_z <- standardise(nci$smoking, std_params$smoking)
X_orig <- as.matrix(nci[, c("CR_z", "NANA_z", "CP_z", "CS_z", "age_z", "race_z", "smoke_z")])
set.seed(42)
cv_fit <- cv.glmnet(X_orig, nci$status, family = "binomial", alpha = 1, nfolds = 10, type.measure = "auc", nlambda = 20)
coefs <- coef(cv_fit, s = "lambda.min")
compute_uLCI_orig <- function(d) {
  z <- cbind(1, (log1p(d$CR) - std_params$CR_log["mean"]) / std_params$CR_log["sd"],
             (log1p(d$NANA) - std_params$NANA_log["mean"]) / std_params$NANA_log["sd"],
             (log1p(d$CP) - std_params$CP_log["mean"]) / std_params$CP_log["sd"],
             (log1p(d$CS) - std_params$CS_log["mean"]) / std_params$CS_log["sd"],
             (d$age - std_params$age["mean"]) / std_params$age["sd"],
             (d$race_bin - std_params$race_bin["mean"]) / std_params$race_bin["sd"],
             (d$smoking - std_params$smoking["mean"]) / std_params$smoking["sd"])
  as.numeric(plogis(z %*% as.numeric(coefs)))
}
nci$uLCI <- compute_uLCI_orig(nci); co$uLCI <- compute_uLCI_orig(co)
cat("Original model (with race): NCI-MD AUC", round(as.numeric(pROC::auc(nci$status, nci$uLCI, quiet = TRUE)), 3),
    "| Colorado AUC", round(as.numeric(pROC::auc(co$status, co$uLCI, quiet = TRUE)), 3), "\n")

RES <- list()

# ==============================================================================
# PART 1. RACE-FREE uLCI (PRIMARY MODEL) AND ALTERNATIVE MODELS
# ==============================================================================
set.seed(2026)

# ---- helpers -----------------------------------------------------------------
z <- function(x, p) (x - p["mean"]) / p["sd"]

make_X <- function(d, vars) {
  cols <- list(
    CR    = z(log1p(d$CR),   std_params$CR_log),
    NANA  = z(log1p(d$NANA), std_params$NANA_log),
    CP    = z(log1p(d$CP),   std_params$CP_log),
    CS    = z(log1p(d$CS),   std_params$CS_log),
    age   = z(d$age,         std_params$age),
    smoke = z(d$smoking,     std_params$smoking),
    race  = z(d$race_bin,    std_params$race_bin)
  )
  X <- do.call(cbind, cols[vars])
  colnames(X) <- vars
  X
}

# Stratified fold assignment (fixed for reproducibility)
strat_folds <- function(y, k = 10) {
  f <- integer(length(y))
  for (cl in unique(y)) {
    idx <- which(y == cl)
    f[idx] <- sample(rep(seq_len(k), length.out = length(idx)))
  }
  f
}

# Fixed fold sets reused by every model so comparisons are paired
y_nci <- nci$status
FOLDS <- replicate(N_REPEATS, strat_folds(y_nci), simplify = FALSE)

# Fit Lasso with lambda chosen by repeated 10-fold CV (binomial deviance)
fit_lasso <- function(vars, data = nci, folds = FOLDS) {
  X <- make_X(data, vars); y <- data$status
  lam <- glmnet(X, y, family = "binomial", alpha = 1, nlambda = 100)$lambda
  cvm <- sapply(folds, function(f)
    cv.glmnet(X, y, family = "binomial", alpha = 1, lambda = lam,
              foldid = f, type.measure = "deviance")$cvm)
  lam_best <- lam[which.min(rowMeans(cvm))]
  fit <- glmnet(X, y, family = "binomial", alpha = 1, lambda = lam)
  # out-of-fold predictions (first fold set) at the chosen lambda
  oof <- numeric(length(y))
  for (k in sort(unique(folds[[1]]))) {
    tr <- folds[[1]] != k
    m  <- glmnet(X[tr, , drop = FALSE], y[tr], family = "binomial", alpha = 1, lambda = lam)
    oof[!tr] <- predict(m, X[!tr, , drop = FALSE], s = lam_best, type = "response")
  }
  list(vars = vars, fit = fit, lambda = lam_best,
       coef = as.matrix(coef(fit, s = lam_best)), oof = oof)
}

predict_model <- function(m, data) {
  as.numeric(predict(m$fit, make_X(data, m$vars), s = m$lambda, type = "response"))
}

auc_ci <- function(y, p, boot = N_BOOT_CI) {
  r  <- roc(y, p, quiet = TRUE, direction = "<", levels = c(0, 1))
  ci <- if (boot > 0) ci.auc(r, method = "bootstrap", boot.n = boot, progress = "none")
        else ci.auc(r)
  c(AUC = as.numeric(auc(r)), lo = ci[1], hi = ci[3])
}
fmt <- function(a) sprintf("%.2f (%.2f-%.2f)", a[1], a[2], a[3])

# ==============================================================================
# A1. PRIMARY RACE-FREE uLCI
# ==============================================================================
PRIMARY_VARS <- c("CR", "NANA", "CP", "CS", "age", "smoke")
m_primary <- fit_lasso(PRIMARY_VARS)

cat("\n=== A1. PRIMARY RACE-FREE uLCI (locked) ===\n")
cat(sprintf("lambda (repeated 10-fold CV, deviance): %.5f\n", m_primary$lambda))
print(round(m_primary$coef, 4))

nci$uLCI_rf <- predict_model(m_primary, nci)
co$uLCI_rf  <- predict_model(m_primary, co)

# Youden threshold from out-of-fold predictions
roc_oof  <- roc(nci$status, m_primary$oof, quiet = TRUE, direction = "<", levels = c(0, 1))
thr_rf   <- coords(roc_oof, "best", best.method = "youden", ret = "threshold")$threshold[1]
cat(sprintf("Youden threshold (out-of-fold): %.3f\n", thr_rf))

a_nci <- auc_ci(nci$status, nci$uLCI_rf)
a_oof <- auc_ci(nci$status, m_primary$oof)
a_co  <- auc_ci(co$status,  co$uLCI_rf)
cat("NCI-MD apparent AUC:      ", fmt(a_nci), "\n")
cat("NCI-MD out-of-fold AUC:   ", fmt(a_oof), "\n")
cat("Colorado (locked) AUC:    ", fmt(a_co),  "\n")

RES$model <- list(lambda = m_primary$lambda, coef = setNames(as.numeric(m_primary$coef), rownames(m_primary$coef)),
                  threshold = thr_rf, auc_app_nci = a_nci, auc_oof_nci = a_oof, auc_co = a_co)
sens_spec <- function(y, p, t) c(sens = mean(p[y == 1] >= t), spec = mean(p[y == 0] < t))
cat("Sens/Spec at threshold, NCI-MD:  ", round(sens_spec(nci$status, nci$uLCI_rf, thr_rf), 3), "\n")
cat("Sens/Spec at threshold, Colorado:", round(sens_spec(co$status,  co$uLCI_rf,  thr_rf), 3), "\n")

# Paired comparison with the original (race-including) model from script 02, if present
if ("uLCI" %in% names(co)) {
  for (nm in c("NCI-MD", "Colorado")) {
    d <- if (nm == "NCI-MD") nci else co
    t <- roc.test(roc(d$status, d$uLCI, quiet = TRUE, direction = "<", levels = c(0, 1)),
                  roc(d$status, d$uLCI_rf, quiet = TRUE, direction = "<", levels = c(0, 1)),
                  method = "delong")
    cat(sprintf("%s original vs race-free: %.3f vs %.3f, DeLong P = %.3f\n",
                nm, t$estimate[1], t$estimate[2], t$p.value))
    RES$orig_vs_rf[[nm]] <- c(orig = unname(t$estimate[1]), rf = unname(t$estimate[2]), p = t$p.value)
  }
}

# ==============================================================================
# A3/A4/A5. ALTERNATIVE MODELS (Supplement only), same folds and procedure
# ==============================================================================
alt <- list(
  "Metabolites only (CR, NANA, CP, CS)"      = c("CR", "NANA", "CP", "CS"),
  "Metabolites + smoking"                    = c("CR", "NANA", "CP", "CS", "smoke"),
  "Metabolites + age (no smoking)"           = c("CR", "NANA", "CP", "CS", "age"),
  "PRIMARY: metabolites + age + smoking"     = PRIMARY_VARS,
  "Original specification (+ race)"          = c(PRIMARY_VARS, "race"),
  "Without CS (CR, NANA, CP + age, smoking)" = c("CR", "NANA", "CP", "age", "smoke"),
  "Without CR"                               = c("NANA", "CP", "CS", "age", "smoke"),
  "Without NANA"                             = c("CR", "CP", "CS", "age", "smoke"),
  "Without CP"                               = c("CR", "NANA", "CS", "age", "smoke"),
  "Clinical only (age + smoking)"            = c("age", "smoke")
)

cat("\n=== A3-A5. ALTERNATIVE MODELS (refit in NCI-MD, applied unchanged to Colorado) ===\n")
alt_tab <- do.call(rbind, lapply(names(alt), function(nm) {
  m  <- if (identical(alt[[nm]], PRIMARY_VARS)) m_primary else fit_lasso(alt[[nm]])
  pn <- predict_model(m, nci); pc <- predict_model(m, co)
  an <- auc_ci(nci$status, m$oof, boot = 0)
  ac <- auc_ci(co$status, pc, boot = 0)
  pd <- if (identical(alt[[nm]], PRIMARY_VARS)) NA else
    roc.test(roc(co$status, co$uLCI_rf, quiet = TRUE, direction = "<", levels = c(0, 1)),
             roc(co$status, pc, quiet = TRUE, direction = "<", levels = c(0, 1)),
             method = "delong")$p.value
  data.frame(model = nm,
             NCI_MD_oof_AUC = fmt(an), Colorado_AUC = fmt(ac),
             DeLong_P_vs_primary_CO = ifelse(is.na(pd), "ref", sprintf("%.3f", pd)),
             nonzero = paste(rownames(m$coef)[-1][m$coef[-1, 1] != 0], collapse = ","))
}))
print(alt_tab, row.names = FALSE, right = FALSE)
RES$alt <- alt_tab

# Note on reweighting (Reviewer 3, M2c): AUC is a rank statistic computed within
# cases and controls separately, so uniformly reweighting Colorado to the NCI-MD
# case fraction leaves it unchanged. Demonstrated numerically:
w_case <- (375 / 845) / mean(co$status)
w_ctrl <- (470 / 845) / mean(co$status == 0)
wauc <- function(y, p, w) {
  pos <- p[y == 1]; neg <- p[y == 0]; wp <- w[y == 1]; wn <- w[y == 0]
  num <- sum(outer(pos, neg, ">") * outer(wp, wn) + 0.5 * outer(pos, neg, "==") * outer(wp, wn))
  num / (sum(wp) * sum(wn))
}
w <- ifelse(co$status == 1, w_case, w_ctrl)
RES$reweighted_auc <- wauc(co$status, co$uLCI_rf, w)
cat(sprintf("\nColorado AUC reweighted to NCI-MD case fraction: %.3f (unweighted %.3f)\n",
            wauc(co$status, co$uLCI_rf, w), a_co[1]))

# ==============================================================================
# PART 2. EVALUATION: OPTIMISM, CALIBRATION, SUBGROUPS, NRI/IDI
# ==============================================================================
set.seed(2026)

rocf <- function(y, p) roc(y, p, quiet = TRUE, direction = "<", levels = c(0, 1))
aucv <- function(y, p) as.numeric(auc(rocf(y, p)))
fmt  <- function(a) sprintf("%.2f (%.2f-%.2f)", a[1], a[2], a[3])
auc_ci <- function(y, p) { r <- rocf(y, p); ci <- ci.auc(r); c(ci[2], ci[1], ci[3]) }
lp <- function(p) qlogis(pmin(pmax(p, 1e-8), 1 - 1e-8))

# Calibration intercept (calibration-in-the-large, slope fixed at 1) and slope
cal_stats <- function(y, p) {
  l <- lp(p)
  c(intercept = unname(coef(glm(y ~ offset(l), family = binomial))[1]),
    slope     = unname(coef(glm(y ~ l, family = binomial))[2]),
    brier     = mean((y - p)^2))
}

# ==============================================================================
# A2. OPTIMISM-CORRECTED PERFORMANCE (Harrell bootstrap)
# ==============================================================================
cat("\n=== A2. OPTIMISM CORRECTION (B =", B_OPTIMISM, ") ===\n")
p_app  <- nci$uLCI_rf
app    <- c(AUC = aucv(nci$status, p_app), cal_stats(nci$status, p_app)[c("intercept", "slope")])
strat_folds <- function(y, k = 10) {
  f <- integer(length(y))
  for (cl in unique(y)) { idx <- which(y == cl); f[idx] <- sample(rep(seq_len(k), length.out = length(idx))) }
  f
}
opt <- t(replicate(B_OPTIMISM, {
  i  <- sample(nrow(nci), replace = TRUE)
  bd <- nci[i, ]
  fb <- replicate(3, strat_folds(bd$status), simplify = FALSE)  # 3 x 10-fold CV inside each replicate
  mb <- fit_lasso(m_primary$vars, data = bd, folds = fb)
  pb <- as.numeric(predict(mb$fit, make_X(bd, mb$vars), s = mb$lambda, type = "response"))
  po <- as.numeric(predict(mb$fit, make_X(nci, mb$vars), s = mb$lambda, type = "response"))
  sb <- c(aucv(bd$status, pb), cal_stats(bd$status, pb)[c("intercept", "slope")])
  so <- c(aucv(nci$status, po), cal_stats(nci$status, po)[c("intercept", "slope")])
  sb - so
}))
optimism <- colMeans(opt)
cat(sprintf("Apparent AUC %.3f | optimism %.4f | corrected AUC %.3f\n",
            app[1], optimism[1], app[1] - optimism[1]))
RES$optimism <- list(apparent = app, optimism = optimism, B = B_OPTIMISM)
cat(sprintf("Optimism-corrected calibration slope %.3f (apparent %.3f)\n",
            app[3] - optimism[3], app[3]))

# ==============================================================================
# A6. CALIBRATION
# ==============================================================================
cat("\n=== A6. CALIBRATION ===\n")
boot_cal <- function(y, p, B = B_CI) {
  s <- t(replicate(B, { i <- sample(length(y), replace = TRUE); cal_stats(y[i], p[i]) }))
  est <- cal_stats(y, p)
  rbind(est = est, lo = apply(s, 2, quantile, 0.025), hi = apply(s, 2, quantile, 0.975))
}
show_cal <- function(lbl, y, p) {
  b  <- boot_cal(y, p)
  hl <- hoslem.test(y, p, g = 10)$p.value
  cat(sprintf("%-34s intercept %6.3f (%6.3f to %6.3f) | slope %5.3f (%5.3f-%5.3f) | Brier %.3f | HL P = %.3g\n",
              lbl, b[1, 1], b[2, 1], b[3, 1], b[1, 2], b[2, 2], b[3, 2], b[1, 3], hl))
  RES$calibration[[lbl]] <<- list(est = b[1, ], lo = b[2, ], hi = b[3, ], hl_p = hl)
}
show_cal("NCI-MD (apparent)",            nci$status, nci$uLCI_rf)
show_cal("NCI-MD (out-of-fold)",         nci$status, m_primary$oof)
show_cal("Colorado (locked, before)",    co$status,  co$uLCI_rf)

# Logistic recalibration (intercept + slope on the logit; Cox 1958 / Platt form)
recal_full <- glm(co$status ~ lp(co$uLCI_rf), family = binomial)
cat(sprintf("Recalibration fitted on all Colorado: intercept %.3f, slope %.3f\n",
            coef(recal_full)[1], coef(recal_full)[2]))
RES$recal_coef <- coef(recal_full)
show_cal("Colorado recalibrated (in-sample)", co$status, fitted(recal_full))

# Cross-validated recalibration: fit on 9/10, evaluate on held-out 1/10
cv_recal <- numeric(nrow(co)); fco <- strat_folds(co$status)
for (k in 1:10) {
  tr <- fco != k
  g  <- glm(status ~ l, family = binomial, data = data.frame(status = co$status[tr], l = lp(co$uLCI_rf[tr])))
  cv_recal[!tr] <- predict(g, newdata = data.frame(l = lp(co$uLCI_rf[!tr])), type = "response")
}
show_cal("Colorado recalibrated (10-fold CV)", co$status, cv_recal)

# ==============================================================================
# A7. HISTOLOGY
# ==============================================================================
cat("\n=== A7. HISTOLOGY (each case group vs all controls) ===\n")
hist_auc <- function(d, lbl, code, name) {
  keep <- d$status == 0 | (d$status == 1 & !is.na(d$Histology) & d$Histology == code)
  dd <- d[keep, ]
  cat(sprintf("%-9s %-26s n cases = %3d  AUC %s\n", lbl, name, sum(dd$status), fmt(auc_ci(dd$status, dd$uLCI_rf))))
}
hist_auc(nci, "NCI-MD",   0, "Adenocarcinoma")
hist_auc(nci, "NCI-MD",   1, "Squamous cell carcinoma")
hist_auc(co,  "Colorado", 0, "Adenocarcinoma")
hist_auc(co,  "Colorado", 1, "Non-adenocarcinoma")

# ==============================================================================
# A8. STAGE
# ==============================================================================
cat("\n=== A8. STAGE (each stage vs all controls) ===\n")
for (nm in c("NCI-MD", "Colorado")) {
  d <- if (nm == "NCI-MD") nci else co
  for (s in c("I", "II", "III", "IV")) {
    dd <- d[d$status == 0 | (!is.na(d$stage_group) & d$stage_group == s), ]
    cat(sprintf("%-9s stage %-3s n = %3d  AUC %s\n", nm, s, sum(dd$status), fmt(auc_ci(dd$status, dd$uLCI_rf))))
  }
  cs <- d[d$status == 1 & d$stage_group %in% c("I", "II", "III", "IV"), ]
  jt <- jonckheere.test(cs$uLCI_rf, as.integer(factor(cs$stage_group, levels = c("I", "II", "III", "IV"))),
                        alternative = "increasing", nperm = 5000)
  med <- tapply(cs$uLCI_rf, factor(cs$stage_group, levels = c("I", "II", "III", "IV")), median)
  RES$jt[[nm]] <- list(medians = med, p = jt$p.value)
  cat(sprintf("%-9s medians by stage I-IV: %s | Jonckheere-Terpstra P = %.3g\n",
              nm, paste(sprintf("%.2f", med), collapse = ", "), jt$p.value))
}

# ==============================================================================
# A9. SMOKING STRATA
# ==============================================================================
cat("\n=== A9. NEVER- vs EVER-SMOKER ===\n")
for (nm in c("NCI-MD", "Colorado")) {
  d  <- if (nm == "NCI-MD") nci else co
  rn <- rocf(d$status[d$smoking == 0], d$uLCI_rf[d$smoking == 0])
  re <- rocf(d$status[d$smoking == 1], d$uLCI_rf[d$smoking == 1])
  tt <- roc.test(rn, re, method = "bootstrap", boot.n = 2000, paired = FALSE, progress = "none")
  RES$smoking_diff[[nm]] <- c(never = as.numeric(auc(rn)), ever = as.numeric(auc(re)), p = tt$p.value)
  cat(sprintf("%-9s never %s (n=%d) | ever %s (n=%d) | bootstrap P = %.3f\n", nm,
              fmt(c(ci.auc(rn)[2], ci.auc(rn)[1], ci.auc(rn)[3])), sum(d$smoking == 0),
              fmt(c(ci.auc(re)[2], ci.auc(re)[1], ci.auc(re)[3])), sum(d$smoking == 1), tt$p.value))
}

# ==============================================================================
# A10. NRI / IDI vs clinical model (age + smoking)
# ==============================================================================
cat("\n=== A10. NRI / IDI vs clinical model (age + smoking) ===\n")
clin <- glm(status ~ age + smoking, data = nci, family = binomial)
nci$clin_rf <- predict(clin, type = "response")
co$clin_rf  <- predict(clin, newdata = co, type = "response")
for (nm in c("NCI-MD", "Colorado")) {
  d <- if (nm == "NCI-MD") nci else co
  cat(nm, ": clinical AUC", sprintf("%.3f", aucv(d$status, d$clin_rf)),
      "| uLCI AUC", sprintf("%.3f", aucv(d$status, d$uLCI_rf)), "\n")
  suppressMessages(invisible(capture.output(
    r <- nribin(event = d$status, p.std = d$clin_rf, p.new = d$uLCI_rf,
                 updown = "diff", cut = 0, niter = NRI_ITER, alpha = 0.05))))
  print(round(r$nri[c("NRI", "NRI+", "NRI-"), ], 3))
  RES$nri[[nm]] <- r$nri[c("NRI", "NRI+", "NRI-"), c("Estimate", "Lower", "Upper")]
  idi <- function(y, pn, po) (mean(pn[y == 1]) - mean(pn[y == 0])) - (mean(po[y == 1]) - mean(po[y == 0]))
  bi  <- replicate(NRI_ITER, { i <- sample(nrow(d), replace = TRUE); idi(d$status[i], d$uLCI_rf[i], d$clin_rf[i]) })
  cat(sprintf("  IDI %.3f (%.3f-%.3f)\n", idi(d$status, d$uLCI_rf, d$clin_rf),
              quantile(bi, 0.025), quantile(bi, 0.975)))
  RES$idi[[nm]] <- c(est = idi(d$status, d$uLCI_rf, d$clin_rf), lo = unname(quantile(bi, 0.025)), hi = unname(quantile(bi, 0.975)))
}

# ==============================================================================
# A14. RACE-STRATIFIED AUC (descriptive)
# ==============================================================================
cat("\n=== A14. RACE-STRATIFIED AUC (descriptive only) ===\n")
for (nm in c("NCI-MD", "Colorado")) {
  d <- if (nm == "NCI-MD") nci else co
  for (r in c(1, 0)) {
    dd <- d[d$race_bin == r, ]
    lbl <- if (r == 1) "African American" else if (nm == "NCI-MD") "European American" else "All other"
    RES$race_strata[[paste(nm, lbl)]] <- c(cases = sum(dd$status), controls = sum(dd$status == 0), auc_ci(dd$status, dd$uLCI_rf))
    cat(sprintf("%-9s %-18s cases %3d / controls %3d  AUC %s\n", nm, lbl,
                sum(dd$status), sum(dd$status == 0), fmt(auc_ci(dd$status, dd$uLCI_rf))))
  }
}

# ==============================================================================
# A15. UNIVARIATE METABOLITE AUC WITHIN SMOKING STRATA
# ==============================================================================
cat("\n=== A15. UNIVARIATE METABOLITE AUC BY SMOKING STRATUM ===\n")
for (nm in c("NCI-MD", "Colorado")) {
  d <- if (nm == "NCI-MD") nci else co
  for (s in c(0, 1)) {
    dd <- d[d$smoking == s, ]
    RES$univariate[[paste(nm, ifelse(s == 0, "never", "ever"))]] <- sapply(c("CR", "NANA", "CP", "CS"), function(m) aucv(dd$status, dd[[m]]))
    cat(sprintf("%-9s %-6s", nm, ifelse(s == 0, "never", "ever")),
        paste(sapply(c("CR", "NANA", "CP", "CS"), function(m)
          sprintf("%s %.3f", m, aucv(dd$status, dd[[m]]))), collapse = " | "), "\n")
  }
}

# ==============================================================================
# PART 3. SURVIVAL ANALYSES
# ==============================================================================
hr_vec <- function(fit, term) { s <- summary(fit)$conf.int; p <- summary(fit)$coefficients
  c(hr = s[term, 1], lo = s[term, 3], hi = s[term, 4], p = p[term, "Pr(>|z|)"]) }
hr_line <- function(fit, term) {
  s <- summary(fit)$conf.int; p <- summary(fit)$coefficients
  sprintf("HR %.2f (%.2f-%.2f), P = %.3g", s[term, 1], s[term, 3], s[term, 4], p[term, "Pr(>|z|)"])
}

tertile_block <- function(d, lbl, stages) {
  x <- d[d$status == 1 & d$stage_group %in% stages & !is.na(d$surv_months) & !is.na(d$dead), ]
  q <- quantile(x$uLCI_rf, c(1/3, 2/3))
  x$tert <- factor(cut(x$uLCI_rf, c(-Inf, q, Inf), labels = c("Low", "Medium", "High")),
                   levels = c("Low", "Medium", "High"))
  x$stage_f <- factor(x$stage_group, levels = stages)
  lr <- survdiff(Surv(surv_months, dead) ~ tert, data = x)
  ev <- tapply(x$dead, x$tert, sum); nn <- table(x$tert)
  cat(sprintf("\n%s, stages %s: n = %d, deaths = %d\n", lbl, paste(stages, collapse = "/"),
              nrow(x), sum(x$dead)))
  cat("  n per tertile (L/M/H):     ", paste(nn, collapse = "/"), "\n")
  cat("  deaths per tertile (L/M/H):", paste(ev, collapse = "/"), "\n")
  cat(sprintf("  log-rank P = %.3g\n", 1 - pchisq(lr$chisq, 2)))
  # Trend: tertile as ordinal 0/1/2
  x$tert_n <- as.integer(x$tert) - 1
  f_st <- if (length(stages) > 1) coxph(Surv(surv_months, dead) ~ tert + stage_f + female, data = x)
          else coxph(Surv(surv_months, dead) ~ tert + female, data = x)
  cat("  Primary Cox (stage + sex adjusted):  High vs Low", hr_line(f_st, "tertHigh"),
      "| Medium vs Low", hr_line(f_st, "tertMedium"), "\n")
  f_tr <- if (length(stages) > 1) coxph(Surv(surv_months, dead) ~ tert_n + stage_f + female, data = x)
          else coxph(Surv(surv_months, dead) ~ tert_n + female, data = x)
  cat("  Per-tertile trend (stage + sex):    ", hr_line(f_tr, "tert_n"), "\n")
  f_full <- if (length(stages) > 1) coxph(Surv(surv_months, dead) ~ tert + stage_f + female + age + smoking, data = x)
            else coxph(Surv(surv_months, dead) ~ tert + female + age + smoking, data = x)
  cat("  Sensitivity (+ age, smoking):        High vs Low", hr_line(f_full, "tertHigh"), "\n")
  zph <- cox.zph(f_st)$table["GLOBAL", "p"]
  cat(sprintf("  Proportional hazards (global Schoenfeld) P = %.3f\n", zph))
  RES$survival[[paste(lbl, paste(stages, collapse = ""))]] <<- list(n = nrow(x), deaths = sum(x$dead), n_tert = as.numeric(nn),
    deaths_tert = as.numeric(ev), logrank_p = 1 - pchisq(lr$chisq, 2), hr_high = hr_vec(f_st, "tertHigh"),
    hr_medium = hr_vec(f_st, "tertMedium"), hr_trend = hr_vec(f_tr, "tert_n"), hr_high_full = hr_vec(f_full, "tertHigh"), ph_p = zph)
  invisible(x)
}

cat("=== A11. SURVIVAL BY uLCI TERTILE ===\n")
for (nm in c("NCI-MD", "Colorado")) {
  d <- if (nm == "NCI-MD") nci else co
  tertile_block(d, nm, c("I", "II"))
  tertile_block(d, nm, "I")
  tertile_block(d, nm, c("I", "II", "III", "IV"))
}

cat("\n=== A12. PER-METABOLITE COX HR (per 1 SD log1p), all cases with stage ===\n")
for (nm in c("NCI-MD", "Colorado")) {
  d <- if (nm == "NCI-MD") nci else co
  x <- d[d$status == 1 & d$stage_group %in% c("I", "II", "III", "IV") & !is.na(d$surv_months), ]
  x$stage_f <- factor(x$stage_group, levels = c("I", "II", "III", "IV"))
  for (m in c("CR", "NANA", "CP", "CS")) {
    x$mz <- as.numeric(scale(log1p(x[[m]])))
    f <- coxph(Surv(surv_months, dead) ~ mz + stage_f + age + female + smoking, data = x)
    cat(sprintf("%-9s %-5s %s\n", nm, m, hr_line(f, "mz")))
    RES$met_hr[[paste(nm, m)]] <- c(hr_vec(f, "mz"), n = nrow(x), deaths = sum(x$dead))
  }
}

# ==============================================================================
# PART 4. BENCHMARK CLASSIFIERS (NESTED CROSS-VALIDATION)
# ==============================================================================
set.seed(2026)

feat <- function(d) data.frame(CR = log1p(d$CR), NANA = log1p(d$NANA), CP = log1p(d$CP),
                               CS = log1p(d$CS), age = d$age, smoking = d$smoking)
X  <- feat(nci); Xc <- feat(co)
y  <- factor(nci$status, levels = c(0, 1), labels = c("Control", "Case"))
aucv <- function(yy, p) as.numeric(auc(roc(yy, p, quiet = TRUE, direction = "<", levels = c(0, 1))))

inner <- trainControl(method = "cv", number = 5, classProbs = TRUE,
                      summaryFunction = twoClassSummary, allowParallel = FALSE)
methods <- list(
  Lasso = list(method = "glmnet", grid = expand.grid(alpha = 1, lambda = 10^seq(-4, -0.5, length.out = 30))),
  kNN   = list(method = "knn",        grid = expand.grid(k = seq(5, 51, by = 4))),
  SVM   = list(method = "svmRadial",  grid = expand.grid(C = 2^(-2:5), sigma = c(0.01, 0.05, 0.1, 0.2))),
  RF    = list(method = "rf",         grid = expand.grid(mtry = 1:4)),
  NB    = list(method = "naive_bayes", grid = expand.grid(laplace = 0, usekernel = c(TRUE, FALSE), adjust = 1))
)
fit_one <- function(m, Xtr, ytr) {
  args <- list(x = Xtr, y = ytr, method = m$method, metric = "ROC", trControl = inner,
               tuneGrid = m$grid, preProcess = c("center", "scale"))
  if (m$method == "rf") args$ntree <- 500
  do.call(train, args)
}

strat <- createMultiFolds(y, k = OUTER_K, times = OUTER_REPEATS)  # training indices
res <- sapply(names(methods), function(nm) {
  sapply(strat, function(tr) {
    f <- fit_one(methods[[nm]], X[tr, ], y[tr])
    p <- predict(f, X[-tr, ], type = "prob")[, "Case"]
    aucv(as.integer(y[-tr]) - 1, p)
  })
})

cat("=== A13. NESTED CV BENCHMARK (outer 10-fold x 5 repeats; inner 5-fold tuning) ===\n")
ext <- sapply(names(methods), function(nm) {
  f <- fit_one(methods[[nm]], X, y)
  aucv(co$status, predict(f, Xc, type = "prob")[, "Case"])
})
tab <- data.frame(method = names(methods),
                  NCI_MD_nestedCV_AUC = sprintf("%.2f +/- %.2f", colMeans(res), apply(res, 2, sd)),
                  Colorado_AUC = sprintf("%.2f", ext))
print(tab, row.names = FALSE)
RES$benchmark <- data.frame(method = names(methods), mean = colMeans(res), sd = apply(res, 2, sd), colorado = ext)

# ==============================================================================
# PART 5. FIGURES, TABLE 2, SUMMARY NUMBERS, RESULTS FILE
# ==============================================================================
set.seed(2026)

theme_ulci <- theme_classic(base_size = FONT_SIZE, base_family = FONT) +
  theme(text = element_text(size = FONT_SIZE, family = FONT, colour = "black"),
        plot.title = element_text(face = "bold", hjust = 0.5, size = FONT_SIZE),
        plot.subtitle = element_text(hjust = 0.5, size = FONT_SIZE, margin = ggplot2::margin(b = 4)),
        plot.tag = element_text(face = "bold", size = FONT_SIZE),
        axis.title = element_text(size = FONT_SIZE), axis.text = element_text(size = FONT_SIZE, colour = "black"),
        legend.title = element_text(size = FONT_SIZE), legend.text = element_text(size = FONT_SIZE),
        legend.background = element_blank(), legend.key = element_blank(), legend.box.background = element_blank(),
        legend.key.size = unit(3.5, "mm"), plot.background = element_blank(), panel.background = element_blank(),
        axis.line = element_line(linewidth = 0.4), axis.ticks = element_line(linewidth = 0.4))
# Okabe-Ito colorblind-safe palette
OI <- c(orange = "#E69F00", sky = "#56B4E9", green = "#009E73", yellow = "#F0E442", blue = "#0072B2",
        vermillion = "#D55E00", purple = "#CC79A7", grey = "#999999")
stage_cols <- c(Control = "#BFBFBF", I = OI[["sky"]], II = OI[["blue"]], III = OI[["orange"]], IV = OI[["vermillion"]])
roc_cols   <- c("Stage I" = OI[["sky"]], "Stage II" = OI[["blue"]], "Stage III" = OI[["orange"]], "Stage IV" = OI[["vermillion"]])
tert_cols  <- c(Low = OI[["blue"]], Medium = OI[["orange"]], High = OI[["vermillion"]])
cc_fill    <- c("0" = OI[["sky"]], "1" = OI[["orange"]])   # control, case

rocf <- function(y, p) roc(y, p, quiet = TRUE, direction = "<", levels = c(0, 1))
ci3  <- function(y, p) { r <- rocf(y, p); ci <- ci.auc(r, method = "bootstrap", boot.n = 2000, progress = "none"); c(as.numeric(auc(r)), ci[1], ci[3]) }  # point estimate = AUC, not bootstrap median
f3   <- function(a) sprintf("%.2f (%.2f-%.2f)", a[1], a[2], a[3])
pfmt <- function(p) if (p < 0.001) "P < 0.001" else sprintf("P = %.3f", p)
cohorts <- list("NCI-MD" = nci, "Colorado" = co)
titles  <- c("NCI-MD" = "NCI-MD development cohort", "Colorado" = "Colorado validation cohort")

# ------------------------------------------------------------------------------
# Figure 1. uLCI by case-control status and stage
# ------------------------------------------------------------------------------
fig1_panel <- function(nm) {
  d <- cohorts[[nm]]
  d$grp <- ifelse(d$status == 0, "Control", d$stage_group)
  d <- d[!is.na(d$grp), ]
  d$grp <- factor(d$grp, levels = c("Control", "I", "II", "III", "IV"))
  n <- table(d$grp)
  cs <- d[d$status == 1, ]
  jt <- jonckheere.test(cs$uLCI_rf, as.integer(cs$grp) - 1, alternative = "increasing", nperm = 10000)
  ggplot(d, aes(grp, uLCI_rf, fill = grp)) +
    geom_hline(yintercept = thr_rf, linetype = "dotted", colour = "grey55") +
    geom_jitter(width = 0.18, size = 0.35, alpha = 0.35, colour = "grey45") +
    geom_boxplot(outlier.shape = NA, alpha = 0.75, width = 0.62, linewidth = 0.35) +
    scale_fill_manual(values = stage_cols, guide = "none") +
    scale_x_discrete(labels = paste0(levels(d$grp), "\n(n=", n, ")")) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
        labs(title = titles[nm], subtitle = paste0("Trend across stage among cases\nJonckheere-Terpstra ", pfmt(jt$p.value)), x = NULL, y = "uLCI score") + theme_ulci
}
fig1 <- fig1_panel("NCI-MD") + fig1_panel("Colorado") + plot_annotation(tag_levels = "A")
save_fig(fig1, "Figure1", FIG_W, 4.1)

# ------------------------------------------------------------------------------
# Figure 2. Stage-specific ROC curves (each stage vs all controls)
# ------------------------------------------------------------------------------
stage_auc <- list()
fig2_panel <- function(nm) {
  d <- cohorts[[nm]]; out <- NULL; labs <- c()
  for (s in c("I", "II", "III", "IV")) {
    dd <- d[d$status == 0 | (!is.na(d$stage_group) & d$stage_group == s), ]
    r  <- rocf(dd$status, dd$uLCI_rf)
    stage_auc[[paste(nm, s)]] <<- c(n_ctrl = sum(dd$status == 0), n_case = sum(dd$status), ci3(dd$status, dd$uLCI_rf))
    lab <- sprintf("Stage %s: %.2f (n=%d)", s, auc(r), sum(dd$status))
    labs <- c(labs, lab)
    out <- rbind(out, data.frame(fpr = 1 - r$specificities, tpr = r$sensitivities, stage = lab))
  }
  out$stage <- factor(out$stage, levels = labs)
  out <- out[order(out$stage, out$fpr, out$tpr), ]
  ggplot(out, aes(fpr, tpr, colour = stage)) +
    geom_abline(linetype = "dotted", colour = "grey70") +
    geom_step(linewidth = 0.55, direction = "vh") +
    scale_colour_manual(values = setNames(unname(roc_cols), labs), name = "AUC") +
    coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    labs(title = titles[nm], x = "1 - Specificity", y = "Sensitivity") + theme_ulci +
    theme(legend.position = c(0.97, 0.03), legend.justification = c(1, 0))
}
fig2 <- fig2_panel("NCI-MD") + fig2_panel("Colorado") + plot_annotation(tag_levels = "A")
save_fig(fig2, "Figure2", FIG_W, 3.9)

# ------------------------------------------------------------------------------
# Kaplan-Meier helper
# ------------------------------------------------------------------------------
km_panel <- function(nm, stages, title, tag) {
  d <- cohorts[[nm]]
  x <- d[d$status == 1 & d$stage_group %in% stages & !is.na(d$surv_months) & !is.na(d$dead), ]
  q <- quantile(x$uLCI_rf, c(1/3, 2/3))
  x$tert <- factor(cut(x$uLCI_rf, c(-Inf, q, Inf), labels = c("Low", "Medium", "High")), levels = c("Low", "Medium", "High"))
  x$stage_f <- factor(x$stage_group, levels = stages)
  lr <- survdiff(Surv(surv_months, dead) ~ tert, data = x)
  fit <- survfit(Surv(surv_months, dead) ~ tert, data = x)
  s <- summary(fit, censored = TRUE)
  km <- data.frame(time = s$time, surv = s$surv, tert = sub("tert=", "", s$strata))
  km <- rbind(data.frame(time = 0, surv = 1, tert = c("Low", "Medium", "High")), km)
  km$tert <- factor(km$tert, levels = c("Low", "Medium", "High"))
  cx <- if (length(stages) > 1) coxph(Surv(surv_months, dead) ~ tert + stage_f + female, data = x)
        else coxph(Surv(surv_months, dead) ~ tert + female, data = x)
  hr <- summary(cx)$conf.int["tertHigh", ]
  ev <- tapply(x$dead, x$tert, sum); nn <- table(x$tert)
  lab <- sprintf("%s tertile (n = %d; deaths = %d)", c("Low", "Medium", "High"), nn, ev)
  brks <- pretty(c(0, max(x$surv_months)), n = 6); brks <- brks[brks <= max(x$surv_months)]
  xl <- c(0, max(brks, max(x$surv_months)))
  p_km <- ggplot(km, aes(time, surv, colour = tert)) + geom_step(linewidth = 0.6) +
    scale_colour_manual(values = tert_cols, labels = lab, name = NULL) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
    scale_x_continuous(breaks = brks, limits = xl, expand = expansion(mult = c(0.08, 0.03))) +
    labs(title = title, subtitle = sprintf("Log-rank %s\nHR, high vs. low tertile: %.2f (%.2f-%.2f)", pfmt(1 - pchisq(lr$chisq, 2)), hr[1], hr[3], hr[4]),
         x = NULL, y = "Overall survival probability", tag = tag) +
    theme_ulci + theme(legend.position = "bottom", legend.direction = "vertical", legend.justification = c(0, 1),
                       legend.margin = ggplot2::margin(0, 0, 0, 0), legend.box.margin = ggplot2::margin(-4, 0, 0, 0))
  # number at risk
  sr <- summary(fit, times = brks, extend = TRUE)
  risk <- data.frame(time = sr$time, n = sr$n.risk, tert = factor(sub("tert=", "", sr$strata), levels = c("High", "Medium", "Low")))
  p_risk <- ggplot(risk, aes(time, tert, label = n, colour = tert)) +
    geom_text(size = TXT, family = FONT, show.legend = FALSE) +
    scale_colour_manual(values = tert_cols) +
    scale_x_continuous(breaks = brks, limits = xl, expand = expansion(mult = c(0.08, 0.03))) +
    labs(x = "Time since diagnosis (months)", y = NULL, title = "Number at risk") +
    theme_ulci + theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(),
                       plot.title = element_text(face = "plain", hjust = 0, size = FONT_SIZE),
                       axis.text.y = element_text(colour = rev(unname(tert_cols))))
  p_km / p_risk + plot_layout(heights = c(4, 1))
}
fig3 <- wrap_elements(km_panel("NCI-MD", c("I", "II"), "NCI-MD, stage I-II", "A")) |
        wrap_elements(km_panel("Colorado", c("I", "II"), "Colorado, stage I-II", "B"))
save_fig(fig3, "Figure3", FIG_W, 5.6)

# ------------------------------------------------------------------------------
# Supplementary Figure S6. Survival by uLCI tertile, all stages (cases with known stage)
# ------------------------------------------------------------------------------
save_fig(wrap_elements(km_panel("NCI-MD", c("I", "II", "III", "IV"), "NCI-MD, all stages", "A")) |
         wrap_elements(km_panel("Colorado", c("I", "II", "III", "IV"), "Colorado, all stages", "B")), "FigureS6", FIG_W, 5.6)

# ------------------------------------------------------------------------------
# Supplementary Figure S2. Observed proportion of cases by uLCI quartile, per stage
# ------------------------------------------------------------------------------
s2_panel <- function(nm) {
  d <- cohorts[[nm]]; qs <- quantile(d$uLCI_rf, c(0.25, 0.5, 0.75))
  d$Q <- cut(d$uLCI_rf, c(-Inf, qs, Inf), labels = paste0("Q", 1:4))
  out <- NULL
  for (s in c("I", "II", "III", "IV")) {
    dd <- d[d$status == 0 | (!is.na(d$stage_group) & d$stage_group == s), ]
    for (q in levels(d$Q)) {
      k <- sum(dd$status[dd$Q == q]); n <- sum(dd$Q == q)
      b <- binom.test(k, n)$conf.int
      out <- rbind(out, data.frame(stage = paste("Control vs stage", s), Q = q, p = k / n, lo = b[1], hi = b[2]))
    }
  }
  ggplot(out, aes(Q, p * 100, colour = stage, group = stage)) +
    geom_errorbar(aes(ymin = lo * 100, ymax = hi * 100), width = 0.12, position = position_dodge(0.35), linewidth = 0.4) +
    geom_point(position = position_dodge(0.35), size = 1.6) + geom_line(position = position_dodge(0.35), linewidth = 0.45) +
    scale_colour_manual(values = unname(roc_cols), name = NULL) +
    scale_y_continuous(limits = c(0, 100)) +
    labs(title = nm, x = "uLCI quartile (within cohort)", y = "Cases in quartile (%)") + theme_ulci +
    theme(legend.position = c(0.02, 0.98), legend.justification = c(0, 1))
}
save_fig(s2_panel("NCI-MD") + s2_panel("Colorado") + plot_annotation(tag_levels = "A"), "FigureS2", FIG_W, 3.9)

# ------------------------------------------------------------------------------
# Supplementary Figure S3. uLCI vs clinical model (age + smoking)
# ------------------------------------------------------------------------------
clin <- glm(status ~ age + smoking, data = nci, family = binomial)
nci$clin_rf <- predict(clin, type = "response"); co$clin_rf <- predict(clin, newdata = co, type = "response")
cmp <- list()
s3_panel <- function(nm) {
  d <- cohorts[[nm]]; d$clin_rf <- if (nm == "NCI-MD") nci$clin_rf else co$clin_rf
  pu <- if (nm == "NCI-MD") m_primary$oof else d$uLCI_rf   # NCI-MD: out-of-fold predictions
  ru <- rocf(d$status, pu); rc <- rocf(d$status, d$clin_rf)
  t  <- roc.test(ru, rc, method = "bootstrap", boot.n = 2000, progress = "none")
  cmp[[nm]] <<- list(u = ci3(d$status, pu), c = ci3(d$status, d$clin_rf), p = t$p.value)
  lu <- sprintf("uLCI: %.2f", auc(ru)); lc <- sprintf("Age + smoking: %.2f", auc(rc))
  df <- rbind(data.frame(fpr = 1 - ru$specificities, tpr = ru$sensitivities, m = lu),
              data.frame(fpr = 1 - rc$specificities, tpr = rc$sensitivities, m = lc))
  df$m <- factor(df$m, levels = c(lu, lc)); df <- df[order(df$m, df$fpr, df$tpr), ]
  ggplot(df, aes(fpr, tpr, colour = m)) + geom_abline(linetype = "dotted", colour = "grey70") +
    geom_step(linewidth = 0.6, direction = "vh") +
    scale_colour_manual(values = c(OI[["vermillion"]], OI[["blue"]]), name = "AUC") + coord_equal() +
    labs(title = nm, x = "1 - Specificity", y = "Sensitivity") + theme_ulci +
    theme(legend.position = c(0.97, 0.03), legend.justification = c(1, 0))
}
save_fig(s3_panel("NCI-MD") + s3_panel("Colorado") + plot_annotation(tag_levels = "A"), "FigureS3", FIG_W, 3.9)

# ------------------------------------------------------------------------------
# Supplementary Figure S4. uLCI by smoking status and case-control group
# ------------------------------------------------------------------------------
s4_panel <- function(nm) {
  d <- cohorts[[nm]]
  d$g <- factor(paste(ifelse(d$smoking == 0, "Never", "Ever"), ifelse(d$status == 1, "Case", "Control")),
                levels = c("Never Control", "Never Case", "Ever Control", "Ever Case"))
  n <- table(d$g)
  pv <- sapply(c(0, 1), function(s) wilcox.test(uLCI_rf ~ status, data = d[d$smoking == s, ])$p.value)
  ggplot(d, aes(g, uLCI_rf, fill = factor(status))) +
    geom_boxplot(outlier.shape = NA, width = 0.6, alpha = 0.8, linewidth = 0.35) +
    geom_jitter(width = 0.15, size = 0.3, alpha = 0.3, colour = "grey40") +
    annotate("text", x = c(1.5, 3.5), y = 1.04, size = TXT, family = FONT, label = sapply(pv, pfmt)) +
    scale_fill_manual(values = cc_fill, guide = "none") +
    scale_x_discrete(labels = gsub(" ", "\n", paste0(levels(d$g), " (n=", n, ")"))) +
    scale_y_continuous(limits = c(0, 1.06), breaks = seq(0, 1, 0.2)) +
    labs(title = nm, x = NULL, y = "uLCI score") + theme_ulci
}
save_fig(s4_panel("NCI-MD") + s4_panel("Colorado") + plot_annotation(tag_levels = "A"), "FigureS4", FIG_W, 3.9)

# ------------------------------------------------------------------------------
# Supplementary Figure S5. Calibration (NCI-MD out-of-fold; Colorado before and after
# cross-validated logistic recalibration)
# ------------------------------------------------------------------------------
lp <- function(p) qlogis(pmin(pmax(p, 1e-8), 1 - 1e-8))
strat_folds <- function(y, k = 10) { f <- integer(length(y)); for (cl in unique(y)) { i <- which(y == cl); f[i] <- sample(rep(seq_len(k), length.out = length(i))) }; f }
fco <- strat_folds(co$status); co$recal_cv <- NA
for (k in 1:10) {
  tr <- fco != k
  g  <- glm(s ~ l, family = binomial, data = data.frame(s = co$status[tr], l = lp(co$uLCI_rf[tr])))
  co$recal_cv[!tr] <- predict(g, newdata = data.frame(l = lp(co$uLCI_rf[!tr])), type = "response")
}
bins <- function(y, p, lab) {
  b <- cut(p, unique(quantile(p, seq(0, 1, 0.1))), include.lowest = TRUE)
  data.frame(pred = tapply(p, b, mean), obs = tapply(y, b, mean), set = lab)
}
s5a <- ggplot(bins(nci$status, m_primary$oof, "NCI-MD (out-of-fold)"), aes(pred, obs)) +
  geom_abline(linetype = "dotted", colour = "grey60") + geom_line(colour = OI[["blue"]]) + geom_point(colour = OI[["blue"]]) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(title = "NCI-MD (out-of-fold predictions)", x = "Predicted probability", y = "Observed proportion of cases") + theme_ulci
s5dat <- rbind(bins(co$status, co$uLCI_rf, "Before (locked model)"), bins(co$status, co$recal_cv, "After (cross-validated recalibration)"))
s5dat$set <- factor(s5dat$set, levels = c("Before (locked model)", "After (cross-validated recalibration)"))
s5b <- ggplot(s5dat, aes(pred, obs, colour = set)) +
  geom_abline(linetype = "dotted", colour = "grey60") + geom_line() + geom_point() +
  scale_colour_manual(values = c(OI[["vermillion"]], OI[["blue"]]), name = NULL) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(title = "Colorado", x = "Predicted probability", y = "Observed proportion of cases") + theme_ulci +
  theme(legend.position = c(0.98, 0.02), legend.justification = c(1, 0))
save_fig(s5a + s5b + plot_annotation(tag_levels = "A"), "FigureS5", FIG_W, 3.9)



# ==============================================================================
# Numbers for the text and Table 2
# ==============================================================================
cat("\n=== TABLE 2 ===\n")
row <- function(lbl, y, p) { a <- ci3(y, p); RES$table2[[lbl]] <<- c(controls = sum(y == 0), cases = sum(y == 1), auc = a[1], lo = a[2], hi = a[3])
  cat(sprintf("%-34s %3d / %3d  %s\n", lbl, sum(y == 0), sum(y == 1), f3(a))) }
for (nm in names(cohorts)) {
  d <- cohorts[[nm]]
  pov <- if (nm == "NCI-MD") m_primary$oof else d$uLCI_rf
  row(paste(nm, if (nm == "NCI-MD") "overall (out-of-fold)" else "overall (locked)"), d$status, pov)
  if (nm == "NCI-MD") row("NCI-MD overall (apparent)", d$status, d$uLCI_rf)
  for (s in c("I", "II", "III", "IV")) { a <- stage_auc[[paste(nm, s)]]
    RES$table2[[paste(nm, "Stage", s)]] <- c(controls = a[[1]], cases = a[[2]], auc = a[[3]], lo = a[[4]], hi = a[[5]])
    cat(sprintf("%-34s %3d / %3d  %s\n", paste("  Stage", s, "vs controls"), a[1], a[2], f3(a[3:5]))) }
  for (g in list(c("I", "II"), c("III", "IV"))) {
    dd <- d[d$status == 0 | d$stage_group %in% g, ]; row(paste0(nm, " Stage ", paste(g, collapse = "+")), dd$status, dd$uLCI_rf) }
  for (h in list(c(0, "Adenocarcinoma"), c(1, "Squamous cell carcinoma"))) {
    dd <- d[d$status == 0 | (!is.na(d$Histology) & d$Histology == as.numeric(h[1])), ]; row(paste(nm, h[2]), dd$status, dd$uLCI_rf) }
  for (s in c(0, 1)) { dd <- d[d$smoking == s, ]; row(paste(nm, ifelse(s == 0, "Never-smokers", "Ever-smokers")), dd$status, dd$uLCI_rf) }
  for (f in c(0, 1)) { dd <- d[!is.na(d$female) & d$female == f, ]; row(paste(nm, ifelse(f == 1, "Female", "Male")), dd$status, dd$uLCI_rf) }
}

cat("\n=== MEDIANS BY GROUP ===\n")
for (nm in names(cohorts)) { d <- cohorts[[nm]]; g <- ifelse(d$status == 0, "Control", d$stage_group)
  m <- tapply(d$uLCI_rf, factor(g, levels = c("Control", "I", "II", "III", "IV")), median); RES$medians[[nm]] <- m; print(round(m, 2)) }

cat("\n=== uLCI vs CLINICAL MODEL ===\n")
RES$clinical <- cmp
for (nm in names(cmp)) cat(sprintf("%s: uLCI %s | age+smoking %s | bootstrap %s\n", nm, f3(cmp[[nm]]$u), f3(cmp[[nm]]$c), pfmt(cmp[[nm]]$p)))

cat("\n=== OPERATING CHARACTERISTICS AT THRESHOLD", round(thr_rf, 3), "===\n")
for (nm in names(cohorts)) { d <- cohorts[[nm]]; p <- if (nm == "NCI-MD") m_primary$oof else d$uLCI_rf
  se <- mean(p[d$status == 1] >= thr_rf); sp <- mean(p[d$status == 0] < thr_rf)
  RES$opchar[[nm]] <- c(sens = se, spec = sp, lrp = se / (1 - sp), lrn = (1 - se) / sp)
  cat(sprintf("%s: sensitivity %.2f, specificity %.2f, false-positive rate %.0f%%, LR+ %.1f, LR- %.2f\n",
              nm, se, sp, 100 * (1 - sp), se / (1 - sp), (1 - se) / sp)) }

cat("\n=== DECISION CURVE: thresholds with net benefit above treat-all and treat-none ===\n")
for (nm in c("NCI-MD", "Colorado")) {
  dd <- data.frame(status = if (nm == "NCI-MD") nci$status else co$status,
                   pp     = if (nm == "NCI-MD") m_primary$oof else co$recal_cv)
  dc <- as.data.frame(suppressMessages(dca(status ~ pp, data = dd, thresholds = seq(0.05, 0.95, 0.01)))$dca)
  nb <- function(v) dc$net_benefit[dc$variable == v]
  th <- dc$threshold[dc$variable == "pp"]
  ok <- th[nb("pp") > pmax(nb("all"), 0) + 1e-9]
  RES$dca[[nm]] <- range(ok)
  cat(sprintf("%s (%s): %.2f to %.2f\n", nm, if (nm == "NCI-MD") "out-of-fold" else "recalibrated", min(ok), max(ok)))
}

cat("\n=== COHORT DESCRIPTION ===\n")
for (nm in names(cohorts)) { d <- cohorts[[nm]]
  RES$cohort[[nm]] <- c(age_mean = mean(d$age), age_sd = sd(d$age), female = sum(d$female, na.rm = TRUE), never = sum(d$smoking == 0), n = nrow(d))
  cat(sprintf("%s: age %.1f (%.1f); female %d; never %d; cases with known stage %d; deaths among cases %d\n",
              nm, mean(d$age), sd(d$age), sum(d$female, na.rm = TRUE), sum(d$smoking == 0),
              sum(d$status == 1 & d$stage_group %in% c("I", "II", "III", "IV")), sum(d$dead[d$status == 1], na.rm = TRUE))) }

# ---- export all collected results
jsonlite::write_json(RES, file.path(OUT_DIR, "ulci_revision_results.json"), auto_unbox = TRUE, digits = 6, pretty = TRUE, keep_vec_names = TRUE)
cat("\nResults written to ulci_revision_results.json\n")

# ==============================================================================
# PART 6. ADDITIONAL SUPPLEMENTARY FIGURES (S1 flow diagram, S7, S8)
# ==============================================================================
# ---- Supplementary Figure S1: participant flow ------------------------------
n_nci_raw <- if (exists("nci_raw")) nrow(nci_raw) else 949
n_co_raw  <- if (exists("co_raw"))  nrow(co_raw)  else 505
flow_boxes <- function(c0, title, sub, n_raw, excl_txt, d) {
  st <- table(factor(d$stage_group[d$status == 1], levels = c("I", "II", "III", "IV")))
  ad <- sum(d$status == 1 & d$Histology %in% 0); sq <- sum(d$status == 1 & d$Histology %in% 1)
  data.frame(
    x = c(c0, c0, c0 + 1.45, c0, c0 - 0.95, c0 + 0.95, c0 + 0.95, c0 + 0.95),
    y = c(9.3, 8.1, 7.1, 6.0, 4.6, 4.6, 3.2, 1.8),
    lab = c(paste0(title, "\n", sub),
            paste0("Records\nn = ", n_raw),
            paste0("Excluded, n = ", n_raw - nrow(d), "\n", excl_txt),
            paste0("Analytic set\nn = ", nrow(d)),
            paste0("Population controls\nn = ", sum(d$status == 0)),
            paste0("Lung cancer cases\nn = ", sum(d$status == 1)),
            paste0("Stage I: ", st[1], "   II: ", st[2], "\nIII: ", st[3], "   IV: ", st[4], "   Missing: ", sum(d$status == 1) - sum(st)),
            paste0("Adenocarcinoma: ", ad, "\nSquamous cell carcinoma: ", sq)),
    fill = "white",
    bold = c(TRUE, rep(FALSE, 7)))
}
flow_arrows <- function(c0) data.frame(
  x    = c(c0,   c0,   c0,   c0,   c0,   c0 + 0.95, c0 + 0.95),
  y    = c(8.95, 7.75, 7.1,  5.65, 5.65, 4.25,      2.85),
  xend = c(c0,   c0,   c0 + 0.6, c0 - 0.95, c0 + 0.95, c0 + 0.95, c0 + 0.95),
  yend = c(8.45, 6.35, 7.1,  4.95, 4.95, 3.6,       2.2))
fl <- rbind(flow_boxes(2.5, "NCI-MD case-control study", "Greater Baltimore, MD", n_nci_raw,
                       "(incomplete metabolomic\nor clinical data)", nci),
            flow_boxes(7.5, "Colorado Lung Cancer Cohort", "University of Colorado", n_co_raw,
                       "(missing cortisol sulfate)", co))
fa <- rbind(flow_arrows(2.5), flow_arrows(7.5))
figS1 <- ggplot() +
  geom_segment(data = fa, aes(x, y, xend = xend, yend = yend), arrow = arrow(length = unit(1.6, "mm")), linewidth = 0.35) +
  geom_label(data = fl, aes(x, y, label = lab, fill = I(fill), fontface = ifelse(bold, "bold", "plain")), size = TXT, family = FONT,
             label.padding = unit(1.6, "mm"), label.r = unit(0.6, "mm"), lineheight = 0.95) +
  annotate("text", x = 5, y = 0.75, size = TXT, family = FONT,
           label = "Colorado: four participants with an uncertain case-control field were classified after review\nof clinical records (three controls, one case) and retained.") +
  coord_cartesian(xlim = c(0.2, 9.8), ylim = c(0.5, 9.7)) + theme_void()
save_fig(figS1, "FigureS1", FIG_W, 6.2)

# ---- Supplementary Figures S7 and S8: metabolites by smoking status --------
met_panel <- function(d, m, ttl) {
  d$g <- factor(paste(ifelse(d$smoking == 0, "Never", "Ever"), ifelse(d$status == 1, "Case", "Control")),
                levels = c("Never Control", "Never Case", "Ever Control", "Ever Case"))
  d$v <- log1p(d[[m]])
  pv <- sapply(c(0, 1), function(s) wilcox.test(v ~ status, data = d[d$smoking == s, ])$p.value)
  top <- max(d$v, na.rm = TRUE)
  ggplot(d, aes(g, v, fill = factor(status))) +
    geom_boxplot(outlier.size = 0.3, width = 0.6, alpha = 0.8, linewidth = 0.3) +
    annotate("text", x = c(1.5, 3.5), y = top * 1.06, size = TXT, family = FONT, label = sapply(pv, pfmt)) +
    scale_fill_manual(values = cc_fill, guide = "none") +
    scale_x_discrete(labels = c("Never\ncontrol", "Never\ncase", "Ever\ncontrol", "Ever\ncase")) +
    labs(title = ttl, x = NULL, y = paste0(m, " (log1p)")) + theme_ulci
}
for (nm in names(cohorts)) {
  d <- cohorts[[nm]]
  g <- met_panel(d, "CR", "CR") + met_panel(d, "NANA", "NANA") + met_panel(d, "CP", "CP") + met_panel(d, "CS", "CS") +
    plot_layout(ncol = 2) + plot_annotation(tag_levels = "A", title = paste0(nm, ": urinary metabolites by smoking status and case-control group"),
                                            theme = theme(plot.title = element_text(face = "bold", size = FONT_SIZE, family = FONT)))
  save_fig(g, if (nm == "NCI-MD") "FigureS7" else "FigureS8", FIG_W, 6.8)
}

# ==============================================================================
# PART 7. TABLES AS PDF
# ==============================================================================
tbl_theme <- gridExtra::ttheme_minimal(
  base_size = FONT_SIZE, base_family = FONT, padding = unit(c(3.5, 2.2), "mm"),
  core = list(fg_params = list(hjust = 0, x = 0.03), bg_params = list(fill = NA)),
  colhead = list(fg_params = list(hjust = 0, x = 0.03, fontface = "bold"), bg_params = list(fill = NA)))
wrap <- function(x, w) vapply(as.character(x), function(s) paste(strwrap(s, w), collapse = "\n"), "")
build_table_page <- function(df, title, foot, wrap_w) {
  df[] <- lapply(df, function(col) wrap(col, wrap_w))
  names(df) <- wrap(names(df), min(22, wrap_w))
  g <- gridExtra::tableGrob(df, rows = NULL, theme = tbl_theme)
  rule <- function(y) grid::segmentsGrob(x0 = unit(0, "npc"), x1 = unit(1, "npc"), y0 = unit(y, "npc"), y1 = unit(y, "npc"), gp = grid::gpar(lwd = 0.8))
  g <- gtable::gtable_add_grob(g, list(rule(1), rule(0)), t = 1, l = 1, r = ncol(g))
  g <- gtable::gtable_add_grob(g, rule(0), t = nrow(g), l = 1, r = ncol(g))
  ttl <- grid::textGrob(paste(strwrap(title, 100), collapse = "\n"), x = 0, hjust = 0, gp = grid::gpar(fontface = "bold", fontsize = FONT_SIZE, fontfamily = FONT))
  parts <- list(ttl, g); hts <- grid::unit.c(grid::grobHeight(ttl) + unit(3, "mm"), sum(g$heights))
  if (!is.null(foot)) {
    ft <- grid::textGrob(paste(strwrap(foot, 105), collapse = "\n"), x = 0, hjust = 0, gp = grid::gpar(fontsize = FONT_SIZE, fontfamily = FONT))
    parts <- c(parts, list(ft)); hts <- grid::unit.c(hts, grid::grobHeight(ft) + unit(4, "mm"))
  }
  list(page = gridExtra::arrangeGrob(grobs = parts, ncol = 1, heights = hts),
       w = grid::convertWidth(sum(g$widths), "in", valueOnly = TRUE) + 0.6,
       h = grid::convertHeight(sum(hts), "in", valueOnly = TRUE) + 0.6)
}
save_table <- function(df, file, title, foot = NULL, wrap_w = 38) {
  name <- sub("\\.pdf$", "", file)
  TABLES[[name]] <<- list(df = df, title = title, foot = foot)
  ww <- wrap_w                                   # narrow the text wrapping until it fits MAX_W
  repeat { b <- build_table_page(df, title, foot, ww); if (b$w <= MAX_W || ww <= 12) break; ww <- ww - 3 }
  w <- min(MAX_W, max(7, b$w))
  if (b$h <= MAX_H) { save_fig(b$page, name, w, b$h); return(invisible()) }
  k <- ceiling(b$h / (MAX_H - 0.5))              # too tall: split rows over pages
  repeat {
    idx <- split(seq_len(nrow(df)), cut(seq_len(nrow(df)), k, labels = FALSE))
    pages <- lapply(seq_along(idx), function(i) build_table_page(df[idx[[i]], , drop = FALSE],
                    if (i == 1) title else paste(title, "(continued)"), if (i == length(idx)) foot else NULL, ww))
    if (all(vapply(pages, function(x) x$h, 1) <= MAX_H) || k >= nrow(df)) break
    k <- k + 1
  }
  for (i in seq_along(pages)) save_fig(pages[[i]]$page, paste0(name, "_part", i), w, pages[[i]]$h)
}
ci_s <- function(v, d = 2) sprintf(paste0("%.", d, "f (%.", d, "f-%.", d, "f)"), v[1], v[2], v[3])
pct  <- function(k, n) sprintf("%d (%.0f%%)", k, 100 * k / n)

# ---- Table 1: cases vs. controls within each cohort, with P values ----------------
pfmt <- function(p) if (is.na(p)) "" else if (p < 0.001) "<0.001" else if (p < 0.01) sprintf("%.3f", p) else sprintf("%.2f", p)
cat_test <- function(g, y) {               # chi-square, or Fisher exact if any expected count < 5
  ok <- !is.na(g) & !is.na(y); t <- table(y[ok], g[ok])
  e <- suppressWarnings(chisq.test(t, correct = FALSE))$expected
  if (any(e < 5)) fisher.test(t)$p.value else chisq.test(t, correct = FALSE)$p.value
}
npct <- function(k, n) sprintf("%d (%.0f)", k, 100 * k / n)
table1_build <- function(cohorts) {
  rows <- list(); add <- function(...) rows[[length(rows) + 1]] <<- c(...)
  blocks <- lapply(cohorts, function(d) list(c0 = d[d$status == 0, ], c1 = d[d$status == 1, ], d = d))
  col <- function(f) unlist(lapply(blocks, function(b) c(f(b$c0, "ctrl"), f(b$c1, "case"), "")))
  setp <- function(v, ps) { v[c(3, 6)] <- ps; v }
  # age
  v <- col(function(x, k) sprintf("%.1f (%.1f)", mean(x$age), sd(x$age)))
  add("Age, years, mean (SD)", setp(v, sapply(blocks, function(b) pfmt(wilcox.test(age ~ status, b$d)$p.value))), "var")
  # categorical blocks
  catblock <- function(title, var, levels, labels) {
    v <- rep("", 6); v <- setp(v, sapply(blocks, function(b) pfmt(cat_test(b$d[[var]], b$d$status))))
    add(title, v, "group")
    for (i in seq_along(levels)) add(labels[i], col(function(x, k) { ok <- !is.na(x[[var]]); npct(sum(x[[var]][ok] == levels[i]), sum(ok)) }), "level")
  }
  catblock("Sex, n (%)", "female", c(0, 1), c("Male", "Female"))
  catblock("Race, n (%)", "race_bin", c(1, 0), c("African American", "European American or other"))
  catblock("Smoking status, n (%)", "smoking", c(0, 1), c("Never", "Ever (former or current)"))
  caseonly <- function(f) unlist(lapply(blocks, function(b) c("", f(b$c1), "")))
  add("Stage, n (%)", rep("", 6), "group")
  for (s in c("I", "II", "III", "IV")) add(s, caseonly(function(x) { ok <- x$stage_group %in% c("I", "II", "III", "IV"); npct(sum(x$stage_group[ok] == s), sum(ok)) }), "level")
  add("Histology, n (%)", rep("", 6), "group")
  for (h in list(c(0, "Adenocarcinoma"), c(1, "Squamous cell carcinoma")))
    add(h[2], caseonly(function(x) { ok <- !is.na(x$Histology); npct(sum(x$Histology[ok] == as.numeric(h[1])), sum(ok)) }), "level")
  add("Follow-up of cases", rep("", 6), "group")
  add("Median follow-up, months (reverse Kaplan–Meier)", caseonly(function(x) {
    r <- survival::survfit(survival::Surv(surv_months, 1 - dead) ~ 1, data = x); sprintf("%.0f", summary(r)$table[["median"]]) }), "level")
  add("Deaths, n (%)", caseonly(function(x) npct(sum(x$dead == 1), nrow(x))), "level")
  out <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(out) <- c("Characteristic", "NCI-MD controls", "NCI-MD cases", "NCI-MD P", "Colorado controls", "Colorado cases", "Colorado P", "type")
  out
}
# ---- Table 2 sensitivity and specificity at the locked threshold (exact binomial 95% CI)
cpci <- function(k, n) { ci <- binom.test(k, n)$conf.int; sprintf("%.2f (%.2f–%.2f)", k / n, ci[1], ci[2]) }
t1x <- table1_build(list(`NCI-MD` = nci, Colorado = co))
sup <- c("Sex, n (%)" = "a", "Race, n (%)" = "b", "Stage, n (%)" = "c")
t1x$Characteristic <- ifelse(t1x$type == "level", paste0("   ", t1x$Characteristic),
                             ifelse(t1x$Characteristic %in% names(sup), paste0(t1x$Characteristic, " (", sup[t1x$Characteristic], ")"), t1x$Characteristic))
t1 <- t1x[, 1:7]
names(t1) <- c("Characteristic", "NCI-MD controls (n = 470)", "NCI-MD cases (n = 375)", "NCI-MD P",
               "Colorado controls (n = 211)", "Colorado cases (n = 277)", "Colorado P")
RES$table1 <- t1
save_table(t1, "Table1.pdf", "Table 1. Characteristics of cases and controls in the development and validation cohorts",
           paste("P values compare cases with controls within each cohort (Wilcoxon rank-sum test for age; chi-square test for categorical variables, or Fisher exact test when any expected count was below 5).",
                 "(a) Sex was not recorded for one Colorado control; percentages are among participants with known sex.",
                 "(b) Race was self-reported and is not a predictor in uLCI. In Colorado, 24 participants of other or unknown race are included in the second row.",
                 "(c) Stage was not available for 11 NCI-MD and 9 Colorado cases; percentages are among cases with known stage.",
                 "Median follow-up by the reverse Kaplan-Meier method; deaths ascertained through the National Death Index."), wrap_w = 30)

# ---- Table 2 ------------------------------------------------------------------
t2r <- function(k) { v <- RES$table2[[k]]; c(sprintf("%d / %d", v[[1]], v[[2]]), ci_s(unname(v[3:5]))) }
t2keys <- list("NCI-MD (development)" = NULL,
  "Overall, apparent" = "NCI-MD overall (apparent)", "Overall, out-of-fold" = "NCI-MD overall (out-of-fold)",
  "Stage I vs. all controls" = "NCI-MD Stage I", "Stage II vs. all controls" = "NCI-MD Stage II",
  "Stage III vs. all controls" = "NCI-MD Stage III", "Stage IV vs. all controls" = "NCI-MD Stage IV",
  "Stage I-II vs. all controls" = "NCI-MD Stage I+II", "Stage III-IV vs. all controls" = "NCI-MD Stage III+IV",
  "Adenocarcinoma" = "NCI-MD Adenocarcinoma", "Squamous cell carcinoma" = "NCI-MD Squamous cell carcinoma",
  "Never-smokers" = "NCI-MD Never-smokers", "Ever-smokers" = "NCI-MD Ever-smokers",
  "Colorado (locked external validation)" = NULL, "Overall " = "Colorado overall (locked)",
  "Stage I vs. all controls " = "Colorado Stage I", "Stage II vs. all controls " = "Colorado Stage II",
  "Stage III vs. all controls " = "Colorado Stage III", "Stage IV vs. all controls " = "Colorado Stage IV",
  "Stage I-II vs. all controls " = "Colorado Stage I+II", "Stage III-IV vs. all controls " = "Colorado Stage III+IV",
  "Adenocarcinoma " = "Colorado Adenocarcinoma", "Squamous cell carcinoma " = "Colorado Squamous cell carcinoma",
  "Never-smokers " = "Colorado Never-smokers", "Ever-smokers " = "Colorado Ever-smokers")
t2 <- do.call(rbind, lapply(names(t2keys), function(l) {
  k <- t2keys[[l]]
  if (is.null(k)) data.frame(a = toupper(l), b = "", c = "") else { v <- t2r(k); data.frame(a = paste0("   ", trimws(l)), b = v[1], c = v[2]) }
}))
# sensitivity at the locked threshold (exact binomial 95% CI); NCI-MD uses out-of-fold predictions
sens_of <- function(k) {
  if (is.null(k) || k == "NCI-MD overall (apparent)") return("")
  coh <- if (startsWith(k, "NCI-MD")) "NCI-MD" else "Colorado"
  d <- if (coh == "NCI-MD") nci else co
  p <- if (coh == "NCI-MD") m_primary$oof else d$uLCI_rf
  sub <- sub("^(NCI-MD|Colorado) ", "", k)
  sel <- d$status == 1 & switch(sub,
    "overall (out-of-fold)" = TRUE, "overall (locked)" = TRUE,
    "Stage I" = d$stage_group %in% "I", "Stage II" = d$stage_group %in% "II", "Stage III" = d$stage_group %in% "III",
    "Stage IV" = d$stage_group %in% "IV", "Stage I+II" = d$stage_group %in% c("I", "II"), "Stage III+IV" = d$stage_group %in% c("III", "IV"),
    "Adenocarcinoma" = d$Histology %in% 0, "Squamous cell carcinoma" = d$Histology %in% 1,
    "Never-smokers" = d$smoking == 0, "Ever-smokers" = d$smoking == 1)
  cpci(sum(p[sel] >= thr_rf), sum(sel))
}
t2$d <- vapply(names(t2keys), function(l) sens_of(t2keys[[l]]), "")
spec_of <- function(d, p, sel) cpci(sum(p[d$status == 0 & sel] < thr_rf), sum(d$status == 0 & sel))
RES$table2_spec <- list(
  `NCI-MD` = c(all = spec_of(nci, m_primary$oof, TRUE), never = spec_of(nci, m_primary$oof, nci$smoking == 0), ever = spec_of(nci, m_primary$oof, nci$smoking == 1)),
  Colorado = c(all = spec_of(co, co$uLCI_rf, TRUE), never = spec_of(co, co$uLCI_rf, co$smoking == 0), ever = spec_of(co, co$uLCI_rf, co$smoking == 1)))
RES$table2_sens <- setNames(t2$d, names(t2keys))
names(t2) <- c("Cohort and subgroup", "Controls / cases, n", "AUC (95% CI)", "Sensitivity (95% CI)")
save_table(t2, "Table2.pdf", "Table 2. Discrimination and sensitivity of the locked uLCI by stage and subgroup in the development and validation cohorts",
           paste0("CIs from 2,000 bootstrap resamples. Stage-specific rows compare cases of that stage with all controls. Subgroup and overall AUCs are based on different case and control compositions and are not directly comparable. Race-stratified estimates are in Supplementary Table S9.", sprintf(" Sensitivity at the locked threshold (%.2f; Youden J on NCI-MD out-of-fold predictions) with exact binomial 95%% CIs; NCI-MD values use out-of-fold predictions. Specificity: NCI-MD %s, Colorado %s; never-smokers %s and %s; ever-smokers %s and %s.", thr_rf, RES$table2_spec[["NCI-MD"]][["all"]], RES$table2_spec$Colorado[["all"]], RES$table2_spec[["NCI-MD"]][["never"]], RES$table2_spec$Colorado[["never"]], RES$table2_spec[["NCI-MD"]][["ever"]], RES$table2_spec$Colorado[["ever"]])))

# ---- Supplementary Table S2: locked coefficients ------------------------------
cfv <- RES$model$coef
sgn <- function(v) sprintf("%+.2f", v)
s2 <- data.frame(Feature = c("Intercept", "CR", "NANA", "CP", "CS", "Age", "Smoking status (ever = 1)"),
                 Coefficient = sgn(cfv[c("(Intercept)", "CR", "NANA", "CP", "CS", "age", "smoke")]),
                 Interpretation = c("Reflects NCI-MD case fraction", "Higher CR, higher uLCI", "Higher NANA, higher uLCI", "Higher CP, higher uLCI",
                                    "Near zero; retained as part of the prespecified panel", "Contribution not reproduced in Colorado", "Improves discrimination in Colorado"))
save_table(s2, "TableS2.pdf", "Supplementary Table S2. Locked race-free uLCI Lasso coefficients on standardized features",
           sprintf("Prediction = logistic(intercept + sum of coefficient x standardized feature). Features are log1p metabolite values, age, and smoking status standardized to NCI-MD means and SDs. Lambda = %.5f; Youden threshold (out-of-fold) = %.2f.",
                   RES$model$lambda, RES$model$threshold))

# ---- Supplementary Table S4: benchmark ---------------------------------------
bm <- RES$benchmark
s3 <- data.frame(Classifier = c("Lasso logistic regression (uLCI)", "k-nearest neighbors", "Support vector machine (RBF)", "Random forest (500 trees)", "Naive Bayes")[match(bm$method, c("Lasso", "kNN", "SVM", "RF", "NB"))],
                 `NCI-MD nested CV AUC, mean (SD)` = sprintf("%.2f (%.2f)", bm$mean, bm$sd),
                 `Colorado AUC` = sprintf("%.2f", bm$colorado), check.names = FALSE)
save_table(s3, "TableS4.pdf", "Supplementary Table S4. Benchmark classifier comparison under nested cross-validation",
           sprintf("Outer 10-fold cross-validation repeated %d times with identical folds for all methods; hyperparameters tuned by inner 5-fold cross-validation. Each method was then tuned on all NCI-MD data and applied to Colorado.", OUTER_REPEATS))

# ---- Supplementary Table S12: per-metabolite Cox ------------------------------
hr_s <- function(v) sprintf("%.2f (%.2f-%.2f); P = %s", v[["hr"]], v[["lo"]], v[["hi"]], formatC(v[["p"]], format = "g", digits = 2))
s4 <- data.frame(Metabolite = c("CR", "NANA", "CP", "CS"),
                 `NCI-MD HR per SD (95% CI)` = sapply(c("CR", "NANA", "CP", "CS"), function(m) hr_s(RES$met_hr[[paste("NCI-MD", m)]])),
                 `Colorado HR per SD (95% CI)` = sapply(c("CR", "NANA", "CP", "CS"), function(m) hr_s(RES$met_hr[[paste("Colorado", m)]])), check.names = FALSE)
save_table(s4, "TableS12.pdf", "Supplementary Table S12. Cox proportional-hazards analysis for individual urinary metabolites, adjusted for stage",
           sprintf("Per 1-SD increase in log1p metabolite, adjusted for stage (I-IV), age, sex, and smoking status. NCI-MD: %d cases, %d deaths. Colorado: %d cases, %d deaths. All-cause mortality (National Death Index).",
                   RES$met_hr[["NCI-MD CR"]][["n"]], RES$met_hr[["NCI-MD CR"]][["deaths"]], RES$met_hr[["Colorado CR"]][["n"]], RES$met_hr[["Colorado CR"]][["deaths"]]))

# ---- Supplementary Table S6: alternative models ------------------------------
s9 <- RES$alt; names(s9) <- c("Model", "NCI-MD out-of-fold AUC (95% CI)", "Colorado AUC (95% CI)", "DeLong P vs. primary (Colorado)", "Predictors retained")
s9 <- s9[, c(1, 5, 2, 3, 4)]
save_table(s9, "TableS6.pdf", "Supplementary Table S6. Alternative models refit in NCI-MD and applied unchanged to Colorado",
           sprintf("Same Lasso procedure and folds as the primary uLCI. Reweighting Colorado to the NCI-MD case fraction gave AUC %.2f (unchanged).", RES$reweighted_auc), wrap_w = 30)

# ---- Supplementary Table S11: calibration ------------------------------------
cal_s <- function(c, k) sprintf("%.2f (%.2f to %.2f)", c$est[[k]], c$lo[[k]], c$hi[[k]])
s10 <- do.call(rbind, lapply(names(RES$calibration), function(l) { c <- RES$calibration[[l]]
  data.frame(Predictions = l, `Calibration intercept (95% CI)` = cal_s(c, "intercept"), `Calibration slope (95% CI)` = cal_s(c, "slope"),
             `Brier score` = sprintf("%.3f", c$est[["brier"]]), `Hosmer-Lemeshow P` = formatC(c$hl_p, format = "g", digits = 2), check.names = FALSE) }))
save_table(s10, "TableS11.pdf", "Supplementary Table S11. Calibration before and after recalibration",
           "Logistic recalibration (intercept and slope on the logit) has the same form as Platt scaling of the linear predictor. In-sample recalibration gives intercept 0 and slope 1 by construction; the 10-fold cross-validated estimates show expected performance in new data.")

# ---- Supplementary Table S5: optimism ---------------------------------------
o <- RES$optimism
s11 <- data.frame(Metric = c("AUC", "Calibration slope"),
                  Apparent = sprintf("%.2f", c(o$apparent[["AUC"]], o$apparent[["slope"]])),
                  Optimism = sprintf("%.4f", c(o$optimism[[1]], o$optimism[["slope"]])),
                  `Optimism-corrected` = sprintf("%.2f", c(o$apparent[["AUC"]] - o$optimism[[1]], o$apparent[["slope"]] - o$optimism[["slope"]])), check.names = FALSE)
save_table(s11, "TableS5.pdf", "Supplementary Table S5. Optimism-corrected development performance",
           sprintf("Values were rounded after calculation, so the optimism-corrected value may differ by 0.01 from the apparent value minus the optimism. Harrell bootstrap, %d replicates; each replicate repeated the complete Lasso procedure including penalty selection.", o$B))

# ---- Supplementary Table S3: NRI / IDI --------------------------------------
nri_s <- function(m, r) sprintf("%.2f (%.2f-%.2f)", m[r, "Estimate"], m[r, "Lower"], m[r, "Upper"])
s12 <- do.call(rbind, lapply(c("NCI-MD", "Colorado"), function(c) data.frame(Cohort = c,
  `NRI (95% CI)` = nri_s(RES$nri[[c]], "NRI"), `NRI, cases` = nri_s(RES$nri[[c]], "NRI+"), `NRI, controls` = nri_s(RES$nri[[c]], "NRI-"),
  `IDI (95% CI)` = ci_s(RES$idi[[c]], 2), check.names = FALSE)))
save_table(s12, "TableS3.pdf", "Supplementary Table S3. Net reclassification and integrated discrimination improvement over age and smoking status",
           "Category-free NRI and IDI of uLCI versus a logistic model of age and smoking status fit in NCI-MD and applied unchanged to Colorado; bootstrap 95% CIs.")

# ---- Supplementary Table S9: race strata ------------------------------------
s13 <- do.call(rbind, lapply(names(RES$race_strata), function(k) { v <- RES$race_strata[[k]]
  data.frame(`Cohort, subgroup` = k, `Controls / cases` = sprintf("%d / %d", v[[2]], v[[1]]), `AUC (95% CI)` = ci_s(unname(v[3:5])), check.names = FALSE) }))
save_table(s13, "TableS9.pdf", "Supplementary Table S9. Race-stratified discrimination (descriptive)",
           "Race is not a predictor in uLCI. Estimates are descriptive; the Colorado African American subgroup is too small for inference.")

# ---- Supplementary Table S8: univariate AUC ---------------------------------
s14 <- do.call(rbind, lapply(names(RES$univariate), function(k) { v <- RES$univariate[[k]]
  data.frame(`Cohort, stratum` = k, CR = sprintf("%.2f", v[["CR"]]), NANA = sprintf("%.2f", v[["NANA"]]),
             CP = sprintf("%.2f", v[["CP"]]), CS = sprintf("%.2f", v[["CS"]]), check.names = FALSE) }))
save_table(s14, "TableS8.pdf", "Supplementary Table S8. Univariate discrimination of each metabolite by smoking stratum",
           "AUC of each creatinine-normalized metabolite alone for cases versus controls within each smoking stratum.")

# ---- Supplementary Table S7: original model with race -----------------------
if (exists("coefs") && "uLCI" %in% names(co)) {
  oc <- as.matrix(coefs)[, 1]
  map <- c("(Intercept)" = "Intercept", CR_z = "CR", NANA_z = "NANA", CP_z = "CP", CS_z = "CS", age_z = "Age", race_z = "Race (African American = 1)", smoke_z = "Smoking status")
  s16 <- data.frame(Item = map[names(oc)], `Original model (with race)` = sprintf("%+.2f", oc),
                    `Revised uLCI (race-free)` = c(sgn(cfv[["(Intercept)"]]), sgn(cfv[["CR"]]), sgn(cfv[["NANA"]]), sgn(cfv[["CP"]]), sgn(cfv[["CS"]]),
                                                   sgn(cfv[["age"]]), "Not included", sgn(cfv[["smoke"]]))[match(names(oc), names(map))], check.names = FALSE)
  s16 <- rbind(s16, data.frame(Item = c("NCI-MD apparent AUC", "Colorado AUC"), `Original model (with race)` = sprintf("%.2f", c(RES$orig_vs_rf$`NCI-MD`[["orig"]], RES$orig_vs_rf$Colorado[["orig"]])),
               `Revised uLCI (race-free)` = sprintf("%.2f (DeLong P = %.3f)", c(RES$orig_vs_rf$`NCI-MD`[["rf"]], RES$orig_vs_rf$Colorado[["rf"]]), c(RES$orig_vs_rf$`NCI-MD`[["p"]], RES$orig_vs_rf$Colorado[["p"]])), check.names = FALSE))
  save_table(s16, "TableS7.pdf", "Supplementary Table S7. Originally submitted model including race (for comparison only)",
             "Original-model coefficients regenerated with the original code (20-value penalty grid, cross-validated AUC, seed 42).")
} else cat("Supplementary Table S7 skipped: original model not available.\n")

# ---- Supplementary Table S10: sex-stratified and stage IV-excluded discrimination (descriptive)
extra_row <- function(lbl, d) { a <- ci3(d$status, d$uLCI_rf); RES$extra[[lbl]] <<- c(controls = sum(d$status == 0), cases = sum(d$status == 1), auc = a[1], lo = a[2], hi = a[3])
  data.frame(`Cohort, subgroup` = lbl, `Controls / cases` = sprintf("%d / %d", sum(d$status == 0), sum(d$status == 1)), `AUC (95% CI)` = ci_s(a), check.names = FALSE) }
s17 <- do.call(rbind, lapply(names(cohorts), function(nm) { d <- cohorts[[nm]]; rbind(
  extra_row(paste(nm, "women"), d[d$female %in% 1, ]),
  extra_row(paste(nm, "men"), d[d$female %in% 0, ]),
  extra_row(paste(nm, "excluding stage IV cases"), d[!(d$stage_group %in% "IV"), ])) }))
save_table(s17, "TableS10.pdf", "Supplementary Table S10. Discrimination by sex and after excluding stage IV cases (descriptive)",
           "Sex is not a predictor in uLCI. Excluding stage IV removes cases of known stage IV; all controls are retained. 95% CIs from 2,000 bootstrap resamples.")

# ---- Supplementary Table S14: seven-day analyte stability ---------------------
# Laboratory stability experiment (not derived from the cohort files): percent deviation of the
# mean day-7 concentration from the mean day-0 concentration, n = 150 urine aliquots per condition.
stab <- data.frame(
  Analyte = c("CR", "NANA", "CP", "CS"),
  rt_pct  = c(3.2, 8.4, 4.7, -11.9),     # room temperature, day 7
  c4_pct  = c(2.9, 4.6, 4.0, -8.5))      # 4 degrees C, day 7
RES$stability <- stab
fmt_pct <- function(v) ifelse(v > 0, sprintf("+%.1f", v), sprintf("\u2212%.1f", abs(v)))
s14 <- setNames(data.frame(stab$Analyte, fmt_pct(stab$rt_pct), fmt_pct(stab$c4_pct)),
                c("Analyte", "Room temperature, day 7, % deviation from day 0", "4\u00b0C, day 7, % deviation from day 0"))
stopifnot(all(abs(c(stab$rt_pct, stab$c4_pct)) <= 15))   # all within the +/-15% acceptance limit
save_table(s14, "TableS14.pdf", "Supplementary Table S14. Seven-day analyte stability",
           paste("Urine aliquots (n = 150 per condition) were stored for 7 days at room temperature or at 4\u00b0C and compared with aliquots analyzed on day 0.",
                 "Percent deviation = (mean day-7 concentration \u2212 mean day-0 concentration) / mean day-0 concentration \u00d7 100.",
                 "All four analytes were stable for 7 days under both conditions, with every value within the \u00b115% acceptance limit; deviations were smaller at 4\u00b0C for every analyte."))

# ==============================================================================
# REVIEWER ANALYSES SUMMARY: every reviewer request, the analysis, and the result
# ==============================================================================
f3c <- function(v) sprintf("%.2f (%.2f-%.2f)", v[[1]], v[[2]], v[[3]])
t2v <- function(k) { v <- RES$table2[[k]]; f3c(unname(v[3:5])) }
altv <- function(m) { r <- RES$alt[RES$alt$model == m, ]; sprintf("NCI-MD %s; Colorado %s; P vs. primary %s", sub(" .*", "", r$NCI_MD_oof_AUC), sub(" .*", "", r$Colorado_AUC), r$DeLong_P_vs_primary_CO) }
hrv <- function(o) sprintf("%.2f (%.2f-%.2f)", o[["hr"]], o[["lo"]], o[["hi"]])
pv  <- function(x) if (x < 0.001) "<0.001" else sprintf("%.3f", x)
calv <- function(l, k) { c <- RES$calibration[[l]]; sprintf("%.2f (%.2f to %.2f)", c$est[[k]], c$lo[[k]], c$hi[[k]]) }
S <- RES$survival; O <- RES$optimism
rv <- data.frame(check.names = FALSE,
  Comment = c("Editor 1; R2.3", "Editor 1; R2.2", "R3.M2a", "R3.M2b", "R3.M2c", "R2.5; R3.M3", "R2.6; R3.M9",
              "R2.6", "R1.2", "R2.4", "R2.7", "R2.7", "R2.7", "R3.M6", "R3.M6", "R3.M7", "R3.M8", "R3.m3",
              "R3.m7", "R3.m8", "R3.m12", "R1.4", "Anticipated", "Anticipated"),
  Analysis = c("Race-free uLCI refit, locked, applied to Colorado", "Optimism correction (bootstrap of full Lasso procedure)",
               "Four metabolites only", "Original model vs. race-free model (Colorado)", "Colorado reweighted to NCI-MD case fraction",
               "Model without CS", "Model without smoking status", "Model without age", "AUC by histology (vs. all controls)",
               "uLCI trend across stage (Jonckheere-Terpstra)", "Cox, stage I-II, high vs. low tertile (stage + sex adjusted)",
               "Cox, stage I only, high vs. low tertile (sex adjusted)", "Cox, stage I-II, further adjusted for age and smoking",
               "Calibration of locked model in Colorado", "Recalibration, 10-fold cross-validated (Colorado)",
               "Deaths per tertile (low/medium/high), stage I-II", "Benchmark classifiers, nested CV (mean AUC)",
               "Sensitivity / specificity at Youden threshold", "Never- vs. ever-smoker AUC", "CP hazard ratio per SD (stage adjusted)",
               "NRI / IDI vs. age + smoking model", "Race-stratified AUC (descriptive)", "Sex-stratified AUC (descriptive)",
               "AUC excluding stage IV cases"),
  Result = c(
    sprintf("NCI-MD apparent %s; out-of-fold %s; Colorado %s", t2v("NCI-MD overall (apparent)"), t2v("NCI-MD overall (out-of-fold)"), t2v("Colorado overall (locked)")),
    sprintf("Optimism %.4f; corrected AUC %.2f; corrected slope %.2f", O$optimism[[1]], O$apparent[["AUC"]] - O$optimism[[1]], O$apparent[["slope"]] - O$optimism[["slope"]]),
    altv("Metabolites only (CR, NANA, CP, CS)"),
    sprintf("%.2f vs. %.2f; DeLong P = %s", RES$orig_vs_rf$Colorado[["orig"]], RES$orig_vs_rf$Colorado[["rf"]], pv(RES$orig_vs_rf$Colorado[["p"]])),
    sprintf("AUC %.2f (unchanged)", RES$reweighted_auc),
    altv("Without CS (CR, NANA, CP + age, smoking)"), altv("Metabolites + age (no smoking)"), altv("Metabolites + smoking"),
    sprintf("NCI-MD adeno %s, squamous %s; Colorado adeno %s, squamous %s", t2v("NCI-MD Adenocarcinoma"), t2v("NCI-MD Squamous cell carcinoma"),
            t2v("Colorado Adenocarcinoma"), t2v("Colorado Squamous cell carcinoma")),
    sprintf("NCI-MD P = %s; Colorado P = %s", pv(RES$jt$`NCI-MD`$p), pv(RES$jt$Colorado$p)),
    sprintf("NCI-MD HR %s; Colorado HR %s", hrv(S[["NCI-MD III"]]$hr_high), hrv(S[["Colorado III"]]$hr_high)),
    sprintf("NCI-MD HR %s; Colorado HR %s", hrv(S[["NCI-MD I"]]$hr_high), hrv(S[["Colorado I"]]$hr_high)),
    sprintf("NCI-MD HR %s; Colorado HR %s; PH test P = %.2f and %.2f", hrv(S[["NCI-MD III"]]$hr_high_full), hrv(S[["Colorado III"]]$hr_high_full),
            S[["NCI-MD III"]]$ph_p, S[["Colorado III"]]$ph_p),
    sprintf("Intercept %s; slope %s", calv("Colorado (locked, before)", "intercept"), calv("Colorado (locked, before)", "slope")),
    sprintf("Intercept %s; slope %s; HL P = %s", calv("Colorado recalibrated (10-fold CV)", "intercept"), calv("Colorado recalibrated (10-fold CV)", "slope"),
            pv(RES$calibration[["Colorado recalibrated (10-fold CV)"]]$hl_p)),
    sprintf("NCI-MD %s; Colorado %s", paste(S[["NCI-MD III"]]$deaths_tert, collapse = "/"), paste(S[["Colorado III"]]$deaths_tert, collapse = "/")),
    paste(sprintf("%s %.2f (Colorado %.2f)", RES$benchmark$method, RES$benchmark$mean, RES$benchmark$colorado), collapse = "; "),
    sprintf("NCI-MD %.2f / %.2f; Colorado %.2f / %.2f", RES$opchar$`NCI-MD`[["sens"]], RES$opchar$`NCI-MD`[["spec"]], RES$opchar$Colorado[["sens"]], RES$opchar$Colorado[["spec"]]),
    sprintf("NCI-MD %.2f vs. %.2f (P = %s); Colorado %.2f vs. %.2f (P = %s)", RES$smoking_diff$`NCI-MD`[["never"]], RES$smoking_diff$`NCI-MD`[["ever"]], pv(RES$smoking_diff$`NCI-MD`[["p"]]),
            RES$smoking_diff$Colorado[["never"]], RES$smoking_diff$Colorado[["ever"]], pv(RES$smoking_diff$Colorado[["p"]])),
    sprintf("NCI-MD %s (P = %s); Colorado %s (P = %s)", hrv(RES$met_hr[["NCI-MD CP"]]), pv(RES$met_hr[["NCI-MD CP"]][["p"]]), hrv(RES$met_hr[["Colorado CP"]]), pv(RES$met_hr[["Colorado CP"]][["p"]])),
    sprintf("NRI %.2f and %.2f; IDI %.2f and %.2f (NCI-MD; Colorado)", RES$nri$`NCI-MD`["NRI", "Estimate"], RES$nri$Colorado["NRI", "Estimate"], RES$idi$`NCI-MD`[["est"]], RES$idi$Colorado[["est"]]),
    paste(sprintf("%s %.2f", names(RES$race_strata), sapply(RES$race_strata, function(v) v[[3]])), collapse = "; "),
    paste(sprintf("%s %.2f", names(RES$extra)[grepl("women|men", names(RES$extra))], sapply(RES$extra[grepl("women|men", names(RES$extra))], function(v) v[[3]])), collapse = "; "),
    paste(sprintf("%s %s", sub(" excluding stage IV cases", "", names(RES$extra)[grepl("stage IV", names(RES$extra))]),
                  sapply(RES$extra[grepl("stage IV", names(RES$extra))], function(v) f3c(unname(v[3:5])))), collapse = "; ")),
  Output = c("Table 2; Suppl. Tables S2, S7", "Suppl. Table S5", "Suppl. Table S6", "Suppl. Tables S6, S7", "Suppl. Table S6 footnote",
             "Suppl. Table S6", "Suppl. Table S6", "Suppl. Table S6", "Table 2", "Figure 1", "Figure 3", "Text", "Text",
             "Suppl. Table S11", "Suppl. Table S11; Fig. S5", "Figure 3 (risk table, legend)", "Suppl. Table S4", "Text",
             "Suppl. Fig. S4", "Suppl. Table S12", "Suppl. Table S3", "Suppl. Table S9", "Suppl. Table S10", "Suppl. Table S10"))
save_table(rv, "Reviewer_Analyses_Summary.pdf", "Reviewer analyses summary: each request, the analysis performed, and the result (for checking; not for submission)",
           "R, reviewer; M, major comment; m, minor comment. All numbers are read from the same results used for the manuscript, Supplementary Data, and response letter.", wrap_w = 60)

# ==============================================================================
# EDITABLE WORD FILE WITH ALL TABLES (Arial, FONT_SIZE pt)
# ==============================================================================
flextable::set_flextable_defaults(font.family = FONT, font.size = FONT_SIZE, padding = 2)
fp_b <- officer::fp_text(font.family = FONT, font.size = FONT_SIZE, bold = TRUE)
fp_n <- officer::fp_text(font.family = FONT, font.size = FONT_SIZE)
doc <- officer::read_docx()
tab_key <- function(n) { if (grepl("^Table[0-9]", n)) as.numeric(sub("^Table([0-9]+).*", "\\1", n))
                          else if (grepl("^TableS", n)) 100 + as.numeric(sub("^TableS([0-9]+).*", "\\1", n)) else 1000 }
for (nm in names(TABLES)[order(vapply(names(TABLES), tab_key, 1))]) {
  t <- TABLES[[nm]]
  ft <- flextable::flextable(as.data.frame(t$df, check.names = FALSE))
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::font(ft, fontname = FONT, part = "all")
  ft <- flextable::fontsize(ft, size = FONT_SIZE, part = "all")
  ft <- flextable::autofit(ft)
  ft <- flextable::fit_to_width(ft, max_width = 6.5)
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(t$title, fp_b)))
  doc <- flextable::body_add_flextable(doc, ft)
  if (!is.null(t$foot)) doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(t$foot, fp_n)))
  doc <- officer::body_add_break(doc)
}
print(doc, target = file.path(OUT_DIR, "Tables_editable.docx"))

jsonlite::write_json(RES, file.path(OUT_DIR, "ulci_revision_results.json"), auto_unbox = TRUE, digits = 6, pretty = TRUE, keep_vec_names = TRUE)
cat("\nFigures and tables saved to:", normalizePath(OUT_DIR), "\n")
print(list.files(OUT_DIR, pattern = "\\.(pdf|svg|tif|docx|json)$"))

writeLines(capture.output(sessionInfo()), file.path(OUT_DIR, "sessionInfo.txt"))
cat("\nAll analyses finished.\n")
