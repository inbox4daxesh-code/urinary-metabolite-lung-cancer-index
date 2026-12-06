# uLCI: an interpretable urinary metabolite index for lung cancer detection

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24899338.svg)](https://doi.org/10.5281/zenodo.24899338)

R code for:

> Khan MA, Pine SR, Gonzalez FJ, Wang XW, Harris CC, Patel DP. An interpretable urinary metabolite index (uLCI) for noninvasive lung cancer detection: development and independent external validation. *Cancer Research Communications* (manuscript CRC-26-0675).

One script, `uLCI_analysis.R`, regenerates every number, figure, and data-derived table in the article from the two cohort data files.

## The model

uLCI is an L1-penalized (Lasso) logistic regression of four prespecified urinary metabolites and two clinical variables:

| Predictor | Description |
|---|---|
| CR | creatine riboside |
| NANA | N-acetylneuraminic acid |
| CP | 27-nor-5β-cholestane-3α,7α,12α,24R,25S-pentol |
| CS | cortisol sulfate |
| Age | years |
| Smoking status | ever (former or current) vs. never |

Race is not a predictor. Metabolites were quantified by targeted LC-MS/MS with stable isotope-labeled internal standards, normalized to urinary creatinine, and log1p-transformed. All features were standardized to the development-cohort means and SDs. The model was fit in the NCI-Maryland case-control study (NCI-MD; 470 controls, 375 cases), locked, and applied without refitting to the Colorado Lung Cancer Cohort (211 controls, 277 cases).

| Term (standardized feature) | Locked coefficient |
|---|---|
| Intercept | −0.23 |
| CR | +1.14 |
| NANA | +1.26 |
| CP | +0.94 |
| CS | −0.02 |
| Age | −0.21 |
| Smoking status | +0.28 |

Penalty λ = 0.00497, selected by 10-times-repeated 10-fold cross-validation on binomial deviance with fixed stratified folds. Classification threshold 0.45 (Youden J on out-of-fold predictions).

| Discrimination | AUC (95% CI) |
|---|---|
| NCI-MD, apparent | 0.90 (0.87–0.92) |
| NCI-MD, out-of-fold | 0.89 (0.87–0.91) |
| NCI-MD, optimism-corrected (1,000 bootstrap replicates) | 0.89 |
| Colorado, locked external validation | 0.74 (0.69–0.78) |

Both cohorts are case-control samples. The score has not been evaluated in a screening population, and its absolute probabilities require recalibration before use in a new setting.

## Requirements

R ≥ 4.3 and RStudio (the script opens a file dialog to select the input files). Missing CRAN packages are installed automatically on first run: readxl, dplyr, tidyr, rstudioapi, glmnet, pROC, ResourceSelection, nricens, clinfun, survival, caret, randomForest, kernlab, naivebayes, ggplot2, patchwork, dcurves, scales, jsonlite, gridExtra, svglite, flextable, officer, and ragg. The R session of each run is saved in `output/sessionInfo.txt`.

## Running the analysis

1. Open `uLCI_analysis.R` in RStudio and set the working directory to the folder that contains it (Session > Set Working Directory > To Source File Location).
2. Click **Source**. Two file dialogs open: select the NCI-MD file first, then the Colorado file. The script checks that the files were not swapped.
3. Results are written to `output/`. Run time is about 20 minutes on a laptop.

All random steps use fixed seeds and fixed fold assignments, so a run on the same data reproduces the published results exactly. Setting `QUICK_TEST <- TRUE` at the top of the script runs every step in a few minutes with fewer resamples; quick-test numbers are not the published values.

## Input files

Two Excel files, one per cohort. Metabolite values are creatinine-normalized concentrations as reported by the laboratory (not log-transformed). Column names must match exactly.

**NCI-MD (development cohort)**

| Column | Content |
|---|---|
| `Status (control=0,cases=1)` | case-control status |
| `CR`, `NANA`, `NCP_NM`, `CS_NM` | CR, NANA, CP, and CS |
| `Age` | years |
| `Sex (Male=1,Female=2)` | sex |
| `Race (AA=1,EA=2)` | self-reported race (descriptive analyses and comparison model only) |
| `Smoking (NSK=0,SK=1)` | 0 = never, 1 = ever |
| `St` | stage 1 to 4 (cases) |
| `Histology` | 0 = adenocarcinoma, 1 = squamous cell carcinoma |
| `Time_Survival_Months`, `Status_Dead` | follow-up in months and vital status (1 = died) |

**Colorado (validation cohort)**

| Column | Content |
|---|---|
| `status` | case-control status (0 = control, 1 = case) |
| `CR`, `NANA`, `NCP_nM`, `CS_nM` | CR, NANA, CP, and CS |
| `Age_org` | years |
| `Sex (Male=0,Female=1)` | `M` or `F` |
| `race (AA: 0, 1:EA, 2: Other, 3: Unknown )` | self-reported race as text (`African Am.` = African American) |
| `Smoking (NSK=0,SK=1)` | smoking history as free text, mapped to never or ever by the rules in the script (Supplementary Table S13 of the article) |
| `Stage_Org` | stage 1 to 4 (cases) |
| `Histology` | 0 = adenocarcinoma, 1 = squamous cell carcinoma |
| `Time_Survival_Months`, `Status_Dead` | follow-up in months and vital status (1 = died) |

## Outputs

Each figure and table is saved in `output/` as PDF, SVG, and 400-dpi TIFF (Arial 9 pt), labeled with its number in the article.

| Output | Article item |
|---|---|
| `Figure1` | uLCI distributions by case-control status and stage |
| `Figure2` | Stage-specific ROC curves |
| `Figure3` | Overall survival by uLCI tertile, stage I–II |
| `FigureS1`–`FigureS8` | Supplementary Figures S1–S8 |
| `Table1`, `Table2` | Tables 1 and 2 |
| `TableS2`–`TableS12`, `TableS14` | Supplementary Tables S2–S12 and S14 |
| `Tables_editable.docx` | all tables as editable Word tables |
| `Reviewer_Analyses_Summary` | each reviewer-requested analysis and its result |
| `ulci_revision_results.json` | every number reported in the article |

Supplementary Tables S1 (LC-MS/MS conditions) and S13 (Colorado smoking-history mapping rules) are descriptive and appear only in the Supplementary Data. Supplementary Table S14 reports a laboratory stability experiment whose summary values are entered in the script.

## Analyses

In order, the script performs:

- penalty selection and locking of the race-free model
- alternative and leave-one-metabolite-out models, refit by the same procedure in NCI-MD and applied unchanged to Colorado
- the originally submitted model including race (comparison only)
- Harrell bootstrap optimism correction, repeating the complete modeling procedure in each replicate
- discrimination with DeLong and bootstrap CIs, by stage, smoking status, histology, race, and sex, and after excluding stage IV cases
- Jonckheere-Terpstra trend across stage
- net reclassification and integrated discrimination improvement over age and smoking status
- calibration intercept and slope with bootstrap CIs, Hosmer-Lemeshow test, Brier score, and cross-validated logistic recalibration
- decision-curve analysis
- Kaplan-Meier and Cox models adjusted for stage and sex, with sensitivity analyses adjusted for age and smoking status
- nested cross-validation of k-nearest neighbors, support vector machine, random forest, and naive Bayes classifiers

Reporting follows TRIPOD+AI for the prediction model and REMARK for the prognostic analyses.

## Data availability

The participant-level data are not included in this repository because they come from human research participants and are subject to institutional and consent restrictions.

**What is available.** De-identified participant-level data for both cohorts, in exactly the format described under [Input files](#input-files): the four creatinine-normalized urinary metabolite concentrations (CR, NANA, CP, CS), age, sex, self-reported race, smoking status, case-control status, stage, histology, and survival follow-up. These are the files the script reads, so a recipient can reproduce every result in the article. Raw LC-MS/MS acquisition files can be requested in the same way.

**How to request the data.** Send an email to the corresponding author, Daxesh P. Patel (daxeshkumar.patel@nih.gov), with:

1. your name, position, and institution
2. a short description of the research question and planned analyses
3. the cohort or cohorts requested (NCI-MD, Colorado, or both)
4. confirmation that you will not attempt to identify any participant and will not share the data with third parties

**What happens next.** Requests are reviewed by the study investigators. Release requires approval by the relevant institutional review processes and a data use agreement between the institutions: NCI for the NCI-MD study, and the University of Colorado for the Colorado Lung Cancer Cohort. Data are released for noncommercial research consistent with participant consent.

**Using the model without the data.** The locked model is fully specified above and in Supplementary Table S2 of the article. To score your own samples, log1p-transform the creatinine-normalized metabolite values, standardize each feature with the NCI-MD means and SDs saved by the script in `output/ulci_revision_results.json`, and apply the coefficients. Probabilities should be recalibrated in any new population.

## Citation

Please cite the article and the archived release (see [`CITATION.cff`](CITATION.cff)):

> Khan MA, Pine SR, Gonzalez FJ, Wang XW, Harris CC, Patel DP. uLCI: code for an interpretable urinary metabolite index for lung cancer detection. Zenodo. https://doi.org/10.5281/zenodo.24899338

## License

See [`LICENSE`](LICENSE). This work was prepared by employees of the U.S. Government as part of their official duties and is dedicated to the public domain.

## Contact

Daxesh P. Patel, PhD, Laboratory of Human Carcinogenesis, Center for Cancer Research, National Cancer Institute, NIH. daxeshkumar.patel@nih.gov

Supported by the Intramural Research Program of the NIH, National Cancer Institute, Center for Cancer Research (ZIA BC 011492).
