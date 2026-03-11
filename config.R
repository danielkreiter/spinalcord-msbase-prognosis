# Parameters
SC_MRI_MAX_INTERVAL = 365.25 # Maximal number of days that spinal cord MRI may have taken place before CIS
EDSS_MAX_INTERVAL = 180 # Maximal number of days that EDSS was determined before baseline SC MRI
BRAIN_MRI_MAX_INTERVAL = 180 # Maximal number of days that baseline brain MRI took place after baseline SC MRI
MIN_FOLLOW_UP = 365.25 # Minimal follow-up after first EDSS
CDP_INTERVAL = 365.25 # Minimal interval to confirm disability progression

BIO_EFFECTIVENESS = list("ALE" = 5 * 365, "OCR" = 0.5*365, "RTX" = 0.5*365, "CLA" = 96 * 7, "NAT" = 60, "OFA" = 0.5 * 365, "MIT" = 0.5 * 365) # Biological effectiveness of DMTs in days

# Classification of DMTs and allowed add-on therapies
hdmt = c("NAT", "OCR", "MIT", "RTX", "CLA", "ALE", "OFA") # High efficacy-therapies
idmt = c("DMF", "SIP", "FIN", "PON", "OZA") # Intermediate efficacy-therapies
ldmt = c("GLA", "MTX", "AZA", "IVIG", "IFN", "TER", "MYC") # Low efficacy-therapies
allowed = c("FAM", "PRED", "PLAS", "VIT", "IVIG") # Allowed add-on therapies

# Libraries
library("svMisc")
library("ggplot2")
library("reticulate")
library("stringr")
library("jsonlite")
library("RColorBrewer")
library("doParallel")
library("foreach")
library("gtsummary")
library("labelled")
library("survival")
library("lubridate")
library("tidyr")
library("dplyr")
library("ggsurvfit")
library("survminer")
library("rms")
library("forplo")
library("scales")
library("ggpubr")
library("grid")
library("gridExtra")
library("gridtext")
library("ggtext")

# Function to fFormat p values
format_pval <- function(p, digits = 3) {
  sapply(p, function(x) {
    if (is.na(x)) return(NA_character_)
    if (x < 1e-5) "<0.00001"
    else if (x < 1e-4) "<0.0001"
    else if (x < 1e-3) "<0.001"
    else if (x < 1e-2) "<0.01"
    else if (x < 0.05) "<0.05"
    else sprintf(paste0("%.", digits, "f"), x)
  })
}

# Format p values for plots
format_pval_plot <- function(p, digits = 3) {
  sapply(p, function(x) {
    if (is.na(x)) return(NA_character_)
    if (x < 1e-5) "<b>p&lt;0.00001</b>"
    else if (x < 1e-4) "<b>p&lt;0.0001</b>"
    else if (x < 1e-3) "<b>p&lt;0.001</b>"
    else if (x < 1e-2) "<b>p&lt;0.01</b>"
    else if (x < 0.05) "<b>p&lt;0.05</b>"
    else sprintf(paste0("p = %.", digits, "f"), x)
  })
}

# Function to create forest plots from Cox models
forest_plot <- function(mod, title){
  pvals = summary(mod)$coefficients[, "Pr(>|z|)"]
  hr = summary(mod)$coefficients[, "exp(coef)"]
  lci = exp(confint(mod, level=0.95)[, "2.5 %"])
  uci = exp(confint(mod, level=0.95)[, "97.5 %"])
  mat = cbind(hr, lci, uci)
  forplo(mat, pval=format_pval(pvals), xlim=c(0.6,1.8), em="HR", title=title)
}

# For parallel computing
num_cores = detectCores() - 1
cluster = makeCluster(num_cores)
