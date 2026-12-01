# ============================================================
# LIFE-Adult final reanalysis
# 02 — Descriptives / Table 1
# ============================================================

required_pkgs <- c("dplyr", "openxlsx")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing_pkgs)>0) stop("Install missing packages: ", paste(missing_pkgs, collapse=", "))
library(dplyr); library(openxlsx)

input_csv <- "final_analysis_variables_R.csv"
if (!file.exists(input_csv)) stop("Run 01_build_final_dataset.R first.")
dat <- read.csv(input_csv, stringsAsFactors=FALSE, check.names=FALSE)

mean_sd <- function(x) c(n=sum(!is.na(x)), mean=mean(x,na.rm=TRUE), sd=sd(x,na.rm=TRUE))
med_iqr <- function(x) c(n=sum(!is.na(x)), median=median(x,na.rm=TRUE), q1=unname(quantile(x,.25,na.rm=TRUE)), q3=unname(quantile(x,.75,na.rm=TRUE)))

rows <- list(
  c(Characteristic="Total sample", n=nrow(dat), Value="—"),
  {z=mean_sd(dat$age_f); c(Characteristic="Age, years", n=z["n"], Value=sprintf("%.2f ± %.2f",z["mean"],z["sd"]))},
  c(Characteristic="Female sex", n=sum(!is.na(dat$female_f)), Value=sprintf("%d (%.1f%%)",sum(dat$female_f==1,na.rm=TRUE),100*mean(dat$female_f==1,na.rm=TRUE))),
  {z=mean_sd(dat$bmi_f); c(Characteristic="Body mass index, kg/m²", n=z["n"], Value=sprintf("%.2f ± %.2f",z["mean"],z["sd"]))},
  c(Characteristic="Current smoking", n=sum(!is.na(dat$current_smoking_f)), Value=sprintf("%d (%.1f%%)",sum(dat$current_smoking_f==1,na.rm=TRUE),100*mean(dat$current_smoking_f==1,na.rm=TRUE))),
  {z=med_iqr(dat$alcohol_f); c(Characteristic="Alcohol intake, g/day", n=z["n"], Value=sprintf("%.2f [%.2f, %.2f]",z["median"],z["q1"],z["q3"]))},
  c(Characteristic="Diabetes", n=sum(!is.na(dat$diabetes_num)), Value=sprintf("%d (%.1f%%)",sum(dat$diabetes_num==1,na.rm=TRUE),100*mean(dat$diabetes_num==1,na.rm=TRUE))),
  {z=mean_sd(dat$ids); c(Characteristic="IDS-SR total score", n=z["n"], Value=sprintf("%.2f ± %.2f",z["mean"],z["sd"]))},
  {z=mean_sd(dat$cesd); c(Characteristic="CES-D total score", n=z["n"], Value=sprintf("%.2f ± %.2f",z["mean"],z["sd"]))},
  {z=mean_sd(dat$psqi_f); c(Characteristic="PSQI global score", n=z["n"], Value=sprintf("%.2f ± %.2f",z["mean"],z["sd"]))},
  {z=mean_sd(dat$steps_mean_final); c(Characteristic="Mean daily steps, steps/day", n=z["n"], Value=sprintf("%.2f ± %.2f",z["mean"],z["sd"]))},
  {z=mean_sd(dat$diet); c(Characteristic="FFQ-based dietary score", n=z["n"], Value=sprintf("%.2f ± %.2f",z["mean"],z["sd"]))},
  {z=med_iqr(dat$il6_final); c(Characteristic="IL-6, pg/mL", n=z["n"], Value=sprintf("%.2f [%.2f, %.2f]",z["median"],z["q1"],z["q3"]))},
  {z=med_iqr(dat$hscrp_final); c(Characteristic="hsCRP, mg/L", n=z["n"], Value=sprintf("%.2f [%.2f, %.2f]",z["median"],z["q1"],z["q3"]))}
)

tab <- as.data.frame(do.call(rbind, rows), stringsAsFactors=FALSE)
tab$n <- as.integer(tab$n)
print(tab, row.names=FALSE)
write.xlsx(tab, "02_Table1_final_R.xlsx", overwrite=TRUE)
cat("\nWritten: 02_Table1_final_R.xlsx\n")
