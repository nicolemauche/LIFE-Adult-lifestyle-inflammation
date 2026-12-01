# ============================================================
# LIFE-Adult final reanalysis
# 03 — Staged primary regressions + predefined BH-FDR families
# M1: age + sex
# M2: + BMI + current smoking + alcohol (PRIMARY)
# M3: + PSQI
# ============================================================

required_pkgs <- c("dplyr", "openxlsx")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing_pkgs)>0) stop("Install missing packages: ", paste(missing_pkgs, collapse=", "))
library(dplyr); library(openxlsx)

dat <- read.csv("final_analysis_variables_R.csv", stringsAsFactors=FALSE, check.names=FALSE)

safe_scale <- function(x) as.numeric(scale(x))
fit_one <- function(data, outcome, predictor, covars) {
  vars <- unique(c(outcome,predictor,covars))
  d <- data[complete.cases(data[,vars,drop=FALSE]),vars,drop=FALSE]
  f <- as.formula(paste(outcome,"~",paste(c(predictor,covars),collapse=" + ")))
  m <- lm(f,data=d)
  sm <- summary(m)$coef[predictor,]
  ci <- confint(m,predictor,level=.95)
  dz <- as.data.frame(lapply(d, safe_scale))
  mz <- lm(f,data=dz)
  beta <- coef(mz)[predictor]
  data.frame(n=nrow(d), B=unname(sm[1]), SE=unname(sm[2]), CI_low=unname(ci[1]), CI_high=unname(ci[2]), Beta=unname(beta), p=unname(sm[4]))
}

spec <- data.frame(
  model_id=c("P1","P2","P3","P4","P5","P6","P7","P8"),
  outcome=c("ids","ids","log_il6","log_hscrp","log_il6","log_hscrp","ids","ids"),
  predictor=c("steps","diet","steps","steps","diet","diet","log_il6","log_hscrp"),
  family=c("lifestyle_depression","lifestyle_depression","lifestyle_inflammation","lifestyle_inflammation","lifestyle_inflammation","lifestyle_inflammation","inflammation_depression","inflammation_depression"),
  stringsAsFactors=FALSE)

covars <- list(M1=c("age_f","female_f"), M2=c("age_f","female_f","bmi_f","current_smoking_f","alcohol_f"), M3=c("age_f","female_f","bmi_f","current_smoking_f","alcohol_f","psqi_f"))

res <- bind_rows(lapply(seq_len(nrow(spec)), function(i) {
  bind_rows(lapply(names(covars), function(mod) {
    cbind(spec[i,c("model_id","outcome","predictor","family")], Model=mod,
          fit_one(dat,spec$outcome[i],spec$predictor[i],covars[[mod]]))
  }))
}))

# Primary FDR only within predefined M2 families
res$q <- NA_real_
for (fam in unique(spec$family)) {
  idx <- which(res$Model=="M2" & res$family==fam)
  res$q[idx] <- p.adjust(res$p[idx], method="BH")
}

cat("\nPrimary M2 results with BH-FDR:\n")
print(res %>% filter(Model=="M2") %>% select(model_id,outcome,predictor,n,B,Beta,p,q), row.names=FALSE)

# M2 refit in exactly the M3 complete-case sample
same_sample <- bind_rows(lapply(seq_len(nrow(spec)), function(i) {
  all_m3 <- unique(c(spec$outcome[i],spec$predictor[i],covars$M3))
  d3 <- dat[complete.cases(dat[,all_m3,drop=FALSE]),,drop=FALSE]
  a <- fit_one(dat,spec$outcome[i],spec$predictor[i],covars$M2)
  b <- fit_one(d3,spec$outcome[i],spec$predictor[i],covars$M2)
  c <- fit_one(dat,spec$outcome[i],spec$predictor[i],covars$M3)
  data.frame(model_id=spec$model_id[i],outcome=spec$outcome[i],predictor=spec$predictor[i],
             M2_full_n=a$n,M2_full_Beta=a$Beta,M2_full_p=a$p,
             M2_restricted_n=b$n,M2_restricted_Beta=b$Beta,M2_restricted_p=b$p,
             M3_n=c$n,M3_Beta=c$Beta,M3_p=c$p)
}))

write.xlsx(list(Staged=res, Primary_M2=res %>% filter(Model=="M2"), SameSample_M2_M3=same_sample),
           "03_primary_staged_regressions_R.xlsx", overwrite=TRUE)
cat("\nWritten: 03_primary_staged_regressions_R.xlsx\n")
