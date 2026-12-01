# ============================================================
# LIFE-Adult final reanalysis
# 04 — CES-D sensitivity + deterministic sensitivity regressions
# ============================================================
required_pkgs <- c("dplyr", "openxlsx")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing_pkgs)>0) stop("Install missing packages: ", paste(missing_pkgs, collapse=", "))
library(dplyr); library(openxlsx)
dat <- read.csv("final_analysis_variables_R.csv",stringsAsFactors=FALSE,check.names=FALSE)

fit_one <- function(data,outcome,predictor,covars){
  v=unique(c(outcome,predictor,covars)); d=data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
  f=as.formula(paste(outcome,"~",paste(c(predictor,covars),collapse=" + "))); m=lm(f,d)
  z=as.data.frame(lapply(d,function(x) as.numeric(scale(x)))); mz=lm(f,z)
  co=summary(m)$coef[predictor,]; ci=confint(m,predictor)
  data.frame(n=nrow(d),B=co[1],SE=co[2],CI_low=ci[1],CI_high=ci[2],Beta=coef(mz)[predictor],p=co[4])
}
M1=c("age_f","female_f"); M2=c("age_f","female_f","bmi_f","current_smoking_f","alcohol_f"); M3=c(M2,"psqi_f")

# CES-D
cesd_spec=data.frame(model_id=c("C1","C2","C3","C4"),outcome="cesd",predictor=c("steps","diet","log_il6","log_hscrp"),family=c("lifestyle_depression","lifestyle_depression","inflammation_depression","inflammation_depression"))
cesd=bind_rows(lapply(1:nrow(cesd_spec),function(i) bind_rows(lapply(c("M1","M2","M3"),function(mm){
  cv=get(mm); cbind(cesd_spec[i,],Model=mm,fit_one(dat,"cesd",cesd_spec$predictor[i],cv))
}))))
cesd$q=NA_real_
for(fam in unique(cesd$family)){idx=which(cesd$Model=="M2" & cesd$family==fam); cesd$q[idx]=p.adjust(cesd$p[idx],"BH")}

# LIFE-ES alternative diet sensitivity
life_es_spec=data.frame(model_id=c("LE1","LE2","LE3","LE4"),outcome=c("ids","log_il6","log_hscrp","cesd"),predictor="life_es")
life_es=bind_rows(lapply(1:nrow(life_es_spec),function(i) bind_rows(lapply(c("M2","M3"),function(mm){
  cbind(life_es_spec[i,],Model=mm,fit_one(dat,life_es_spec$outcome[i],"life_es",get(mm)))
}))))

# >=5 evaluable days
steps5_spec=data.frame(model_id=c("S5P1","S5P3","S5P4","S5C1"),outcome=c("ids","log_il6","log_hscrp","cesd"),predictor="steps_1000_5d")
steps5=bind_rows(lapply(1:nrow(steps5_spec),function(i) bind_rows(lapply(c("M2","M3"),function(mm){
  cbind(steps5_spec[i,],Model=mm,fit_one(dat,steps5_spec$outcome[i],"steps_1000_5d",get(mm)))
}))))

write.xlsx(list(CESD=cesd,LIFE_ES=life_es,Steps_5d=steps5),"04_CESD_and_sensitivities_R.xlsx",overwrite=TRUE)
cat("\nCES-D M2:\n"); print(cesd %>% filter(Model=="M2") %>% select(model_id,predictor,n,B,Beta,p,q),row.names=FALSE)
cat("\nWritten: 04_CESD_and_sensitivities_R.xlsx\n")
